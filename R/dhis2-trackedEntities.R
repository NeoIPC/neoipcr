get_trackedEntities_request <- function(
    req_base, dataset_options, programId, trackedEntityTypeId)
{
  # `orgUnit` is a base field: read_patients() always needs it — to mark
  # isTest (include_test_data = TRUE) or to filter out test units (FALSE),
  # which are exhaustive, plus hierarchy keys — and drops it after the joins.
  fields <- "trackedEntity,inactive,potentialDuplicate,orgUnit"
  attributeFields <- "attribute,value"

  if(dataset_options$include_unenrolled_patients)
    req_base <- req_base |>
    httr2::req_url_query(trackedEntityType = trackedEntityTypeId)
  else
  {
    req_base <- req_base |>
    httr2::req_url_query(program = programId)

    # A patient is fetched only for a stay the caller named. An open stay is an
    # ask under `include_incomplete` "enrollments" and a cancelled stay under
    # `include_cancelled_enrollments`; a patient held by either carries no
    # completed stay, so the request narrows to the completed program status
    # only where the caller named neither, or the patient of an open or
    # cancelled stay alone would be left out of the fetch altogether.
    wants_incomplete <- "enrollments" %in% dataset_options$include_incomplete
    wants_cancelled <- isTRUE(dataset_options$include_cancelled_enrollments)
    if (!wants_incomplete && !wants_cancelled)
      req_base <- req_base |>
      httr2::req_url_query(programStatus = "COMPLETED")
  }

  if(dataset_options$include_timestamps)
  {
    fields <- paste0(fields,",createdAt,createdAtClient,updatedAt,updatedAtClient")
    attributeFields <- paste0(attributeFields,",createdAt,updatedAt")
  }

  if(dataset_options$include_deleted)
    fields <- paste0(fields,",deleted")

  if(dataset_options$include_user != "no")
  {
    # Entity-level `storedBy` added in phase-b-event-details (closing
    # the latent-drop symmetric with enrollments + events). Previously
    # only per-attribute `storedBy` was requested; the entity itself
    # also carries one and it's now in `patients_cols`.
    fields <- paste0(
      fields,
      ",storedBy,createdBy[username],updatedBy[username]")
    attributeFields <- paste0(attributeFields,",storedBy")
  }

  fields <- paste0(fields, ",attributes[", attributeFields, "]")

  req_base |>
    httr2::req_url_path_append("trackedEntities") |>
    httr2::req_url_query(fields = fields)
}

read_patients <- function(trackedEntities, metadata, dataset_options)
{
  opts <- dataset_options

  .empty_result <- function()
    list(
      public             = compile_schema(patients_cols, opts),
      internal_map       = tibble::tibble(
        patient_key    = integer(),
        trackedEntity  = character()),
      reconciliation_log = .reconciliation_log())

  # Entity gate short-circuit: under `include_patient = "no"` the
  # public patients tibble is 0×0. `assert_schema` + `finalize_to_schema`
  # short-circuit too, but returning early here avoids running the
  # whole unnest / join / pivot pipeline on a dataset the caller has
  # explicitly opted out of.
  if (opts$include_patient == "no")
    return(.empty_result())

  # Empty-input guard: DHIS2 returned no tracked entities. Produce a
  # valid empty dataset rather than crashing on missing columns.
  if (nrow(trackedEntities) == 0L)
    return(.empty_result())

  # One row per tracked entity, with the attribute values in a table of their
  # own that is pivoted and joined onto it: a patient carrying none of the
  # selected attributes keeps its row, with those columns missing, instead of
  # leaving the dataset together with its attribute rows.
  patients <- trackedEntities |>
    dplyr::select(!"attributes")
  attribute_values <- trackedEntities |>
    dplyr::select("trackedEntity", "attributes") |>
    tidyr::unnest_longer("attributes") |>
    tidyr::unnest_wider("attributes", names_sep = "_") |>
    dplyr::inner_join(
      metadata$trackedEntityAttributes |>
        dplyr::select("attribute","code","valueType","optionSet"),
      dplyr::join_by("attributes_attribute" == "attribute")) |>
    dplyr::left_join(
      metadata$options |>
        dplyr::arrange(.data$optionSet_code, .data$sortOrder) |>
        dplyr::group_by(.data$optionSet_code) |>
        dplyr::summarise(levels = list(.data$code)),
      dplyr::join_by("optionSet" == "optionSet_code")) |>
    dplyr::select(!c("attributes_attribute", "optionSet"))

  # Filter attributes to the user-selected subset. Every attribute in
  # `patient_columns` is a code stem (e.g. "sex", "birth_weight"); the
  # DHIS2 TEA codes are `NEOIPC_[TEA_]<UPPER>`. The "id" → "patient_id"
  # mapping is the legacy naming preserved in the schema; everything
  # else is a 1:1 stem match against the lowercased/stripped code.
  allowed_codes <- .selected_patient_columns(opts)
  if ("id" %in% allowed_codes)
    allowed_codes <- c(allowed_codes, "patient_id")
  # `gest_age` pulls its paired `total_gestation_days` — per the schema
  # note, both TEAs carry the same datum in two shapes (text vs
  # integer) and stay in sync via DHIS2 program rules.
  # `gestational_age` is the user-facing patient_columns key; the
  # DHIS2-derived column codes are `gest_age` (text "25+4") and
  # `total_gestation_days` (integer total days). Both must be in
  # allowed_codes so the pre-pivot factor pinning picks them up.
  if ("gestational_age" %in% allowed_codes)
    allowed_codes <- c(allowed_codes, "gest_age", "total_gestation_days")
  # `include_invalid_patients` can be an exception list (records exempt
  # from the invalid-patient filter in `import_dhis2()`). When it is,
  # `patient_id` must remain accessible regardless of `patient_columns`
  # so the list can be matched onto the patients.
  if (has_exception_list(opts))
    allowed_codes <- c(allowed_codes, "patient_id")
  # The eligibility and range filters compare the birth weight and the total
  # gestation days whatever `patient_columns` selects, the total computed
  # from the gestational-age text where it is missing; the schema narrowing
  # at the end drops the three again unless selected.
  if (.patient_filters_run(opts))
    allowed_codes <- c(
      allowed_codes, "birth_weight", "total_gestation_days", "gest_age")
  # The reconciliation of the gestational age compares the text with the
  # total whatever `patient_columns` selects; the narrowing at the end drops
  # both again unless selected.
  if (.reconciliation_runs(opts))
    allowed_codes <- c(allowed_codes, "gest_age", "total_gestation_days")
  # Match against the normalized code (lowercase, NEOIPC_[TEA_]
  # prefix stripped) — same extraction that will run below.
  normalized_code <- stringr::str_extract(
    .fold_identifier_lower(attribute_values$code), "^neoipc_(tea_)?(.+)$", group = 2)
  attribute_values <- attribute_values |>
    dplyr::filter(normalized_code %in% allowed_codes)

  # Both tables carry timestamps: the tracked entity's own and each
  # attribute value's `attributes_createdAt` / `attributes_updatedAt`.
  timestamps <- if (dataset_options$include_timestamps)
    \(x) dplyr::mutate(x, dplyr::across(
      tidyselect::contains("At", ignore.case = FALSE), readr::parse_datetime))
  else
    \(x) dplyr::select(x, !tidyselect::contains("At", ignore.case = FALSE))
  patients <- timestamps(patients)
  attribute_values <- timestamps(attribute_values)

  if(dataset_options$include_user != "no")
  {
    patients <- patients |>
      resolve_user_fields(metadata, c("storedBy", "createdBy", "updatedBy"))
    attribute_values <- attribute_values |>
      resolve_user_fields(metadata, "attributes_storedBy")
  }
  # `metadata$users` → `metadata$.users_internal_map` on every lookup above.
  # `metadata$users` carries the public three-mode shape (0×0 / 1-col
  # `user_key` / full) declared by `users_cols`; pseudo mode intentionally
  # drops `username`, so FK substitution here must read the internal map
  # carrying `user_key + username + user` regardless of the public mode.
  # See `R/schema-orgunits.R::users_cols` and
  # `R/dhis2-users.R::read_metadata_users()`.

  if(!dataset_options$include_test_data ||
     length(dataset_options$country_filter) > 0 ||
     length(dataset_options$trial_filter) > 0)
    patients <- patients |>
      dplyr::semi_join(
        metadata$.departments_internal_map, dplyr::join_by("orgUnit"))

  # Pre-pivot factor-level pinning on `code`: guarantees one column per
  # expected TEA stem regardless of whether the input data carried
  # rows for every attribute. Paired with `pivot_wider(..., names_expand =
  # TRUE)` below, this closes the pivot-volatility hazard where a
  # filter-induced absence of one attribute's rows would silently drop
  # its columns from the pivot output.
  expected_codes <- c(
    "patient_id", "sex", "birth_weight", "gest_age",
    "total_gestation_days", "delivery_mode", "multiple_birth", "siblings")
  expected_codes <- intersect(expected_codes, allowed_codes)

  attribute_values <- attribute_values |>
    dplyr::mutate(
      attributes_value = convert_value(
        .data$attributes_value, .data$valueType, .data$levels),
      code = factor(
        stringr::str_extract(
          .fold_identifier_lower(.data$code), "^neoipc_(tea_)?(.+)$", group = 2),
        levels = expected_codes)
    ) |>
    tidyr::pivot_wider(
      id_cols = "trackedEntity",
      names_from = "code",
      values_from = tidyselect::starts_with("attributes_"),
      names_glue = "{code}_{.value}",
      names_vary = "slowest",
      names_expand = TRUE)

  # A patient without a value keeps a `NULL` in that value's list column,
  # which the unnest turns into `NA`.
  patients <- patients |>
    dplyr::left_join(attribute_values, dplyr::join_by("trackedEntity")) |>
    tidyr::unnest_longer(dplyr::ends_with("value"), keep_empty = TRUE) |>
    dplyr::rename_with(
      ~ stringr::str_remove(.x, "_attributes"),
      tidyselect::contains("_attributes_")) |>
    dplyr::rename_with(
      ~ stringr::str_remove(.x, "_value$"),
      tidyselect::ends_with("_value")) |>
    add_key_column("patient_key")

  if(dataset_options$include_department != "no" ||
     dataset_options$include_hospital != "no" ||
     dataset_options$include_country != "no" ||
     dataset_options$include_world_bank_class != "no" ||
     dataset_options$include_test_data ||
     has_exception_list(dataset_options))
  {
    # Select only the hierarchy columns the schema declares under
    # the current opts, plus orgUnit for the join key.
    hierarchy_cols <- intersect(
      c("department_key", "hospital_key", "country_key",
        "world_bank_class_key"),
      names(compile_schema(patients_cols, opts)))
    patients <- patients |>
      dplyr::left_join(
        metadata$.departments_internal_map |>
          dplyr::select(tidyselect::all_of(c("orgUnit", hierarchy_cols))),
        dplyr::join_by("orgUnit"))
  }

  # The `isTest` marker answers the patient's registered unit against the
  # test-unit ids, not against the departments map: a patient may be
  # registered at a unit that is no department, and a marker missing tells
  # nobody whether a record is a test unit.
  if(dataset_options$include_test_data)
    patients <- patients |>
      dplyr::mutate(isTest = .data$orgUnit %in% metadata$.test_unit_ids)

  # `orgUnit` is reader-internal scratch: fetched as a base field, consumed
  # by the departments join and the marker above and/or the test-unit
  # `semi_join` — which are exhaustive over `include_test_data` — and dropped
  # here before the schema finalize. `any_of` tolerates the (never-reached)
  # empty-body path.
  patients <- patients |>
    dplyr::select(!tidyselect::any_of("orgUnit"))

  # The coordinating centre's reconciliation of the gestational age (see
  # `reconcile` on `dhis2_dataset_options()`) runs here, before the filters
  # below, which judge the reconciled total: the internal map is built after
  # them, so a patient they remove leaves with its enrolments and events.
  reconciliation_log <- .reconciliation_log()
  if (.reconciliation_runs(opts)) {
    reconciled <- .reconcile_gestational_age(patients)
    patients <- reconciled$records
    reconciliation_log <- .reconciliation_log(reconciled$changes)
  }

  # Apply eligibility and range filters early so downstream joins operate on
  # fewer rows
  patients <- patients |>
    filter_patients(
      dataset_options$birth_weight_from,
      dataset_options$birth_weight_to,
      dataset_options$gestational_age_from,
      dataset_options$gestational_age_to,
      dataset_options$include_ineligible_patients)

  # Narrow to the public schema + loud-assert. `orgUnit` — the only
  # reader-internal column not declared on `patients_cols` — was dropped
  # above, so no `scratch` declaration is needed here: the birth weight, the
  # total gestation days and the gestational-age text are declared, and the
  # schema's selection under `opts` drops them unless selected.
  # Internal map: carries `patient_key + trackedEntity` for
  # downstream readers (read_enrollments) that need to substitute
  # the raw DHIS2 TE uid with the integer key. Built before finalize
  # so `trackedEntity` is always available regardless of schema gates.
  internal_map <- patients |>
    dplyr::select("patient_key", "trackedEntity")

  patients <- patients |>
    finalize_to_schema(patients_cols, opts)
  assert_schema(patients, patients_cols, opts)

  list(
    public             = patients,
    internal_map       = internal_map,
    reconciliation_log = reconciliation_log)
}
