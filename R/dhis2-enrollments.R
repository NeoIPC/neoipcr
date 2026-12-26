get_enrollments_request <- function(req_base, dataset_options, programId)
{
  # `orgUnit` is a base field: read_enrollments() always needs it — to mark
  # isTest (include_test_data = TRUE) or to filter out test units (FALSE), which
  # are exhaustive, plus hierarchy keys — and drops it after the joins.
  fields <- "enrollment,trackedEntity,enrolledAt,followUp,orgUnit"

  if("enrollments" %in% dataset_options$include_notes)
    fields <- paste0(fields, ",notes")

  # An open (not completed) stay and a cancelled stay are separate asks: open
  # stays under include_incomplete "enrollments", cancelled stays under
  # include_cancelled_enrollments. Either brings every program status and the
  # `status` column into the read; the returned-dataset filter then keeps each
  # kind the caller named. Fetching all and narrowing on return avoids a
  # multi-valued programStatus the API's treatment of which would need its own check.
  wants_incomplete <- "enrollments" %in% dataset_options$include_incomplete
  wants_cancelled <- isTRUE(dataset_options$include_cancelled_enrollments)
  if(wants_incomplete || wants_cancelled)
    fields <- paste0(fields,",status")
  else
    req_base <- req_base |>
      httr2::req_url_query(programStatus = "COMPLETED")

  if(dataset_options$include_timestamps)
    fields <- paste0(
      fields,
      ",occurredAt,createdAt,createdAtClient,updatedAt,updatedAtClient,completedAt")

  if(dataset_options$include_deleted)
    fields <- paste0(fields,",deleted")

  if(dataset_options$include_user != "no")
    fields <- paste0(
      fields,",completedBy,storedBy,createdBy[username],updatedBy[username]")

  req_base |>
    httr2::req_url_path_append("enrollments") |>
    httr2::req_url_query(program = programId) |>
    httr2::req_url_query(fields = fields)
}

read_enrollments <- function(enrollments, patients, metadata, dataset_options)
{
  opts <- dataset_options

  # Entity gate short-circuit: under `include_enrollment = "no"` the
  # public enrollments tibble is 0×0, and downstream readers that
  # consume `enrollments` must tolerate the empty shape. Matches the
  # pattern in `read_patients()`.
  .empty_result <- function()
    list(
      public       = compile_schema(enrollments_cols, opts),
      internal_map = tibble::tibble(
        enrollment_key = integer(),
        enrollment     = character(),
        patient_key    = integer(),
        enrolledAt     = as.Date(character()),
        orgUnit        = character()))

  if (opts$include_enrollment == "no")
    return(.empty_result())

  if (nrow(enrollments) == 0L)
    return(.empty_result())

  # Substitute raw DHIS2 `trackedEntity` UID with `patient_key` via
  # the orchestrator-internal patients map. The public patients tibble
  # may not carry `trackedEntity` (it's gated on include_dhis2_ids),
  # so the join goes through `.patients_internal_map` which always
  # carries `patient_key + trackedEntity` regardless of schema gates.
  enrollments <- enrollments |>
    dplyr::inner_join(
      metadata$.patients_internal_map,
      dplyr::join_by("trackedEntity")) |>
    dplyr::mutate(
      enrolledAt = readr::parse_date(
        stringr::str_sub(.data$enrolledAt, end = 10))) |>
    dplyr::select(!"trackedEntity")

  # A payload can lack the requested `status`; `finalize_to_schema` then
  # materializes the column as missing, and the import's convention reads
  # a missing status as completed. The conversion therefore runs only
  # when the column is there, since on an absent one it could only error.
  if(("enrollments" %in% dataset_options$include_incomplete ||
      isTRUE(dataset_options$include_cancelled_enrollments)) &&
     "status" %in% names(enrollments))
    enrollments <- enrollments |>
      dplyr::mutate(
        status = factor(.data$status, levels = c(
          "ACTIVE", "COMPLETED", "CANCELLED")))

  if(dataset_options$include_timestamps)
    enrollments <- enrollments |>
      dplyr::mutate(
        dplyr::across(
          tidyselect::any_of(
            c("occurredAt","createdAt","createdAtClient","updatedAt",
              "updatedAtClient","completedAt")), readr::parse_datetime))

  if(dataset_options$include_test_data ||
     dataset_options$include_department != "no" ||
     dataset_options$include_hospital != "no" ||
     dataset_options$include_country != "no" ||
     dataset_options$include_world_bank_class != "no" ||
     has_exception_list(dataset_options))
  {
    hierarchy_cols <- intersect(
      c("department_key", "hospital_key", "country_key",
        "world_bank_class_key"),
      names(compile_schema(enrollments_cols, opts)))
    enrollments <- enrollments |>
      dplyr::left_join(
        metadata$.departments_internal_map |>
          dplyr::select(tidyselect::all_of(c("orgUnit", hierarchy_cols))),
        dplyr::join_by("orgUnit"))
  }

  # The `isTest` marker answers the enrolment's own unit against the
  # test-unit ids, not against the departments map: a kept enrolment may
  # stand at a unit no department the import reads, and a marker missing
  # tells nobody whether a record is a test unit.
  if(dataset_options$include_test_data)
    enrollments <- enrollments |>
      dplyr::mutate(isTest = .data$orgUnit %in% metadata$.test_unit_ids)

  if(dataset_options$include_user != "no")
    enrollments <- enrollments |>
      resolve_user_fields(
        metadata, c("storedBy", "createdBy", "updatedBy", "completedBy"))

  if(!dataset_options$include_test_data ||
     length(dataset_options$country_filter) > 0 ||
     length(dataset_options$trial_filter) > 0)
    enrollments <- enrollments |>
      dplyr::semi_join(
        metadata$.departments_internal_map, dplyr::join_by("orgUnit"))

  enrollments <- enrollments |>
    add_key_column("enrollment_key")

  # The enrolment date and the unit ride along for downstream readers:
  # the reconciliation of the day of life reads the date, and the events
  # reader resolves the `enrollment_*` side of the hierarchy pair from
  # the unit, which no public enrolment tier carries. The unit is read
  # here, before the scratch drop below strips it from the working frame.
  internal_map <- enrollments |>
    dplyr::select("enrollment_key", "enrollment",
                  tidyselect::any_of("patient_key"), "enrolledAt",
                  tidyselect::any_of("orgUnit"))

  enrollments <- enrollments |>
    dplyr::select(!tidyselect::any_of("orgUnit"))

  # Narrow to the public schema + loud-assert.
  enrollments <- enrollments |>
    finalize_to_schema(enrollments_cols, opts,
                       scratch = c("trackedEntity", "notes"))
  assert_schema(enrollments, enrollments_cols, opts)

  list(public = enrollments, internal_map = internal_map)
}

# Enrollment-notes reader, mirroring `read_event_notes()`. The raw
# enrollments response carries a `notes` nested field per enrollment;
# the enrollment reader drops it via finalize_to_schema's scratch
# list so this reader needs the raw response as its first argument.
#
# Same user-lookup asymmetry as event notes (see
# `dhis2-events.R::read_event_notes` for the rationale): `createdBy`
# is a DHIS2 UID, so we join on the internal map's `user` column;
# `storedBy` is a username, so we join on `username`.
read_enrollment_notes <- function(enrollments_raw, processed_enrollments,
                                  metadata, dataset_options)
{
  opts <- dataset_options

  if (!entity_exists(enrollment_notes_cols, opts))
    return(compile_schema(enrollment_notes_cols, opts))

  if (nrow(enrollments_raw) == 0L)
    return(compile_schema(enrollment_notes_cols, opts))

  notes <- enrollments_raw |>
    dplyr::inner_join(
      processed_enrollments |>
        dplyr::select("enrollment_key", "enrollment"),
      dplyr::join_by("enrollment")) |>
    dplyr::select("enrollment_key", "notes") |>
    dplyr::filter(!is.na(.data$notes) & lengths(.data$notes) > 0)

  if (nrow(notes) == 0) {
    public <- compile_schema(enrollment_notes_cols, opts)
    assert_schema(public, enrollment_notes_cols, opts)
    return(public)
  }

  notes <- notes |>
    tidyr::unnest_longer("notes") |>
    tidyr::hoist("notes",
      note = "note",
      value = "value",
      storedBy = "storedBy",
      storedAt = "storedAt",
      createdBy = "createdBy",
      .remove = TRUE)

  if (nrow(notes) == 0) {
    public <- compile_schema(enrollment_notes_cols, opts)
    assert_schema(public, enrollment_notes_cols, opts)
    return(public)
  }

  if (opts$include_user != "no")
    notes <- notes |>
      resolve_user_fields(metadata, "createdBy", by = "uid") |>
      resolve_user_fields(metadata, "storedBy")

  if (opts$include_timestamps && "storedAt" %in% names(notes))
    notes <- notes |>
      dplyr::mutate(storedAt = readr::parse_datetime(.data$storedAt))

  public <- notes |>
    finalize_to_schema(enrollment_notes_cols, opts)
  assert_schema(public, enrollment_notes_cols, opts)

  public
}
