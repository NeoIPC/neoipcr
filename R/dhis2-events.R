get_events_request <- function(req_base, dataset_options, programId)
{
  # `orgUnit` is a base field: read_events() always needs it — to mark isTest
  # (include_test_data = TRUE) or to filter out test units (FALSE), which are
  # exhaustive, plus hierarchy keys — and drops it after the joins.
  # `createdAt` is fetched whatever `include_timestamps` says, because it
  # decides the infection rank, which a dataset keeps always; the schema
  # keeps the timestamp column itself only under that opt-in.
  #
  # NEOIPC-COMPAT(dhis2-240-event-follow-up): DHIS2 2.40 calls an event's
  # follow-up mark `followup`, 2.41 sends it under that name and as `followUp`,
  # and later lines as `followUp` alone (`Event.java` of the tracker's views at
  # 2.40.12, 2.41.11, 2.42.7.1, and 2.43.3). A field that a line does not know
  # is left out of its answer without an error, so both are asked for, and
  # read_events() takes the one that came. Remove `followup` here, and its case
  # there, once `neoipcr_supported_versions()` lists no DHIS2 2.40 release.
  fields <- paste0(
    "event,programStage,enrollment,trackedEntity,occurredAt,followUp,followup,",
    "orgUnit,createdAt")
  dataValueFields <- "dataElement,value"

  if("events" %in% dataset_options$include_incomplete)
    fields <- paste0(fields,",status")
  else
    req_base <- req_base |>
    httr2::req_url_query(status = "COMPLETED")

  # The events endpoint filters an event by its ENROLMENT's program status:
  # `programStatus` reaches `JdbcEventStore` as `pi.status = :program_status`
  # (`TrackerEventCriteriaMapper.java:209` to `JdbcEventStore.java:1218-1221`,
  # DHIS2 2.40.12), so a pin to `COMPLETED` leaves out every event of a
  # cancelled or open stay. The enrolment read already fetches every status and
  # narrows on return, and `read_events()` joins the events to those returned
  # enrolments, so where an open or a cancelled stay is asked for this request
  # carries no completed-status pin and keeps only the returned stays' events.
  wants_incomplete <- "enrollments" %in% dataset_options$include_incomplete
  wants_cancelled <- isTRUE(dataset_options$include_cancelled_enrollments)
  if (!wants_incomplete && !wants_cancelled)
    req_base <- req_base |>
    httr2::req_url_query(programStatus = "COMPLETED")

  if(dataset_options$include_timestamps)
  {
    fields <- paste0(
      fields,
      ",scheduledAt,completedAt,createdAtClient,updatedAt,updatedAtClient")

    dataValueFields <- paste0(dataValueFields,",createdAt,updatedAt")
  }

  if(dataset_options$include_deleted)
    fields <- paste0(fields,",deleted")

  if("events" %in% dataset_options$include_notes)
    fields <- paste0(fields,",notes")

  if(dataset_options$include_user != "no")
  {
    # `completedBy` is a plain String in DHIS2 (Event.java) — no
    # `[username]` subselect needed. Added in phase-b-event-details
    # alongside the entity-level user-field merger from the old
    # `eventDetails` sidecar.
    fields <- paste0(
      fields,
      ",storedBy,createdBy[username],updatedBy[username],completedBy")
    # Per-DE companions extended in phase-b-event-details to cover all
    # five DataValue.java audit fields (was only `createdBy[username]`).
    dataValueFields <- paste0(
      dataValueFields,
      ",storedBy,createdBy[username],updatedBy[username]")
  }

  fields <- paste0(fields,",dataValues[", dataValueFields, "]")

  req_base |>
    httr2::req_url_path_append("events") |>
    httr2::req_url_query(program = programId) |>
    httr2::req_url_query(fields = fields)
}

read_events <- function(events, enrollments, metadata, dataset_options)
{
  opts <- dataset_options

  .empty_result <- function()
    list(
      public       = compile_schema(events_cols, opts),
      internal_map = tibble::tibble(
        event_key      = integer(),
        event          = character(),
        event_type_key = factor(
          character(),
          levels = c("adm","pro","bsi","nec","ssi","hap","end")),
        enrollment_key = integer(),
        patient_key    = integer(),
        occurredAt     = as.Date(character())))

  if (opts$include_event == "no")
    return(.empty_result())

  if (nrow(events) == 0L)
    return(.empty_result())

  if (opts$include_enrollment == "no" || opts$include_patient == "no")
    return(.empty_result())

  # Raw `programStage` → `event_type_key` + raw `enrollment` →
  # `enrollment_key` + `patient_key` substitution via internal maps.
  # `.enrollments_internal_map` carries enrollment_key + enrollment +
  # patient_key (patient_key derived from the enrollment→patient chain
  # inside read_enrollments, not from trackedEntity on the raw events),
  # the enrolment date, and the stay's organisation unit. The events
  # schema declares neither the date nor the unit, so the join takes the
  # links and the unit, renaming it to `enrollment_orgUnit` — the second
  # fat-lookup key below, beside the event's own `orgUnit`.
  # The raw data values and notes have no consumer on this frame:
  # `read_event_data()` and `read_event_notes()` pivot them from the raw
  # response the caller holds, and this reader takes their keys through
  # the internal map below. Dropping them first keeps the raw payload
  # out of every copy the joins below make.
  events <- events |>
    dplyr::select(!tidyselect::any_of(c("dataValues", "notes"))) |>
    dplyr::inner_join(
      metadata$.eventTypes_internal_map,
      dplyr::join_by("programStage")) |>
    dplyr::inner_join(
      metadata$.enrollments_internal_map |>
        dplyr::select("enrollment_key", "enrollment", "patient_key",
                      enrollment_orgUnit = tidyselect::any_of("orgUnit")),
      dplyr::join_by("enrollment")) |>
    dplyr::mutate(
      occurredAt = readr::parse_date(
        stringr::str_sub(.data$occurredAt, end = 10)))

  # The dataset calls the follow-up mark `followup`.
  # NEOIPC-COMPAT(dhis2-240-event-follow-up): see get_events_request(). An
  # answer without `followUp` has the mark under the dataset's name already.
  if ("followUp" %in% names(events))
    events <- events |>
      dplyr::select(!tidyselect::any_of("followup")) |>
      dplyr::rename(followup = "followUp")

  # Hierarchy key pairs: join the departments' internal map,
  # `metadata$.departments_internal_map`, twice — by the event's
  # own `orgUnit` for the `event_*` side, and by `enrollment_orgUnit`, the
  # unit of the event's enrolment, for the `enrollment_*` side — as
  # read_patients() and read_enrollments() do for their one join. The
  # joins run on the map's own columns, not the schema's: DHIS2 accepts
  # an event recorded outside its enrolment's unit, so the two sides are
  # resolved before the schema projects the tiers, and the internal map
  # below carries the pair to the form-data, findings, and notes readers
  # whatever tier the public events show.
  map_keys <- intersect(
    .hierarchy_key_names, names(metadata$.departments_internal_map))
  if (length(map_keys) > 0L) {
    event_map <- metadata$.departments_internal_map |>
      dplyr::select(tidyselect::all_of(c(
        "orgUnit", map_keys))) |>
      dplyr::rename_with(\(x) paste0("event_", x),
                         tidyselect::all_of(map_keys))
    events <- events |>
      dplyr::left_join(event_map, dplyr::join_by("orgUnit"))
  }
  # The `isTest` marker answers whether the unit that recorded the event is a
  # test unit. It comes from the test-unit ids, not from the internal map: an
  # event may stand at a unit no department filter and no departments table
  # knows, and a marker missing tells nobody whether a record is a test unit.
  if (isTRUE(opts$include_test_data))
    events <- events |>
      dplyr::mutate(isTest = .data$orgUnit %in% metadata$.test_unit_ids)
  if (length(map_keys) > 0L && "enrollment_orgUnit" %in% names(events)) {
    enrollment_map <- metadata$.departments_internal_map |>
      dplyr::select(tidyselect::all_of(c("orgUnit", map_keys))) |>
      dplyr::rename_with(\(x) "enrollment_orgUnit", tidyselect::all_of("orgUnit")) |>
      dplyr::rename_with(\(x) paste0("enrollment_", x),
                         tidyselect::all_of(map_keys))
    events <- events |>
      dplyr::left_join(enrollment_map, dplyr::join_by("enrollment_orgUnit"))
  }

  # A payload can lack the requested `status`; `finalize_to_schema` then
  # materializes the column as missing, and the import's convention reads
  # a missing status as completed. The conversion therefore runs only
  # when the column is there, since on an absent one it could only error.
  if ("events" %in% opts$include_incomplete && "status" %in% names(events))
    events <- events |>
      dplyr::mutate(
        status = factor(
          .data$status,
          levels = c(
            "ACTIVE", "COMPLETED", "VISITED", "SCHEDULE", "OVERDUE", "SKIPPED"))
      )

  # Test-data, country, and trial exclusion needs no filter of the events
  # here: the inner join on `.enrollments_internal_map` above reaches only
  # the stays that exclusion kept, which read_enrollments() applied to the
  # map before building it. Filtering the events on their own `orgUnit`
  # would instead drop an event of a kept stay recorded outside the
  # imported departments, which this import owes to the stay's department.

  # Entity-level user fields, matched on the username: `storedBy` and
  # `completedBy` carry it directly, `createdBy` and `updatedBy` are
  # requested as `createdBy[username]`.
  if (opts$include_user != "no")
    events <- events |>
      resolve_user_fields(
        metadata, c("storedBy", "createdBy", "updatedBy", "completedBy"))

  # Entity-level timestamps: the ISO-8601 Instants that `events_cols`
  # declares as POSIXct, which it does only under `include_timestamps` —
  # the same option that requests them in `get_events_request()`. The set
  # comes from the schema rather than from an "At" suffix, because
  # `occurredAt` ends in "At" too and is already a Date by now. `any_of()`
  # because DHIS2 omits a field that is null on every event in the
  # response; `finalize_to_schema()` materializes it as NA.
  datetime_cols <- names(purrr::keep(
    compile_schema(events_cols, opts), \(col) inherits(col, "POSIXct")))
  events <- events |>
    dplyr::mutate(dplyr::across(
      tidyselect::any_of(datetime_cols), readr::parse_datetime))

  # `orgUnit`, `enrollment_orgUnit`, `programStage`, `trackedEntity`,
  # `enrollment` are reader-internal scratch — fetched for the joins /
  # filter above and either substituted (programStage → event_type_key,
  # trackedEntity → patient_key, enrollment → enrollment_key) or used
  # only for the departments lookups (the two org units). `isTest` is
  # declared on events_cols and survives the finalize. `event` stays if
  # the id opt-in is set; the schema gates it. `dataValues` / `notes`
  # are dropped at the top of this reader, so they never reach here.
  events <- events |>
    add_key_column("event_key")

  # The infection rank: per patient, the patient record's infection forms
  # ranked by `createdAt` and then by the DHIS2 event id in code-point
  # order, since 2 forms saved in 1 request can share a `createdAt` to the
  # millisecond. The event key the import assigns is random; validation
  # rule 49 breaks a tie of one date by this rank instead. Forms with no
  # parseable `createdAt` are not ranked at all: the import cannot order
  # what it does not date.
  if ("createdAt" %in% names(events)) {
    # Already a POSIXct under `include_timestamps`, where the parse above
    # ran; still the fetched string otherwise.
    created_at <- events$createdAt
    if (is.character(created_at))
      created_at <- readr::parse_datetime(created_at)
    ranked <- (events$event_type_key %in% .infection_event_types) &
      !is.na(created_at)
    ranker <- tibble::tibble(
      patient_key = events$patient_key[ranked],
      event       = events$event[ranked],
      event_key   = events$event_key[ranked],
      created_at  = created_at[ranked]) |>
      # `event` orders in code points, whatever locale R runs in.
      dplyr::arrange(.data$patient_key, .data$created_at, .data$event,
                     .locale = "C") |>
      dplyr::mutate(infection_rank = dplyr::row_number(),
                    .by = "patient_key") |>
      dplyr::select("event_key", "infection_rank")
    events <- events |>
      dplyr::left_join(ranker, dplyr::join_by("event_key"))
  }

  # The links, the date, and the hierarchy pairs ride along for the
  # reconciliations and the child readers, which read them whatever
  # tier the public events carry: the pseudonymized tier leaves the
  # pairs and the links out of the public table, and the form-data,
  # findings, and notes children materialize them from here.
  internal_map <- events |>
    dplyr::select("event_key", "event", "event_type_key", "enrollment_key",
                  "patient_key", "occurredAt",
                  tidyselect::any_of(c(
                    paste0("event_", .hierarchy_key_names),
                    paste0("enrollment_", .hierarchy_key_names),
                    "isTest")))

  events <- events |>
    finalize_to_schema(
      events_cols, opts,
      scratch = c(
        "orgUnit", "enrollment_orgUnit", "programStage", "trackedEntity",
        "enrollment"))

  assert_schema(events, events_cols, opts)

  list(public = events, internal_map = internal_map)
}

# The links and hierarchy pairs `read_events()`' internal map carries,
# joined onto a child of the pseudonymized tier. What a form-data,
# findings, or notes child must take from that map is exactly what its
# own compiled schema declares: `col_inherited_from()` has decided that
# a key lands directly on the child only where the events table omits
# it. The join runs after the pivot, so the keys ride along as row keys
# rather than pivoting into per-DE payload, and before the
# finalize, so the values are present where the schema expects them
# instead of materializing as `NA`. Columns the child already carries
# are left out, which makes the synthesized empty shapes no-ops.
.event_child_keys_join <- function(child, processed_events, child_cols, opts)
{
  declared <- names(compile_schema(child_cols, opts))
  take <- setdiff(
    intersect(declared, setdiff(names(processed_events), "event")),
    c("event_key", names(child)))
  if (length(take) == 0L)
    return(child)
  child |>
    dplyr::left_join(
      processed_events |>
        dplyr::select(tidyselect::all_of(c("event_key", take))),
      dplyr::join_by("event_key"))
}

read_event_notes <- function(events, processed_events, metadata, dataset_options)
{
  opts <- dataset_options

  # Entity gate short-circuit. Under the schema contract the reader
  # ALWAYS returns a schema-shaped tibble (never NULL) — callers
  # guard on column presence, not null-ness.
  if (!entity_exists(event_notes_cols, opts))
    return(compile_schema(event_notes_cols, opts))

  if (nrow(events) == 0L)
    return(compile_schema(event_notes_cols, opts))

  events <- events |>
    dplyr::select("event", "notes") |>
    dplyr::inner_join(
      processed_events |>
        dplyr::select("event_key", "event"),
      dplyr::join_by("event")) |>
    dplyr::select("event_key", "notes") |>
    dplyr::filter(!is.na(.data$notes) & lengths(.data$notes) > 0)

  if (nrow(events) == 0) {
    public <- compile_schema(event_notes_cols, opts)
    assert_schema(public, event_notes_cols, opts)
    return(public)
  }

  events <- events |>
    tidyr::unnest_longer("notes") |>
    tidyr::hoist("notes",
      note = "note",
      value = "value",
      storedBy = "storedBy",
      storedAt = "storedAt",
      createdBy = "createdBy",
      .remove = TRUE)

  if (nrow(events) == 0) {
    public <- compile_schema(event_notes_cols, opts)
    assert_schema(public, event_notes_cols, opts)
    return(public)
  }

  # A note's `createdBy` is DHIS2's whole tracker User object, since the
  # request asks for `notes` without narrowing them, so it is matched on
  # the User's `uid`. `storedBy` is a plain username.
  if (opts$include_user != "no")
    events <- events |>
      resolve_user_fields(metadata, "createdBy", by = "uid") |>
      resolve_user_fields(metadata, "storedBy")

  if (opts$include_timestamps && "storedAt" %in% names(events))
    events <- events |>
      dplyr::mutate(storedAt = readr::parse_datetime(.data$storedAt))

  public <- events |>
    .event_child_keys_join(processed_events, event_notes_cols, opts) |>
    finalize_to_schema(event_notes_cols, opts)
  assert_schema(public, event_notes_cols, opts)

  public
}

read_event_data <- function(events, processed_events, metadata, dataset_options, event_type_key)
{
  opts <- dataset_options
  cols <- event_data_cols_for(event_type_key)

  # Entity gate short-circuit: under `include_event = "no"` every
  # per-event-type tibble is 0×0.
  if (!entity_exists(cols, opts))
    return(compile_schema(cols, opts))

  # Empty-input guard: when DHIS2 returns no events, parse_resp
  # produces a 0-col tibble — the select/unnest chain below would
  # crash on missing columns.
  if (nrow(events) == 0L)
    return(compile_schema(cols, opts))

  # Derive the set of declared DE codes for the pivot's `code`-factor
  # pinning. "Declared DE codes" = every schema atom minus the link /
  # hierarchy / isTest / vs_days columns minus the per-DE companion
  # columns (which the pivot generates from value + storedBy +
  # createdBy + updatedBy + createdAt + updatedAt). Under the schema
  # contract this set is a pure function of opts.
  all_names  <- names(compile_schema(cols, opts))
  non_de     <- c(
    "event_key", "enrollment_key", "patient_key", "isTest", "vs_days",
    paste0("event_", .hierarchy_key_names),
    paste0("enrollment_", .hierarchy_key_names))
  companion  <- grepl(
    "_(storedBy|createdBy|updatedBy|createdAt|updatedAt)$", all_names)
  de_codes   <- setdiff(all_names[!companion], non_de)

  events <- events |>
    dplyr::select("event", "dataValues") |>
    dplyr::inner_join(
      processed_events |>
        dplyr::filter(.data$event_type_key == !!event_type_key) |>
        dplyr::select("event", "event_key"),
      dplyr::join_by("event")) |>
    tidyr::unnest_longer("dataValues") |>
    tidyr::unnest_wider("dataValues") |>
    resolve_data_value_audit(metadata, opts)

  if (nrow(events) > 0) {
    events <- events |>
      dplyr::inner_join(
        metadata$dataElements |>
          dplyr::select("dataElement","code","valueType","optionSet"),
        dplyr::join_by("dataElement")) |>
      dplyr::left_join(
        metadata$options |>
          dplyr::arrange(.data$optionSet_code, .data$sortOrder) |>
          dplyr::group_by(.data$optionSet_code) |>
          dplyr::summarise(levels = list(.data$code)),
        dplyr::join_by("optionSet" == "optionSet_code")) |>
      dplyr::mutate(
        value = convert_value(.data$value, .data$valueType, .data$levels),
        code = stringr::str_extract(
          .fold_identifier_lower(.data$code),
          "^neoipc_(admission|surveillance_end|bsi|nec|hap|ssi|surgery)_(.+)$",
          group = 2),
        .keep = "unused") |>
      dplyr::select(!c("event","dataElement","optionSet"))

    # Apply pre-pivot renames for NEC / HAP so the schema's post-
    # rename DE codes match the data. `device_association → dev_ass`
    # on HAP; `secondary_bsi → sec_bsi` on NEC and HAP.
    if (event_type_key == "nec")
      events <- events |>
        dplyr::mutate(code = dplyr::if_else(
          .data$code == "secondary_bsi", "sec_bsi", .data$code))
    else if (event_type_key == "hap")
      events <- events |>
        dplyr::mutate(code = dplyr::recode_values(
          .data$code,
          "device_association" ~ "dev_ass",
          "secondary_bsi"      ~ "sec_bsi",
          default              = .data$code))

    # Filter to the declared DE codes. Pathogen + AB_SUBST codes fall
    # out here (they route to infectiousAgentFindings and substanceDays
    # in their own sub-tasks). LOS falls out for admission (dropped
    # per the protocol).
    events <- events |>
      dplyr::filter(.data$code %in% de_codes)

    # Pin the `code` factor to the declared DE codes so that
    # `pivot_wider(..., names_expand = TRUE)` guarantees one
    # column-group per declared code regardless of whether any
    # surviving event carried that DE. Closes the pivot-volatility
    # hazard (the `vs_days` crash was the canonical instance).
    events <- events |>
      dplyr::mutate(code = factor(.data$code, levels = de_codes))

    events <- events |>
      tidyr::pivot_wider(
        names_from  = "code",
        values_from = !c("code", "event_key"),
        names_glue  = "{code}_{.value}",
        names_vary  = "slowest",
        names_expand = TRUE) |>
      tidyr::unnest_longer(dplyr::ends_with("value"), keep_empty = TRUE) |>
      dplyr::relocate(dplyr::ends_with("value"), .after = "event_key") |>
      dplyr::rename_with(
        ~ stringr::str_extract(.x, "^(.+)_value$", 1),
        tidyselect::ends_with("_value"))
  } else {
    # No surviving events: synthesize the expected shape directly from
    # the schema. Without this branch, the pivot path above can't run
    # (no rows → no columns to expand), and finalize_to_schema would
    # fail looking for declared columns that don't exist.
    events <- compile_schema(cols, opts)
  }

  # Derived column: vs_days = inv_days + niv_days on surveillance-end.
  # Under the schema contract both operands are guaranteed present
  # (pre-pivot factor pinning + names_expand). The legacy reader's
  # crash on missing columns is fixed by construction.
  if (event_type_key == "end" && "vs_days" %in% all_names)
    events <- events |>
      dplyr::mutate(vs_days = .data$inv_days + .data$niv_days)

  # Tail loud-finalize + assertion. `finalize_to_schema` aborts on any
  # column the schema does not declare, drops declared columns that
  # `opts` excludes, and materializes absent included ones as NA;
  # `assert_schema` verifies the final shape.
  events <- .event_child_keys_join(events, processed_events, cols, opts) |>
    finalize_to_schema(cols, opts)
  assert_schema(events, cols, opts)

  events
}

# Reader for `infectiousAgentFindings` *and* its sibling
# `unknownPathogenNames`. Returns a list with both tibbles.
#
# The split is load-bearing here, not at the call site: `name` is in
# `findings_cols`'s `scratch` set (allowed into `finalize_to_schema()`
# but stripped from the public output, because the design keeps the
# main findings tibble lean — see the schema comment on
# `unknownPathogenNames_cols`). `split_unknown_pathogen_names()` reads
# `name`, so the split runs on the pre-finalize intermediate while `name`
# is still attached.
read_infectious_agent_findings <- function(events_raw, processed_events, metadata, dataset_options)
{
  opts <- dataset_options

  # Both children share the `include_event != "no"` gate. When closed,
  # emit each child's schema-shaped 0×0 directly.
  if (!entity_exists(findings_cols, opts))
    return(empty_findings_pair(opts))

  if (nrow(events_raw) == 0L)
    return(empty_findings_pair(opts))

  # Pre-pivot type levels: every DE-suffix this reader turns into a
  # column. `names_expand = TRUE` + this factor guarantees every
  # column exists regardless of data content — fixes failure pattern
  # #6 (missing `source` / `multiple` / resistance-marker / `name`
  # columns when no surviving pathogen carried the corresponding DE).
  type_levels <- c(
    "pathogen",           # base pathogen_key id
    "pathogen_source",    # BSI / HAP source code
    "pathogen_multiple",  # BSI multiple flag
    "pathogen_name",      # free-text pathogen name
    "pathogen_3gcr",
    "pathogen_car",
    "pathogen_cor",
    "pathogen_mrsa",
    "pathogen_vre")

  pathogen_data <- events_raw |>
    dplyr::select("event", "dataValues") |>
    dplyr::inner_join(
      processed_events |>
        dplyr::filter(.data$event_type_key %in% c("bsi","nec","ssi","hap")) |>
        dplyr::select("event", "event_key", "event_type_key"),
      dplyr::join_by("event"))

  if (nrow(pathogen_data) == 0)
    return(empty_findings_pair(opts))

  pathogen_data <- pathogen_data |>
    tidyr::unnest_longer("dataValues") |>
    tidyr::unnest_wider("dataValues")

  # A form nobody has filled in yet — one the validation pass reads among
  # the not-yet-completed records — returns an empty `dataValues` array,
  # which the unnest above drops to no rows; the readers' tables are then
  # empty, as without any finding.
  if (nrow(pathogen_data) == 0L)
    return(empty_findings_pair(opts))

  pathogen_data <- pathogen_data |>
    dplyr::inner_join(
      metadata$dataElements |>
        dplyr::select("dataElement", "code"),
      dplyr::join_by("dataElement")) |>
    dplyr::filter(stringr::str_detect(.data$code, "PATHOGEN_\\d"))

  if (nrow(pathogen_data) == 0)
    return(empty_findings_pair(opts))

  intermediate <- pathogen_data |>
    dplyr::mutate(
      type = factor(
        .fold_identifier_lower(stringr::str_replace(
          .data$code, "^.+(PATHOGEN)_\\d+(.*)$", "\\1\\2")),
        levels = type_levels),
      index = as.integer(stringr::str_replace(
        .data$code, "^.+PATHOGEN_(\\d+).*$", "\\1")),
      secondary_bsi = stringr::str_detect(.data$code, "_SEC_BSI_"),
      .keep = "unused") |>
    dplyr::select("event_key", "event_type_key", "type", "index",
                  "secondary_bsi", "value") |>
    tidyr::pivot_wider(
      names_from  = "type",
      values_from = "value",
      names_expand = TRUE) |>
    dplyr::rename_with(
      ~ stringr::str_extract(.x, "^pathogen_(.+)$", 1),
      .cols = tidyselect::starts_with("pathogen_")) |>
    dplyr::mutate(
      dplyr::across(
        tidyselect::all_of(c("3gcr", "car", "cor", "mrsa", "vre")),
        ~ factor(
          dplyr::recode_values(as.integer(.x),
                               0 ~ "no", 1 ~ "yes", -1 ~ "not_tested"),
          levels = c("no", "yes", "not_tested"))),
      multiple     = as.logical(.data$multiple),
      pathogen_key = as.integer(.data$pathogen),
      source = factor(
        dplyr::case_when(
          as.character(.data$event_type_key) == "bsi" &
            as.integer(.data$source) == 1L ~ "B",
          as.character(.data$event_type_key) == "bsi" &
            as.integer(.data$source) == 2L ~ "C",
          as.character(.data$event_type_key) == "bsi" &
            as.integer(.data$source) == 3L ~ "B+C",
          as.character(.data$event_type_key) == "hap" &
            as.integer(.data$source) == 1L ~ "U",
          as.character(.data$event_type_key) == "hap" &
            as.integer(.data$source) == 2L ~ "L",
          as.character(.data$event_type_key) == "hap" &
            as.integer(.data$source) == 3L ~ "U+L"),
        levels = c("B", "C", "B+C", "U", "L", "U+L")),
      .keep = "unused") |>
    add_key_column("agent_finding_key")

  unknownPathogenNames <- split_unknown_pathogen_names(intermediate, opts)

  # Every finding's slot and concept for the reconciliations, which read them
  # whatever tier the public findings carry: the pseudonymized tier leaves
  # them out.
  internal_map <- intermediate |>
    dplyr::select("agent_finding_key", "event_key", "secondary_bsi", "index",
                  "pathogen_key")

  findings <- intermediate |>
    .event_child_keys_join(processed_events, findings_cols, opts) |>
    finalize_to_schema(
      findings_cols, opts,
      scratch = c("event_type_key", "name", "pathogen"))
  assert_schema(findings, findings_cols, opts)

  list(
    infectiousAgentFindings = findings,
    unknownPathogenNames    = unknownPathogenNames,
    internal_map            = internal_map)
}

# Pre-finalize-intermediate → `unknownPathogenNames`. Reads the still-
# attached `name` column off the intermediate produced by
# `read_infectious_agent_findings()`; only that caller has the
# intermediate, so this is an internal helper, not an exported reader.
split_unknown_pathogen_names <- function(intermediate, opts)
{
  if (!entity_exists(unknownPathogenNames_cols, opts))
    return(compile_schema(unknownPathogenNames_cols, opts))

  public <- intermediate |>
    dplyr::filter(!is.na(.data$name) & nzchar(.data$name)) |>
    dplyr::select("agent_finding_key", "name") |>
    finalize_to_schema(unknownPathogenNames_cols, opts)
  assert_schema(public, unknownPathogenNames_cols, opts)

  public
}

empty_findings_pair <- function(opts)
{
  list(
    infectiousAgentFindings = compile_schema(findings_cols, opts),
    unknownPathogenNames    = compile_schema(unknownPathogenNames_cols, opts),
    internal_map            = tibble::tibble(
      agent_finding_key = integer(),
      event_key         = integer(),
      secondary_bsi     = logical(),
      index             = integer(),
      pathogen_key      = integer()))
}

read_substance_days <- function(events_raw, processed_events, metadata, dataset_options)
{
  opts <- dataset_options

  if (!entity_exists(substanceDays_cols, opts))
    return(compile_schema(substanceDays_cols, opts))

  if (nrow(events_raw) == 0L)
    return(compile_schema(substanceDays_cols, opts))

  pathogen_data <- events_raw |>
    dplyr::select("event", "dataValues") |>
    dplyr::inner_join(
      processed_events |>
        dplyr::select("event", "event_key"),
      dplyr::join_by("event"))

  if (nrow(pathogen_data) == 0) {
    public <- compile_schema(substanceDays_cols, opts)
    assert_schema(public, substanceDays_cols, opts)
    return(public)
  }

  pathogen_data <- pathogen_data |>
    tidyr::unnest_longer("dataValues") |>
    tidyr::unnest_wider("dataValues")

  # An event whose form returns an empty `dataValues` array — the same case
  # the findings reader guards — leaves no row for the slot pivot below.
  if (nrow(pathogen_data) == 0L) {
    public <- compile_schema(substanceDays_cols, opts)
    assert_schema(public, substanceDays_cols, opts)
    return(public)
  }

  public <- pathogen_data |>
    dplyr::inner_join(
      metadata$dataElements |>
        dplyr::select("dataElement", "code") |>
        dplyr::filter(stringr::str_starts(
          .data$code, "NEOIPC_SURVEILLANCE_END_AB_SUBST_\\d\\d")),
      dplyr::join_by("dataElement")) |>
    resolve_data_value_audit(metadata, opts) |>
    dplyr::select(!"dataElement") |>
    dplyr::mutate(
      # Substance slots are 2-digit zero-padded (AB_SUBST_01..AB_SUBST_99); capture both digits.
      index = as.integer(stringr::str_extract(
        .data$code,
        "^NEOIPC_SURVEILLANCE_END_AB_SUBST_(\\d\\d)(_DAYS)?$", 1)),
      name = factor(
        dplyr::if_else(
          stringr::str_ends(.data$code, "_DAYS"),
          "days", "substance_code"),
        levels = c("substance_code", "days")),
      .keep = "unused") |>
    # One row per slot. The substance and the days are separate data
    # values, each with its own audit fields, so those pivot into
    # per-value companions (`substance_code_createdBy`, `days_updatedAt`,
    # …) like every other value field; as id columns they would split a
    # slot whose two values were entered by different users or at
    # different times into two rows.
    tidyr::pivot_wider(
      id_cols      = c("event", "event_key", "index"),
      names_from   = "name",
      values_from  = !c("event", "event_key", "index", "name"),
      names_glue   = "{name}_{.value}",
      names_expand = TRUE) |>
    dplyr::rename_with(
      ~ stringr::str_extract(.x, "^(.+)_value$", 1),
      tidyselect::ends_with("_value")) |>
    dplyr::mutate(days = as.integer(.data$days)) |>
    .event_child_keys_join(processed_events, substanceDays_cols, opts) |>
    finalize_to_schema(substanceDays_cols, opts, scratch = "event")
  assert_schema(public, substanceDays_cols, opts)

  public
}

# Resolve the audit fields of DHIS2's tracker `DataValue` to the types of
# their per-value companion columns (see `event_data_attribute_cols()`):
# the three user fields to `user_key`, matched on the username, the two
# timestamps to POSIXct. Each timestamp is parsed only when present, since
# DHIS2 omits a field that is null on every data value in the response.
resolve_data_value_audit <- function(data_values, metadata, opts)
{
  if (opts$include_user != "no")
    data_values <- data_values |>
      resolve_user_fields(metadata, c("storedBy", "createdBy", "updatedBy"))

  if (isTRUE(opts$include_timestamps))
    data_values <- data_values |>
      dplyr::mutate(dplyr::across(
        tidyselect::any_of(c("createdAt", "updatedAt")),
        readr::parse_datetime))

  data_values
}
