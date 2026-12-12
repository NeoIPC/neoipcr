#' Import data from a NeoIPC DHIS2 server
#'
#' @param connection_options The options to use for connecting to the DHIS2
#'  server.
#' @param dataset_options The options to use for the dataset configuration
#'
#' @returns A NeoIPC dataset. Its `validationResults` slot holds the findings
#'  of the import's validation pass in the shape [validate()] returns, the
#'  warnings' among them (see [validation_rule_severities()]), and flagged
#'  only on events of the stays the returned dataset held before the pass
#'  removed what its errors flag: the pass judges rules 19 and 49, and the
#'  attribution warnings 70 to 72, by the patient's every stay the import's
#'  org units hold, another period's and still-open ones included, and
#'  reports neither those stays nor the infections on them, though the
#'  context of warnings 70 to 72 can name a procedure of such a stay.
#'  Without
#'  the attributes that describe its run (`rules_run`, `rules_skipped` and
#'  `findings_exempted`) and with `NA` for a context value the pass read
#'  from a patient attribute the returned `patients` does not carry (rule 56's
#'  `siblings` and rule 58's `gest_age`, see `patient_columns` on
#'  [dhis2_dataset_options()]), and
#'  `validationSummary` counts them: one row per rule that flagged or
#'  exempted a record, with the rule's record kind — `patients`,
#'  `enrollments` or `events`, the level it is recorded on; see the table on
#'  [validate()] — `n_removed`, the distinct records an error rule flagged
#'  and the import removed, `n_exempted`, the distinct records the exception
#'  list exempted from the rule, and `n_warned`, the distinct records a
#'  warning flagged and the import kept — only an error removes a record, at
#'  patient level or at infection level;
#'  and one row per record kind, with `rule_id`
#'  `NA`, counting the distinct records of that kind the findings concern:
#'  every finding concerns its patient, a finding of an enrolment- or
#'  event-level rule also concerns its enrolment, and a finding of an
#'  event-level rule also concerns its event — only the `patients` and
#'  `enrollments` totals count findings of the rules whose error removes a
#'  patient, since a rule that flags an infection keeps the record and its
#'  stays — so the `patients` row's
#'  `n_removed` is the number of patients the pass removed. An exception
#'  keeps a record from the rule it names, not from the others: a record
#'  exempted from one rule and flagged under another counts in `n_exempted`
#'  for the one and in `n_removed` or `n_warned` for the other, and an error
#'  removes it all the same. Nor does it keep a record from the
#'  dataset's shape, which the summary does not describe: a patient without
#'  an enrolment exempted under rule 1 is exempted in the summary and stays
#'  only with `include_unenrolled_patients` (see [dhis2_dataset_options()]),
#'  and an enrolment without an admission form exempted under rule 26 is
#'  exempted in the summary and always leaves with the orphan removal that
#'  follows the pass, its patient with it when nothing else remains, since
#'  the admission-form invariant stands aside only under
#'  `include_invalid_patients = TRUE`, which runs no pass. Both slots are
#'  0×0 when the pass does not run: with `include_invalid_patients = TRUE`,
#'  or without patients.
#'
#'  Its `reconciliationSummary` slot counts the stored values the import
#'  repaired under `reconcile = TRUE` (see [dhis2_dataset_options()]) before
#'  its filters and the pass: one row per reconciliation, in the order of
#'  [reconciliation_ids()], zero counts included, with `reconciliation_id`;
#'  `record_kind`, the kind of record it acts on — `patients`, `enrollments`
#'  or `events`; `n_repaired`, the distinct records of that kind in the
#'  returned dataset it repaired; and `n_reported`, the ones it reported
#'  without repairing them. A record the import reconciled and then left out
#'  — outside the reporting period, or removed by a filter or by the pass —
#'  is not counted, so the summary describes the dataset it comes with. The
#'  counts are `NA` where the import could not read the records the
#'  reconciliation acts on, so that a 0 always means it read them and found
#'  none to change: reconciliations 1, 2, 5 and 6 act on the forms, which
#'  are read through their events and the events through their enrolments,
#'  so they count `NA` under `include_enrollment` or `include_event`
#'  `"no"`. The slot is 0×0 when the import reconciles nothing:
#'  under `reconcile = FALSE`, or without patients.
#'  [reconciliation_details()] lists the records themselves.
#'
#'  Beside the public tables the dataset keeps what an edition's recount of
#'  the two summaries reads from: `validationExempted`, the findings the
#'  exception list exempted, trimmed to `rule_id` and the three key columns
#'  because a finding's context carries the malformed value the exception is
#'  taken on; `editionClassValues`, the birth weight, total gestation days,
#'  and gestational-age text of every patient a finding names — the patients
#'  the pass removed included, whom no public table holds — judged as the
#'  pass judged them, the text alone standing for a patient whose stored
#'  total is missing; and `reconciliationLog`, the per-record log the
#'  reconciliation summary counts from, trimmed to reconciliation, action,
#'  and keys. The class values hold only the columns the returned patients
#'  table carries, shadowing the caller's selection rather than keeping an
#'  attribute the dataset dropped; `assert_data_protection()` guards all
#'  three slots against carrying more than these columns. Each is present
#'  exactly where the summary it feeds is populated; they ride on the raw
#'  dataset, and the reference- and department-report datasets, which carry
#'  the summaries, hold none of them.
#' @export
import_dhis2 <- function(
    connection_options = dhis2_connection_options(),
    dataset_options = dhis2_dataset_options())
{
  check_neoipcr_dhis2_conopt(connection_options)
  check_neoipcr_dhis2_dsopt(dataset_options)

  # Validation removes patients, so it has nothing to do when the caller
  # imports none: a metadata-only import must not trip the validation pass's
  # own option preconditions. With patients it needs the full enrollments and
  # events to check them against, and keeping unvalidated patients quietly
  # would contradict the option, so that case aborts here — before any
  # request is made — naming both ways out. The constructor stays permissive
  # on purpose: the option matrix the schema tests enumerate includes shapes
  # an import would refuse.
  validation_requested <-
    !rlang::is_bool(dataset_options$include_invalid_patients) ||
    dataset_options$include_invalid_patients == FALSE
  if (dataset_options$include_patient != "no" && validation_requested &&
      (dataset_options$include_enrollment != "full" ||
       dataset_options$include_event != "full"))
    rlang::abort(c(
      gettext("Validating patients needs the full enrollments and events to check them against."),
      x = gettextf(
        "%s is \"%s\" and %s is \"%s\", while %s asks for validation.",
        "`include_enrollment`", dataset_options$include_enrollment,
        "`include_event`", dataset_options$include_event,
        "`include_invalid_patients`"),
      i = gettextf("Import both with %s, or set %s to keep every patient unvalidated.",
                   "\"full\"", "`include_invalid_patients = TRUE`")),
      class = "neoipcr_validation_needs_facts")
  # An exception list is mapped onto the imported records by its record
  # columns and by the patients' ids, which only the full patient tier
  # carries; a list without them would fail inside that mapping, after every
  # request was made. Without patients the pass does not run and the list is
  # not read, so it is not checked either.
  if (dataset_options$include_patient != "no" &&
      !rlang::is_bool(dataset_options$include_invalid_patients)) {
    dataset_options$include_invalid_patients <- check_exception_list(
      dataset_options$include_invalid_patients,
      gettextf("%s must be %s, %s, or a data frame of exception records.",
               "`include_invalid_patients`", "`TRUE`", "`FALSE`"))
    if (dataset_options$include_patient != "full")
      rlang::abort(c(
        gettext("An exception list needs the full patient tier: its records are matched by patient id."),
        x = gettextf("%s is \"%s\".", "`include_patient`", dataset_options$include_patient),
        i = gettextf("Set %s (%s is kept for the matching whatever %s says), or drop the exception list.",
                     "`include_patient = \"full\"`", "`patient_id`", "`patient_columns`")),
        class = "neoipcr_validation_needs_facts")
    if (dataset_options$include_department == "no")
      rlang::abort(c(
        gettext("An exception list needs a department tier: its records are matched within their department."),
        x = gettextf("%s is \"%s\".", "`include_department`", "no"),
        i = gettextf("Set %s to %s or %s, or set %s to keep every patient unvalidated.",
                     "`include_department`", "\"pseudo\"", "\"full\"",
                     "`include_invalid_patients = TRUE`")),
        class = "neoipcr_validation_needs_facts")
  }
  # Rules 64 and 65 compare a record's department with its stay's, which a
  # department tier of "no" leaves out of every table; both rules would
  # skip and `.assert_no_rule_skipped()` would abort the import under
  # `neoipcr_validation_rule_skipped` only after the last request. This
  # check refuses the combination before the first one and names the tier
  # it needs. The list above names the tier its own records need, so this
  # general check follows it.
  if (dataset_options$include_patient != "no" && validation_requested &&
      dataset_options$include_department == "no")
    rlang::abort(c(
      gettext("Validating patients needs a department tier: rules 64 and 65 compare a record's department with its stay's."),
      x = gettextf("%s is \"%s\".", "`include_department`", "no"),
      i = gettextf("Set %s to %s or %s, or set %s to keep every patient unvalidated.",
                   "`include_department`", "\"pseudo\"", "\"full\"",
                   "`include_invalid_patients = TRUE`")),
      class = "neoipcr_validation_needs_facts")

  d2req_base <- dhis2_request(connection_options)

  user_info <- d2req_base |>
    get_user_info()

  metadata <- get_metadata(d2req_base, user_info, dataset_options)

  # The metadata read settles the department count: with more than one
  # department an exception list's records join on the department code as
  # well (see `resolve_validation_exceptions()`), so a list without it is
  # refused here, before the tracker requests. A count of zero is a filter
  # that matched nothing, which is diagnosed as such below.
  if (dataset_options$include_patient != "no" && validation_requested &&
      !rlang::is_bool(dataset_options$include_invalid_patients) &&
      nrow(metadata$.departments_internal_map) > 1L &&
      !("DEPARTMENT_CODE" %in% names(dataset_options$include_invalid_patients)))
    rlang::abort(c(
      gettextf("The exception list needs %s when more than one department is imported.",
               "`DEPARTMENT_CODE`"),
      x = sprintf(ngettext(nrow(metadata$.departments_internal_map),
                           "%d department was imported.",
                           "%d departments were imported."),
                  nrow(metadata$.departments_internal_map)),
      i = gettextf("Add the column, or narrow the import to one department with %s.",
                   "`department_filter`")),
      class = "neoipcr_invalid_exception_list")

  tracker_req <- d2req_base |>
    httr2::req_url_path_append("tracker") |>
    httr2::req_url_query(
      skipPaging = "true",
      includeDeleted = tolower(dataset_options$include_deleted))

  # Push org unit filters to the API to reduce network traffic and memory use.
  # metadata$departments and metadata$countries are already filtered during
  # metadata processing (assemble_metadata), so we can use them directly.
  #
  # trackedEntities and enrollments accept a multi-UID org-unit parameter; the
  # /tracker/events endpoint takes only a single org unit, so a country- or
  # access-scoped import fans its event requests out one org unit per request.
  # A department or trial filter does not scope the events by org unit at all:
  # it scopes the stays, and an event of a scoped stay may be recorded under a
  # unit the scoping does not name, where an org-unit request would never see
  # it — while the import counts that event for the stay's department. The
  # events follow the enrolments instead: the import reads the scoped
  # enrolments first and then requests their events through repeated
  # `enrollments` parameters, chunked per `.event_enrolment_chunk_size`. The
  # endpoint parses that parameter on every supported line, as
  # `TrackerEventCriteria.enrollments` on 2.40 and
  # `EventRequestParams.enrollments` on 2.41 onward. These requests carry
  # no org-unit parameter, and with neither org unit nor ou mode DHIS2
  # defaults to ACCESSIBLE, searching the importing user's accessible units
  # (`TrackerEventCriteriaMapperUtils.getOrgUnitMode` at 2.40.12,
  # `RequestParamsValidator.validateOrgUnitMode` at 2.41.9.1); an event
  # recorded beyond that reach stays out.
  #
  # All requests of one phase run in parallel. The org-unit query differs
  # across DHIS2 lines AND between endpoints, so it is built from
  # `dhis2_ou_dialect()`:
  #   * `mode_key` (ouMode -> orgUnitMode in 2.41) applies to every request
  #     scoped by org unit.
  #   * `ou_key` (orgUnit -> orgUnits in 2.41) + the multi-UID separator apply
  #     ONLY to trackedEntities/enrollments. The events endpoint keeps the
  #     SINGULAR `orgUnit` parameter on every line — it never gained `orgUnits`
  #     — so `event_ou_query()` hardcodes it. (Sending `orgUnits` to
  #     /tracker/events on 2.41+ makes the server drop the unknown param and
  #     reject the request with HTTP 400.)
  dialect  <- dhis2_ou_dialect(metadata$system$version)
  mode_key <- dialect$mode_key
  ou_key   <- dialect$ou_key

  ou_query <- function(mode, ou_value)
    stats::setNames(list(mode, ou_value), c(mode_key, ou_key))

  event_ou_query <- function(mode, id)
    stats::setNames(list(mode, id), c(mode_key, "orgUnit"))

  multi_uid <- dialect$multi_uid

  # A department or trial filter scopes stays, so its events follow the stay's
  # enrolments; a country filter and the access scope name org-unit subtrees
  # that the events endpoint serves per unit.
  by_enrolments <- length(dataset_options$department_filter) > 0 ||
                   length(dataset_options$trial_filter) > 0

  if (by_enrolments) {
    dept_ids <- metadata$.departments_internal_map |>
      dplyr::pull(.data$orgUnit)

    logger::log_debug(
      "department selection: {length(dataset_options$department_filter)} department code(s) and {length(dataset_options$trial_filter)} trial code(s) resolved to {length(dept_ids)} accessible org unit(s)",
      namespace = "neoipcr")
    # An empty resolution here sends `orgUnit=` blank, which DHIS2 rejects with a
    # cryptic 409 ("At least one organisation unit must be specified"). Surface
    # the actual cause: the most common one is selecting a test department while
    # include_test_data is FALSE, since test units are dropped (dhis2-metadata.R)
    # before the department and trial filters are applied; for a trial, that its
    # member departments lie outside the org units the account can see.
    if (length(dept_ids) == 0L) {
      by_department <- length(dataset_options$department_filter) > 0
      by_trial <- length(dataset_options$trial_filter) > 0
      # Both filters make a plural subject, which a translation may have to
      # agree with, so each case is a sentence of its own.
      headline <- if (by_department && by_trial)
        gettextf(
          "%s and %s matched no accessible %s org unit after metadata filtering; a tracker query with no org unit would be rejected by DHIS2.",
          "department_filter", "trial_filter", "NEO_DEPARTMENT")
      else
        gettextf(
          "%s matched no accessible %s org unit after metadata filtering; a tracker query with no org unit would be rejected by DHIS2.",
          if (by_department) "department_filter" else "trial_filter", "NEO_DEPARTMENT")
      rlang::abort(
        c(headline,
          "i" = if (by_department)
            gettextf("If a test department was selected, set %s (it is %s).",
                     "include_test_data = TRUE", dataset_options$include_test_data),
          "i" = if (by_trial)
            gettext("A trial's member departments may lie outside the org units the account can see.")),
        class = "neoipcr_empty_department_filter")
    }

    te_enrl_req <- tracker_req |>
      httr2::req_url_query(!!!ou_query("SELECTED", multi_uid(dept_ids)))

  } else if (length(dataset_options$country_filter) > 0) {
    # The raw DHIS2 `country` id lives on the orchestrator-internal
    # countries map (not on `metadata$countries`, which is the
    # schema-conformant public tibble under the three-mode contract).
    country_ids <- metadata$.countries_internal_map |>
      dplyr::pull(.data$country)

    te_enrl_req <- tracker_req |>
      httr2::req_url_query(!!!ou_query("DESCENDANTS", multi_uid(country_ids)))

    event_reqs <- lapply(country_ids, \(id) tracker_req |>
      httr2::req_url_query(!!!event_ou_query("DESCENDANTS", id)))

  } else {
    te_enrl_req <- tracker_req |>
      httr2::req_url_query(!!!stats::setNames(list("ACCESSIBLE"), mode_key))
    event_reqs <- list(te_enrl_req)
  }

  # The validation pass judges rules 19 and 49, and the attribution warnings
  # 70 to 72, by every stay of the patient record the import's org units
  # hold — those of other reporting periods and
  # those still open — before the period narrows the dataset, so with the pass
  # to run the import also fetches the patients, enrolments and events that
  # are not completed, whatever `include_incomplete` asks the dataset to
  # hold. A stay of the patient record in an org unit the import was not
  # asked for is in none of its reads and no base: a department-scoped import
  # and a network-wide one can thus judge one patient record differently.
  # The patients go wide with the rest because the server's program-status
  # filter answers only with patients holding one completed stay, and a stay
  # still open belongs to the judgment the same as a stay of another period.
  # What is returned still selects exactly what the options asked for: the
  # wide fetch serves the pass's judgment alone (see the narrowing after the
  # pass below).
  read_options <- dataset_options
  if (.validation_pass_runs(dataset_options))
    read_options$include_incomplete <- union(
      dataset_options$include_incomplete, c("enrollments", "events"))

  te_enrl_reqs <- list(
    trackedEntities = get_trackedEntities_request(
      te_enrl_req,
      read_options,
      metadata$programId,
      metadata$trackedEntityTypeId),
    enrollments = get_enrollments_request(
      te_enrl_req, read_options, metadata$programId))

  # Issue one parallel batch, trace each response (URL + status only) before
  # the error check so a failed sibling request is still logged, and abort on
  # any HTTP error with the response body. With on_error = "continue", failed
  # requests come back as error objects (class httr2_error), not responses.
  perform_batch <- function(reqs, endpoints) {
    if (length(reqs) == 0L) return(list())
    resps <- reqs |>
      httr2::req_perform_parallel(progress = FALSE, on_error = "continue")
    for (i in seq_along(resps)) log_dhis2_request(resps[[i]], endpoints[[i]])
    for (i in seq_along(resps)) {
      if (rlang::is_error(resps[[i]])) {
        err <- resps[[i]]
        resp <- err$resp
        body <- tryCatch(
          httr2::resp_body_string(resp),
          error = \(e) conditionMessage(err))
        status <- tryCatch(
          httr2::resp_status(resp),
          error = \(e) gettext("unknown"))
        rlang::abort(gettextf(
          "DHIS2 %s returned HTTP %s.\nResponse body:\n%s",
          paste0("tracker/", endpoints[i]), status, body))
      }
    }
    resps
  }

  parse_resp <- \(resp) {
    tbl <- httr2::resp_body_json(resp) |>
      tibble::tibble() |>
      tidyr::unnest_longer(1)
    if (nrow(tbl) == 0 || ncol(tbl) == 0)
      return(tibble::tibble())
    tbl <- tidyr::unnest_wider(tbl, 1)
    # An event response whose events all hold empty `dataValues` arrays
    # leaves that column logical, not the list of per-event value rows the
    # readers' unnests expect; empty rows then read as valueless forms.
    if ("dataValues" %in% names(tbl) && !rlang::is_bare_list(tbl$dataValues))
      tbl$dataValues <- rep(list(NULL), nrow(tbl))
    tbl
  }

  if (by_enrolments) {
    # The events cannot be asked for beside the patients and stays: they ride
    # on the enrolments this first batch reads.
    resps <- perform_batch(te_enrl_reqs, names(te_enrl_reqs))
    trackedEntities_raw <- parse_resp(resps[[1]])
    enrollments_raw <- parse_resp(resps[[2]])

    enrollment_uids <- unique(enrollments_raw$enrollment)
    chunks <- .enrolment_chunks(enrollment_uids)
    logger::log_debug(
      "DHIS2 tracker: issuing {length(chunks)} event requests over {length(enrollment_uids)} enrolment(s)",
      namespace = "neoipcr")
    event_reqs <- lapply(chunks, \(uids) get_events_request(
      tracker_req |>
        httr2::req_url_query(enrollments = uids, .multi = "explode"),
      read_options, metadata$programId))
    events_raw <- perform_batch(
      event_reqs, rep("events", length(event_reqs))) |>
      purrr::map(parse_resp) |>
      purrr::list_rbind()
  } else {
    reqs <- c(
      te_enrl_reqs,
      lapply(event_reqs, \(req)
        get_events_request(req, read_options, metadata$programId)))
    logger::log_debug(
      "DHIS2 tracker: issuing {length(reqs)} requests ({length(reqs) - 2L} event org-unit splits)",
      namespace = "neoipcr")
    resps <- perform_batch(
      reqs,
      c("trackedEntities", "enrollments",
        rep("events", length(reqs) - 2L)))
    trackedEntities_raw <- parse_resp(resps[[1]])
    enrollments_raw <- parse_resp(resps[[2]])
    events_raw <- resps[-(1:2)] |>
      purrr::map(parse_resp) |>
      purrr::list_rbind()
  }

  logger::log_info(
    "DHIS2 imported: trackedEntities={nrow(trackedEntities_raw)} enrollments={nrow(enrollments_raw)} events={nrow(events_raw)}",
    namespace = "neoipcr")

  # The validation pass reads patient attributes whatever the caller selected
  # (`.pass_patient_columns`: rule 56 the multiple-birth flag and the number of
  # infants, rules 57 and 73 the birth weight and the gestational age, rule 58
  # the gestational-age text): with the pass to run, the patients are read as the
  # full tier with those added to the selection (the pseudonymized tier's
  # selection being its key alone), and are narrowed to the requested shape
  # once the pass has run, the findings' context with them, so the dataset
  # holds only the patient attributes that were asked for.
  patient_read_options <- dataset_options
  if (.validation_pass_runs(dataset_options)) {
    patient_read_options$include_patient <- "full"
    patient_read_options$patient_columns <- union(
      if (dataset_options$include_patient == "full")
        .selected_patient_columns(dataset_options),
      .pass_patient_columns)
  }
  patients_result <- read_patients(trackedEntities_raw, metadata, patient_read_options)
  patients <- patients_result$public
  metadata$.patients_internal_map <- patients_result$internal_map
  # The records the reconciliations act on, from the patient reader on; the
  # summary counts the ones the returned dataset still holds.
  metadata$.reconciliation_log <- patients_result$reconciliation_log

  enrollments_result <- read_enrollments(enrollments_raw, patients, metadata, read_options)
  enrollments <- enrollments_result$public
  metadata$.enrollments_internal_map <- enrollments_result$internal_map

  # Rule 65 asks whether the patient's own department stands under none of
  # its stays, a question about the whole record: the stays the reporting
  # period narrows away further down are outside the period, not gone from
  # the record, and the pass may not read them as gone — under a period it
  # judges the patient on the stays this import read that are not cancelled,
  # which is what keeps a transfer within the network silent; a cancelled
  # stay leaves the pass with everything it carries. The findings can name
  # only the patients the narrowed dataset holds, so nothing reaches a
  # dropped one. Both keys of the pair belong in the offer: the patient tier
  # gates `patient_key` on the enrolments on its own, independently of the
  # department tier that gates the stay's department key.
  if (all(c("patient_key", "department_key") %in% names(enrollments)))
    metadata$.stays_read <-
      .non_cancelled_enrolments(enrollments) |>
        dplyr::select("patient_key", "department_key")

  events_result <- read_events(events_raw, enrollments, metadata, read_options)
  events <- events_result$public
  metadata$.events_internal_map <- events_result$internal_map

  # The reporting period narrows the dataset to the enrolments whose
  # surveillance ended in it, together with their events and the patients they
  # leave enrolled. Without the validation pass this runs before the form data
  # is read: the readers follow the event map, so narrowing it to the kept
  # events narrows them, and nothing outside the period reaches the caller.
  # With the pass it runs after rules 19 and 49, and the attribution warnings
  # 70 to 72, have judged every stay of the patient record and before the rest
  # of the rules run, so the rest judge the period's stays as this function
  # always made them: neither an out-of-period enrolment stripped of its end
  # form nor a patient stripped of every enrolment is reported as invalid.
  if (!.validation_pass_runs(dataset_options)) {
    narrowed <- narrow_to_surveillance_period(
      patients, enrollments, events,
      dataset_options$surveillance_end_from,
      dataset_options$surveillance_end_to)
    patients    <- narrowed$patients
    enrollments <- narrowed$enrollments
    events      <- narrowed$events
    if ("event_key" %in% names(events))
      metadata$.events_internal_map <- metadata$.events_internal_map |>
        dplyr::semi_join(events, dplyr::join_by("event_key"))
  }

  admissionData <- read_event_data(
    events_raw, metadata$.events_internal_map, metadata, dataset_options, "adm")

  metadata$dataset_options <- dataset_options

  # The notes are matched to their enrolment on the DHIS2 enrolment id,
  # which the internal map always carries and the public enrolments only
  # when read in full under `include_dhis2_ids`. The notes of an enrolment
  # the reporting period or the validation pass leaves out go with it in
  # the post-filter.
  enrollment_notes <- read_enrollment_notes(
    enrollments_raw, metadata$.enrollments_internal_map, metadata,
    dataset_options)
  eventNotes <- read_event_notes(
    events_raw, metadata$.events_internal_map, metadata, dataset_options)
  surveillanceEndData <- read_event_data(
    events_raw, metadata$.events_internal_map, metadata, dataset_options, "end")
  sepsisData <- read_event_data(
    events_raw, metadata$.events_internal_map, metadata, dataset_options, "bsi")
  necData <- read_event_data(
    events_raw, metadata$.events_internal_map, metadata, dataset_options, "nec")
  pneumoniaData <- read_event_data(
    events_raw, metadata$.events_internal_map, metadata, dataset_options, "hap")
  surgeryData <- read_event_data(
    events_raw, metadata$.events_internal_map, metadata, dataset_options, "pro")
  ssiData <- read_event_data(
    events_raw, metadata$.events_internal_map, metadata, dataset_options, "ssi")

  findings_pair <- read_infectious_agent_findings(
    events_raw, metadata$.events_internal_map, metadata, dataset_options)
  infectiousAgentFindings <- findings_pair$infectiousAgentFindings
  unknownPathogenNames    <- findings_pair$unknownPathogenNames

  substanceDays <- read_substance_days(
    events_raw, metadata$.events_internal_map, metadata, dataset_options)
  # read_substance_days_details

  # The coordinating centre's reconciliation of the forms (see `reconcile` on
  # `dhis2_dataset_options()`), before the admission filter below and the
  # pass, which judge the reconciled values. It reads the links and dates off
  # the internal maps, which carry them whatever tier the public tibbles
  # have. Without the pass the event map is narrowed to the reporting period
  # first; with it, reconciliation repairs every form the wide read brought
  # in, and `reconciliationSummary` counts only the records the returned
  # dataset holds. The enrolment map is never narrowed, so that a readmission
  # is told from a first admission by every enrolment of the patient the
  # import read, whether or not the period keeps it.
  if (.form_reconciliations_run(dataset_options)) {
    reconciled <- .reconcile_event_data(
      list(
        admissionData           = admissionData,
        sepsisData              = sepsisData,
        necData                 = necData,
        pneumoniaData           = pneumoniaData,
        surgeryData             = surgeryData,
        ssiData                 = ssiData,
        infectiousAgentFindings = infectiousAgentFindings,
        unknownPathogenNames    = unknownPathogenNames),
      frame       = metadata$.events_internal_map,
      enrollments = metadata$.enrollments_internal_map,
      findings    = findings_pair$internal_map)
    admissionData           <- reconciled$data$admissionData
    sepsisData              <- reconciled$data$sepsisData
    necData                 <- reconciled$data$necData
    pneumoniaData           <- reconciled$data$pneumoniaData
    surgeryData             <- reconciled$data$surgeryData
    ssiData                 <- reconciled$data$ssiData
    infectiousAgentFindings <- reconciled$data$infectiousAgentFindings
    unknownPathogenNames    <- reconciled$data$unknownPathogenNames
    metadata$.reconciliation_log <- dplyr::bind_rows(
      metadata$.reconciliation_log,
      .reconciliation_log(reconciled$changes))
  }

  admissionData <- admissionData |>
    filter_admissions(dataset_options$include_ineligible_patients)

  class(patients) <- c("neoipcr_pat", class(patients))
  class(enrollments) <- c("neoipcr_enr", class(enrollments))
  class(events) <- c("neoipcr_evt", class(events))
  # eventNotes / enrollment_notes are always tibbles under the schema
  # contract (never NULL — gate → 0×0 instead). Slug `_eln` aligned
  # with the `_evn` precedent pending the class-slug-rename task.
  class(eventNotes) <- c("neoipcr_evn", class(eventNotes))
  class(enrollment_notes) <- c("neoipcr_eln", class(enrollment_notes))
  class(admissionData) <- c("neoipcr_adm", class(admissionData))
  class(surveillanceEndData) <- c("neoipcr_end", class(surveillanceEndData))
  class(surgeryData) <- c("neoipcr_pro", class(surgeryData))
  class(sepsisData) <- c("neoipcr_bsi", class(sepsisData))
  class(necData) <- c("neoipcr_nec", class(necData))
  class(ssiData) <- c("neoipcr_ssi", class(ssiData))
  class(pneumoniaData) <- c("neoipcr_hap", class(pneumoniaData))
  class(substanceDays) <- c("neoipcr_sbd", class(substanceDays))
  class(infectiousAgentFindings) <- c("neoipcr_iaf", class(infectiousAgentFindings))

  class(metadata) <- c("neoipcr_metadata", class(metadata))

  r <- structure(
    list(
      patients = patients,
      enrollments = enrollments,
      enrollment_notes = enrollment_notes,
      events = events,
      eventNotes = eventNotes,
      admissionData = admissionData,
      surveillanceEndData = surveillanceEndData,
      sepsisData = sepsisData,
      necData = necData,
      pneumoniaData = pneumoniaData,
      surgeryData = surgeryData,
      ssiData = ssiData,
      substanceDays = substanceDays,
      infectiousAgentFindings = infectiousAgentFindings,
      unknownPathogenNames = unknownPathogenNames,
      # The validation slots exist on every dataset in their schema's shape:
      # their columns and no rows where the pass below runs and fills them,
      # 0×0 where it does not.
      validationResults = compile_schema(validationResults_cols, dataset_options),
      validationSummary = compile_schema(validationSummary_cols, dataset_options),
      # Likewise the reconciliation summary, filled once the dataset has its
      # final shape.
      reconciliationSummary = compile_schema(
        reconciliationSummary_cols, dataset_options),
      metadata = metadata,
      `.cache` = new.env(parent = emptyenv())),
    class = c("neoipcr_ds", "list"))

  # The option-only preconditions of this pass were checked before the first
  # request; how many departments the import holds is known only now.
  if(dataset_options$include_patient != "no" && validation_requested)
  {
    if(!rlang::is_bool(dataset_options$include_invalid_patients))
      exceptions <- resolve_validation_exceptions(
        r, dataset_options$include_invalid_patients)
    else exceptions <- NULL

    # Rules 19 and 49 read the patient's other stays, and warnings 70 to 72
    # the attribution rule 19 rests on, so they all run before the period
    # narrows the dataset, over every stay of the patient record the import
    # fetched within its org-unit scope — other periods' and still open
    # ones included. They judge from the completed forms of non-cancelled
    # stays alone: a not-yet-completed form neither counts there nor is a
    # base, and the read holds no cancelled stay. Their findings remove no
    # stay of any period, and an infection of the patient's period whose
    # 14 days, follow-up window, or attribution the wide read settles on
    # thus does not depend on where the period begins.
    wide <- r
    wide$enrollments <- r$enrollments |>
      dplyr::filter(is.na(.data$status) | .data$status != "CANCELLED")
    wide$events <- r$events |>
      dplyr::filter(is.na(.data$status) | .data$status == "COMPLETED") |>
      dplyr::semi_join(wide$enrollments, dplyr::join_by("enrollment_key"))
    for (slot in c("admissionData", "surveillanceEndData", "sepsisData",
                   "necData", "pneumoniaData", "surgeryData", "ssiData",
                   "infectiousAgentFindings", "substanceDays", "eventNotes"))
      if ("event_key" %in% names(wide[[slot]]))
        wide[[slot]] <- wide[[slot]] |>
          dplyr::semi_join(wide$events, dplyr::join_by("event_key"))
    if ("agent_finding_key" %in% names(wide$unknownPathogenNames) &&
        "agent_finding_key" %in% names(wide$infectiousAgentFindings))
      wide$unknownPathogenNames <- wide$unknownPathogenNames |>
        dplyr::semi_join(wide$infectiousAgentFindings,
                         dplyr::join_by("agent_finding_key"))
    if ("enrollment_key" %in% names(wide$enrollment_notes))
      wide$enrollment_notes <- wide$enrollment_notes |>
        dplyr::semi_join(wide$enrollments, dplyr::join_by("enrollment_key"))
    v_wide <- wide |> validate(rules = .wide_pass_rules, exceptions = exceptions)
    # The full tiers this pass requires give every rule its columns, so a
    # rule that could not run means the dataset is not what the pass needs;
    # the import refuses it rather than storing a pass that reads as
    # complete. An exempted finding leaves the public findings, whose
    # context would carry the malformed value the exception is taken on,
    # and returns below as `validationExempted`, trimmed to rule and keys.
    .assert_no_rule_skipped(v_wide)
    exempted_wide <- attr(v_wide, "findings_exempted")

    # What the caller asked for of the wide read returns now: first the
    # records `include_incomplete` did not name, which were never the
    # period's to hold, then the period narrows to the stays that ended in
    # it, then the forms and notes of every event left out leave with it,
    # and at last the status columns the wide read added drop, the schema
    # of the requested options standing again. A row whose status is missing
    # counts as completed here, as the import's convention for a missing
    # status has always read it. This agrees with the server's own COMPLETED
    # filter on every payload that keeps the API's serialization rule of
    # sending the requested status; a payload that omits the status of a
    # record which is not completed diverges here by keeping it.
    if (!("events" %in% dataset_options$include_incomplete))
      r$events <- r$events |>
        dplyr::filter(is.na(.data$status) | .data$status == "COMPLETED")
    had_stay <- unique(r$enrollments$patient_key)
    # The cancelled stays' keys, taken while the read's status columns
    # still stand: the narrow pass below judges none of them, whatever this
    # option lets the returned dataset keep.
    cancelled <- r$enrollments |>
      dplyr::filter(.data$status == "CANCELLED") |>
      dplyr::pull(.data$enrollment_key)
    if (!("enrollments" %in% dataset_options$include_incomplete))
      r$enrollments <- r$enrollments |>
        dplyr::filter(is.na(.data$status) | .data$status == "COMPLETED")
    # The filters above replay the parent relations built into the reads: the
    # event read is scoped to what the enrolment read covers, by the enrolment
    # uids it returned or by the org units asked for, and a patient query that
    # names the completed program status answers only with patients holding
    # one completed stay. Replay them record-wise too, or the narrow pass
    # below judges what the returned dataset never holds: a completed event
    # of the open stay the status filter left with, and — whatever the
    # period, since the narrowing keeps a patient it finds without a stay — a
    # patient whose every stay fell out, whom rule 1 then reports as holding
    # no enrolment.
    r$events <- r$events |>
      dplyr::semi_join(r$enrollments, dplyr::join_by("enrollment_key"))
    r$patients <- r$patients |>
      dplyr::filter(!(.data$patient_key %in% had_stay) |
                    .data$patient_key %in%
                      unique(r$enrollments$patient_key))
    narrowed <- narrow_to_surveillance_period(
      r$patients, r$enrollments, r$events,
      dataset_options$surveillance_end_from,
      dataset_options$surveillance_end_to)
    r$patients    <- narrowed$patients
    r$enrollments <- narrowed$enrollments
    r$events      <- narrowed$events
    for (slot in c("admissionData", "surveillanceEndData", "sepsisData",
                   "necData", "pneumoniaData", "surgeryData", "ssiData",
                   "infectiousAgentFindings", "substanceDays", "eventNotes"))
      if ("event_key" %in% names(r[[slot]]) &&
          "event_key" %in% names(r$events))
        r[[slot]] <- r[[slot]] |>
          dplyr::semi_join(r$events, dplyr::join_by("event_key"))
    if ("agent_finding_key" %in% names(r$unknownPathogenNames) &&
        "agent_finding_key" %in% names(r$infectiousAgentFindings))
      r$unknownPathogenNames <- r$unknownPathogenNames |>
        dplyr::semi_join(r$infectiousAgentFindings,
                         dplyr::join_by("agent_finding_key"))
    if ("enrollment_key" %in% names(r$enrollment_notes) &&
        "enrollment_key" %in% names(r$enrollments))
      r$enrollment_notes <- r$enrollment_notes |>
        dplyr::semi_join(r$enrollments, dplyr::join_by("enrollment_key"))
    r$enrollments <- finalize_to_schema(
      r$enrollments, enrollments_cols, dataset_options)
    class(r$enrollments) <- c(
      "neoipcr_enr", setdiff(class(r$enrollments), "neoipcr_enr"))
    r$events <- finalize_to_schema(r$events, events_cols, dataset_options)
    class(r$events) <- c(
      "neoipcr_evt", setdiff(class(r$events), "neoipcr_evt"))

    # Findings are stored and counted only for the records the returned
    # dataset held before the pass removed anything: an infection of
    # another period's or a not-yet-completed stay, which the wide read
    # judged as a base, stays as unreported as that stay itself — the
    # dataset reports neither as invalid.
    v_wide <- v_wide[v_wide$event_key %in% r$events$event_key, ]
    exempted_wide <- exempted_wide[
      exempted_wide$event_key %in% r$events$event_key, ]

    # The remaining rules judge the period's stays that no cancellation
    # ended, as they did before the wide read. An eligibility rule finds
    # what the eligibility filter above removes under its default; with
    # ineligible patients requested it would remove exactly the records
    # that option keeps, so the pass leaves it out.
    rules <- setdiff(validation_rule_ids(), .wide_pass_rules)
    if (isTRUE(dataset_options$include_ineligible_patients))
      rules <- setdiff(rules, .eligibility_rules)
    # No rule of this pass judges a cancelled stay or builds on one,
    # whatever `include_incomplete` let the returned dataset keep: the copy
    # the pass runs on drops the cancelled stays with their events, forms,
    # agent findings, unknown names, and notes, and the patients whose
    # every stay is cancelled, so rule 1 reports none of them; the returned
    # dataset keeps all of them.
    narrow <- r
    narrow$enrollments <- narrow$enrollments |>
      dplyr::filter(!(.data$enrollment_key %in% cancelled))
    narrow$events <- narrow$events |>
      dplyr::semi_join(narrow$enrollments, dplyr::join_by("enrollment_key"))
    for (slot in c("admissionData", "surveillanceEndData", "sepsisData",
                   "necData", "pneumoniaData", "surgeryData", "ssiData",
                   "infectiousAgentFindings", "substanceDays", "eventNotes"))
      if ("event_key" %in% names(narrow[[slot]]) &&
          "event_key" %in% names(narrow$events))
        narrow[[slot]] <- narrow[[slot]] |>
          dplyr::semi_join(narrow$events, dplyr::join_by("event_key"))
    if ("agent_finding_key" %in% names(narrow$unknownPathogenNames) &&
        "agent_finding_key" %in% names(narrow$infectiousAgentFindings))
      narrow$unknownPathogenNames <- narrow$unknownPathogenNames |>
        dplyr::semi_join(narrow$infectiousAgentFindings,
                         dplyr::join_by("agent_finding_key"))
    if ("enrollment_key" %in% names(narrow$enrollment_notes) &&
        "enrollment_key" %in% names(narrow$enrollments))
      narrow$enrollment_notes <- narrow$enrollment_notes |>
        dplyr::semi_join(narrow$enrollments,
                         dplyr::join_by("enrollment_key"))
    narrow$patients <- narrow$patients |>
      dplyr::filter(!(.data$patient_key %in% had_stay) |
                    .data$patient_key %in%
                      unique(narrow$enrollments$patient_key))
    v_narrow <- narrow |> validate(rules = rules, exceptions = exceptions)
    .assert_no_rule_skipped(v_narrow)
    exempted_narrow <- attr(v_narrow, "findings_exempted")

    v <- dplyr::bind_rows(v_wide, v_narrow) |>
      dplyr::arrange(.data$rule_id)
    # `bind_rows()` keeps the first input's run attributes; the dataset
    # stores the findings, not the runs' bookkeeping.
    attr(v, "rules_run") <- NULL
    attr(v, "rules_skipped") <- NULL
    attr(v, "findings_exempted") <- NULL
    exempted <- dplyr::bind_rows(exempted_wide, exempted_narrow)
    # A warning reports its record and keeps it; only an error removes a
    # record. Of the errors, rules 19, 29, 30, 33, 34, 37, 38, and 49 remove
    # the infection they flag, whose forms, infectious agents, and
    # secondary BSI the post-filter cascade takes with it, and keep the
    # patient record, since removing the record would select infants on
    # the outcome. Every other error still removes its patient.
    warned <- v$rule_id %in% .warning_rule_ids()
    errors <- v[!warned, ]
    infection_errors <- errors[
      errors$rule_id %in% .infection_removal_rules, ]
    patient_errors <- errors[
      !(errors$rule_id %in% .infection_removal_rules), ]
    r$validationResults <- v
    r$validationSummary <- .validation_summary(
      errors, exempted, v[warned, ],
      patient_rules = setdiff(validation_rule_ids(), .infection_removal_rules))
    # What an edition's recount of these summaries reads from, kept beside
    # the public tables: the exempted findings trimmed to rule and keys —
    # their context carries the malformed value the exception is taken on,
    # which is why they left the public findings — and the bound's class
    # values of every patient a finding names, the patients about to be
    # removed included, whom no public table will hold. The values are the
    # ones this pass judged the records by: the reconciled ones, before the
    # schema narrowing below and before these removals; only the columns
    # the returned patients table keeps stand in the end, with that
    # narrowing.
    r$validationExempted <- exempted |>
      dplyr::select("rule_id", "patient_key", "enrollment_key", "event_key")
    named_patients <- unique(c(v$patient_key, exempted$patient_key))
    class_values <- r$patients |>
      dplyr::filter(.data$patient_key %in% named_patients) |>
      dplyr::select("patient_key", "birth_weight", "total_gestation_days",
                    "gest_age")
    # Not a patient table: it sheds the class `r$patients` carries, so a
    # class predicate cannot mistake the four judge columns for one.
    class(class_values) <- c("tbl_df", "tbl", "data.frame")
    r$editionClassValues <- class_values
    r$events <- r$events |>
      dplyr::anti_join(infection_errors, dplyr::join_by("event_key"))
    r$patients <- r$patients |>
      dplyr::anti_join(patient_errors, dplyr::join_by("patient_key"))
  }

  # The patients read wider for the pass narrow to the requested shape (see
  # the patient read above); the pass columns, which the schema declares,
  # leave by its selection under the requested options unless selected, and
  # so do the values of them the findings recorded.
  if (.validation_pass_runs(dataset_options)) {
    narrowed <- finalize_to_schema(r$patients, patients_cols, dataset_options)
    class(narrowed) <- c("neoipcr_pat", setdiff(class(narrowed), "neoipcr_pat"))
    r$patients <- narrowed
    # The kept class values hold no attribute the returned patients table
    # does not: a shadow of the caller's selection, not a third source of
    # the attributes the masking below removes from the findings. Judge
    # values stand as this pass read them; this drops columns, never a value.
    # `all_of()` on the intersection, not `any_of()` over the patients'
    # names: the slot keeps its own column order, which the recount's
    # shape gate names.
    keep <- intersect(names(r$editionClassValues), names(r$patients))
    r$editionClassValues <- r$editionClassValues |>
      dplyr::select(tidyselect::all_of(keep))
    r$validationResults <- .mask_unreturned_patient_context(
      r$validationResults, r$patients)
  }

  r <- r |>
    apply_postfilter()

  # The reconciliations count the records the dataset holds now, after the
  # reporting period, the filters, the pass and the orphan removal.
  if (.reconciliation_runs(dataset_options)) {
    r$reconciliationSummary <- .reconciliation_summary(
      r$metadata$.reconciliation_log, r)
    # The log the same summary is counted from, kept beside the public
    # tables for an edition's recount: the summary itself discards it, and
    # it carries reconciliation, action, and keys only — no repaired value
    # and none of the audit fields, which describe the stored value.
    r$reconciliationLog <- r$metadata$.reconciliation_log
  }

  # Strip orchestrator-internal lookups — they are not part of the
  # public `neoipcr_metadata` shape. Must happen after
  # resolve_validation_exceptions (uses .departments_internal_map) and
  # apply_postfilter.
  # Hierarchy order: metadata → fact entities
  r$metadata$.wb_country_map               <- NULL
  r$metadata$.orgUnitAttributes_internal_map <- NULL
  r$metadata$.trials_internal_map      <- NULL
  r$metadata$.countries_internal_map   <- NULL
  r$metadata$.hospitals_internal_map   <- NULL
  r$metadata$.departments_internal_map <- NULL
  r$metadata$.users_internal_map       <- NULL
  r$metadata$.eventTypes_internal_map  <- NULL
  r$metadata$.patients_internal_map    <- NULL
  r$metadata$.enrollments_internal_map <- NULL
  r$metadata$.stays_read               <- NULL
  r$metadata$.events_internal_map      <- NULL
  r$metadata$.reconciliation_log       <- NULL

  r |>
    assert_data_protection(dataset_options)
}

#' Supported DHIS2, metadata-package, and infectious-agent list versions
#'
#' The version combinations `neoipcr` declares support for: the DHIS2 releases
#' that are **both** verified against a live server — not on fixtures alone —
#' **and** still current targets. [import_dhis2()] warns when it reads a server
#' whose major.minor line is not among them.
#'
#' Both halves are load-bearing, because they exclude different things. Live
#' verification excludes 2.43, which has never been run against a real server.
#' Being a current target excludes 2.40.3.2, which *was* verified live and
#' passed — it is dropped because it carries a defect fixed in 2.40.4, not
#' because neoipcr failed on it.
#'
#' This range is deliberately narrower than the set of DHIS2 releases that
#' exist. A live import against 2.42 is known to fail, and 2.43 has never been
#' run against a live server, so both lines fall outside it and raise the
#' warning — even though the offline tests in
#' `tests/testthat/test-import-dhis2.R` deliberately drive them too, to keep the
#' version-dependent request-shape logic covered. Those offline runs are not
#' evidence that a real server of that version works, and the declared range
#' follows the live verification rather than them.
#'
#' Note that the warning is raised per major.minor **line**, so a patch release
#' of a listed line does not raise it even when that exact release is known to
#' be broken. 2.40.3.2 is such a release: it is excluded from this list, but a
#' server reporting it is on the supported 2.40 line and so reads without a
#' warning.
#'
#' Widening the range means verifying a live server of that line first. The
#' metadata-package axis currently has a single released line, so its supported
#' range is expressed as a lower bound.
#'
#' The infectious-agent axis is the one release of the NeoIPC infectious-agent
#' list whose codes the bundled classification covers: [get_infectious_agents()]
#' returns them, and a finding recorded with a code the release lacks has no
#' classification.
#'
#' @returns A list with three elements: `dhis2`, a character vector of
#'   supported DHIS2 versions (each parseable by [base::numeric_version()]);
#'   `metadata_package`, the supported NeoIPC metadata-package version range;
#'   and `infectious_agents`, the version of that release of the
#'   infectious-agent list, `NA` where the bundled classification was built
#'   from a commit of the list without its release tag.
#' @export
neoipcr_supported_versions <- function()
  list(
    dhis2 = c("2.40.12.0", "2.41.9.0"),
    metadata_package = ">= 0.0.1-alpha",
    infectious_agents = internal_infectious_agent_ontology$version)

# The major.minor line of a version, e.g. "2.40" for 2.40.3.2.
version_line <- function(version)
  paste(unclass(numeric_version(version))[[1]][1:2], collapse = ".")

# The set of supported DHIS2 minor lines (major.minor), derived from the
# declared version list.
supported_dhis2_lines <- function()
  unique(vapply(neoipcr_supported_versions()$dhis2, version_line, character(1)))

# Warn (not error) when a server's DHIS2 line is outside the supported set.
# Deliberately says "supported", not "tested": the offline matrix in
# tests/testthat/test-import-dhis2.R drives unsupported lines too, so being
# outside this set does not mean being untested — it means no live server of
# that line has been verified. Nor does it promise the read will work: on 2.42
# a live import is known to fail outright.
warn_if_unsupported_dhis2 <- function(version)
{
  if(!version_line(version) %in% supported_dhis2_lines())
    rlang::warn(c(
      gettextf("DHIS2 version %s is outside neoipcr's supported range.", version),
      "i" = gettextf(
        "Supported DHIS2 lines: %s.",
        paste(supported_dhis2_lines(), collapse = ", ")),
      "i" = gettext(
        "Reading an unsupported server is unverified: it may fail outright, or return incomplete data without reporting an error.")),
      class = "neoipcr_unsupported_dhis2_version")
}

# Resolve the DHIS2 tracker org-unit request dialect for a server version.
#
# DHIS2 2.41 renamed the tracker org-unit query parameters and changed the
# multi-UID separator. On 2.40 the parameters are `ouMode` / `orgUnit` and
# multiple ids are semicolon-separated; the semicolons must be pre-encoded as
# `%3B` and wrapped in `I()` because the servlet container parses a literal
# `;` as a parameter delimiter while httr2 leaves it unencoded (valid per RFC
# 3986), so without pre-encoding + I() the ids would be split or double-encoded.
# On 2.41+ the parameters are `orgUnitMode` / `orgUnits` and ids are joined
# with a plain comma (httr2 currently percent-encodes it to `%2C` on the wire,
# but a literal comma is equally valid for a query value; only the comma-join
# matters, not its encoding).
#
# All releases from 2.41 onward use the new parameter names, so the >= 2.41
# branch is deliberately shared across 2.41/2.42/2.43 as one dialect; it is
# split only if a future version diverges again.
#
# `ou_key` (and `multi_uid`) apply to the trackedEntities/enrollments endpoints
# only. The `/tracker/events` endpoint keeps the singular `orgUnit` parameter on
# every line (it never gained `orgUnits`); `mode_key` still applies there. See
# `event_ou_query()` in `import_dhis2()`.
#
# `version` is a `numeric_version`. Returns a list of `mode_key`, `ou_key`, and
# `multi_uid(ids)` (which joins ids into the version's on-the-wire shape).
dhis2_ou_dialect <- function(version)
{
  v41 <- version >= "2.41"
  list(
    mode_key = if (v41) "orgUnitMode" else "ouMode",
    ou_key   = if (v41) "orgUnits" else "orgUnit",
    multi_uid =
      if (v41) function(ids) paste0(ids, collapse = ",")
      else     function(ids) I(paste0(ids, collapse = "%3B")))
}

# Enrolment UIDs carried per event request, as repeated `enrollments`
# parameters. The request URL has to stay inside the request-line budget of
# the most constrained servlet DHIS2 runs behind: Tomcat's default HTTP
# header size is 8 KiB, and the fixed program and fields parameters of the
# event request already fill part of it. One UID adds its eleven characters
# and the repeated parameter name.
.event_enrolment_chunk_size <- 200L

# The enrolment UIDs grouped into request-sized chunks, in import order.
.enrolment_chunks <- function(uids)
  split(uids, ceiling(seq_along(uids) / .event_enrolment_chunk_size))

dhis2_request <- function(connection_options)
{
  req <- httr2::request(connection_options$base_url)
  if(exists('token', where = connection_options))
    req |>
    httr2::req_headers(
      Authorization = sprintf("ApiToken %s", connection_options$token),
      .redact = "Authorization")
  else if(exists('session_id', where = connection_options))
    req |>
    httr2::req_cookies_set(JSESSIONID = connection_options$session_id)
  else
    req |>
    httr2::req_auth_basic(
      username = connection_options$username,
      password = connection_options$password)
}

add_key_column <- function(table, key_name = "key")
{
  table |>
    dplyr::mutate(random = ids::random_id(nrow(table))) |>
    dplyr::arrange(.data$random) |>
    dplyr::select(!"random") |>
    dplyr::mutate(!!key_name := dplyr::row_number()) |>
    dplyr::relocate(tidyselect::all_of(key_name))
}

convert_value <- function(values, valueTypes, levelsLists)
{
  len <- length(values)
  convertedValues <- vector(mode = "list", length = len)
  for (i in seq_len(len)) {
    value <- values[i]
    valueType <- valueTypes[i]
    levels <- unlist(levelsLists[i])
    if(!is.null(levels))
      value <- factor(value, levels = levels)
    else if (stringr::str_starts(valueType, "INTEGER"))
      value <- as.integer(value)
    else if (valueType == "BOOLEAN" || valueType == "TRUE_ONLY")
      value <- as.logical(value)

    convertedValues[[i]] <- value
  }
  return(convertedValues)
}
