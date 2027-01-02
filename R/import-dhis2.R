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
#'  context of warnings 70 to 72 can name a procedure of such a stay, with
#'  its free-text `procedure_description`, and that of rule 49 the date of an
#'  infection on one (`occurredAt_previous`).
#'  The slot lacks the attributes that describe its run (`rules_run`,
#'  `rules_skipped` and `findings_exempted`), and a context value is `NA`
#'  where it comes from a column that the returned dataset leaves out: rule
#'  56's `siblings` and rule 58's `gest_age` where `patient_columns` leaves
#'  the attribute out, and under `include_event = "pseudo"` the slot of an
#'  infectious agent or a substance (`index` of rules 20 and 52 to 54, and
#'  `index_other` of rule 54) and the free-text name of an infectious agent
#'  (`name` of rule 20). The other context values stay at every tier, those
#'  of a record that the pass removed included, which no table holds any
#'  more.
#'
#'  The pass judges the same records by the same rules at every tier: with
#'  `include_enrollment` or `include_event` at `"pseudo"` it reads the
#'  enrolments and events at the full tier for its own judgment, and the
#'  dataset returns only what the tier asked for carries (see
#'  [dhis2_dataset_options()]). So a validated pseudonymized import gives
#'  every figure that the full import of the same records gives. Where the
#'  patients are pseudonymized too, `patient_columns` has to name
#'  `birth_weight` and `gestational_age`, which both calculations read:
#'  without them, [calculate_department_data()] and
#'  [calculate_reference_data()] refuse the dataset.
#'
#'  Requests are made only where they can have an effect: the import sends no
#'  tracker request whose answer could reach no row of the dataset — none at
#'  all for a metadata-only import, and no stay or event request for an import
#'  that keeps patients unvalidated and names no stay tier, whatever its event
#'  tier, since the events are read through the stays they belong to. The
#'  dataset is unchanged in every option combination; only the transfer
#'  shrinks.
#'
#'  `validationSummary` counts the findings: one row per rule that flagged or
#'  exempted a record, with the rule's record kind — `patients`,
#'  `enrollments` or `events`, the level it is recorded on; see the table on
#'  [validate()] — `n_removed`, the distinct records an error rule flagged
#'  and the import removed, `n_exempted`, the distinct records the exception
#'  list exempted from the rule, and `n_warned`, the distinct records a
#'  warning flagged and the import kept — only an error removes a record, at
#'  patient level or at infection level;
#'  and one row per record kind, with `rule_id`
#'  `NA`, which says for all rules together what became of the dataset. Its
#'  `n_removed` counts all that the pass took out: the patients it removed,
#'  every enrolment and event of theirs that the dataset would otherwise
#'  hold, and the infections that a rule removes alone. An enrolment or event
#'  that an error names counts even where it would have left by itself, such
#'  as an enrolment without an admission form, so that this row is never
#'  smaller than that of a rule. Its `n_exempted` and `n_warned` count a
#'  finding while the record on which it was made is in the dataset, with its
#'  enrolment and its patient; an infection exempted from a rule that would
#'  have removed it alone counts as an event only.
#'  `metadata$validation_summary_version` is 2 for these rows; a dataset
#'  without it was imported while they counted the records that the findings
#'  concern, in the dataset or not. An exception
#'  keeps a record from the rule it names, not from the others: a record
#'  exempted from one rule and flagged under another counts in the row of the
#'  one as exempted and in the row of the other as removed or warned of, and an
#'  error removes it all the same. Nor does it keep a record from the
#'  dataset's shape, which the rules' rows do not describe: a patient without
#'  an enrolment exempted under rule 1 is exempted in the rule's row and stays
#'  only with `include_unenrolled_patients` (see [dhis2_dataset_options()]),
#'  and an enrolment without an admission form exempted under rule 26 is
#'  exempted in the rule's row and always leaves with the orphan removal that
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
#'  taken on; `validationRemovals`, the numbers of enrolments and of events
#'  that the pass took out of the dataset, for each patient an error names;
#'  `editionClassValues`, the birth weight, total gestation days,
#'  and gestational-age text of every patient a finding names — the patients
#'  the pass removed included, whom no public table holds — judged as the
#'  pass judged them, the text alone standing for a patient whose stored
#'  total is missing; and `reconciliationLog`, the per-record log the
#'  reconciliation summary counts from, trimmed to reconciliation, action,
#'  and keys, and to the records the returned dataset holds. The class values
#'  hold only the columns the returned patients table carries, shadowing the
#'  caller's selection rather than keeping an attribute the dataset dropped;
#'  the import refuses to return a dataset in which one of
#'  the four slots carries more than these columns. Each is present
#'  exactly where the summary it feeds is populated; they ride on the raw
#'  dataset, and the reference- and department-report datasets, which carry
#'  the summaries, hold none of them.
#'
#'  `filteredAdmissions` names, by `event_key` alone, the admission events of
#'  the dataset whose form the eligibility filter took out (see
#'  `include_ineligible_patients` on [dhis2_dataset_options()]). Such an event
#'  has no row in `admissionData`, like that of a completed form that stores no
#'  value, and rule 75 of [validate()] flags only the second. The slot is
#'  absent where the filter did not run.
#'
#'  A tracked-entity read the server silently cut off at its ceiling on one
#'  unpaged read is refused, as `neoipcr_tracked_entity_limit_reached`, with
#'  the count the server holds for the import's scope beside the ceiling it
#'  stopped at; a read below the ceiling, one verified complete, one the
#'  server does not cap (a ceiling of zero or below), an empty read, and the
#'  read of an import that keeps no patients (`include_patient = "no"`,
#'  which keeps nothing the read could change) are not. The import proceeds
#'  under a warning where an answer settles the check without verifying: the
#'  settings read is answered 403 — DHIS2 itself answers no 403 for this
#'  setting on the supported lines, so such an answer comes from a proxy in
#'  front of it or from a future build — or the verification is answered
#'  without a usable count. Both warn once
#'  (`neoipcr_tracked_entity_limit_unverified`) and
#'  import without the verification. Every other way the check cannot
#'  finish refuses the import (`neoipcr_tracked_entity_limit_check_failed`)
#'  — the settings read fails or answers no whole number, the verification
#'  read fails or answers a body that is unreadable — since whether the
#'  read was cut off cannot then be established and a read that may be
#'  truncated is never imported; a retry settles these failures.
#'
#'  Its `ssiAttribution` slot stores the wide read's attribution: one row
#'  per completed, dated SSI attributed to a procedure,
#'  the SSIs recorded on a readmission outside the surveillance period among
#'  them, so an SSI counts with the procedure it is attributed to even where
#'  its form left the dataset with its stay (§13.10.1). The row holds the
#'  attribution itself (the procedure the SSI falls to and its date, the
#'  procedures sharing that date, and the voiding and eligibility the
#'  attribution decided), the SSI form's fields the SSI figures read, and the
#'  flags of the infectious agents the form's findings named, beside the
#'  codes of those findings and the slot side each stood in
#'  (`named_agent_keys` with `named_agent_secondary`), which left with them;
#'  no susceptibility result is stored, so a carried finding reads as
#'  untested: `flagged_rule_ids` lists the rules that judged the form — 19 and
#'  49 of the wide pass, 20, 41, 42, 55, and 61 of a run of its own, and, for a
#'  carried form, the narrow pass's own errors on it — and a flagged row counts
#'  in no figure, like a flagged infection everywhere else; `from_other_period`
#'  stands where the form's own stay is no stay of the period, and
#'  `attributed_outside_period` where the form is an event of this period but the
#'  wide read attributed the SSI to a procedure of an earlier period this dataset
#'  does not hold and that procedure's own stay survives the validation pass; such
#'  a row stands so this period's event-based readers leave that SSI's own event
#'  out, the procedure's period counting it once as a carried row (§13.1.5). An
#'  SSI the wide read attributed to an earlier-period procedure whose stay would
#'  not stand as a stay of the period is left unflagged and counts with its own
#'  stay. A row stands where the dataset keeps its attributed
#'  procedure and its patient (an `attributed_outside_period` row holds its own
#'  event in place of a procedure it does not), and where its own
#'  stay — a stay of the period, or, for a carried row, the stay it rode in on —
#'  survives the validation pass, so an SSI on a stay the pass or the eligibility
#'  filter removes counts in no period. The slot is 0×0 when the
#'  pass does not run, and a dataset persisted before the slot carries no
#'  member; both are attributed over the records they hold, as they always
#'  were.
#' @export
import_dhis2 <- function(
    connection_options = dhis2_connection_options(),
    dataset_options = dhis2_dataset_options())
{
  check_neoipcr_dhis2_conopt(connection_options)
  check_neoipcr_dhis2_dsopt(dataset_options)

  # Validation removes patients, so it has nothing to do when the caller
  # imports none: a metadata-only import must not trip the validation pass's
  # own option preconditions. With patients it needs their enrolments and
  # events to check them against, at either tier that holds them: the pass
  # reads them at the full tier for its own judgment, and the dataset returns
  # only what the caller's tier carries. Keeping unvalidated patients quietly
  # would contradict the option, so an import without them aborts here —
  # before any request is made — naming both ways out. The constructor stays
  # permissive on purpose: the option matrix the schema tests enumerate
  # includes shapes an import would refuse.
  validation_requested <-
    !rlang::is_bool(dataset_options$include_invalid_patients) ||
    dataset_options$include_invalid_patients == FALSE
  if (dataset_options$include_patient != "no" && validation_requested &&
      (dataset_options$include_enrollment == "no" ||
       dataset_options$include_event == "no"))
    rlang::abort(c(
      gettext("Validating patients needs their enrolments and events to check them against."),
      x = gettextf(
        "%s is \"%s\" and %s is \"%s\", while %s asks for validation.",
        "`include_enrollment`", dataset_options$include_enrollment,
        "`include_event`", dataset_options$include_event,
        "`include_invalid_patients`"),
      i = gettextf("Import both with %s or %s, or set %s to keep every patient unvalidated.",
                   "\"pseudo\"", "\"full\"", "`include_invalid_patients = TRUE`")),
      class = "neoipcr_validation_needs_facts")
  # An exception list is matched onto the imported records by its record
  # columns and by the patients' ids. The full tier keeps those ids on the
  # returned patients; the pseudonymized tier reads each id only to resolve
  # the list to record keys and drops it before the dataset returns (see
  # the patient narrowing near the end of this function). A list without the
  # tiers it matches on would fail inside that mapping, after every request
  # was made, so the tiers are checked here before the first one. Without
  # patients the pass does not run and the list is not read, so it is not
  # checked either.
  if (dataset_options$include_patient != "no" &&
      !rlang::is_bool(dataset_options$include_invalid_patients)) {
    dataset_options$include_invalid_patients <- check_exception_list(
      dataset_options$include_invalid_patients,
      gettextf("%s must be %s, %s, or a data frame of exception records.",
               "`include_invalid_patients`", "`TRUE`", "`FALSE`"))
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

  # Paging is disabled per DHIS2 line: 2.42+ ignores `skipPaging` and would
  # answer with the first page alone (see `dhis2_paging_query()`).
  tracker_req <- d2req_base |>
    httr2::req_url_path_append("tracker") |>
    httr2::req_url_query(
      !!!dhis2_paging_query(metadata$system$version),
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
  #
  # `pass_options` are the options of the datasets the pass judges: the
  # caller's, with the enrolments and events at the full tier, which is what
  # the rules read and `validate()` asks for. `read_options` are those with the
  # records that are not completed besides. The requests follow the opt-ins
  # and never the tier, so the full tier fetches nothing that a pseudonymized
  # read would not. Without the pass both are the caller's options.
  pass_options <- dataset_options
  read_options <- dataset_options
  if (.validation_pass_runs(dataset_options)) {
    pass_options <- .full_pass_options(dataset_options)
    read_options <- pass_options
    read_options$include_incomplete <- union(
      dataset_options$include_incomplete, c("enrollments", "events"))
  }

  # Which of the three tracker reads can answer at all, given the option
  # tiers and the joins the readers apply (see `read_enrollments()` and
  # `read_events()`): a read whose answer the next join empties is not
  # asked for, and the empty raw stands in for its parsed answer. The pass
  # forces both record tiers wide, so with the pass all three are always
  # read; the pinning tests of the wide rows guard that.
  need_patients <- dataset_options$include_patient != "no"
  need_enrollments <- need_patients && (
    .validation_pass_runs(dataset_options) ||
    dataset_options$include_enrollment != "no")
  need_events <- need_enrollments && (
    .validation_pass_runs(dataset_options) ||
    dataset_options$include_event != "no")

  te_enrl_reqs <- list()
  if (need_patients)
    te_enrl_reqs$trackedEntities <- get_trackedEntities_request(
      te_enrl_req,
      read_options,
      metadata$programId,
      metadata$trackedEntityTypeId)
  if (need_enrollments)
    te_enrl_reqs$enrollments <- get_enrollments_request(
      te_enrl_req, read_options, metadata$programId)

  parse_resp <- \(resp, endpoint) {
    tbl <- .dhis2_json(resp, paste0("tracker/", endpoint)) |>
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

  # Issue one parallel batch and give the table of each answer. Each response
  # is traced (URL + status only) before the error check so a failed sibling
  # request is still logged, and any HTTP error aborts with the response body.
  # With on_error = "continue", failed requests come back as error objects
  # (class httr2_error), not responses.
  perform_batch <- function(reqs, endpoints) {
    if (length(reqs) == 0L) return(list())
    resps <- reqs |>
      httr2::req_perform_parallel(progress = FALSE, on_error = "continue")
    for (i in seq_along(resps))
      log_dhis2_request(resps[[i]], endpoints[[i]], req = reqs[[i]])
    for (i in seq_along(resps)) {
      if (rlang::is_error(resps[[i]])) {
        err <- resps[[i]]
        resp <- err$resp
        body <- tryCatch(
          httr2::resp_body_string(resp),
          error = \(e) conditionMessage(err)) |>
          .without_url_enrolments(err$request$url)
        status <- tryCatch(
          httr2::resp_status(resp),
          error = \(e) gettext("unknown"))
        rlang::abort(gettextf(
          "DHIS2 %s returned HTTP %s.\nResponse body:\n%s",
          paste0("tracker/", endpoints[i]), status, body))
      }
    }
    lapply(seq_along(resps), \(i) parse_resp(resps[[i]], endpoints[[i]]))
  }

  if (by_enrolments) {
    # The events cannot be asked for beside the patients and stays: they ride
    # on the enrolments this first batch reads. `perform_batch()` answers by
    # position, so each table is taken where its endpoint stands in the
    # request names, and a read that was not asked for stands in as its
    # empty table.
    answers <- perform_batch(te_enrl_reqs, names(te_enrl_reqs))
    req_names <- names(te_enrl_reqs)
    trackedEntities_raw <- if (need_patients)
      answers[[match("trackedEntities", req_names)]]
    else
      tibble::tibble()
    enrollments_raw <- if (need_enrollments)
      answers[[match("enrollments", req_names)]]
    else
      tibble::tibble()

    if (need_events) {
      # An answer without any enrolment has no columns. It then leaves no chunk
      # and so no event request, since one that names no enrolment would ask
      # for every event the account reaches.
      enrollment_uids <- as.character(unique(enrollments_raw[["enrollment"]]))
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
        purrr::list_rbind()
    } else {
      events_raw <- tibble::tibble()
    }
  } else {
    event_reqs_built <- if (need_events)
      lapply(event_reqs, \(req)
        get_events_request(req, read_options, metadata$programId))
    else
      list()
    reqs <- c(te_enrl_reqs, stats::setNames(
      event_reqs_built, rep("events", length(event_reqs_built))))
    logger::log_debug(
      "DHIS2 tracker: issuing {length(reqs)} requests ({length(reqs) - length(te_enrl_reqs)} event org-unit splits)",
      namespace = "neoipcr")
    answers <- perform_batch(reqs, names(reqs))
    req_names <- names(reqs)
    trackedEntities_raw <- if (need_patients)
      answers[[match("trackedEntities", req_names)]]
    else
      tibble::tibble()
    enrollments_raw <- if (need_enrollments)
      answers[[match("enrollments", req_names)]]
    else
      tibble::tibble()
    events_raw <- answers[req_names == "events"] |>
      purrr::list_rbind()
  }

  logger::log_info(
    "DHIS2 imported: trackedEntities={nrow(trackedEntities_raw)} enrollments={nrow(enrollments_raw)} events={nrow(events_raw)}",
    namespace = "neoipcr")

  # A read the server cut at its tracked-entity ceiling answers as a
  # complete result, so an import past the ceiling would quietly hold fewer
  # patients than the surveillance holds. Verified before the tracker rows
  # are read into patients; see `check_tracked_entity_limit()`. An import
  # that keeps no patients is not checked — it keeps nothing the read could
  # change.
  if (dataset_options$include_patient != "no")
    check_tracked_entity_limit(
      d2req_base, metadata$system$version, nrow(trackedEntities_raw),
      te_enrl_reqs$trackedEntities)

  # The validation pass reads patient attributes whatever the caller selected
  # (`.pass_patient_columns`: rule 56 the multiple-birth flag and the number of
  # infants, rules 57 and 73 the birth weight and the gestational age, rule 58
  # the gestational-age text): with the pass to run, the patients are read as the
  # full tier with those added to the caller's selection, so an attribute the
  # caller selected under the pseudonymized tier rides the wide read and keeps
  # its value (the schema narrowed it to the key alone would drop it), and are
  # narrowed to the requested shape once the pass has run, the findings' context
  # with them, so the dataset holds only the patient attributes that were asked
  # for.
  patient_read_options <- dataset_options
  if (.validation_pass_runs(dataset_options)) {
    patient_read_options$include_patient <- "full"
    patient_read_options$patient_columns <- union(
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
  if (all(c("patient_key", "department_key") %in% names(enrollments))) {
    stays_read <- .drop_deleted_rows(.non_cancelled_enrolments(enrollments))
    deleted_patient_keys_read <- .deleted_keys(patients, "patient_key")
    if (length(deleted_patient_keys_read))
      stays_read <- stays_read |>
        dplyr::filter(!(.data$patient_key %in% deleted_patient_keys_read))
    metadata$.stays_read <- stays_read |>
      dplyr::select("patient_key", "department_key")
  }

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
    # The event map drives the form readers and the reconciliations below, so
    # narrowing it here to the period's events keeps an out-of-period event's
    # form data and notes out of the intermediate tables and unjudged by the
    # reconciliations. No returned figure marks this saving: the post-filter
    # drops those forms, the reconciliation summary intersects its counts with
    # the records the dataset returns, and the returned log names those records
    # alone — so the map is narrowed here for what it keeps the readers and
    # reconciliations from reading, not for the caller's output.
    if ("event_key" %in% names(events))
      metadata$.events_internal_map <- metadata$.events_internal_map |>
        dplyr::semi_join(events, dplyr::join_by("event_key"))
    # The read fetched every program status whenever an open or a cancelled
    # stay was asked for; the dataset keeps only the kinds the caller named, as
    # the return-side filter does when the pass runs, so a cancelled-only
    # request never returns an open stay. Only the status column can drop a stay
    # here, so where none is present the dataset is left exactly as the
    # narrowing made it; where one does drop, its events, forms, and notes leave
    # with it and a patient left without a stay of its own leaves too.
    if ("status" %in% names(enrollments)) {
      kept <- .keep_named_program_status(enrollments, dataset_options)
      if (!identical(kept$enrollment_key, enrollments$enrollment_key)) {
        had_stay <- unique(enrollments$patient_key)
        enrollments <- kept
        if ("enrollment_key" %in% names(events))
          events <- events |>
            dplyr::semi_join(enrollments, dplyr::join_by("enrollment_key"))
        if ("patient_key" %in% names(patients))
          patients <- patients |>
            dplyr::filter(!(.data$patient_key %in% had_stay) |
                          .data$patient_key %in%
                            unique(enrollments$patient_key))
        metadata$.enrollments_internal_map <-
          metadata$.enrollments_internal_map |>
          dplyr::semi_join(enrollments, dplyr::join_by("enrollment_key"))
        if ("event_key" %in% names(events))
          metadata$.events_internal_map <- metadata$.events_internal_map |>
            dplyr::semi_join(events, dplyr::join_by("event_key"))
      }
    }
  }

  admissionData <- read_event_data(
    events_raw, metadata$.events_internal_map, metadata, dataset_options, "adm")

  # An exception list names patients by their id and departments by their code.
  # The import reads both to resolve the list, at every tier, but a dataset
  # returns the ids at the full patient tier alone, whatever `patient_columns`
  # selects, and the codes at the full department tier alone. So the options it
  # carries keep the list only where both tiers are full, and the marker
  # elsewhere: a code beside the pseudonymized key of its department would
  # undo that tier. The department filter is the caller's own input and echoes
  # unchanged.
  metadata$dataset_options <-
    if (dataset_options$include_patient == "full" &&
        dataset_options$include_department == "full")
      dataset_options
    else
      serializable_dataset_options(dataset_options, keep_department_filter = TRUE)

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

  # Seven rules judge on a column of these three tables that the pseudonymized
  # event tier does not return: rules 20 and 59 on the slot of an infectious
  # agent (`index`), rule 20 on its free-text name as well (`name`), and rules
  # 52 to 54, 62, and 63 on the slot of a substance (`index`). So the pass
  # reads them at the full tier, and they narrow with the findings' context
  # once it has run (see below). The forms above hold the same items at every
  # tier, so they are read at the caller's.
  findings_pair <- read_infectious_agent_findings(
    events_raw, metadata$.events_internal_map, metadata, pass_options)
  infectiousAgentFindings <- findings_pair$infectiousAgentFindings
  unknownPathogenNames    <- findings_pair$unknownPathogenNames

  substanceDays <- read_substance_days(
    events_raw, metadata$.events_internal_map, metadata, pass_options)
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

  # The eligibility filter takes the form of a late admission out and leaves its
  # event, which then looks like the event of a form that stores no value. The
  # keys of these events stay beside the tables, so that rule 75, in the pass and
  # in a later `validate()`, asks no team for an answer its form states.
  filtered_admissions <- NULL
  if (!isTRUE(dataset_options$include_ineligible_patients) &&
      "event_key" %in% names(admissionData)) {
    eligible <- filter_admissions(admissionData)
    filtered_admissions <- tibble::tibble(
      event_key = setdiff(admissionData$event_key, eligible$event_key))
    admissionData <- eligible
  }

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
      # Likewise the stored SSI attribution, which the wide read below fills
      # whenever the pass runs — its verdicts and attribution are what the
      # pass's wide read computed, so the schema's entity gate is the pass.
      ssiAttribution = compile_schema(ssiAttribution_cols, dataset_options),
      metadata = metadata,
      `.cache` = new.env(parent = emptyenv())),
    class = c("neoipcr_ds", "list"))
  # Absent, and not empty, where the filter did not run.
  r$filteredAdmissions <- filtered_admissions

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
    # `wide` shares the dataset's cache environment by reference. Give it a cache
    # of its own: the surgery-procedure cells and anything else this pass caches
    # are computed over every stay of the patient regardless of the period, and
    # must not be read back as the period dataset's own, whose denominator is the
    # stays the period keeps. Without this the wide read's procedure cells leak
    # into the returned dataset and the SSI rate table counts a stay the period
    # dropped among the denominator.
    wide <- new_cache(wide)
    # The copy holds the enrolments and events at the full tier and says so,
    # which `validate()` asks for; the returned dataset's own options stay the
    # caller's.
    wide$metadata$dataset_options <- pass_options
    # No rule of this pass judges a deleted record or builds on one, whatever
    # `include_deleted` let the read keep: the deleted patients, enrolments, and
    # events leave first, and the cascade below carries their stays, events,
    # forms, findings, and unknown names out with them.
    deleted_patient_keys <- .deleted_keys(r$patients, "patient_key")
    wide$patients <- .drop_deleted_rows(r$patients)
    wide$enrollments <- .drop_deleted_rows(
      r$enrollments |>
        dplyr::filter(is.na(.data$status) | .data$status != "CANCELLED"))
    if (length(deleted_patient_keys) && "patient_key" %in% names(wide$enrollments))
      wide$enrollments <- wide$enrollments |>
        dplyr::filter(!(.data$patient_key %in% deleted_patient_keys))
    wide$events <- .drop_deleted_rows(
      r$events |>
        dplyr::filter(is.na(.data$status) | .data$status == "COMPLETED")) |>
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
    # The full-tier read gives every rule its columns, so a rule that could
    # not run means the dataset is not what the pass needs;
    # the import refuses it rather than storing a pass that reads as
    # complete. An exempted finding leaves the public findings, whose
    # context would carry the malformed value the exception is taken on,
    # and returns below as `validationExempted`, trimmed to rule and keys.
    .assert_no_rule_skipped(v_wide)
    exempted_wide <- attr(v_wide, "findings_exempted")

    # The SSI forms' error rules belong to the forms the narrow pass below
    # judges, where an SSI of a readmission outside the period is already
    # gone. Run them over the wide copy for the stored SSI attribution alone:
    # their findings decide which attribution rows count, they remove no
    # record, and the dataset's validation report stays what the narrow pass
    # answers for the forms it holds.
    v_ssi_wide <- wide |>
      validate(rules = .ssi_attribution_error_rules, exceptions = exceptions)
    .assert_no_rule_skipped(v_ssi_wide)
    # The wide verdicts on SSI forms, read before the filter below narrows
    # the findings to the returned dataset's events: a carried SSI's verdict
    # names a form the dataset does not hold.
    wide_ssi_flags <- v_wide[v_wide$rule_id %in% c(19L, 49L), ]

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
    # Keep each program status the caller named; the events and forms that
    # rode in with a stay left out leave with it below, where every slot
    # semi-joins back onto the stays this filter keeps.
    r$enrollments <- .keep_named_program_status(r$enrollments, dataset_options)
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
    # The period's events, before the pass removes any: a stored attribution
    # row's own event is in this set exactly when the SSI form stands on a
    # stay the period keeps, so the flag marks the carried SSIs whose forms
    # stand on a stay the period dropped.
    period_event_keys <- r$events$event_key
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
    # The pass judges the period's stays and events on copies of its own at the
    # full tier (`narrow` below). They take the schema of `pass_options` and
    # are not left as the read stands: the read asks for the records that are
    # not completed too, so its tables carry `status`, and where the caller did
    # not ask for them the rules read every record as completed by the column's
    # absence (`.with_status()`), while a payload that omits the status would
    # leave a missing value there, which they pass over. `pass_options` keep the
    # caller's `include_incomplete`, so the copies shed `status` exactly where
    # the returned tables do.
    pass_enrollments <- finalize_to_schema(
      r$enrollments, enrollments_cols, pass_options)
    class(pass_enrollments) <- c(
      "neoipcr_enr", setdiff(class(pass_enrollments), "neoipcr_enr"))
    pass_events <- finalize_to_schema(
      r$events, events_cols, pass_options)
    class(pass_events) <- c(
      "neoipcr_evt", setdiff(class(pass_events), "neoipcr_evt"))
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
    # The attribution the wide read yields, computed once here over every stay
    # and handed to the gate and the slot below. A row of it whose own event the
    # period dropped is a carried row: an SSI the wide read attributed to a
    # procedure the period keeps, from a stay the period dropped.
    wide_attribution <- .ssi_attribution(wide)
    # No rule of this pass judges a cancelled stay or builds on one,
    # whatever `include_incomplete` let the returned dataset keep: the copy
    # the pass runs on drops the cancelled stays with their events, forms,
    # agent findings, unknown names, and notes, and the patients whose
    # every stay is cancelled, so rule 1 reports none of them; the returned
    # dataset keeps all of them.
    narrow <- r
    # Its stays and events are the full-tier copies made above, which hold the
    # rows of the returned tables: a schema takes columns away and no record.
    narrow$metadata$dataset_options <- pass_options
    narrow$enrollments <- pass_enrollments
    narrow$events <- pass_events
    narrow$enrollments <- .drop_deleted_rows(
      narrow$enrollments |>
        dplyr::filter(!(.data$enrollment_key %in% cancelled)))
    if (length(deleted_patient_keys) && "patient_key" %in% names(narrow$enrollments))
      narrow$enrollments <- narrow$enrollments |>
        dplyr::filter(!(.data$patient_key %in% deleted_patient_keys))
    narrow$events <- .drop_deleted_rows(narrow$events) |>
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
      .drop_deleted_rows() |>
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
    r$validationResults <- v
    # What the validation summary and an edition's recount of it read from,
    # kept beside the public tables: the exempted findings trimmed to rule and
    # keys — their context carries the malformed value the exception is taken
    # on, which is why they left the public findings — how many enrolments and
    # events of each patient the pass takes out, whom no public table will
    # hold, and the bound's class values of every patient a finding names, the
    # patients about to be removed included. The values are the
    # ones this pass judged the records by: the reconciled ones, before the
    # schema narrowing below and before these removals; only the columns
    # the returned patients table keeps stand in the end, with that
    # narrowing.
    r$validationExempted <- exempted |>
      dplyr::select("rule_id", "patient_key", "enrollment_key", "event_key")
    r$validationRemovals <- .validation_removals(narrow, errors)
    named_patients <- unique(c(v$patient_key, exempted$patient_key))
    class_values <- r$patients |>
      dplyr::filter(.data$patient_key %in% named_patients) |>
      dplyr::select("patient_key", "birth_weight", "total_gestation_days",
                    "gest_age")
    # Not a patient table: it sheds the class `r$patients` carries, so a
    # class predicate cannot mistake the four judge columns for one.
    class(class_values) <- c("tbl_df", "tbl", "data.frame")
    r$editionClassValues <- class_values

    r <- .apply_error_removals(r, errors)

    # Each carried row stands in the slot only where its stay would survive the
    # very pass an in-period stay answers for, so the narrow set and the orphan
    # removal judge a carried stay just as they judge an in-period one — an SSI
    # on an ineligible readmission counts nowhere, not with the procedure it
    # rode in on (§13.10.1). The gate runs the same per-stay pass over the
    # period's stays together with each carried stay, and a carried form's own
    # infection-removing errors become flags rather than removals. The same
    # per-stay pass also judges the stays of the outside procedures an in-period
    # SSI is attributed to: an in-period SSI counts with another period's
    # procedure only where that procedure's stay would survive, the mirror of the
    # carried-stay gate. Where the pass does not run the slot is not written and
    # neither runs.
    carry_surviving <- integer(0)
    carry_flags <- v_narrow[0L, c("event_key", "rule_id")]
    outside_attrib_surviving <- integer(0)
    if (.validation_pass_runs(dataset_options)) {
      period_stays <- narrow$enrollments$enrollment_key
      candidate_events <- wide_attribution$event_key[
        !(wide_attribution$event_key %in% period_event_keys)]
      if (length(candidate_events)) {
        carry <- .ssi_carry_survival(
          wide, period_stays, candidate_events, rules, exceptions)
        carry_surviving <- carry$surviving
        carry_flags <- carry$flags
      }
      # The outside procedures an in-period SSI is attributed to, judged the same
      # way: only a stay that would survive as a stay of the period holds a valid
      # attribution for `attributed_outside_period`.
      outside_attrib_events <- unique(wide_attribution$attributed_key[
        wide_attribution$event_key %in% period_event_keys &
          !is.na(wide_attribution$attributed_key) &
          !(wide_attribution$attributed_key %in% period_event_keys)])
      if (length(outside_attrib_events))
        outside_attrib_surviving <- .ssi_carry_survival(
          wide, period_stays, outside_attrib_events, rules, exceptions)$surviving
    }
  }

  # The patients read wider for the pass narrow to the requested shape (see
  # the patient read above); the pass columns, which the schema declares,
  # leave by its selection under the requested options unless selected, and
  # so do the values of them the findings recorded.
  if (.validation_pass_runs(dataset_options)) {
    narrowed <- finalize_to_schema(r$patients, patients_cols, dataset_options)
    # A pseudonymized dataset never returns the patient id: the schema
    # carries it while an exception list is resolved, so `finalize_to_schema`
    # keeps it, and it is dropped here so no returned pseudonymized dataset
    # holds it, list or no list. The full tier keeps it.
    if (dataset_options$include_patient == "pseudo")
      narrowed <- narrowed |>
        dplyr::select(-tidyselect::any_of("patient_id"))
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
    # The other tables the pass read at the full tier take the shape of the
    # caller's, the stays and events having taken theirs above. A child of the
    # events holds a key only where the events table lacks it, and a full-tier
    # read left such a key to the events, so it
    # is taken from the events' map as the readers take it: the schema alone
    # would fill the column with missing values.
    for (slot in setdiff(names(.pass_wide_tables()), c("enrollments", "events"))) {
      cols <- .pass_wide_tables()[[slot]]
      slot_class <- class(r[[slot]])
      r[[slot]] <- r[[slot]] |>
        .event_child_keys_join(
          r$metadata$.events_internal_map, cols, dataset_options) |>
        finalize_to_schema(cols, dataset_options)
      class(r[[slot]]) <- slot_class
    }
    # The findings' context follows the tables' columns: a value from a column
    # that the dataset leaves out goes to missing, whether the column is one of
    # the patients' attributes or one of the enrolments', events', or findings'.
    # The values of a removed record stay, since its finding reports them.
    r$validationResults <- .mask_unreturned_patient_context(
      r$validationResults, r$patients)
    r$validationResults <- .mask_unreturned_tier_context(
      r$validationResults, dataset_options)
  }

  r <- r |>
    apply_postfilter()

  # The rows for all rules say what became of the dataset, so the summary is
  # counted once the removals and the orphan removal have run.
  r$metadata$validation_summary_version <- validation_summary_version
  if (.validation_pass_runs(dataset_options))
    r$validationSummary <- .pass_summary(
      r$validationResults, r$validationExempted, r$validationRemovals, r)

  # The reconciliations count the records the dataset holds now, after the
  # reporting period, the filters, the pass and the orphan removal.
  if (.reconciliation_runs(dataset_options)) {
    r$reconciliationSummary <- .reconciliation_summary(
      r$metadata$.reconciliation_log, r)
    # The log the same summary is counted from, kept beside the public
    # tables for an edition's recount: the summary itself discards it, and
    # it carries reconciliation, action, and keys only — no repaired value
    # and none of the audit fields, which describe the stored value. It names
    # the records the dataset holds and no other: the import reconciles every
    # record it reads, those of another period among them.
    r$reconciliationLog <- .held_reconciliation_log(
      r$metadata$.reconciliation_log, r)
  }

  # Strip orchestrator-internal lookups — they are not part of the
  # public `neoipcr_metadata` shape. Must happen after
  # resolve_validation_exceptions (uses .departments_internal_map) and
  # apply_postfilter.
  # Hierarchy order: metadata → fact entities
  r$metadata$.orgUnitAttributes_internal_map <- NULL
  r$metadata$.trials_internal_map      <- NULL
  r$metadata$.countries_internal_map   <- NULL
  r$metadata$.hospitals_internal_map   <- NULL
  r$metadata$.departments_internal_map <- NULL
  r$metadata$.test_unit_ids            <- NULL
  r$metadata$.users_internal_map       <- NULL
  r$metadata$.eventTypes_internal_map  <- NULL
  r$metadata$.patients_internal_map    <- NULL
  r$metadata$.enrollments_internal_map <- NULL
  r$metadata$.stays_read               <- NULL
  r$metadata$.events_internal_map      <- NULL
  r$metadata$.reconciliation_log       <- NULL

  # The wide read's attribution, stored after the post-filter so that a row
  # stands exactly where the returned dataset keeps its attributed procedure
  # and patient, and — for a carried row — where its own stay would have
  # survived the pass (`carry_surviving`). The verdicts come from
  # `wide_ssi_flags` and `v_ssi_wide`, which hold the forms the period dropped —
  # `v_wide` no longer does, having been narrowed to the returned dataset's
  # events — with the carried form's own narrow errors, `carry_flags`, folded in.
  # `outside_attrib_surviving` gates `attributed_outside_period` on the same pass.
  if (.validation_pass_runs(dataset_options))
    r$ssiAttribution <- .ssi_attribution_slot(
      wide, wide_attribution, period_event_keys, r,
      wide_ssi_flags, v_ssi_wide, carry_surviving, carry_flags,
      outside_attrib_surviving)

  r |>
    assert_data_protection(dataset_options)
}

# Remove from the dataset `ds` the records the non-warning findings `errors`
# judge invalid: an infection-removal rule's finding anti-joins the event it
# names, every other error its patient. The import's pass and the carried-stay
# gate both call this, so neither can drift from the other's removal rule; each
# caller decides which findings to hand in, and the gate keeps a carried form's
# own infection-removing error back as a flag rather than handing it here.
.apply_error_removals <- function(ds, errors)
{
  infection_errors <- errors[
    errors$rule_id %in% .infection_removal_rules, ]
  patient_errors <- errors[
    !(errors$rule_id %in% .infection_removal_rules), ]
  ds$events <- ds$events |>
    dplyr::anti_join(infection_errors, dplyr::join_by("event_key"))
  ds$patients <- ds$patients |>
    dplyr::anti_join(patient_errors, dplyr::join_by("patient_key"))
  ds
}

# Whether each carried SSI — one the wide read attributed to a procedure the
# period keeps, from a stay the period dropped — would stand were its stay a
# stay of the period, so `.ssi_attribution_slot()` gates a carried row on that
# instead of the bare `from_other_period` exemption. It runs the same `rules`,
# `exceptions`, removals, and `apply_postfilter()` over a copy of `wide` (which
# already excludes the cancelled stays and holds completed-only events, and
# which `filter_admissions()` already thinned), ONE carried stay at a time: the
# period's stays together with that stay's own records and no other carried
# stay's — as an in-period stay answers for no other stay, one carried stay's
# defect reaches none other. A carried form's own infection-removing error (a
# repeat, an unattributed SSI) stands as a flag, not a removal, so it still
# reaches the slot flagged and counts nowhere; a patient-removing error on it,
# like the one an in-period form loses its patient for, is applied to the copy
# and takes the stay with its siblings. A stay the pass or the orphan removal
# takes (an ineligible admission past the day-of-life window, for one) leaves its
# SSI with it, exactly as an in-period form the pass removes leaves its row.
# Returns the surviving event keys and the flags to fold in. Nothing of any copy
# reaches the returned dataset.
#
# Each copy takes its period stays from `wide`'s completed records rather than
# the narrow pass's own input, which under `include_incomplete = "events"` also
# keeps the period's not-yet-completed forms and judges them. It is still what
# a carried stay's survival turns on: under the default options the two hold the
# same completed period stays; a patient the narrow pass removes over such a
# form leaves the slot anyway through its filter on the returned patients; and
# the carried stays come from `wide` here, as the narrow slot reads them. What a
# copy does not reproduce is a rule that relates a carried stay's records to a
# period stay's not-yet-completed form, reachable only under
# `include_incomplete = "events"`.
.ssi_carry_survival <- function(
    wide, period_enrollment_keys, candidate_events, rules, exceptions)
{
  had_stay <- unique(wide$enrollments$patient_key)
  # The stays that carry a candidate SSI event: the enrolments of those events in
  # the wide read, judged each on its own.
  carry_enrollments <- unique(wide$events$enrollment_key[
    wide$events$event_key %in% candidate_events])

  # Whether one carried stay would survive as a stay of the period, judged over
  # the period's stays together with its own records alone. Its own
  # infection-removing errors stand as flags; its patient-removing errors and
  # every other finding in the copy are applied. Returns its surviving candidate
  # event keys and the flags to fold in.
  .judge_one <- function(carry_enrollment) {
    stay_events <- wide$events$event_key[
      wide$events$enrollment_key == carry_enrollment &
        wide$events$event_key %in% candidate_events]
    keep_enrollments <- union(period_enrollment_keys, carry_enrollment)
    copy <- new_cache(wide)
    copy$enrollments <- wide$enrollments |>
      dplyr::filter(.data$enrollment_key %in% keep_enrollments)
    copy$events <- wide$events |>
      dplyr::filter(.data$enrollment_key %in% keep_enrollments)
    for (slot in c("admissionData", "surveillanceEndData", "sepsisData",
                   "necData", "pneumoniaData", "surgeryData", "ssiData",
                   "infectiousAgentFindings", "substanceDays", "eventNotes"))
      if ("event_key" %in% names(copy[[slot]]) &&
          "event_key" %in% names(copy$events))
        copy[[slot]] <- copy[[slot]] |>
          dplyr::semi_join(copy$events, dplyr::join_by("event_key"))
    if ("agent_finding_key" %in% names(copy$unknownPathogenNames) &&
        "agent_finding_key" %in% names(copy$infectiousAgentFindings))
      copy$unknownPathogenNames <- copy$unknownPathogenNames |>
        dplyr::semi_join(copy$infectiousAgentFindings,
                         dplyr::join_by("agent_finding_key"))
    if ("enrollment_key" %in% names(copy$enrollment_notes) &&
        "enrollment_key" %in% names(copy$enrollments))
      copy$enrollment_notes <- copy$enrollment_notes |>
        dplyr::semi_join(copy$enrollments, dplyr::join_by("enrollment_key"))
    copy$patients <- wide$patients |>
      dplyr::filter(!(.data$patient_key %in% had_stay) |
                    .data$patient_key %in%
                      unique(copy$enrollments$patient_key))

    v_copy <- copy |> validate(rules = rules, exceptions = exceptions)
    .assert_no_rule_skipped(v_copy)
    errors_copy <- v_copy[!(v_copy$rule_id %in% .warning_rule_ids()), ]
    # The carried form's own infection-removing findings are flags, not removals;
    # the wide run already flagged the SSI-form rules it shares with this set, and
    # the slot builder de-duplicates what arrives twice. Everything else, the
    # form's patient-removing findings included, the copy answers for.
    held <- errors_copy$rule_id %in% .infection_removal_rules &
            errors_copy$event_key %in% stay_events
    copy <- .apply_error_removals(copy, errors_copy[!held, ])
    copy <- copy |> apply_postfilter()
    list(surviving = stay_events[stay_events %in% copy$events$event_key],
         flags = errors_copy[held, c("event_key", "rule_id")])
  }

  surviving <- integer(0)
  flag_rows <- list()
  for (carry_enrollment in carry_enrollments) {
    one <- .judge_one(carry_enrollment)
    surviving <- union(surviving, one$surviving)
    flag_rows[[length(flag_rows) + 1L]] <- one$flags
  }
  list(surviving = surviving, flags = dplyr::bind_rows(flag_rows))
}

# Keep each program status the caller named, on either return path. The
# enrolment read fetches every program status whenever an open or a cancelled
# stay is asked for, so a cancelled-only request still brings the open stays;
# the dataset narrows them on return rather than sending the API a
# multi-valued programStatus whose treatment would need its own check. A
# missing status reads completed here, as the import's convention for a missing
# status has always read it.
.keep_named_program_status <- function(enrollments, dataset_options) {
  if (!("status" %in% names(enrollments)))
    return(enrollments)
  keep_active <- "enrollments" %in% dataset_options$include_incomplete
  keep_cancelled <- isTRUE(dataset_options$include_cancelled_enrollments)
  enrollments |>
    dplyr::filter(
      is.na(.data$status) | .data$status == "COMPLETED" |
        (keep_active & .data$status == "ACTIVE") |
        (keep_cancelled & .data$status == "CANCELLED"))
}

#' Supported DHIS2, metadata-package, and infectious-agent list versions
#'
#' The version combinations `neoipcr` declares support for: the DHIS2 releases
#' that are **both** verified against a live server — not on fixtures alone —
#' **and** still current targets. [import_dhis2()] warns when it reads a server
#' whose major.minor line is not among them.
#'
#' Both halves are load-bearing, because they exclude different things. Live
#' verification excludes every line that no import has read from a real server.
#' Being a current target excludes 2.40.3.2, which *was* verified live and
#' passed — it is dropped because it carries a defect fixed in 2.40.4, not
#' because neoipcr failed on it.
#'
#' A release is verified when an import over a freshly seeded server of it holds
#' as many patients, enrolments, and events as the server itself reports. The
#' offline tests in `tests/testthat/test-import-dhis2.R` drive further versions,
#' to keep the version-dependent request-shape logic covered. Those runs are not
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
    dhis2 = c("2.40.12.0", "2.41.11.0", "2.42.7.1", "2.43.3.0"),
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
# that line has been verified.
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

# Resolve the DHIS2 tracker paging request for a server version: the one
# query parameter that makes the tracker endpoints answer unpaged.
#
# DHIS2 renamed this parameter and removed the old one. 2.40 parses only
# `skipPaging` (PagingAndSortingCriteriaAdapter at 2.40.12). 2.41 parses
# both and refuses the pair when the two values are equal
# (RequestParamsValidator at 2.41.11); its enrolment, event and
# tracked-entity request classes implement PageRequestParams, whose
# isPaged() answers on `paging` before the deprecated `skipPaging`, so
# `paging=false` already disables paging on all three endpoints. From 2.42
# the tracker request classes know only `paging`, which defaults to true
# (`paging = true` in EnrollmentRequestParams at 2.42.7 and 2.43.3). A
# `skipPaging` sent to 2.42+ is ignored silently and the response holds the
# first page only, which the import would read as the whole result. As
# with the org-unit dialect, all releases from 2.41 onward share the
# parameter and the branch is split only if a future version diverges
# again.
#
# Unpaged is not uncapped. A response that pages nothing back still holds at
# most the server's tracked-entity ceiling, a system setting (50,000 by
# default) that silently limits an unpaged tracked-entity query with a SQL
# LIMIT and raises nothing; only an over-large page size errors. It is
# `KeyTrackedEntityInstanceMaxLimit` at 2.40.12 and `KeyTrackedEntityMaxLimit`
# from 2.41 on, the new key already named at 2.41.0; each line's
# tracked-entity store applies it to the unpaged query in its limit clause
# (`getFromSubQueryLimitAndOffset` at 2.40.12 and 2.42.7,
# `addLimitAndOffset` at 2.41.11). An import past that ceiling reads short on
# every line, paging off or on.
#
# `version` is a `numeric_version`. Returns the named query parameter.
dhis2_paging_query <- function(version)
{
  if (version >= "2.41")
    list(paging = "false")
  else
    # NEOIPC-COMPAT(dhis2-240-paging): the 2.40 tracker endpoints parse only
    # `skipPaging` and nothing else; remove this branch once
    # `neoipcr_supported_versions()` lists no DHIS2 2.40 release, since every
    # later line takes `paging`.
    list(skipPaging = "true")
}

# The name under which a server's tracked-entity ceiling is stored as a
# system setting: `KeyTrackedEntityInstanceMaxLimit` at 2.40.12 (its
# `SettingKey`) and `KeyTrackedEntityMaxLimit` from 2.41 on, which 2.41.0
# already carries. `version` is a `numeric_version`.
dhis2_tracked_entity_limit_key <- function(version)
{
  if (version >= "2.41")
    "KeyTrackedEntityMaxLimit"
  else
    # NEOIPC-COMPAT(dhis2-240-settings-key): 2.41 renamed this key along
    # with the paging parameter of dhis2_paging_query(); remove this branch
    # once `neoipcr_supported_versions()` lists no DHIS2 2.40 release.
    "KeyTrackedEntityInstanceMaxLimit"
}

# What a DHIS2 request failure met: the status the server sent, or the
# transport error that ended the request before any answer, such as a
# timeout.
.tracked_entity_read_failure <- function(cnd) {
  status <- tryCatch(httr2::resp_status(cnd$resp), error = function(e) NULL)
  if (is.null(status)) conditionMessage(cnd) else paste0("HTTP ", status)
}

# Refuse an unpaged tracked-entity read the server cut short at its ceiling.
#
# The ceiling bites silently: the tracked-entity store's limit clause
# appends the setting as a SQL LIMIT and raises nothing (2.40.12
# `getFromSubQueryLimitAndOffset`, 2.41.11 `addLimitAndOffset`, 2.42.7.1
# `getFromSubQueryLimitAndOffset`, 2.43.3 `JdbcTrackedEntityStore`), so the
# only sign is a read whose row count equals the setting — which is equally
# a scope holding exactly that many. A one-row paged probe over the very
# criteria of the read settles it: with `totalPages` the server answers the
# total from its count query, which skips the limit clause on every line
# (2.40.12 `getTrackedEntityInstanceCount`, 2.41.11 `getTrackedEntityCount`
# over `getCountQuery`, 2.42.7.1 and 2.43.3 the total supplier handed to the
# pager). More rows in the scope than the read returned means the read is
# truncated and a dataset built on it would count fewer patients than the
# surveillance holds, so the import refuses. A read below the ceiling
# cannot have been cut, and a setting of zero or below switches the ceiling
# off — then no count of a real read equals it, and the check stays silent.
#
# The setting is read over `GET /api/systemSettings/{key}` with
# `Accept: text/plain`. The endpoint answers two ways on every supported
# line: a `*/*` request (httr2's default) gets a JSON map, because its
# content negotiation sends JSON by default (2.40.12 and 2.41.11
# `ContentNegotiationConfig`, 2.42.7.1 and 2.43.3 `WebMvcConfig`), and only
# a request naming plain text is answered with the plain value the check
# reads (2.40.12 and 2.41.11 `SystemSettingController`, 2.42.7.1 and 2.43.3
# `SystemSettingsController`). A 403 on this setting is not DHIS2's own
# answer on the supported lines: the 2.40/2.41 GET carries no authority
# gate, and the 2.42/2.43 one answers 403 only for a confidential key read
# without superuser, which this setting is not. Where a 403 is met all the
# same — a proxy answering in front of the server, or a future build — a
# retry would answer the same, so the check takes it as settled: it warns
# once and proceeds; an unpaged read cut off at the ceiling then goes
# undetected. A settings read that fails for any
# other reason, and an answer that holds no whole number, leave the check
# without the server's ceiling: it neither assumes the factory default, a
# deployment that lowered its ceiling being exactly the one the check is
# for, nor guesses; it refuses the import
# (`neoipcr_tracked_entity_limit_check_failed`), since a read whose
# truncation cannot be settled is never imported and a retry settles these
# failures. A probe that answers no
# usable total — no count, or one the check cannot count — gets a warning
# that the verification could not confirm
# (`neoipcr_tracked_entity_limit_unverified`): the server did page as asked
# and held the count back or gave one no reader could use, and a retry would
# answer the same. A probe
# request that fails outright, or answers a body that is no JSON, refuses
# like a failed settings read.
#
# Not every import is checked: one that keeps no patients
# (`include_patient = "no"`) is not, since the patients and their internal
# map are empty, the enrolments inner-join that map, `read_events()`
# returns its empty result, and the validation pass does not run — no
# record the tracked-entity read could change reaches the dataset.
#
# `n_read` is the row count of the parsed tracked-entity answer and `te_req`
# the request the read went out on. The check's two requests are traced
# through `log_dhis2_request()` as the import's other requests are; the
# probe re-asks the very criteria of the read.
check_tracked_entity_limit <- function(d2req_base, version, n_read, te_req)
{
  if (n_read == 0L)
    # A ceiling that caps allows at least one row and a setting of zero or
    # below lifts it, so an empty read cannot have been cut off: the check
    # asks the server nothing, not even where its answer would have warned.
    return(invisible(NULL))
  key <- dhis2_tracked_entity_limit_key(version)
  outcome <- tryCatch(
    {
      # DHIS2 answers a `*/*` request to this endpoint with a JSON map; the
      # plain value the check reads only comes to a request naming plain
      # text itself.
      resp <- httr2::req_perform(d2req_base |>
        httr2::req_url_path_append("systemSettings", key) |>
        httr2::req_headers(Accept = "text/plain"))
      log_dhis2_request(resp, "systemSettings")
      list(read = "ok", resp = resp)
    },
    httr2_http_403 = function(cnd) {
      log_dhis2_request(cnd, "systemSettings")
      list(read = "forbidden")
    },
    error = function(cnd) {
      log_dhis2_request(cnd, "systemSettings")
      list(read = "failed", cnd = cnd)
    })
  if (identical(outcome$read, "forbidden"))
  {
    rlang::warn(
      c(gettext("The import could not read the DHIS2 tracked-entity read limit."),
        i = gettextf("The read of the %s setting met HTTP 403, which DHIS2 itself does not answer for this setting; a proxy in front of it or a future build might answer it.",
                     sprintf("`%s`", key)),
        i = gettext("An unpaged tracked-entity read cut off at the server's limit would go unnoticed.")),
      class = "neoipcr_tracked_entity_limit_unverified")
    return(invisible(NULL))
  }
  text <- if (identical(outcome$read, "ok"))
    tryCatch(httr2::resp_body_string(outcome$resp), error = function(e) NA_character_)
  else
    NA_character_
  # A number, not an integer cast: only a whole number can stand as the
  # ceiling. A fractional or infinite answer equals no row count and
  # proves nothing about a truncation, so it is refused as an unreadable
  # answer is.
  limit <- suppressWarnings(as.numeric(trimws(text)))
  if (identical(outcome$read, "failed") || is.na(limit) ||
      !is.finite(limit) || limit != floor(limit))
  {
    rlang::abort(
      c(gettext("The import could not read the DHIS2 tracked-entity read limit."),
        i = if (identical(outcome$read, "failed"))
          gettextf("The read of the %s setting met %s.", sprintf("`%s`", key),
                   .tracked_entity_read_failure(outcome$cnd))
        else
          gettextf("The answer to the %s setting held no whole number.",
                   sprintf("`%s`", key)),
        i = gettext("The import cannot tell whether its tracked-entity read was cut off at the server's limit, and never imports one that may be truncated. Retry the import.")),
      class = "neoipcr_tracked_entity_limit_check_failed")
  }
  if (limit <= 0L || n_read != limit)
    return(invisible(NULL))

  probe_req <- te_req |>
    httr2::req_url_query(page = 1, pageSize = 1, totalPages = "true")
  probe_req <- if (version >= "2.41")
    httr2::req_url_query(probe_req, paging = "true")
  else
    # The 2.40 paging adapter reads a standing `skipPaging` as the request
    # for everything and answers no total at all, so the probe goes without
    # the read's flag.
    # NEOIPC-COMPAT(dhis2-240-paging): see dhis2_paging_query().
    httr2::req_url_query(probe_req, skipPaging = NULL)
  probe <- tryCatch(
    {
      resp <- httr2::req_perform(probe_req)
      log_dhis2_request(resp, "trackedEntities")
      list(read = "ok", resp = resp)
    },
    error = function(cnd) {
      log_dhis2_request(cnd, "trackedEntities")
      list(read = "failed", cnd = cnd)
    })
  if (identical(probe$read, "failed"))
    rlang::abort(
      c(gettextf("The tracked-entity read returned exactly the server's limit of %s rows, and the verification read met %s.",
                 format(limit, big.mark = ",", scientific = FALSE),
                 .tracked_entity_read_failure(probe$cnd)),
        i = gettext("The import cannot tell whether its tracked-entity read was cut off at the server's limit, and never imports one that may be truncated. Retry the import.")),
      class = "neoipcr_tracked_entity_limit_check_failed")
  parsed <- tryCatch(
    list(read = "ok", body = httr2::resp_body_json(probe$resp)),
    error = function(cnd) list(read = "unreadable"))
  if (identical(parsed$read, "unreadable"))
    rlang::abort(
      c(gettextf("The tracked-entity read returned exactly the server's limit of %s rows, and the verification read answered with a body the check could not read.",
                 format(limit, big.mark = ",", scientific = FALSE)),
        i = gettext("The import cannot tell whether its tracked-entity read was cut off at the server's limit, and never imports one that may be truncated. Retry the import.")),
      class = "neoipcr_tracked_entity_limit_check_failed")
  body <- parsed$body
  # 2.40 unwraps the pager into the response's top level (`PagingWrapper`
  # with a `@JsonUnwrapped` pager), 2.41 onward nests it under `pager`. The
  # server's total is a Java long, so JSON delivers a number; the coercion
  # keeps the comparison numeric whatever the answer holds and turns
  # anything uncountable into the missing-total case below.
  raw_total <- if (version >= "2.41") body$pager$total else body$total
  total <- if (length(raw_total) == 1L)
    suppressWarnings(as.numeric(raw_total))
  else
    NA_real_
  if (is.na(total))
  {
    rlang::warn(
      c(gettext("The DHIS2 answer to the tracked-entity limit probe carried no usable total."),
        i = gettext("The check whether an unpaged tracked-entity read was cut off at the server's limit is skipped.")),
      class = "neoipcr_tracked_entity_limit_unverified")
    return(invisible(NULL))
  }
  if (total > n_read)
    rlang::abort(
      c(gettextf("The tracked-entity read returned exactly the server's limit of %s rows, but the server counts %s in the import's scope: the read is truncated.",
                 format(limit, big.mark = ",", scientific = FALSE),
                 format(total, big.mark = ",", scientific = FALSE)),
        i = gettextf("Raise the server's %s setting, or narrow the import, for instance with %s, and import again.",
                     sprintf("`%s`", key), "`department_filter`")),
      class = "neoipcr_tracked_entity_limit_reached")
  invisible(NULL)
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
