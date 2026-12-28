#' Apply dataset-level filters anchored on a `dhis2_dataset_options`
#' object.
#'
#' Narrows `x` by the date / range / country filters declared on
#' `dataset_options` and then optionally runs `apply_postfilter()` to
#' cascade orphan removal through the hierarchy. The caller typically
#' uses the same `dataset_options` object that drove `import_dhis2()`;
#' the filters here re-apply the configuration post-hoc (e.g. on a
#' narrower birth-weight range than the original import request).
#'
#' @param x A `neoipcr_ds` object.
#' @param dataset_options A `dhis2_dataset_options` object. Consulted
#'   for `surveillance_end_from/to`, `birth_weight_from/to`,
#'   `gestational_age_from/to`, `country_filter`, and
#'   `include_ineligible_patients`.
#' @param remove_orphans If `TRUE` (default), also runs
#'   `apply_postfilter()` so that hierarchy rows with no surviving
#'   descendants are pruned.
#' @noRd
filter_dataset <- function(x, dataset_options, remove_orphans = TRUE)
{
  opts <- dataset_options

  # The period narrows the patients as well as the enrolments here, before
  # `apply_postfilter()` records which patients arrived unenrolled: left to
  # the cascade, a patient whose every stay ended outside the period would
  # be recorded as one that never had a stay and kept as such.
  narrowed <- narrow_to_surveillance_period(
    x$patients, x$enrollments, x$events,
    opts$surveillance_end_from,
    opts$surveillance_end_to)
  x$patients    <- narrowed$patients
  x$enrollments <- narrowed$enrollments
  x$events      <- narrowed$events

  x$admissionData <- x$admissionData |>
    filter_admissions(opts$include_ineligible_patients)

  x$patients <- x$patients |>
    filter_patients(
      opts$birth_weight_from,
      opts$birth_weight_to,
      opts$gestational_age_from,
      opts$gestational_age_to,
      opts$include_ineligible_patients)

  x$metadata$countries <- x$metadata$countries |>
    filter_countries(opts$country_filter)

  if(remove_orphans)
    x <- x |>
    apply_postfilter()

  # A reader caches the figure it computes on the dataset's `$.cache`
  # environment, keyed on the figure requested and its grouping, never on the
  # dataset's rows. The narrowing above replaced the tibbles but left that
  # environment untouched, and the result still shares it with the caller's
  # dataset, so a later read with `use_cache = TRUE` can answer with the figure
  # computed before the narrowing. A fresh environment makes the narrowed
  # dataset recompute over its narrowed rows. `clean_cache()` is not used here:
  # it empties the shared environment, which is also the caller's.
  x <- new_cache(x)

  return(x)
}

#' Drop the records the calculations refuse so a dataset can be calculated
#'
#' A dataset imported with `include_cancelled_enrollments = TRUE`,
#' `include_deleted = TRUE`, or `include_unenrolled_patients = TRUE` holds
#' records its reports read but the epidemiological calculations refuse: a
#' cancelled stay, a deleted patient, enrolment, or event stands in no numerator
#' and no denominator, so a rate would divide a numerator that counts it by a
#' denominator that leaves it out (§13.10.1), and a patient without a stay moves
#' the birth-weight and gestational-age case-mix figures while standing in none
#' of the stay-based ones. This removes
#'   1. every deleted patient, with its enrolments, events, per-event-type forms,
#'      notes, and SSI attributions;
#'   2. every deleted or cancelled enrolment, with its events, forms, notes, and
#'      SSI attributions;
#'   3. every deleted event, with its forms and notes;
#'   4. every patient with no stay — among them the patient that
#'      `include_unenrolled_patients` kept for the Validation Report, and the
#'      one a cancelled or deleted removal leaves without a stay — with what is
#'      keyed to that patient alone.
#'
#' It also drops
#' any patient and department the removal leaves with no record, leaving a dataset
#' the calculations accept — as if those records had
#' never been imported. It recounts `reconciliationSummary` from the
#' `reconciliationLog` the import kept beside the public tables, so that slot
#' counts only the records that remain, and likewise the exempted and warned
#' records in the rows of `validationSummary` for all rules; a dataset stored
#' without the content that a summary is counted from keeps it as it came. It
#' removes what a `status` or `deleted` column marks and
#' what the enrolment link tells: the
#' import options and those columns are carried unchanged, so a table that came
#' with one of them keeps it as it was, one that came without it gains none, and
#' no kept record names a cancelled or deleted one. An entity imported below the
#' full tier carries no `deleted` column, so a record deleted there is neither seen
#' nor dropped, and the calculation gate still refuses such a dataset — a
#' pseudonymized import asked for with `include_deleted`. An enrolment tier
#' without the patient link tells no patient without a stay, and the gate
#' likewise refuses a dataset that asked for them with
#' `include_unenrolled_patients`. A dataset that holds none of these is returned
#' as it came.
#'
#' @param x A `neoipcr_ds` object, imported with `include_cancelled_enrollments`,
#'   `include_deleted`, or `include_unenrolled_patients`.
#' @returns A `neoipcr_ds` with every cancelled stay, every deleted record its
#'   `deleted` column marks, every patient without a stay, and the records keyed
#'   to them removed, on a fresh cache and, where the import left what they are
#'   counted from, with `reconciliationSummary` and `validationSummary`
#'   recounted.
#' @export
filter_for_calculation <- function(x) {
  check_neoipcr_ds(x)
  x$patients <- .drop_deleted_rows(x$patients)
  x$enrollments <- .drop_deleted_rows(x$enrollments)
  if ("status" %in% names(x$enrollments))
    x$enrollments <- dplyr::filter(
      x$enrollments, is.na(.data$status) | .data$status != "CANCELLED")
  x$events <- .drop_deleted_rows(x$events)
  # The post-filter below spares a patient with no stay wherever
  # `include_unenrolled_patients` asked for it, so these patients leave here,
  # before that pass: the stay-based removals above can leave one too. The
  # cascade then prunes what is keyed to the patient alone — its events under a
  # link-privacy gate, and through them its forms and notes — as it prunes any
  # orphan, and the spared-patient set the post-filter records is empty. An
  # enrolment tier without the patient link cannot tell these patients, and the
  # calculation gate refuses such a dataset; here it drops nothing it cannot
  # see.
  if ("patient_key" %in% names(x$patients) &&
      "patient_key" %in% names(x$enrollments)) {
    stay_patient_keys <- unique(x$enrollments$patient_key)
    x$patients <- x$patients |>
      dplyr::filter(.data$patient_key %in% .env$stay_patient_keys)
  }
  x <- apply_postfilter(x)
  # The import counted the summary over the records it kept, so a repair that
  # ran on a patient or stay the removals above took would stand counted on a
  # dataset that no longer holds it. Recount from the log the import left
  # beside the public tables: it counts only the repairs whose keys the
  # remaining records still hold.
  if (!is.null(x$reconciliationLog))
    x$reconciliationSummary <- .reconciliation_summary(x$reconciliationLog, x)
  # Likewise the rows of the validation summary for all rules, which count the
  # exempted and warned records that are in the dataset: a patient without a
  # stay, exempted from rule 1, has left it here.
  if (!is.null(x$validationRemovals))
    x$validationSummary <- .pass_summary(
      x$validationResults, x$validationExempted, x$validationRemovals, x)
  new_cache(x)
}

# Keep the rows a `deleted` column does not flag; a table imported without
# `include_deleted` carries no such column and is returned as it came.
.drop_deleted_rows <- function(df) {
  if (!("deleted" %in% names(df)))
    return(df)
  dplyr::filter(df, !(.data$deleted %in% TRUE))
}

# The keys of the rows a `deleted` column flags; an empty vector when the table
# carries no such column, so an exclusion built from it drops nothing.
.deleted_keys <- function(df, key) {
  if (!("deleted" %in% names(df)) || !(key %in% names(df)))
    return(character())
  df[[key]][df[["deleted"]] %in% TRUE]
}

# Drop every deleted patient, enrolment, and event from a full-tier dataset,
# with the records keyed to them: the stays of a deleted patient, the events of
# a removed stay, the form data and notes of a removed event, and the unknown
# names of a removed finding. The validation pass judges none of these. Unlike
# `apply_postfilter()`, this removes no patient for losing every stay (the pass
# still reports such a patient under rule 1) and narrows on nothing but the
# `deleted` column — no eligibility, country, or department filter, no factor
# levels dropped.
.drop_deleted_records <- function(x) {
  deleted_patients <- .deleted_keys(x$patients, "patient_key")
  x$patients <- .drop_deleted_rows(x$patients)
  x$enrollments <- .drop_deleted_rows(x$enrollments)
  if (length(deleted_patients) && "patient_key" %in% names(x$enrollments))
    x$enrollments <- x$enrollments |>
      dplyr::filter(!(.data$patient_key %in% deleted_patients))
  x$events <- .drop_deleted_rows(x$events)
  .drop_records_without_stay(x)
}

# Drop every cancelled stay from a full-tier dataset, with the records keyed to
# it, and every patient whose stays were all cancelled: the validation pass judges
# no such stay, counts it as no other or earlier stay of its patient, and has
# nothing to say of a patient held by such stays alone, who has an enrolment and so
# is none of rule 1's. A dataset without the `status` of its enrolments holds
# completed ones only and is returned as it came.
.drop_cancelled_records <- function(x) {
  if (!("status" %in% names(x$enrollments)))
    return(x)
  cancelled <- x$enrollments$status %in% "CANCELLED"
  if (!any(cancelled))
    return(x)
  patients <- x$enrollments$patient_key[cancelled]
  x$enrollments <- dplyr::filter(x$enrollments, !.env$cancelled)
  without_stay <- setdiff(patients, x$enrollments$patient_key)
  x$patients <- x$patients |>
    dplyr::filter(!(.data$patient_key %in% .env$without_stay))
  .drop_records_without_stay(x)
}

# The records of a full-tier dataset that follow the stays it still holds: its
# events, the forms, notes, findings, and substance days keyed to these, the
# unknown names keyed to a finding, the notes of the stays, and the SSI
# attributions. No patient leaves here for losing every stay.
.drop_records_without_stay <- function(x) {
  if ("enrollment_key" %in% names(x$events))
    x$events <- x$events |>
      dplyr::semi_join(x$enrollments, dplyr::join_by("enrollment_key"))
  for (slot in c("admissionData", "surveillanceEndData", "sepsisData",
                 "necData", "pneumoniaData", "surgeryData", "ssiData",
                 "infectiousAgentFindings", "substanceDays", "eventNotes",
                 "filteredAdmissions"))
    if (slot %in% names(x) && "event_key" %in% names(x[[slot]]) &&
        "event_key" %in% names(x$events))
      x[[slot]] <- x[[slot]] |>
        dplyr::semi_join(x$events, dplyr::join_by("event_key"))
  if ("agent_finding_key" %in% names(x$unknownPathogenNames) &&
      "agent_finding_key" %in% names(x$infectiousAgentFindings))
    x$unknownPathogenNames <- x$unknownPathogenNames |>
      dplyr::semi_join(x$infectiousAgentFindings,
                       dplyr::join_by("agent_finding_key"))
  if ("enrollment_key" %in% names(x$enrollment_notes) &&
      "enrollment_key" %in% names(x$enrollments))
    x$enrollment_notes <- x$enrollment_notes |>
      dplyr::semi_join(x$enrollments, dplyr::join_by("enrollment_key"))
  # ssiAttribution ← events and patients, pruned exactly as `apply_postfilter()`
  # prunes it: an attribution of a deleted procedure, patient, or SSI form leaves
  # with the record it stood on, and one carried in from another period goes when
  # its patient does. The guard is on the column, not the member: a slot the wide
  # pass never filled is 0×0, which is a shape, not rows to cascade.
  if ("attributed_key" %in% names(x$ssiAttribution) &&
      "event_key" %in% names(x$events) &&
      "patient_key" %in% names(x$patients)) {
    outside <- x$ssiAttribution$attributed_outside_period
    x$ssiAttribution <- x$ssiAttribution |>
      dplyr::filter(
        .data$attributed_key %in% x$events$event_key | .env$outside,
        .data$patient_key %in% x$patients$patient_key,
        .data$from_other_period |
          .data$event_key %in% x$events$event_key)
  }
  x
}

# Narrow a dataset to its reporting period: the enrolments whose
# surveillance ended in the window (`filter_enrollments_by_surveillance_end()`),
# the events of those enrolments, and the patients they leave enrolled. A
# patient that arrived without any enrolment is not the period's to drop —
# the validation pass reports it under rule 1 and the post-filter prunes it,
# as without a period — so the patients narrowed are the ones that had an
# enrolment and keep none. Which patients are enrolled is read off the
# enrolments where they link to patients, else off the events. No bound, or a
# tier without the enrolment link on the events, leaves all three as they are:
# there is then nothing the period can select by. The form data of the events
# left out is the caller's to prune.
narrow_to_surveillance_period <- function(
    patients,
    enrollments,
    events,
    surveillance_end_from = NULL,
    surveillance_end_to = NULL)
{
  unchanged <- list(patients = patients, enrollments = enrollments, events = events)
  if((is.null(surveillance_end_from) && is.null(surveillance_end_to)) ||
     !("enrollment_key" %in% names(enrollments)) ||
     !("enrollment_key" %in% names(events)))
    return(unchanged)

  enrolled_patients <- function(enrollments, events) {
    if ("patient_key" %in% names(enrollments)) unique(enrollments$patient_key)
    else if ("patient_key" %in% names(events)) unique(events$patient_key)
    else NULL
  }
  enrolled_before <- enrolled_patients(enrollments, events)

  enrollments <- enrollments |>
    filter_enrollments_by_surveillance_end(
      events, surveillance_end_from, surveillance_end_to)
  events <- events |>
    dplyr::semi_join(enrollments, dplyr::join_by("enrollment_key"))

  enrolled_after <- enrolled_patients(enrollments, events)
  if (!is.null(enrolled_before) && "patient_key" %in% names(patients))
    patients <- patients |>
      dplyr::filter(
        .data$patient_key %in% enrolled_after |
          !(.data$patient_key %in% enrolled_before))

  list(patients = patients, enrollments = enrollments, events = events)
}

# The enrolments whose surveillance ended in the window: an enrolment is
# kept when it has a surveillance-end event dated on or after
# `surveillance_end_from` and on or before `surveillance_end_to`, whichever
# bounds are set. With either bound set, an enrolment without a
# surveillance-end event — an active one among them — has no date to fall in
# the window and is left out: a stay that has not ended has not ended in any
# window, and a consumer that wants the open stays sets no period. No bound
# leaves the enrolments as they are.
filter_enrollments_by_surveillance_end <- function(
    enrollments,
    events,
    surveillance_end_from = NULL,
    surveillance_end_to = NULL)
{
  if(is.null(surveillance_end_from) && is.null(surveillance_end_to))
    return(enrollments)

  ends <- events |>
    dplyr::filter(.data$event_type_key == "end")
  if(!is.null(surveillance_end_from))
    ends <- ends |>
      dplyr::filter(.data$occurredAt >= surveillance_end_from)
  if(!is.null(surveillance_end_to))
    ends <- ends |>
      dplyr::filter(.data$occurredAt <= surveillance_end_to)

  enrollments |>
    dplyr::semi_join(ends, dplyr::join_by("enrollment_key"))
}

# The last day of life on which an infant is eligible for the surveillance:
# the protocol admits an infant within 120 days of birth, the day of birth
# being day 1, so day 120 is the last eligible day and day 121 the first
# ineligible one. The eligibility filter below and validation rule 45 read
# the same bound.
.admission_max_dol <- 120L

filter_admissions <- function(
    admission_data,
    include_ineligible_patients = FALSE)
{
  # An `include_event = "no"` import carries a 0×0 admission tibble, which has
  # nothing to filter on. A populated tibble without `dol` is a schema breach
  # and fails below.
  if(include_ineligible_patients || ncol(admission_data) == 0L)
    return(admission_data)

  # A missing day of life is no evidence that the admission lies beyond the
  # window, so only a recorded one leaves here. The admission form stays for
  # the validation pass, which reports a missing value on an admission of
  # type 3 under rule 46; were it removed here, the enrolment would leave with
  # the orphan removal that follows the pass, and no finding would say why.
  admission_data |>
    dplyr::filter(is.na(.data$dol) | .data$dol <= .admission_max_dol)
}

# Whether `filter_patients()` reads a patient attribute under `opts`: the
# eligibility filter and the range filters compare the birth weight and the
# total gestation days, a missing total computed from the gestational-age
# text, so that the reader fetches all three, whatever `patient_columns`
# selects.
.patient_filters_run <- function(opts)
  !isTRUE(opts$include_ineligible_patients) ||
    !is.null(opts$birth_weight_from) || !is.null(opts$birth_weight_to) ||
    !is.null(opts$gestational_age_from) || !is.null(opts$gestational_age_to)

filter_patients <- function(
    patients,
    birth_weight_from = NULL,
    birth_weight_to = NULL,
    gestational_age_from = NULL,
    gestational_age_to = NULL,
    include_ineligible_patients = FALSE)
{
  # The gestational age the filters judge: the stored total, and where it is
  # missing the total the client computes from a gestational-age text in the
  # required format (`.gestation_days_from_text()`), so that a patient whose
  # only gestational age is such a text is judged the way the client judges
  # it, whether or not `reconcile` stored that total. The stored values stay
  # as they are. A patients tibble without the text, which `filter_dataset()`
  # may be handed, is judged by the stored total alone.
  gestation_days <- if ("gest_age" %in% names(patients))
    rlang::quo(dplyr::coalesce(
      .data$total_gestation_days, .gestation_days_from_text(.data$gest_age)))
  else
    rlang::quo(.data$total_gestation_days)

  if(!is.null(birth_weight_from))
    patients <- patients |>
      dplyr::filter(.data$birth_weight >= birth_weight_from)
  if(!is.null(birth_weight_to))
    patients <- patients |>
      dplyr::filter(.data$birth_weight <= birth_weight_to)
  if(!is.null(gestational_age_from))
    patients <- patients |>
      dplyr::filter((!!gestation_days) >= (gestational_age_from * 7))
  # `gestational_age_to` is a completed week, so the bound covers the whole
  # week: `to = 31` keeps 31+0 through 31+6 (days 217 to 223) and drops 32+0.
  # The arithmetic stays in double, with no `1L` or `7L`. Integer arithmetic
  # overflows from week 306783378 up, turning the bound into `NA_integer_` and
  # emptying the cohort behind an integer-overflow warning. That overflow point
  # stands below the largest bound the validator accepts (R's integer maximum,
  # 2147483647), so a double is needed: it holds every accepted bound's product
  # exactly, since that bound's `(to + 1) * 7` is at most 15032385536, well
  # under 2^53. That largest product already stands past the largest day count
  # the integer-class `total_gestation_days` can hold, so a bound that high
  # keeps the whole cohort and no rounding can drop a row.
  if(!is.null(gestational_age_to))
    patients <- patients |>
      dplyr::filter((!!gestation_days) < ((gestational_age_to + 1) * 7))
  # The protocol admits an infant with a birth weight below 1500 g or a
  # gestational age below 32 weeks (224 days); either criterion suffices. A
  # patient whose one recorded criterion fails while the other is missing is
  # left out as ineligible, as registration treats it: the program rule
  # refuses it outside the departments of the org-unit group
  # NEOIPC_ALL_PATIENTS_ELIGIBLE, and inside them it is an infant registered
  # without the value that could have made it eligible. A patient with neither
  # value is not judged here but kept for the validation pass, which reports
  # it under rule 57, or under rule 58 where it records a gestational-age text
  # in the wrong format; removed here, it would leave with no finding to say
  # why.
  if(!include_ineligible_patients)
    patients <- patients |>
      dplyr::filter(
        dplyr::coalesce((!!gestation_days) < 224L, FALSE) |
          dplyr::coalesce(.data$birth_weight < 1500L, FALSE) |
          (is.na(!!gestation_days) & is.na(.data$birth_weight)))
  return(patients)
}

filter_countries <- function(
    countries,
    included_countries)
{
  if(is.null(included_countries) || length(included_countries) < 1)
    return(countries)

  countries |>
    dplyr::filter(.data$code %in% included_countries)
}

#' Orphan-cleanup post-filter.
#'
#' Runs after `filter_dataset()` (and after `import_dhis2()`'s
#' narrowing passes) to prune every tibble in `x` so the final dataset
#' is internally consistent: no fact row whose link-FK points at a
#' removed parent, no metadata row whose hierarchy-key has no surviving
#' descendant.
#'
#' Structure:
#'
#' 1. **One-time prefilter** — neoipcr-specific enrollment invariants
#'    (an enrollment only counts if it has an admission form with data,
#'    unless the dataset was requested with the records the validation
#'    pass would remove; enrollments outside the filtered country /
#'    department lists drop). Runs once before the cascade.
#' 2. **Fixed-point cascade** — link-FK orphan cleanup (`patient_key`
#'    / `enrollment_key` / `event_key`) + hierarchy-metadata upward
#'    cascade with **per-hierarchy-key dynamic anchor selection**
#'    (union of every data-carrying tibble that carries the key, the
#'    `validationResults` contexts included, so every hierarchy key a
#'    finding names resolves in the returned dataset). Iterates until
#'    no tibble loses a row in a full pass.
#'
#' Every join site is **column-presence-guarded**: under link-privacy
#' gates (`include_patient` / `include_enrollment` / `include_event`
#' = `"no"`) the relevant key column is absent from one or more
#' tibbles, and the corresponding semi-join is skipped. Under the
#' inheritance rule hierarchy keys materialize at whichever tibble the
#' rule dictates; the dynamic anchor picks that up without per-entity
#' branching.
#'
#' `country_key` retains **NA-tolerance** because test units have no
#' country and must survive the cascade.
#'
#' A patient with no enrollment is an orphan to the cascade unless the
#' dataset was requested with `include_unenrolled_patients`: that option asks
#' for exactly the patients that arrive without one, so those stay for the
#' caller to validate (rule 1) instead of being pruned with the enrollments
#' they never had. They are recorded before the prefilter, so a patient that
#' arrives with enrollments and loses them to a filter or to the cascade is
#' pruned like any other and cannot surface as unenrolled.
#'
#' @param x A `neoipcr_ds` object.
#' @return `x` with every tibble semi-joined / filtered per the
#'   cascade.
#' @noRd
apply_postfilter <- function(x)
{
  unenrolled_patients <- if (
    isTRUE(x$metadata$dataset_options$include_unenrolled_patients) &&
    "patient_key" %in% names(x$patients) &&
    "patient_key" %in% names(x$enrollments))
    setdiff(x$patients$patient_key, x$enrollments$patient_key)
  else
    integer()

  # Step 1: one-time dataset-driven enrollment prefilter.
  x <- .postfilter_prefilter_enrollments(x)

  # Step 2: fixed-point cascade.
  repeat {
    before <- .postfilter_row_counts(x)
    x      <- .postfilter_pass(x, unenrolled_patients)
    after  <- .postfilter_row_counts(x)
    if (identical(before, after)) break
  }

  # Step 2b: prune the org-unit attribute-value leaves. They hang off
  # departments / hospitals and never anchor the cascade (a value row alone
  # must not keep an org unit alive), so they follow once the hierarchy has
  # settled.
  x <- .postfilter_attribute_values(x)
  x <- .postfilter_trials(x)

  # Step 3: drop unused levels on data-sourced factor columns. Protocol-
  # fixed factors (`levels_source = "fixed"`) keep their full level list
  # per the schema contract; data-sourced factors
  # (`levels_source = "data"`) get their levels regenerated so the level
  # list matches the surviving rows. Prevents the "this country existed
  # in the source data before filtering" leak via unused factor levels.
  x <- .postfilter_droplevels_data_factors(x)

  x
}


# ---- Step 1: one-time prefilter ------------------------------------------
#
# Three pieces, each guarded on column presence so link-privacy gates
# (`"no"`) don't crash:
#   a. Enrollments keep only the ones that have an admission form with
#      data — unless the dataset was requested with the records the
#      validation pass would remove.
#   b. Enrollments keep only NA-country or country-in-filtered-metadata.
#   c. Enrollments keep only department-in-filtered-metadata.
#
# These propagate dataset-options-driven metadata narrowings (country
# filter, department filter, admission-form invariant) down into
# enrollments. The cascade in Step 2 then carries the narrowing through
# the rest of the fact and metadata tibbles.
.postfilter_prefilter_enrollments <- function(x)
{
  if (!("enrollment_key" %in% names(x$enrollments)))
    return(x)

  # (a) admission-form invariant: a stay whose admission form the eligibility
  # filter `filter_admissions()` removed has no form here and leaves with no
  # finding; rule 26 reports an enrolment without an admission *event*, which
  # is a different thing, and no rule reports a form the eligibility filter
  # removed (as `filter_admissions()`'s own comment says). So
  # `include_invalid_patients = TRUE`, which asks for the records the
  # validation pass would remove, keeps it for a `validate()` on the returned
  # dataset instead of dropping it here.
  keep_invalid <- isTRUE(x$metadata$dataset_options$include_invalid_patients)
  if (!keep_invalid &&
      "event_key" %in% names(x$events) &&
      "enrollment_key" %in% names(x$events) &&
      "event_key" %in% names(x$admissionData)) {
    non_end_events <- x$events |>
      dplyr::filter(.data$event_type_key != "end") |>
      dplyr::select("enrollment_key", "event_key")
    with_admission <- non_end_events |>
      dplyr::semi_join(x$admissionData, dplyr::join_by("event_key"))
    x$enrollments <- x$enrollments |>
      dplyr::semi_join(with_admission, dplyr::join_by("enrollment_key"))
  }

  # (b) NA-tolerant country-filter propagation.
  if ("country_key" %in% names(x$metadata$countries) &&
      "country_key" %in% names(x$enrollments)) {
    country_keys <- x$metadata$countries$country_key
    x$enrollments <- x$enrollments |>
      dplyr::filter(
        is.na(.data$country_key) |
          .data$country_key %in% country_keys)
  }

  # (c) department-filter propagation.
  if ("department_key" %in% names(x$metadata$departments) &&
      "department_key" %in% names(x$enrollments))
    x$enrollments <- x$enrollments |>
      dplyr::semi_join(
        x$metadata$departments, dplyr::join_by("department_key"))

  x
}


# ---- Step 2: fixed-point cascade pass ------------------------------------
#
# Executes one full cascade pass:
#   a. Link-FK orphan cleanup across fact tibbles.
#   b. Hierarchy-metadata upward cascade with dynamic anchor selection.
#
# `apply_postfilter()` iterates this pass to a fixed point (no tibble
# loses rows in a full pass).
.postfilter_pass <- function(x, unenrolled_patients = integer())
{
  x <- .postfilter_link_fk_cascade(x, unenrolled_patients)
  x <- .postfilter_hierarchy_cascade(x)
  x
}


# Link-FK cascade — fact-to-fact orphan cleanup.
#
# Every join guarded on column presence on both sides so link-privacy
# gates (`include_patient` / `include_enrollment` / `include_event`
# = `"no"`) turn off the corresponding branch.
.postfilter_link_fk_cascade <- function(x, unenrolled_patients = integer())
{
  # events ← enrollments (link FK).
  if ("enrollment_key" %in% names(x$events) &&
      "enrollment_key" %in% names(x$enrollments))
    x$events <- x$events |>
      dplyr::semi_join(x$enrollments, dplyr::join_by("enrollment_key"))

  # events ← patients (secondary link FK — under include_patient != "no"
  # + include_enrollment == "no" this is the only events→patients
  # linkage).
  if ("patient_key" %in% names(x$events) &&
      "patient_key" %in% names(x$patients))
    x$events <- x$events |>
      dplyr::semi_join(x$patients, dplyr::join_by("patient_key"))

  # per-event-type data ← events.
  event_child_tbls <- c(
    "admissionData", "surveillanceEndData", "sepsisData", "necData",
    "pneumoniaData", "surgeryData", "ssiData",
    "infectiousAgentFindings", "substanceDays", "eventNotes",
    "filteredAdmissions")
  for (t in event_child_tbls) {
    if ("event_key" %in% names(x[[t]]) &&
        "event_key" %in% names(x$events))
      x[[t]] <- x[[t]] |>
        dplyr::semi_join(x$events, dplyr::join_by("event_key"))
  }

  # unknownPathogenNames ← infectiousAgentFindings: the free-text names
  # hang off the findings by `agent_finding_key`, not off the events, so
  # they follow the findings rather than the event cascade above.
  if ("agent_finding_key" %in% names(x$unknownPathogenNames) &&
      "agent_finding_key" %in% names(x$infectiousAgentFindings))
    x$unknownPathogenNames <- x$unknownPathogenNames |>
      dplyr::semi_join(
        x$infectiousAgentFindings, dplyr::join_by("agent_finding_key"))

  # enrollment_notes ← enrollments.
  if ("enrollment_key" %in% names(x$enrollment_notes) &&
      "enrollment_key" %in% names(x$enrollments))
    x$enrollment_notes <- x$enrollment_notes |>
      dplyr::semi_join(x$enrollments, dplyr::join_by("enrollment_key"))

  # ssiAttribution ← events and patients. A stored row stands on its attributed
  # procedure and its patient, or — the reverse direction — carries
  # `attributed_outside_period`: its own SSI form is an event of this dataset
  # while its attributed procedure stands in another period, so the row survives
  # to tell the period's event-based readers to leave that event out (§13.1.5).
  # Where the form stood on a stay this dataset holds — the `from_other_period`
  # flag down — the form's own event leaves it with the rest of that event's
  # children. The guard on the column, not the member: a dataset the pass did
  # not run carries the slot as 0×0, which is shape, not rows to cascade.
  if ("attributed_key" %in% names(x$ssiAttribution) &&
      "event_key" %in% names(x$events) &&
      "patient_key" %in% names(x$patients)) {
    # The schema declares `attributed_outside_period` on the slot, so a slot the
    # gate above admits carries it.
    outside <- x$ssiAttribution$attributed_outside_period
    x$ssiAttribution <- x$ssiAttribution |>
      dplyr::filter(
        .data$attributed_key %in% x$events$event_key | .env$outside,
        .data$patient_key %in% x$patients$patient_key,
        .data$from_other_period |
          .data$event_key %in% x$events$event_key)
  }

  # Upward prune: enrollments with no surviving patient.
  if ("patient_key" %in% names(x$enrollments) &&
      "patient_key" %in% names(x$patients))
    x$enrollments <- x$enrollments |>
      dplyr::semi_join(x$patients, dplyr::join_by("patient_key"))

  # Upward prune: patients with no surviving enrollment, except the ones
  # that arrived without any when the dataset was requested with them.
  if ("patient_key" %in% names(x$patients) &&
      "patient_key" %in% names(x$enrollments)) {
    enrolled <- x$enrollments$patient_key
    x$patients <- x$patients |>
      dplyr::filter(
        .data$patient_key %in% enrolled |
          .data$patient_key %in% unenrolled_patients)
  }

  x
}


# Hierarchy-metadata upward cascade with dynamic anchor selection.
#
# For each of the four hierarchy keys, compute the "surviving key"
# anchor as the union of that key's values across every data-carrying
# tibble (fact or metadata) that carries the column — excluding the
# metadata tibble being filtered, which is the target of the cascade.
#
# The union-based anchor handles every inheritance configuration:
#
#   - Full-department-chain case: `metadata$departments` carries every
#     hierarchy key via pre-join; fact tibbles don't materialize
#     upstream keys directly. Anchor for `hospital_key` /
#     `country_key` / `world_bank_class_key` comes from
#     `metadata$departments`.
#
#   - Pseudo-event case: `events` materializes the hierarchy keys
#     directly (each gated `include_event != "no"` with its level
#     option), while the per-event-type data tibbles carry only their
#     payload plus `event_key`. Anchor for those keys comes from
#     `events`.
#
#   - Full-fact-chain case: hierarchy keys materialize on every fact
#     level. Anchor is the union across every non-empty fact tibble
#     (the cascade converges after link-FK cleanup stabilizes).
#
# NA-tolerance is applied to `country_key` only (test units have no
# country).
.postfilter_hierarchy_cascade <- function(x)
{
  hierarchy_map <- list(
    department_key       = "departments",
    hospital_key         = "hospitals",
    country_key          = "countries",
    world_bank_class_key = "worldBankClasses")

  for (hk in names(hierarchy_map)) {
    md_tbl <- hierarchy_map[[hk]]
    md     <- x$metadata[[md_tbl]]
    if (is.null(md) || !(hk %in% names(md))) next

    surviving <- .surviving_hierarchy_keys(x, hk, exclude_md_tbl = md_tbl)
    # If no other tibble carries the key, there's nothing to propagate
    # from — leave metadata alone.
    if (is.null(surviving)) next

    x$metadata[[md_tbl]] <- md |>
      dplyr::filter(.data[[hk]] %in% surviving)
  }

  x
}


# Collect the union of a hierarchy key's values across every data-
# carrying tibble in `x` that carries the column, excluding the
# metadata tibble being filtered (which is the target). On the events
# side of the fact chain a level travels as the pair named for the
# entity that reads the org unit from — `event_<key>` and
# `enrollment_<key>` — while patients and enrollments carry the plain
# key; a level survives if any fact row names it under any of the
# three. A finding's context names its keys under the same spellings,
# and a finding reports the record however the rest of the dataset
# came to go — a stay outside a reporting period, a patient removed
# under an error — so its key must resolve for a reader of the
# finding. The org-unit attribute-value tables are leaves of
# departments / hospitals and are deliberately not consulted: a value
# row alone must not keep its org unit alive.
#
# Returns `NULL` when no tibble carries the key (caller should skip
# filtering in that case — there's no source of truth).
.surviving_hierarchy_keys <- function(x, hk, exclude_md_tbl)
{
  fact_tbls <- .hierarchy_fact_tables
  md_tbls <- setdiff(
    c("worldBankClasses", "countries", "hospitals", "departments"),
    exclude_md_tbl)

  fact_names <- c(hk, paste0("event_", hk), paste0("enrollment_", hk))

  vals <- list()
  for (t in fact_tbls) {
    tib <- x[[t]]
    if (is.null(tib)) next
    for (fn in intersect(fact_names, names(tib)))
      vals[[length(vals) + 1L]] <- tib[[fn]]
  }
  for (t in md_tbls) {
    tib <- x$metadata[[t]]
    if (!is.null(tib) && hk %in% names(tib))
      vals[[length(vals) + 1L]] <- tib[[hk]]
  }
  findings <- x$validationResults
  if (!is.null(findings) && "context" %in% names(findings))
    for (ctx in findings$context)
      for (fn in intersect(fact_names, names(ctx)))
        vals[[length(vals) + 1L]] <- ctx[[fn]]

  if (length(vals) == 0L) return(NULL)
  unique(unlist(vals))
}


# Prune the org-unit attribute-value tables to the surviving rows of their
# parent metadata tibble. Column-presence-guarded: under a closed gate the
# tables are 0×0, and a fixture dataset may not carry them at all.
.postfilter_attribute_values <- function(x)
{
  leaves <- list(
    list(tbl = "departmentAttributeValues",
         parent = "departments", key = "department_key"),
    list(tbl = "hospitalAttributeValues",
         parent = "hospitals",   key = "hospital_key"))

  for (leaf in leaves) {
    values <- x$metadata[[leaf$tbl]]
    parent <- x$metadata[[leaf$parent]]
    if (is.null(values) || is.null(parent) ||
        !(leaf$key %in% names(values)) || !(leaf$key %in% names(parent)))
      next
    x$metadata[[leaf$tbl]] <- values |>
      dplyr::semi_join(parent, by = leaf$key)
  }

  x
}


# Prune the trial tables to the surviving departments: the department–trial
# link as a leaf of departments, and the trials to those the link still
# names. Column-presence-guarded like the attribute values: with the link
# 0×0 (`include_department = "no"`) the trials keep the set
# `assemble_metadata()` narrowed them to.
.postfilter_trials <- function(x)
{
  links       <- x$metadata$departmentTrials
  departments <- x$metadata$departments
  if (is.null(links) || is.null(departments) ||
      !("department_key" %in% names(links)) ||
      !("department_key" %in% names(departments)))
    return(x)

  x$metadata$departmentTrials <- links |>
    dplyr::semi_join(departments, by = "department_key")

  trials <- x$metadata$trials
  if (!is.null(trials) && "trial_key" %in% names(trials))
    x$metadata$trials <- trials |>
      dplyr::semi_join(x$metadata$departmentTrials, by = "trial_key")

  x
}


# Snapshot row counts of every tibble in `x` for fixed-point detection.
.postfilter_row_counts <- function(x)
{
  fact_tbls <- c(
    "patients", "enrollments", "events",
    "admissionData", "surveillanceEndData", "sepsisData", "necData",
    "pneumoniaData", "surgeryData", "ssiData",
    "infectiousAgentFindings", "unknownPathogenNames", "substanceDays",
    "eventNotes", "filteredAdmissions", "enrollment_notes", "ssiAttribution")
  md_tbls <- c("worldBankClasses", "countries", "hospitals", "departments")

  c(
    vapply(fact_tbls, function(t) {
      tib <- x[[t]]; if (is.null(tib)) 0L else nrow(tib)
    }, integer(1)),
    vapply(md_tbls, function(t) {
      tib <- x$metadata[[t]]; if (is.null(tib)) 0L else nrow(tib)
    }, integer(1)))
}


# Drop unused levels on every data-sourced factor column in `x`.
#
# Per the schema contract, factor columns are either "fixed" (levels
# come from the protocol / DHIS2 source and are asserted by
# `assert_schema`) or "data" (levels come from DHIS2 data and may
# change run-to-run). Fixed-levels factors retain their full declared
# level list regardless of which values survive filtering. Data-sourced
# factors have `droplevels()` applied after the cascade so the level
# list matches the surviving rows — preventing the "this value existed
# in the pre-filter data" leak.
#
# Only tibbles that carry data-sourced factor columns today appear
# below (`countries`, `eventTypes`, `patients`). The helper is
# idempotent and column-presence-guarded, so a future schema that
# adds / removes data-sourced factors just needs its cols list wired
# in here.
.postfilter_droplevels_data_factors <- function(x)
{
  targets <- list(
    list(path = c("metadata", "countries"),  cols = countries_cols),
    list(path = c("metadata", "eventTypes"), cols = eventTypes_cols),
    list(path = "patients",                  cols = patients_cols))

  for (t in targets) {
    tib <- .get_path(x, t$path)
    if (is.null(tib) || nrow(tib) == 0L) next
    tib <- .droplevels_data_factors_on(tib, t$cols)
    x   <- .set_path(x, t$path, tib)
  }

  x
}


# Call `droplevels()` on every column of `tib` whose matching schema
# atom is a factor with `levels_source = "data"`.
.droplevels_data_factors_on <- function(tib, cols_list)
{
  for (col in cols_list) {
    if (!identical(col$levels_source, "data")) next
    if (!(col$name %in% names(tib)))           next
    if (!is.factor(tib[[col$name]]))           next
    tib[[col$name]] <- droplevels(tib[[col$name]])
  }
  tib
}


# Minimal path accessors so `metadata$countries` and `patients` can be
# addressed uniformly in `.postfilter_droplevels_data_factors()`.
.get_path <- function(x, path)
{
  for (p in path) x <- x[[p]]
  x
}

.set_path <- function(x, path, value)
{
  if (length(path) == 1L) {
    x[[path]] <- value
    return(x)
  }
  x[[path[[1]]]] <- .set_path(x[[path[[1]]]], path[-1L], value)
  x
}
