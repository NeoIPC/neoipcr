# The patient attributes `patient_columns` may select, by their keys.
.patient_column_choices <- c(
  "id", "birth_weight", "sex", "delivery_mode", "multiple_birth", "siblings",
  "gestational_age", "inactive", "potentialDuplicate")

# The patient columns an options object selects: the ones it names, or every
# one when it names none, which is what an empty `patient_columns` means.
.selected_patient_columns <- function(opts)
{
  if (length(opts$patient_columns) == 0L)
    return(.patient_column_choices)
  opts$patient_columns
}

# Whether an import reads the trials: to list them, or to select the
# departments by `trial_filter`.
.trials_requested <- function(opts)
  opts$include_trials != "no" || length(opts$trial_filter) > 0L

#' Configure the DHIS2 dataset
#'
#' @param surveillance_end_from The earliest surveillance-end date of the
#'  enrolments to include: an enrolment is included when its surveillance-end
#'  form is dated on or after it. With either bound set, an enrolment without
#'  a surveillance-end form — an active one among them — is left out, since a
#'  stay that has not ended has not ended in any window; and so is a patient
#'  whose enrolments are all left out, while one that arrived without any
#'  stays for rule 1. The enrolments left out are outside the period, not
#'  invalid: the validation pass counts neither them nor the infections on
#'  them, though it reads them beside the period's stays before the
#'  narrowing so that rules 19 and 49, and the attribution warnings 70 to
#'  72, judge across the boundary (see
#'  [import_dhis2()]); an overlap
#'  between a stay in the period and one that ended outside it (rule 17) is
#'  not visible to the pass either. The bounds select by the enrolments'
#'  link to their events, so a tier without it — `include_enrollment` at
#'  `"no"`, or `include_event` below `"full"`, whose events carry no link —
#'  leaves them without effect and the dataset as it is.
#' @param surveillance_end_to The latest surveillance-end date of the
#'  enrolments to include: an enrolment is included when its surveillance-end
#'  form is dated on or before it.
#' @param birth_weight_from The lowest birth weight (in grams) of patient
#'  records to include into the dataset. A bound is a whole number within R's
#'  integer range and zero or above; a negative one is refused, and so is a
#'  `birth_weight_from` above its `birth_weight_to`.
#' @param birth_weight_to The highest birth weight (in grams) of patient
#'  records to include into the dataset, in the same form as
#'  `birth_weight_from`.
#' @param gestational_age_from The lowest gestational age (in completed weeks)
#'  of patient records to include into the dataset, judged by the total
#'  gestation days as `include_ineligible_patients` describes. A bound is a
#'  whole number within R's integer range and zero or above; a negative one is
#'  refused, and so is a `gestational_age_from` above its `gestational_age_to`.
#' @param gestational_age_to The highest gestational age (in completed weeks) of
#'  patient records to include into the dataset, judged by the total
#'  gestation days as `include_ineligible_patients` describes. A bound is a
#'  whole number within R's integer range and zero or above; a negative one is
#'  refused, and so is a `gestational_age_from` above it. The bound covers the
#'  whole completed week: `31` keeps 31+0 through 31+6.
#' @param country_filter ISO 3166 country codes	of the countries the enrolling
#'  departments are located in to include into the dataset.
#' @param department_filter NeoIPC department codes of the departments to
#'  include into the dataset.
#' @param trial_filter Codes of the NeoIPC trials whose departments to
#'  include into the dataset: a department stays when it takes part in at
#'  least one of them, and with it its patients, enrollments and events.
#'  Codes are matched exactly, and a code the instance has no trial for
#'  aborts the import before its tracker requests. Whether the dataset shows
#'  the trials is `include_trials`'s choice: the filter alone leaves
#'  `metadata$trials` empty.
#' @param include_world_bank_class Include the World Bank class into the
#'  dataset. Possible values are "no", "pseudo" and "full"
#' @param include_country Include the country into the dataset. Possible values
#'  are "no", "pseudo" and "full"
#' @param include_hospital Include the hospital into the dataset. Possible
#'  values are "no", "pseudo" and "full"
#' @param include_department Include the department into the dataset. Possible
#'  values are "no", "pseudo" and "full". A validating import needs a
#'  department tier, since rules 64 and 65 compare a record's department with
#'  its stay's (see [import_dhis2()]); "no" goes with
#'  `include_invalid_patients = TRUE` alone.
#' @param include_trials Include the NeoIPC trials the imported departments
#'  take part in: `metadata$trials` lists the trials and
#'  `metadata$departmentTrials` links each department to its trials by
#'  `department_key` and `trial_key`; the link is empty unless
#'  `include_department` is not "no". A trial is an organisation unit group
#'  of the group set `NEOIPC_TRIALS`. With the departments included, only the
#'  trials with at least one department in the dataset are listed; without
#'  them the dataset holds no departments to measure that by, and the trials
#'  listed are those of the departments the import read, whether or not they
#'  contribute data. Possible values are "no", "pseudo"
#'  and "full": under "pseudo" the trials carry `trial_key` alone, under
#'  "full" also their `code` and display names. A trial with few
#'  participating departments narrows down which department a pseudonymized
#'  `department_key` stands for, so linking trials to pseudonymized
#'  departments is the caller's explicit choice, as with
#'  `include_custom_attributes`.
#' @param include_user Include the user metadata into the dataset:
#'  `metadata$users`, and the user columns the other tibbles carry — the
#'  entity-level `createdBy`, `updatedBy`, `completedBy`, and `storedBy` of
#'  enrollments and events, the `createdBy`, `updatedBy`, and `storedBy` of
#'  patients, the `storedBy` and `createdBy` of the notes, and the
#'  `_storedBy`, `_createdBy`, and `_updatedBy` companion columns of a
#'  selected attribute or data value — each held as a `user_key` into
#'  `metadata$users` rather than a name. Possible values are "no", "pseudo"
#'  and "full": under "pseudo" `metadata$users` carries `user_key` alone,
#'  plus the DHIS2 user id where `"users"` is in `include_dhis2_ids`; under
#'  "full" also `username`, `firstName`, `surname`, `email`,
#'  `lastLogin`, and `created`. A `storedBy` column holds what DHIS2
#'  returns, and its meaning depends on how the record was written: from
#'  DHIS2 2.41.9, and on the later lines from 2.42.6 and 2.43.1, a record
#'  written through the tracker API holds the authenticated user's name
#'  there, while the legacy APIs that Tracker Capture writes through still
#'  store the value the client sends, so one dataset can hold both meanings
#'  and attribution of a record rests on `createdBy` and `updatedBy`, which
#'  DHIS2 sets itself. A patient's attribute values carry `storedBy` and
#'  neither `createdBy` nor `updatedBy`: no attribute value is attributed
#'  through its `_storedBy`, and the patient's own `createdBy` and
#'  `updatedBy` say who created and last updated the patient.
#' @param include_patient Include the patient tibble into the dataset and
#'  expose the `patient_key` link column on downstream tibbles. Possible values
#'  are "no", "pseudo" and "full". Under "no" the patient tibble is an empty
#'  (0-col, 0-row) tibble and `patient_key` is absent from every downstream
#'  tibble. Under "pseudo" the patient tibble carries `patient_key` and the
#'  `patient_columns`-selected attributes, but never `id` or any companion
#'  column. Under "full" it carries those attributes with their companion
#'  columns and the patient's own `id` when selected. `patient_key` is present
#'  on downstream tibbles under both "pseudo" and "full".
#' @param patient_columns Character vector selecting which patient-specific
#'  columns beyond `patient_key` are included under `include_patient = "pseudo"`
#'  and "full". Choices: "id", "birth_weight", "sex", "delivery_mode",
#'  "multiple_birth", "siblings", "gestational_age", "inactive",
#'  "potentialDuplicate". Under "full", empty (the default) means all of them;
#'  under "pseudo" it means none beyond `patient_key`. "id" — the patient's
#'  DHIS2 id — is refused at the "pseudo" patient tier; under "no" the patient
#'  columns are ignored entirely. The validation pass reads
#'  `multiple_birth` and
#'  `siblings` (rule 56), `birth_weight` (rules 57 and 73), and `gestational_age`
#'  (rules 57, 58, and 73) whatever the selection and drops them again unless
#'  selected; a later [validate()] on a dataset without them skips the rule
#'  that reads them. Rules 56 and 58 record the value they compared in their
#'  finding's context, `siblings` and the gestational-age text `gest_age`,
#'  and `validationResults` keeps that value only where the returned
#'  patients carry the attribute: under `include_patient = "pseudo"`, or
#'  with the attribute left out of the selection, the field is `NA`. So the
#'  dataset holds only the patient attributes that were asked for. Ignored
#'  when `include_patient` is "no".
#' @param include_enrollment Include the enrollment tibble into the dataset
#'  and expose the `enrollment_key` link column on downstream tibbles. Same
#'  three-mode semantics as `include_patient`.
#' @param include_event Include the event tibble into the dataset and expose
#'  the `event_key` link column on every downstream per-event table
#'  (event details, per-event-type data, findings, substance days, event
#'  notes, unknown pathogen names). Same three-mode semantics as
#'  `include_patient`. Under "pseudo" an event keeps what the calculations
#'  read: its date, type, and infection rank, its links to the enrolment and
#'  the patient, and the organisation-unit hierarchy keys (both the recording
#'  unit's and its stay's). The infectious-agent findings keep the infectious
#'  agent (`pathogen_key`) and whether a finding is a secondary BSI's; the
#'  output protects those through the minimum-cell and withholding rules.
#'  "pseudo" never carries the DHIS2 event id, user fields, timestamps,
#'  `followup`, `deleted`, or the free-text infectious-agent names, which stay
#'  gated on "full". `isTest` is the one exception: where `include_test_data`
#'  opts in, the pseudo event tier carries it, since the import needs that flag
#'  to mark a test unit. [calculate_department_data()] and
#'  [calculate_reference_data()], whose infectious-agent figures read the
#'  findings, run on "pseudo".
#' @param include_dhis2_ids Include the DHIS2 ids into the dataset.
#' @param include_custom_attributes Include the values of the DHIS2 custom
#'  attributes set on organisation units into the dataset, as
#'  `metadata$departmentAttributeValues` and `metadata$hospitalAttributeValues`,
#'  with the attribute definitions in `metadata$orgUnitAttributes`. Possible
#'  values are "departments" and "hospitals"; an entity whose `include_*`
#'  option is "no" contributes nothing. Each value arrives typed by its
#'  attribute's DHIS2 value type. Custom attributes can hold personal data (a
#'  site's contact person), so requesting them under "pseudo" re-identifies the
#'  entity — the caller's explicit choice, as with `include_dhis2_ids`. The
#'  `IsTestunit` attribute is evaluated for test-unit detection regardless of
#'  this option and never appears in the values tables.
#' @param include_timestamps Include the createdAt and modifiedAt timestamps
#'  into the dataset.
#' @param include_ineligible_patients Include data from patients that don't meet
#'  the NeoIPC core case eligibility criteria into the dataset. The validation
#'  pass then leaves out the eligibility rule (45, an admission after day of
#'  life 120), which would otherwise remove the late admissions this option
#'  keeps. Without it, the import leaves out an admission form whose day of
#'  life is above 120, and a patient with a birth weight of 1500 g or more and
#'  a gestational age of 32 weeks or more, or with one of the two recorded at
#'  or beyond its bound and the other missing, as registration treats that
#'  patient. A missing value is not taken for ineligibility otherwise: an
#'  admission form without a day of life and a patient with neither birth
#'  weight nor gestational age stay for the validation pass, which reports the
#'  first under rule 46 when the admission type is 3 and the second under
#'  rule 57, or under rule 58 where it records a gestational-age text in the
#'  wrong format (see [validate()]), rather than leaving the dataset
#'  unreported. The filter judges the values as `reconcile` leaves them, and
#'  where the total gestation days are missing it judges the total the
#'  registration form computes from a gestational-age text in the required
#'  format, so that a patient whose only gestational age is such a text is
#'  judged by it under `reconcile = FALSE` as well, its stored values staying
#'  as they are; under the default, reconciliation 3 stores that total
#'  first. The range filters on the gestational age judge the same total.
#' @param include_unenrolled_patients Include the NeoIPC patient records that
#'  are not enrolled in the surveillance program as well: they are requested
#'  by tracked-entity type rather than by program, and the removal of orphan
#'  records that follows an import leaves in place the patients that arrive
#'  without an enrollment (one that arrives with enrollments and loses them
#'  to a filter is pruned like any other). They reach the returned dataset
#'  only where the validation pass leaves them: rule 1 flags a patient with
#'  no enrollment, so under `include_invalid_patients = FALSE` the pass
#'  removes it first, and it stays with `include_invalid_patients = TRUE`
#'  or an exception naming it under rule 1 — the pairing the Validation
#'  Report uses. Without this option an import with enrollments removes
#'  every patient with no enrollment, the validation pass having flagged it
#'  first where it runs.
#' @param include_test_data Include data from test departments into the dataset.
#' @param include_invalid_patients Include data from patient records that
#'  could have validation errors: `FALSE` (the default) makes the validation
#'  pass remove each patient an error flags a record of — an error of rules
#'  19, 29, 30, 33, 34, 37, 38, and 49 instead removes the infection it
#'  names and keeps the patient — unless an exception names the record, and
#'  keep those only a warning flags (see
#'  [validation_rule_severities()]), `TRUE`
#'  skips the validation pass altogether, though not the reconciliation
#'  `reconcile` asks for, and a data frame of exception
#'  records — as [read_validation_exceptions()] returns it — keeps the named
#'  records despite the rule that flags them. `TRUE` also keeps the
#'  enrolments without an admission form, which the removal of orphan
#'  records after the import otherwise drops, so a [validate()] on the
#'  returned dataset can report them under rule 26. With active enrolments
#'  requested (`include_incomplete`), the pass also reports a patient whose
#'  enrolment rules 43 and 44 question for having stayed open more than 120
#'  days, and keeps it, both rules being warnings; and it refuses such an
#'  import that leaves out the events that are not completed, since on that
#'  dataset rule 43 cannot tell a missing end form from one that is open. An
#'  exception record carries `RULE_ID` (numeric), `NEOIPC_PATIENT_ID`
#'  (character), `ENROLMENT_DATE` and `EVENT_DATE` (`Date`), `EVENT_TYPE`
#'  (one of `adm`, `pro`, `bsi`, `nec`, `ssi`, `hap`, `end`, in any case),
#'  and `DEPARTMENT_CODE` when more than one department is imported; a
#'  record a rule flags at the enrollment level carries `NA` for both
#'  `EVENT_TYPE` and `EVENT_DATE`, or, where the rule shows its finding on
#'  a form, that form's type and date. The records are matched by patient id
#'  within their department, so a list needs `include_patient` other than
#'  `"no"` and `include_department` other than `"no"`. The import reads the id
#'  to resolve the list at either patient tier, dropping it again at `"pseudo"`
#'  before the dataset returns; the full tier keeps `patient_id` whatever
#'  `patient_columns` says. The import resolves the list under either
#'  department tier, since it holds the department codes while it runs. A
#'  returned dataset carries that id only at the full patient tier and the
#'  department codes only at the full department tier, so resolving the same
#'  list on it with [resolve_validation_exceptions()] needs
#'  `include_patient = "full"`, and `include_department = "full"` when more
#'  than one department was imported. Resolving the list during an import,
#'  however, is a patient-tier choice alone: the patient id is read at either
#'  patient tier, and the patient tier is the only one the list matches on.
#'  The import does run the validation pass against the full enrollments and
#'  events whatever the patient tier, so an exception list resolved during an
#'  import needs `include_enrollment` and `include_event` at `"full"` as well;
#'  an import that keeps every patient unvalidated
#'  (`include_invalid_patients = TRUE`) runs no pass and resolves no list, so
#'  it needs neither. An exception keeps a record
#'  from the validation pass, not from the shape of the dataset: a patient
#'  without any enrolment (rule 1) stays in the returned dataset only when
#'  `include_unenrolled_patients` asks for such patients; otherwise the
#'  removal of every patient with no enrollment that follows an import with
#'  enrollments takes it, and its exception only stops the pass from
#'  reporting it. Validation is patient-anchored: with
#'  `include_patient = "no"` there is nothing to validate, the pass is
#'  skipped and a list is not read. When it does run — patients present and
#'  this option not `TRUE` — it needs `include_enrollment` and
#'  `include_event` set to `"full"` and `include_department` set to
#'  `"pseudo"` or `"full"`, and an import asking for less, or handing over
#'  a malformed exception list, aborts before its first request; `TRUE`
#'  imposes no such requirement.
#' @param include_incomplete Include incomplete records into the dataset.
#'  Possible values are "enrollments" and "events": `"enrollments"` are the
#'  enrolments not completed and still under surveillance, `ACTIVE`; `"events"`
#'  the forms not yet completed; both return with their `status`. A cancelled
#'  stay is not an incomplete one — it stands on its own under
#'  `include_cancelled_enrollments`. Where the import's validation pass runs
#'  it reads both kinds whatever this option names, because rules 19 and 49,
#'  and the attribution warnings 70 to 72, judge every stay of the patient's
#'  that the import's org units hold and no cancellation ended; a form not yet
#'  completed there neither counts nor is a base, and the pass judges no
#'  cancelled stay and builds on none. The option then decides whether the
#'  returned dataset holds them — `"enrollments"` without `"events"` excepted,
#'  which the pass refuses, as the `include_invalid_patients` entry says,
#'  since on that dataset rule 43 cannot tell a missing end form from one that
#'  is open. An import with `include_invalid_patients = TRUE` reads them only
#'  where named, since it runs no pass.
#' @param include_cancelled_enrollments Include the enrolments the team
#'  cancelled, `CANCELLED`, and their events, into the dataset. A cancelled
#'  stay is close to a deleted one, so the import leaves it out by default.
#'  Where the import's validation pass runs it judges no cancelled stay
#'  whatever this option names, and the calculations keep a cancelled stay out
#'  of their denominators, so this option serves the reports that read the stay
#'  itself — the Validation Report and the Patient Data Report set it.
#' @param include_notes Include notes into the dataset. Possible values are
#'  "enrollments" and "events"
#' @param include_deleted Include deleted records into the dataset.
#' @param reconcile Repair, before the import's filters and its validation
#'  pass, the stored values the NeoIPC coordinating centre reconciles: values
#'  Tracker Capture derives itself and the partner never chooses, and values
#'  it keeps in a section it hides. The client assigns a day of life
#'  whenever it processes a form that can still be edited, and saves it, so a
#'  different stored value survives only on a completed form or a form of a
#'  completed enrolment, which it shows read-only as stored until the form is
#'  reopened, or where the value was stored around the client; it computes
#'  the total gestation days into a field the partner cannot edit; and a
#'  section it hides stays hidden with what it holds. `TRUE` (the default)
#'  repairs six of them, each numbered as [reconciliation_ids()] lists it:
#'  1. an admission form of an infant admitted from the delivery room or on
#'     the day of birth (admission types 1 and 2) gets day of life 1, which
#'     the client assigns, unless the import read an earlier enrolment of the
#'     patient, whether or not a reporting period keeps it: the admission's
#'     type is then what is wrong, which validation rule 47 reports where the
#'     dataset holds both enrolments. An admission form without a type, to
#'     which the client assigns day 1 as well, is left as stored: under the
#'     default options one stored above day 120 is then dropped by the
#'     admission filter (see `include_ineligible_patients`) with no finding,
#'     since no validation rule checks a missing admission type;
#'  2. on an enrolment reconciliation 1 repaired, the day of life of an
#'     infection or procedure form that the client derived from the stored
#'     admission value, or that is missing, is derived again from day 1;
#'  3. a total of gestation days that differs from the gestational-age text,
#'     or is missing beside it, where that text is in the format the
#'     registration form requires, is computed from the text;
#'  4. a total of gestation days outside 140 to 349 without a text in that
#'     format is removed. A total within that range is left as stored beside
#'     a text in another format, which validation rule 58 reports, and beside
#'     no text at all or an empty one, which no rule reports, since rule 57
#'     counts the total alone as a recorded gestational age;
#'  5. the secondary-BSI infectious agents of a surgical site infection form
#'     whose secondary-BSI item is not Yes are removed;
#'  6. the infectious agents of a sepsis form recorded as culture-negative are
#'     removed, unless the form names an infectious agent and would not then
#'     meet the clinical-sepsis definition: such a form is reported, not
#'     repaired. The configuration also hides the culture-negative item once
#'     the first agent slot names an infectious agent
#'     (`NEOIPC_BSI_NO_POS_CULTURE_HIDE_IF_AGENT_RECORDED`), so the client,
#'     once it processes the reopened form, blanks the flag when slot 1 holds
#'     an agent; the reconciliation follows the completed form instead, which
#'     is what the team sees, and keeps the flag and the antibiotic therapy.
#'
#'  A repaired value's audit fields (`_storedBy`, `_createdBy`, `_updatedBy`,
#'  `_createdAt`, `_updatedAt`) become missing, since they describe the stored
#'  value. `reconciliationSummary` counts the records of the returned dataset
#'  each reconciliation repaired or reported (see [import_dhis2()]). The
#'  eligibility and range filters and the validation pass judge the
#'  reconciled values, so a reconciliation can change which patients and
#'  admissions the dataset keeps. `FALSE` keeps every value as stored, which a
#'  copy of the stored record under Article 15 of the GDPR requires, and which
#'  [reconciliation_details()] needs.
#' @param translate Translate DHIS2 metadata
#' @param locale The locale to translate DHIS2 metadata to
#'
#' @export
dhis2_dataset_options <- function(
    surveillance_end_from = NULL,
    surveillance_end_to = NULL,
    birth_weight_from = NULL,
    birth_weight_to = NULL,
    gestational_age_from = NULL,
    gestational_age_to = NULL,
    country_filter = NULL,
    department_filter = NULL,
    trial_filter = NULL,
    include_world_bank_class = c("no","pseudo","full"),
    include_country = c("no","pseudo","full"),
    include_hospital = c("no","pseudo","full"),
    include_department = c("no","pseudo","full"),
    include_trials = c("no","pseudo","full"),
    include_user = c("no","pseudo","full"),
    include_patient = c("no","pseudo","full"),
    patient_columns = character(),
    include_enrollment = c("no","pseudo","full"),
    include_event = c("no","pseudo","full"),
    include_dhis2_ids = character(),
    include_custom_attributes = character(),
    include_timestamps = FALSE,
    include_test_data = FALSE,
    include_ineligible_patients = FALSE,
    include_unenrolled_patients = FALSE,
    include_invalid_patients = FALSE,
    include_incomplete = character(),
    include_cancelled_enrollments = FALSE,
    include_notes = character(),
    include_deleted = FALSE,
    reconcile = TRUE,
    translate = TRUE,
    locale = NULL)
{
  # A string bound is read as a number, never truncated: `as.integer()` would
  # turn "1000.7" into 1000 and "-0.5" into 0, and the edition route refuses
  # those strings, so both do. A string naming a whole number within what
  # `as.integer()` reads (exponent or hex notation included) becomes its
  # integer; R's integers end at -2147483647, since -2^31 is only
  # `NA_integer_`. A missing string is refused as missing, named as the numeric
  # check names its NA kinds; any other string is refused where it is read, the
  # option and the given string named.
  whole_bound <- function(value, name, call = rlang::caller_env()) {
    if (!is.character(value) || length(value) != 1L)
      return(value)
    if (is.na(value))
      rlang::abort(
        gettextf("`%s` must be a whole number or `NULL`, not a character `NA`.",
                 name),
        class = "neoipcr_invalid_range_options",
        call = call)
    parsed <- suppressWarnings(as.numeric(value))
    if (is.na(parsed) || !is.finite(parsed) || parsed != floor(parsed) ||
        parsed > .Machine$integer.max || parsed < -.Machine$integer.max)
      rlang::abort(
        gettextf("`%s` must be a whole number or `NULL`, not the string \"%s\".",
                 name, value),
        class = "neoipcr_invalid_range_options",
        call = call)
    as.integer(parsed)
  }
  birth_weight_from <- whole_bound(birth_weight_from, "birth_weight_from")
  birth_weight_to <- whole_bound(birth_weight_to, "birth_weight_to")
  gestational_age_from <- whole_bound(gestational_age_from, "gestational_age_from")
  gestational_age_to <- whole_bound(gestational_age_to, "gestational_age_to")

  # The upper limit is a double: the check reads `max` as a double.
  max_bound <- as.double(.Machine$integer.max)
  check_number_whole(birth_weight_from, min = 0, max = max_bound,
                     allow_null = TRUE,
                     class = "neoipcr_invalid_range_options")
  check_number_whole(birth_weight_to, min = 0, max = max_bound,
                     allow_null = TRUE,
                     class = "neoipcr_invalid_range_options")
  check_number_whole(gestational_age_from, min = 0, max = max_bound,
                     allow_null = TRUE,
                     class = "neoipcr_invalid_range_options")
  check_number_whole(gestational_age_to, min = 0, max = max_bound,
                     allow_null = TRUE,
                     class = "neoipcr_invalid_range_options")
  # A `from` above its `to` bounds no patient yet reads like a real range, so it
  # is refused; equal bounds stand, one gram or one completed week wide.
  if (!is.null(birth_weight_from) && !is.null(birth_weight_to) &&
      birth_weight_from > birth_weight_to)
    rlang::abort(gettext("`birth_weight_from` must not be above `birth_weight_to`."),
                 class = "neoipcr_invalid_range_options")
  if (!is.null(gestational_age_from) && !is.null(gestational_age_to) &&
      gestational_age_from > gestational_age_to)
    rlang::abort(gettext("`gestational_age_from` must not be above `gestational_age_to`."),
                 class = "neoipcr_invalid_range_options")
  check_character(country_filter, allow_null = TRUE)
  check_character(department_filter, allow_null = TRUE)
  # A missing code would match a trial group that carries no code.
  check_character(trial_filter, allow_na = FALSE, allow_null = TRUE)
  check_character(patient_columns)
  check_character(include_custom_attributes)
  check_bool(include_timestamps)
  check_bool(include_test_data)
  check_bool(include_ineligible_patients)
  check_bool(include_unenrolled_patients)
  #check_bool(include_invalid_patients) # ToDo: validate
  check_bool(include_cancelled_enrollments)
  check_bool(include_deleted)
  check_bool(reconcile)
  check_bool(translate)

  # `id` selects the patient's DHIS2 tracked-entity id, a direct
  # identifier the pseudonymized tier never carries. Naming it at "pseudo"
  # asks for a column that tier will not provide, so the option is refused
  # with its reason rather than the selection being ignored. The "no" tier
  # ignores `patient_columns` entirely (the entity gate closes the patient
  # table), so only "pseudo" is checked here; "full" carries "id" by
  # selection. An empty `patient_columns` is no such request, so the raw
  # selection is tested, not the all-when-empty expansion
  # `.selected_patient_columns()` does.
  include_patient <- rlang::arg_match(include_patient)
  patient_columns <- rlang::arg_match(
    patient_columns, .patient_column_choices, multiple = TRUE)
  if (include_patient == "pseudo" && "id" %in% patient_columns)
    rlang::abort(c(
      gettext("`patient_columns` cannot select \"id\" at the pseudonymized patient tier."),
      x = gettextf("`include_patient` is \"pseudo\"; \"id\" names the patient's DHIS2 id, which only the \"full\" tier carries."),
      i = gettextf("Set %s, or drop \"id\" from %s.",
                   "`include_patient = \"full\"`", "`patient_columns`")),
      class = "neoipcr_patient_id_needs_full_tier")

  if(!is.null(surveillance_end_from))
    surveillance_end_from <- as.Date(surveillance_end_from)

  if(!is.null(surveillance_end_to))
    surveillance_end_to <- as.Date(surveillance_end_to)

  structure(list(
    surveillance_end_from = surveillance_end_from,
    surveillance_end_to = surveillance_end_to,
    birth_weight_from = birth_weight_from,
    birth_weight_to = birth_weight_to,
    gestational_age_from = gestational_age_from,
    gestational_age_to = gestational_age_to,
    country_filter = country_filter,
    department_filter = department_filter,
    trial_filter = trial_filter,
    include_world_bank_class = rlang::arg_match(include_world_bank_class),
    include_country = rlang::arg_match(include_country),
    include_hospital = rlang::arg_match(include_hospital),
    include_department = rlang::arg_match(include_department),
    include_trials = rlang::arg_match(include_trials),
    include_user = rlang::arg_match(include_user),
    include_patient = include_patient,
    patient_columns = patient_columns,
    include_enrollment = rlang::arg_match(include_enrollment),
    include_event = rlang::arg_match(include_event),
    include_dhis2_ids = rlang::arg_match(
      include_dhis2_ids,
      c("countries","hospitals","departments","patients","enrollments",
        "events","notes","event_types","users"),
      multiple = TRUE),
    include_custom_attributes = rlang::arg_match(
      include_custom_attributes,
      c("departments", "hospitals"),
      multiple = TRUE),
    include_timestamps = include_timestamps,
    include_test_data = include_test_data,
    include_ineligible_patients = include_ineligible_patients,
    include_unenrolled_patients = include_unenrolled_patients,
    include_invalid_patients = include_invalid_patients,
    include_incomplete = rlang::arg_match(
      include_incomplete,
      c("enrollments","events"),
      multiple = TRUE),
    include_cancelled_enrollments = include_cancelled_enrollments,
    include_notes = rlang::arg_match(
      include_notes,
      c("enrollments","events"),
      multiple = TRUE),
    include_deleted = include_deleted,
    reconcile = reconcile,
    translate = translate,
    locale = locale
    # Inherit "list" so jsonlite (and other serialisers) handle it as its
    # underlying list — it is a structure(list(...)) — without needing a bespoke
    # asJSON method; every type check uses inherits(), so the extra class is
    # transparent to them.
  ), class = c("neoipcr_dhis2_dsopt", "list"))
}

# The copy of a dataset's options that a calculated dataset carries out of
# the package. An exception list is a data frame of patient ids and enrolment
# dates, and a department or trial filter names the departments behind
# reference values (every user can read a trial's member departments), so
# each is replaced by a marker saying it was applied: the calculated dataset
# records that a list was used without carrying it, and reference data records
# that it was filtered without saying to what. A department dataset keeps its
# filters, which name its own department. The import applies a filter only
# when it names something, so an empty one leaves as `NULL` rather than as the
# marker; the element stays in place, which `$<-` with `NULL` would not do.
serializable_dataset_options <- function(opts, keep_department_filter)
{
  if (is.data.frame(opts$include_invalid_patients))
    opts$include_invalid_patients <- "exception_list_applied"
  if (!keep_department_filter) {
    for (filter in c("department_filter", "trial_filter"))
      if (!is.null(opts[[filter]]))
        opts[filter] <- list(if (length(opts[[filter]]) > 0L) "applied")
  }
  opts
}
