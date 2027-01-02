# The registry of validation rules, in id order. Each entry names the rule,
# the level its finding is recorded on — the key a finding is identified by
# and an exception record is matched on — the event types a finding may
# name (the types an event-level rule concerns; for an enrolment-level rule
# the form its finding is shown on, which a record may name or leave
# empty), the fields the rule records in a finding's `context`, the
# function that implements it, `dated` on a rule that measures a record's
# age against the date the data was read, which `validate()` then passes as
# a third argument, and `severity = "warning"` on a rule whose finding the
# import's pass reports without removing the patient
# (`validation_rule_severities()`); every other rule is an error. A finding
# is data — keys and the values a rule compared — never a sentence: the
# prose belongs to whichever document renders the finding, where it can be
# localized, and the declared fields are the contract its sentences are
# written against; `validate()` refuses a finding whose fields differ from
# the declaration.
#
# `columns` stands on a rule with a context field whose name does not tell which
# column it holds: a character vector of the columns, each as `table$column`
# with the table's slot, named by their fields. The import's pass judges on the
# full tier whatever tier it returns, and withholds from a pseudonymized dataset
# each value whose column that dataset leaves out
# (`.mask_unreturned_tier_context()`). It takes a field without a declaration
# for every column of its name, whichever table has it, and withholds the value
# where one of them is left out. So a field needs a declaration in two cases:
# 1. it holds a column under another name, which nothing else would withhold;
# 2. it holds a returned column whose name another table withholds, which would
#    be withheld with it.
.frame_fields <- function(type)
  c("enrolledAt", "admOccurredAt", "endOccurredAt", paste0(type, "OccurredAt"))

.completion_fields <- function(type)
  c("enrollment_status", "end_status", paste0(type, "_status"))

# The event types that record an infection.
.infection_event_types <- c("bsi", "nec", "hap", "ssi")

# The rules that find a record the import's own eligibility filter removes
# under its default, which is why they exist: with ineligible patients
# requested (`include_ineligible_patients`) the import's pass leaves them
# out, since they would remove exactly the records that option keeps, and
# they act where `validate()` runs on such a dataset, as the Validation
# Report does.
.eligibility_rules <- 45L

# The rules the import's pass judges over the patient's every stay before
# the reporting period narrows the dataset: rule 19 reads the patient's
# surgeries, rule 49 the patient's earlier infections, and warnings 70 to
# 72 the attribution rule 19 rests on — all of them reach beyond the stays
# of one period. Each finding names its infection by event key: a warning
# the SSI it flags, rules 19 and 49 the infection they remove, which need
# not stand in one period's dataset; the import's pass keeps those findings
# whose event the returned dataset held before its removals, while the
# warnings' context rows can name procedures of the stays it does not hold.
.wide_pass_rules <- c(19L, 49L, 70L, 71L, 72L)

# The error rules registered for SSI forms that the import judges over the wide
# read too, so a carried SSI — one the wide read attributed to a procedure of the
# period from a stay the period dropped — is gated by every error rule that judges
# an in-period SSI's own findings, not by rule 61 alone. Rules 19 and 49 are read
# from the main wide pass's verdicts and applied separately, and rule 11 (form
# completion) is left out here because the wide read holds completed events only,
# so it can never fire. A finding on the wide read
# flags the attribution row and the SSI counts nowhere, as an in-period SSI the
# narrow pass removes counts nowhere. Rule 20 is the unknown infectious-agent
# name, rules 41 and 42 the day of life and the length of stay recorded on the SSI
# form against the values its dates give, rule 55 the secondary-BSI item against
# its secondary-BSI infectious agents, and rule 61 the SSI case definition.
.ssi_attribution_error_rules <- c(20L, 41L, 42L, 55L, 61L)

# The error rules whose finding removes the infection it names, together
# with that infection's forms, infectious agents, and secondary BSI in the
# post-filter, and keeps the patient record: removing the whole
# record for one early or repeat infection would select infants on the
# outcome. Every other error removes its patient.
.infection_removal_rules <- c(19L, 29L, 30L, 33L, 34L, 37L, 38L, 49L)

# The `patient_columns` keys of the patient attributes the pass reads whatever
# `patient_columns` selects — rule 56 the multiple-birth flag and the number of
# infants, rules 57 and 73 the birth weight and the gestational age in both its
# forms, the total gestation days and the text (rule 73 reads the gestational
# age to tell a patient it queries from rule 57's), rule 58 the text: the import
# reads them for the pass and drops them again unless selected. Rules 56 and 58
# record the value they compared in their finding's context, so the import masks
# it there too (`.mask_unreturned_patient_context()`), and the dataset holds only
# the patient attributes the caller asked for.
.pass_patient_columns <- c(
  "multiple_birth", "siblings", "birth_weight", "gestational_age")

# `findings` with every context value set to missing whose field is a
# patient attribute the patients tibble `patients` does not carry: the
# values the patient-level rules compared on the patient record, which the
# import read for its pass whatever `patient_columns` selects and which the
# returned dataset holds only where the caller asked for them. The fields
# are the context fields of the registry's patient-level rules that the
# patient schema declares: rule 56's `siblings`, rule 58's `gest_age`, and
# rule 65's `department_key`. A
# context keeps its fields and their types, so it still holds what the
# registry declares; only the value goes.
.mask_unreturned_patient_context <- function(findings, patients)
{
  declared <- purrr::map_chr(patients_cols, "name")
  patient_rules <- purrr::keep(validation_rules, \(rule) rule$level == "patient")
  masked <- patient_rules |>
    purrr::map(\(rule) setdiff(intersect(rule$context, declared), names(patients))) |>
    rlang::set_names(
      vapply(patient_rules, \(rule) as.character(rule$id), character(1))) |>
    purrr::compact()

  findings$context <- purrr::map2(
    findings$rule_id, findings$context, \(id, context) {
      fields <- masked[[as.character(id)]]
      if (is.null(fields))
        return(context)
      dplyr::mutate(context, dplyr::across(
        tidyselect::all_of(fields), \(value) replace(value, seq_along(value), NA)))
    })
  findings
}

# The tables the import's validation pass reads at the full tier whatever tier
# the caller asks for, by their slot, with the schema of each. The other form
# tables hold the same items at every tier that has them.
.pass_wide_tables <- function()
  list(
    enrollments             = enrollments_cols,
    events                  = events_cols,
    infectiousAgentFindings = findings_cols,
    unknownPathogenNames    = unknownPathogenNames_cols,
    substanceDays           = substanceDays_cols)

# `opts` with the enrolments and events at the full tier: what the validation
# pass reads and judges on. Every other option stays the caller's.
.full_pass_options <- function(opts)
{
  opts$include_enrollment <- "full"
  opts$include_event <- "full"
  opts
}

# The columns the validation pass reads that a dataset imported under `opts`
# does not return, each as `table$column`, since the tables carry columns of the
# same name (their audit columns above all) that the tiers withhold each on its
# own. None for an import at the full tiers, where the pass reads nothing beyond
# what the dataset holds.
.withheld_tier_columns <- function(opts)
{
  columns <- function(opts)
    unlist(purrr::imap(.pass_wide_tables(), \(cols, table)
      sprintf("%s$%s", table, schema_codes(cols, opts))), use.names = FALSE)
  setdiff(columns(.full_pass_options(opts)), columns(opts))
}

# The fields of each rule's context that hold a column of
# `.withheld_tier_columns()`: the column the rule's registry entry declares for
# the field in `columns`, or, without a declaration, a column of the field's own
# name in any of the tables. A list by rule id of the rules that have such a
# field.
.withheld_context_fields <- function(opts)
{
  withheld <- .withheld_tier_columns(opts)
  tables <- names(.pass_wide_tables())
  validation_rules |>
    purrr::map(\(rule) purrr::keep(rule$context, \(field) {
      held <- if (field %in% names(rule$columns)) rule$columns[[field]]
        else sprintf("%s$%s", tables, field)
      any(held %in% withheld)
    })) |>
    rlang::set_names(as.character(validation_rule_ids())) |>
    purrr::keep(\(fields) length(fields) > 0L)
}

# `findings` with every context value set to missing that comes from a column
# the pass read and a dataset imported under `opts` does not return. A context
# keeps its fields and their types, so it still holds what the registry
# declares; only the value goes.
.mask_unreturned_tier_context <- function(findings, opts)
{
  masked <- .withheld_context_fields(opts)
  findings$context <- purrr::map2(
    findings$rule_id, findings$context, \(id, context) {
      fields <- masked[[as.character(id)]]
      if (is.null(fields))
        return(context)
      dplyr::mutate(context, dplyr::across(
        tidyselect::all_of(fields), \(value) replace(value, seq_along(value), NA)))
    })
  findings
}

validation_rules <- list(
  list(id = 1L,  level = "patient",    context = character(),
       fun = validation_rule_1),
  list(id = 2L,  level = "enrollment", event_types = "end",
       context = character(), fun = validation_rule_2),
  list(id = 3L,  level = "enrollment", event_types = "adm",
       context = c("enrolledAt", "occurredAt"),
       columns = c(occurredAt = "events$occurredAt"), fun = validation_rule_3),
  list(id = 4L,  level = "enrollment", event_types = "end",
       context = c("admOccurredAt", "endOccurredAt"), fun = validation_rule_4),
  list(id = 5L,  level = "enrollment", event_types = "adm", context = "status",
       fun = validation_rule_5),
  list(id = 6L,  level = "enrollment", event_types = "end", context = "status",
       fun = validation_rule_6),
  list(id = 7L,  level = "event", event_types = "bsi",
       context = .completion_fields("bsi"), fun = validation_rule_7),
  list(id = 8L,  level = "event", event_types = "nec",
       context = .completion_fields("nec"), fun = validation_rule_8),
  list(id = 9L,  level = "event", event_types = "hap",
       context = .completion_fields("hap"), fun = validation_rule_9),
  list(id = 10L, level = "event", event_types = "pro",
       context = .completion_fields("pro"), fun = validation_rule_10),
  list(id = 11L, level = "event", event_types = "ssi",
       context = .completion_fields("ssi"), fun = validation_rule_11),
  list(id = 12L, level = "event", event_types = "bsi",
       context = .frame_fields("bsi"), fun = validation_rule_12),
  list(id = 13L, level = "event", event_types = "nec",
       context = .frame_fields("nec"), fun = validation_rule_13),
  list(id = 14L, level = "event", event_types = "hap",
       context = .frame_fields("hap"), fun = validation_rule_14),
  list(id = 15L, level = "event", event_types = "pro",
       context = .frame_fields("pro"), fun = validation_rule_15),
  list(id = 17L, level = "enrollment",
       context = c("enrolledAt_this", "endOccurredAt_this",
                   "enrolledAt_other", "endOccurredAt_other"),
       fun = validation_rule_17),
  list(id = 18L, level = "enrollment", event_types = "end",
       context = c("patient_days", "patient_days_calculated"),
       fun = validation_rule_18),
  list(id = 19L, level = "event", event_types = "ssi",
       context = "infection_type", fun = validation_rule_19),
  list(id = 20L, level = "event", event_types = c("bsi", "nec", "hap", "ssi"),
       context = c("index", "secondary_bsi", "name"), fun = validation_rule_20),
  list(id = 21L, level = "enrollment", event_types = "end",
       context = c("ab_substance_days", "ab_days"), fun = validation_rule_21),
  list(id = 22L, level = "event", event_types = "pro",
       context = c("procedure_description", "procedure_code"),
       fun = validation_rule_22),
  list(id = 23L, level = "event", event_types = "pro",
       context = c("procedure_description", "procedure_code"),
       fun = validation_rule_23),
  list(id = 24L, level = "event", event_types = "pro",
       context = c("procedure_description", "procedure_code"),
       fun = validation_rule_24),
  list(id = 25L, level = "enrollment", context = character(),
       fun = validation_rule_25),
  list(id = 26L, level = "enrollment", context = character(),
       fun = validation_rule_26),
  list(id = 27L, level = "event", event_types = "bsi",
       context = c("dol", "dol_calc"), fun = validation_rule_27),
  list(id = 28L, level = "event", event_types = "bsi",
       context = c("los", "los_calc"), fun = validation_rule_28),
  list(id = 29L, level = "event", event_types = "bsi",
       context = "dol", fun = validation_rule_29),
  list(id = 30L, level = "event", event_types = "bsi",
       context = "dos", fun = validation_rule_30),
  list(id = 31L, level = "event", event_types = "hap",
       context = c("dol", "dol_calc"), fun = validation_rule_31),
  list(id = 32L, level = "event", event_types = "hap",
       context = c("los", "los_calc"), fun = validation_rule_32),
  list(id = 33L, level = "event", event_types = "hap",
       context = "dol", fun = validation_rule_33),
  list(id = 34L, level = "event", event_types = "hap",
       context = "dos", fun = validation_rule_34),
  list(id = 35L, level = "event", event_types = "nec",
       context = c("dol", "dol_calc"), fun = validation_rule_35),
  list(id = 36L, level = "event", event_types = "nec",
       context = c("los", "los_calc"), fun = validation_rule_36),
  list(id = 37L, level = "event", event_types = "nec",
       context = "dol", fun = validation_rule_37),
  list(id = 38L, level = "event", event_types = "nec",
       context = "dos", fun = validation_rule_38),
  list(id = 39L, level = "event", event_types = "pro",
       context = c("dol", "dol_calc"), fun = validation_rule_39),
  list(id = 40L, level = "event", event_types = "pro",
       context = c("los", "los_calc"), fun = validation_rule_40),
  list(id = 41L, level = "event", event_types = "ssi",
       context = c("dol", "dol_calc"), fun = validation_rule_41),
  list(id = 42L, level = "event", event_types = "ssi",
       context = c("los", "los_calc"), fun = validation_rule_42),
  list(id = 43L, level = "enrollment", dated = TRUE, severity = "warning",
       context = c("enrolledAt", "days_open"), fun = validation_rule_43),
  list(id = 44L, level = "enrollment", event_types = "end", dated = TRUE,
       severity = "warning", context = c("enrolledAt", "days_open", "status"),
       fun = validation_rule_44),
  list(id = 45L, level = "enrollment", event_types = "adm", context = "dol",
       fun = validation_rule_45),
  list(id = 46L, level = "enrollment", event_types = "adm", context = "dol",
       fun = validation_rule_46),
  list(id = 47L, level = "enrollment", event_types = "adm",
       context = c("type", "enrolledAt", "enrolledAt_previous"),
       fun = validation_rule_47),
  list(id = 48L, level = "enrollment",
       context = c("enrolledAt", "death_date"), fun = validation_rule_48),
  list(id = 49L, level = "event", event_types = .infection_event_types,
       context = c("occurredAt", "occurredAt_previous", "days_between"),
       columns = c(occurredAt = "events$occurredAt"), fun = validation_rule_49),
  list(id = 50L, level = "event", event_types = c("bsi", "hap"),
       context = c("device", "device_days"), fun = validation_rule_50),
  list(id = 51L, level = "enrollment", event_types = "end",
       context = c("count", "days", "patient_days"), fun = validation_rule_51),
  list(id = 52L, level = "enrollment", event_types = "end",
       context = c("index", "substance_code", "substance", "days"),
       fun = validation_rule_52),
  list(id = 53L, level = "enrollment", event_types = "end",
       context = c("index", "substance_code", "substance", "days", "ab_days",
                   "patient_days"),
       fun = validation_rule_53),
  list(id = 54L, level = "enrollment", event_types = "end", severity = "warning",
       context = c("substance_code", "substance", "index", "index_other",
                   "days", "days_other", "ab_days", "substance_days"),
       columns = c(index_other = "substanceDays$index"), fun = validation_rule_54),
  list(id = 55L, level = "event", event_types = c("nec", "hap", "ssi"),
       context = c("sec_bsi", "organisms"), fun = validation_rule_55),
  list(id = 56L, level = "patient", context = "siblings",
       fun = validation_rule_56),
  list(id = 57L, level = "patient", context = character(),
       fun = validation_rule_57),
  list(id = 58L, level = "patient", context = "gest_age",
       fun = validation_rule_58),
  list(id = 59L, level = "event", event_types = "bsi",
       context = "findings", fun = validation_rule_59),
  list(id = 60L, level = "event", event_types = "nec",
       context = c("imaging_count", "clinical_count", "surgical_count"),
       fun = validation_rule_60),
  list(id = 61L, level = "event", event_types = "ssi",
       context = "infection_type", fun = validation_rule_61),
  list(id = 62L, level = "enrollment", event_types = "end",
       context = c("substance_code", "substance", "substance_days", "ab_days"),
       fun = validation_rule_62),
  list(id = 63L, level = "enrollment", event_types = "end",
       context = c("substance_code", "substance", "substance_days", "patient_days"),
       fun = validation_rule_63),
  list(id = 64L, level = "event",
       event_types = c("adm", "pro", "bsi", "nec", "ssi", "hap", "end"),
       severity = "warning",
       context = c("event_department_key", "enrollment_department_key"),
       fun = validation_rule_64),
  list(id = 65L, level = "patient", severity = "warning",
       context = c("department_key", "enrollment_department_key"),
       fun = validation_rule_65),
  # The registry lists rule ids in ascending order, with gaps where an id is
  # retired (rule 16) or a range is left unused; `validation_rule_ids()` reports
  # the ids as they stand.
  list(id = 66L, level = "event", event_types = "pro", severity = "warning",
       context = c("wound_class", "procedure_code"),
       fun = validation_rule_66),
  list(id = 67L, level = "event", event_types = "pro", severity = "warning",
       context = "procedure_code", fun = validation_rule_67),
  list(id = 68L, level = "event", event_types = "pro", severity = "warning",
       context = "procedure_code", fun = validation_rule_68),
  list(id = 69L, level = "event", event_types = "pro", severity = "warning",
       context = c("procedure_description", "procedure_code"),
       fun = validation_rule_69),
  list(id = 70L, level = "event", event_types = "ssi", severity = "warning",
       context = c("procedure_description", "procedure_code"),
       fun = validation_rule_70),
  list(id = 71L, level = "event", event_types = "ssi", severity = "warning",
       context = c("procedure_description", "procedure_code"),
       fun = validation_rule_71),
  list(id = 72L, level = "event", event_types = "ssi", severity = "warning",
       context = c("procedure_description", "procedure_code", "reason"),
       fun = validation_rule_72),
  list(id = 73L, level = "patient", severity = "warning", context = character(),
       fun = validation_rule_73),
  list(id = 74L, level = "enrollment", event_types = "end", severity = "warning",
       context = "count", fun = validation_rule_74),
  list(id = 75L, level = "event",
       event_types = c("adm", "pro", "bsi", "nec", "ssi", "hap", "end"),
       severity = "warning", context = "item", fun = validation_rule_75))

# How long an enrolment may stay active after its enrolment date before
# rules 43 and 44 question it. A neonatal stay past four months is
# exceptional, so an enrolment still open then is most often a record nobody
# closed once the infant left — though it may still be admitted, which is
# why a finding asks for a look and an exception record keeps a genuine stay.
.open_enrolment_max_days <- 120L

# The whole days from an enrolment date to the reference date.
.days_open <- function(enrolled_at, as_of)
  as.integer(as_of - enrolled_at)

# The level of each rule, named by rule id, and the event types a rule's
# finding may name; `check_exception_list()` holds a record's shape to its
# rule's level through these.
.rule_levels <- function()
  rlang::set_names(
    vapply(validation_rules, \(r) r$level, character(1)),
    validation_rule_ids())

.rule_event_types <- function(rule_id)
  validation_rules[[match(rule_id, validation_rule_ids())]]$event_types

# The key a finding, or a resolved exception record, is identified by at its
# rule's level: the key `validate()` exempts on and `.validation_summary()`
# counts.
.level_record_key <- function(f)
{
  level <- unname(.rule_levels()[as.character(f$rule_id)])
  dplyr::case_when(
    level == "patient"    ~ f$patient_key,
    level == "enrollment" ~ f$enrollment_key,
    .default = f$event_key)
}

# `as_of` is a single `Date` or nothing; a caller is told so whatever rules
# it selected, rather than only when one of them reads the date.
.check_as_of <- function(as_of)
{
  if (!is.null(as_of) &&
      (!inherits(as_of, "Date") || length(as_of) != 1L || is.na(as_of)))
    rlang::abort(gettextf("%s must be a single %s.", "`as_of`", "`Date`"))
}

# The date the dated rules measure a record's age against: `as_of` when the
# caller gives one, else the calendar day of the DHIS2 server's own clock
# when the data was read, which the import records on
# `metadata$system$server_date` — the calendar the enrolment dates are on,
# so that the age is whole days on one calendar. A dataset carrying neither
# cannot run those rules.
.reference_date <- function(x, as_of = NULL)
{
  if (!is.null(as_of))
    return(as_of)
  stamp <- x$metadata$system$server_date
  if (is.null(stamp) || length(stamp) != 1L || is.na(stamp))
    rlang::abort(c(
      gettext("The age of an open enrolment is measured against the date the data was read, which this dataset does not carry."),
      i = gettextf("An import records it on %s; pass %s to %s otherwise.",
                   "`metadata$system$server_date`", "`as_of`", "`validate()`")),
      class = "neoipcr_validation_needs_facts")
  # NEOIPC-PERMANENT(dataset-format): never replace this conversion by a
  # class check. A dataset restored from a serialization carries the day as
  # text, and such a file outlives every version of this package; refusing
  # the text would refuse the open-enrolment rules on every one of them.
  as.Date(stamp)
}

# The dataset slot that carries each infection or surgery event type's form
# data, for the rule families that run once per type.
.event_data_slot <- c(
  bsi = "sepsisData",
  hap = "pneumoniaData",
  nec = "necData",
  pro = "surgeryData",
  ssi = "ssiData")

# The status vocabularies the enrolment and event schemas declare
# (`schema-enrollments.R`, `schema-events.R`).
.enrollment_status_levels <- c("ACTIVE", "COMPLETED", "CANCELLED")
.event_status_levels <- c(
  "ACTIVE", "COMPLETED", "VISITED", "SCHEDULE", "OVERDUE", "SKIPPED")

# Enrolments or events with their `status`. The column is imported only when
# `include_incomplete` names the entity; otherwise the request itself was
# filtered to completed records, so every row is completed by construction
# and the column is added saying so, rather than a rule reading its absence
# as "unknown".
.with_status <- function(records, levels)
{
  if ("status" %in% names(records))
    return(records)
  records |>
    dplyr::mutate(status = factor("COMPLETED", levels = levels))
}

# The events whose status is completed. A rule that reads the patient's
# forms across stays judges only the completed forms and reads no
# not-yet-completed one as a base or a window, so `validate()` and the
# import's wide pass read the same forms. A dataset that carries no status
# column was fetched for completed records only, so `.with_status()` reads
# every event completed.
.completed_events <- function(x)
  .with_status(x$events, .event_status_levels) |>
    dplyr::filter(is.na(.data$status) | .data$status == "COMPLETED")

# The enrolments that are not cancelled. `validate()` takes a cancelled stay
# out of its copy of the dataset before any rule runs
# (`.drop_cancelled_records()`), so no rule judges one or builds on one. What
# reads the enrolments elsewhere too, such as the import where it collects
# the stays rule 65 reads and the attribution of the surgical site
# infections, takes them through this filter. A dataset that carries no
# status column was fetched for completed records only, so `.with_status()`
# reads every enrolment completed.
.non_cancelled_enrolments <- function(enrollments)
  .with_status(enrollments, .enrollment_status_levels) |>
    dplyr::filter(is.na(.data$status) | .data$status != "CANCELLED")

# The keys of the enrolments that are not cancelled.
.non_cancelled_enrolment_keys <- function(x)
  .non_cancelled_enrolments(x$enrollments) |>
    dplyr::pull("enrollment_key")

# A rule that cannot run on this dataset — a narrower option tier left out a
# column it reads — says so on the log and contributes nothing, so the pass
# completes with the rules the dataset can support.
.rule_skipped <- function(rule_id, what)
{
  logger::log_warn(
    sprintf("Validation rule %d skipped: dataset lacks %s.", rule_id, what),
    namespace = "neoipcr")
  NULL
}

# Refuse a validation result whose `rules_skipped` attribute names a rule,
# for a caller that must not read a pass with a rule left out as complete —
# the import, which reads every rule's columns for its pass whatever tier it
# returns, so a skip there is a dataset that is not what the pass needs. The
# one option that brings a skip about is `include_incomplete` naming the
# enrolments without the events, which rule 43 cannot judge.
.assert_no_rule_skipped <- function(findings)
{
  skipped <- attr(findings, "rules_skipped")
  if (length(skipped) > 0L)
    rlang::abort(c(
      gettext("The validation pass could not run every rule on this dataset."),
      x = if (length(skipped) == 1L)
            gettextf("Rule %s did not run: the dataset lacks what it reads, which the log names.", skipped)
          else
            gettextf("Rules %s did not run: the dataset lacks what they read, which the log names for each.",
                     paste(skipped, collapse = ", ")),
      i = if (43L %in% skipped)
            gettextf("Rule 43 reads the events that are not completed beside the enrolments that are not completed: name both in %s.",
                     "`include_incomplete`")),
      class = "neoipcr_validation_rule_skipped")
  invisible(findings)
}

.exception_keys <- function()
  tibble::tibble(
    rule_id        = integer(),
    patient_key    = integer(),
    enrollment_key = integer(),
    event_key      = integer())

# The exception records addressed to one rule, in key form with every key
# column present. A rule anti-joins its findings on its natural key — the
# key of its level — with `na_matches = "never"`: an exception whose key is
# `NA` exempts nothing, the contract the `read_validation_exceptions()`
# documentation states. A record in the user's form is written at its rule's
# level, which `check_exception_list()` enforces, so once it has resolved it
# carries that key — with the event's key too when it named the form an
# enrolment-level finding is shown on, which the anti-join does not read; a
# key form built by hand may name another level and then exempts nothing.
.rule_exceptions <- function(exceptions, rule_id)
{
  if (is.null(exceptions))
    return(.exception_keys())
  id <- rule_id
  dplyr::bind_rows(.exception_keys(), exceptions) |>
    dplyr::filter(.data$rule_id == id)
}

# Whatever form the caller passed exceptions in, the rules read key form. A
# list in key form is checked the way the written form is: its rule ids must
# name rules, and its keys must be integers — a key form built by hand with
# a mistyped id would otherwise exempt nothing in silence.
.exceptions_in_key_form <- function(x, exceptions)
{
  if (is.null(exceptions))
    return(.exception_keys())
  if (is.data.frame(exceptions) && "RULE_ID" %in% names(exceptions))
    return(resolve_validation_exceptions(x, exceptions))
  if (!is.data.frame(exceptions) || !"rule_id" %in% names(exceptions))
    rlang::abort(c(
      gettextf("%s must be a data frame of exception records.", "`exceptions`"),
      i = gettextf("Pass the list %s returns, or the key form %s returns.",
                   "`read_validation_exceptions()`", "`resolve_validation_exceptions()`")),
      class = "neoipcr_invalid_exception_list")

  key_cols <- c("department_key", "patient_key", "enrollment_key", "event_key")
  record_keys <- c("patient_key", "enrollment_key", "event_key")
  present <- intersect(key_cols, names(exceptions))
  not_integer <- present[!vapply(
    present,
    \(key) .whole_or_na(exceptions[[key]]),
    logical(1))]
  wrong <- c(
    .rule_id_problem(exceptions$rule_id, "rule_id"),
    # A record with no key at all could name nothing; an empty table is
    # the resolver's own shape for a list without records.
    if (nrow(exceptions) > 0L && !any(record_keys %in% names(exceptions)))
      gettextf("an exception record must name the dataset record it exempts through at least one of %s",
               paste0("`", record_keys, "`", collapse = ", ")),
    if (length(not_integer) > 0L)
      gettextf("%s must hold integer keys or %s",
               paste0("`", not_integer, "`", collapse = ", "), "`NA`"))
  if (length(wrong) > 0L)
    rlang::abort(c(
      gettextf("%s in key form must name existing rules through integer keys.", "`exceptions`"),
      rlang::set_names(wrong, rep("x", length(wrong)))),
      class = "neoipcr_invalid_exception_list")

  dplyr::bind_rows(.exception_keys(), exceptions) |>
    dplyr::mutate(dplyr::across(c("rule_id", tidyselect::all_of(present)), as.integer))
}

#' Ids of the validation rules
#'
#' The integer ids of every rule [validate()] runs, in ascending order. A
#' consumer that lets its user choose rules, or that keeps a catalogue of
#' rule descriptions, checks itself against this list.
#'
#' @returns An integer vector.
#' @family validation
#' @export
validation_rule_ids <- function()
  vapply(validation_rules, \(r) r$id, integer(1))

#' Context fields of the validation rules
#'
#' The names of the fields each rule records in a finding's `context`, as the
#' "Context fields" section of [validate()] lists them. They are the contract
#' a consumer's sentences are written against, so a consumer that keeps a
#' template per rule checks its placeholders against this rather than against
#' a copy of the table.
#'
#' @returns A list named by rule id, each element a character vector of field
#'  names, empty for a rule that records none.
#' @family validation
#' @export
validation_rule_context_fields <- function()
  rlang::set_names(
    lapply(validation_rules, \(r) r$context),
    validation_rule_ids())

#' Severities of the validation rules
#'
#' Whether each rule is an error or a warning. [validate()] reports both
#' alike, and the import's validation pass ([import_dhis2()]) runs both: an
#' error removes what it flags — rules 19, 29, 30, 33, 34, 37, 38, and 49 the
#' infection they name, every other error the patient record — unless an
#' exception names the flagged record, and the pass keeps a patient whose
#' records only warnings flag, counting the records a warning flags in
#' `validationSummary` beside the others. A warning flags a record the
#' analyses can use as it stands although it may hide a mistake the record
#' cannot prove: an enrolment open for more than 120 days, which may be a stay
#' still going on (rules 43 and 44), a substance recorded in two slots of a
#' form, most often one per treatment course, whose days the analyses add up
#' (rule 54), a record standing under a department other than its stay's,
#' which the counts answer to the stay's department anyway (rules 64 and 65),
#' a procedure the group rules cannot settle from its codes alone or whose
#' codes say something the form's other answers contradict (rules 66 to 69), a
#' surgical site infection the attribution cannot settle on one eligible
#' procedure, which leaves it out of the surgical-site-infection rate while
#' every other count of infections keeps it (rule 72) — warnings 70 and 71
#' report an infection an eligible procedure received and leave the rate
#' untouched — a patient with no recorded birth weight beside a recorded
#' gestational age, which leaves that patient out of the reports of a
#' birth-weight class while the overall and gestational-age reports keep it
#' (rule 73), a surveillance-end form with a blank day count, for which the
#' usage and device-associated figures of that count cannot count the stay
#' while the stay's other counts stand (rule 74), and a form that leaves
#' another compulsory answer blank, for which a figure that reads the answer
#' leaves the infection or the procedure out or takes the blank for a No
#' (rule 75). The slots of one substance adding up to more days than the form's
#' antibiotic or patient days prove a mistake, and are an error (rules 62 and
#' 63).
#'
#' @returns A character vector named by rule id, in the order of
#'  [validation_rule_ids()], each element `"error"` or `"warning"`.
#' @family validation
#' @export
validation_rule_severities <- function()
  rlang::set_names(
    vapply(validation_rules,
           \(r) if (is.null(r$severity)) "error" else r$severity,
           character(1)),
    validation_rule_ids())

# The ids of the rules the registry marks as warnings.
.warning_rule_ids <- function()
  validation_rule_ids()[validation_rule_severities() == "warning"]

#' Count a validation result's flagged and exempted records
#'
#' Counts in records what [validate()] flagged and what its exception list
#' exempted: one row per rule that flagged or exempted a record, with the
#' rule's record kind, and one row per record kind, with `rule_id` `NA`,
#' counting the distinct records of that kind the flagged findings concern
#' (`n_flagged`) and the exempted findings concern (`n_exempted`). A rule's
#' record kind is the level the "Context fields" section of [validate()]
#' names for it, so a rule that records several findings on one record, as
#' rules 51 to 54, 74, and 75 do, counts that record once. These are the counts
#' [import_dhis2()] stores as `validationSummary`, which splits the flagged
#' records by severity ([validation_rule_severities()]): those an error
#' flagged and the pass removed (`n_removed`) — rules 19, 29, 30, 33, 34,
#' 37, 38, and 49 the infection they name, every other error the patient —
#' and those a warning flagged (`n_warned`), which it kept unless an error
#' flagged a record of the same patient. Here a rule's flagged records are
#' counted whatever its severity.
#'
#' @param findings A result of [validate()] as it returned it. The exempted
#'  findings are read from its `findings_exempted` attribute, which describes
#'  the whole run and stays unchanged on a subset of the rows, so a subset
#'  would be counted beside every exemption of the run. The import's
#'  `validationResults` carries none of the attributes; its counts are
#'  `validationSummary`.
#'
#' @returns A tibble with `rule_id` (integer), `record_kind` (a factor with
#'  the levels `patients`, `enrollments` and `events`), `n_flagged` and
#'  `n_exempted` (integers). Findings without the attributes [validate()]
#'  sets are an error of class `neoipcr_invalid_validation_result`.
#' @family validation
#' @export
validation_summary <- function(findings)
{
  run <- .validation_run(findings)
  .validation_summary(findings, run$exempted) |>
    dplyr::rename(n_flagged = "n_removed") |>
    dplyr::select(!"n_warned")
}

# The bookkeeping `validate()` attaches to its result: the rules that ran and
# the findings the exceptions exempted. Findings without it, built otherwise
# or stripped of their attributes, are refused, naming the exported function
# `call` belongs to.
.validation_run <- function(findings, call = rlang::caller_env())
{
  run <- list(
    rules_run = attr(findings, "rules_run"),
    exempted  = attr(findings, "findings_exempted"))
  lacking <- c(
    if (!is.integer(run$rules_run)) "`rules_run`",
    if (!is.data.frame(run$exempted)) "`findings_exempted`")
  if (!is.data.frame(findings) || length(lacking) > 0L)
    rlang::abort(c(
      gettextf("%s must be a result of %s.", "`findings`", "`validate()`"),
      x = if (length(lacking) > 0L)
            gettextf("It carries no %s attribute.", lacking[1])
          else
            gettextf("Got %s.", obj_type_friendly(findings))),
      class = "neoipcr_invalid_validation_result",
      call = call)
  run
}

# The kinds of record that the rules are recorded on, by the level that the
# registry declares for a rule.
.record_kinds <- c(
  patient = "patients", enrollment = "enrollments", event = "events")

# Findings with the kind and the key of the record that each was made on. A
# rule's kind is the level the registry declares for it, so an enrolment-level
# rule that names the form it compared is still recorded on the enrolment.
.with_finding_record <- function(findings)
{
  level <- unname(.rule_levels()[as.character(findings$rule_id)])
  findings$record_kind <- unname(.record_kinds[level])
  findings$record_key <- .level_record_key(findings)
  findings
}

# The distinct patients, enrolments, and events that `findings`, with their
# records, concern: every finding concerns its patient, a finding of an
# enrolment- or event-level rule also its enrolment, and a finding of an
# event-level rule also its event.
.concerned_records <- function(findings)
  c(dplyr::n_distinct(findings$patient_key, na.rm = TRUE),
    dplyr::n_distinct(
      findings$enrollment_key[findings$record_kind != "patients"], na.rm = TRUE),
    dplyr::n_distinct(
      findings$event_key[findings$record_kind == "events"], na.rm = TRUE))

# The counts of a run's findings: one row per rule that flagged or
# exempted a record, with the rule's record kind and the distinct records
# it removed, the exception list exempted from it, and it warned of — a
# record a rule flags twice, as rule 20 does an event with two unknown
# pathogen names, is one record — and one row per record kind (`rule_id`
# `NA`) with the distinct records of that kind the findings concern, at zero
# when nothing of that kind was concerned. An exception keeps a record from
# the rule it names, not from the others, so a record exempted from one rule
# and flagged under another counts in both columns.
.validation_summary <- function(removed, exempted, warned = removed[0L, ])
{
  counts <- function(findings, name) {
    f <- .with_finding_record(findings)
    dplyr::bind_rows(
      f |>
        dplyr::group_by(.data$rule_id, .data$record_kind) |>
        dplyr::summarise(
          !!name := dplyr::n_distinct(.data$record_key, na.rm = TRUE),
          .groups = "drop"),
      tibble::tibble(
        rule_id     = NA_integer_,
        record_kind = unname(.record_kinds),
        !!name := .concerned_records(f)))
  }

  by <- dplyr::join_by("rule_id", "record_kind")
  counts(removed, "n_removed") |>
    dplyr::full_join(counts(exempted, "n_exempted"), by) |>
    dplyr::full_join(counts(warned, "n_warned"), by) |>
    dplyr::mutate(
      record_kind = factor(.data$record_kind, levels = unname(.record_kinds)),
      n_removed   = tidyr::replace_na(.data$n_removed, 0L),
      n_exempted  = tidyr::replace_na(.data$n_exempted, 0L),
      n_warned    = tidyr::replace_na(.data$n_warned, 0L)) |>
    dplyr::arrange(.data$record_kind, .data$rule_id) |>
    dplyr::select("rule_id", "record_kind", "n_removed", "n_exempted", "n_warned")
}

# The version of what the import's `validationSummary` counts, which it writes
# to `metadata$validation_summary_version`. From version 2 on, the rows without
# a rule say what became of the dataset (`.pass_summary()`). A dataset without
# the number counts in them the records that the findings concern.
validation_summary_version <- 2L

# The version that the summary of the imported dataset `x` was counted by, as an
# element for a calculated dataset's metadata, whose `validationSummary` is that
# summary; no element where `x` has no number.
#
# NEOIPC-PERMANENT(dataset-format): never give such a dataset the number. It was
# imported before the summary had versions, and a reader tells its count by the
# number's absence.
.validation_summary_stamp <- function(x)
{
  version <- x$metadata$validation_summary_version
  if (is.null(version)) list() else list(validation_summary_version = version)
}

# The summary of the import's validation pass, or of its part in an edition:
# the counts of its `findings` and `exempted` findings for each rule, and in
# the rows without a rule what became of the dataset `ds`, which holds what the
# removals and the orphan removal after them left:
#   1. `n_removed` counts the patients that an error removed, and the
#      enrolments and events that `removals` (`.validation_removals()`) counts.
#   2. `n_exempted` and `n_warned` count the records that the findings concern,
#      each finding while the record that it was made on is in `ds`. An
#      infection exempted from a rule that would have removed it alone counts
#      by its event and not by its enrolment and patient, which that rule keeps
#      either way.
.pass_summary <- function(findings, exempted, removals, ds)
{
  warned <- findings$rule_id %in% .warning_rule_ids()
  errors <- findings[!warned, ]
  kept_with <- function(f) {
    f <- .with_finding_record(f)
    f[(f$record_kind == "patients" &
         f$record_key %in% ds$patients$patient_key) |
        (f$record_kind == "enrollments" &
           f$record_key %in% ds$enrollments$enrollment_key) |
        (f$record_kind == "events" &
           f$record_key %in% ds$events$event_key), ]
  }
  still_exempted <- kept_with(exempted)
  of_infection <- still_exempted$rule_id %in% .infection_removal_rules
  exempted_total <- .concerned_records(still_exempted)
  exempted_total[1:2] <- .concerned_records(
    still_exempted[!of_infection, ])[1:2]

  .validation_summary(errors, exempted, findings[warned, ]) |>
    dplyr::filter(!is.na(.data$rule_id)) |>
    dplyr::bind_rows(tibble::tibble(
      rule_id     = NA_integer_,
      record_kind = factor(.record_kinds, levels = unname(.record_kinds)),
      n_removed   = c(
        dplyr::n_distinct(errors$patient_key[
          !(errors$rule_id %in% .infection_removal_rules)], na.rm = TRUE),
        sum(removals$n_enrollments), sum(removals$n_events)),
      n_exempted  = exempted_total,
      n_warned    = .concerned_records(kept_with(findings[warned, ])))) |>
    dplyr::arrange(.data$record_kind, .data$rule_id)
}

# How many enrolments and events the pass takes out of the dataset by its
# `errors`, for each patient that one of them names. `judged` is what the pass
# judged: the records inside the reporting period and the filters, none
# cancelled or deleted. Counted are
#   1. of a patient that an error removes, the enrolments and events that the
#      dataset would hold had it kept the patient, so none that would have left
#      with the orphan removal;
#   2. every enrolment and event that an error was made on, those of a removed
#      infection included, whether the dataset would have held it or not, so
#      that no rule has removed more records than all rules together.
# The number of each patient is what an edition's recount needs, since no table
# holds these records any more.
.validation_removals <- function(judged, errors)
{
  errors <- .with_finding_record(errors)
  of_infection <- errors$rule_id %in% .infection_removal_rules
  held <- new_cache(judged)
  held$patients <- held$patients |>
    dplyr::semi_join(errors[!of_infection, ], dplyr::join_by("patient_key"))
  held <- apply_postfilter(held)

  patients <- sort(unique(errors$patient_key))
  # The distinct records of a kind that `kept` and `named` hold of each patient.
  count_records <- function(kept, named, key) {
    records <- dplyr::bind_rows(
      dplyr::select(kept, tidyselect::all_of(c("patient_key", key))),
      dplyr::select(named, tidyselect::all_of(c("patient_key", key)))) |>
      dplyr::distinct()
    tabulate(match(records$patient_key, patients), nbins = length(patients))
  }
  tibble::tibble(
    patient_key   = patients,
    n_enrollments = count_records(
      held$enrollments,
      errors[!of_infection & errors$record_kind != "patients", ],
      "enrollment_key"),
    n_events      = count_records(
      held$events, errors[errors$record_kind == "events", ], "event_key"))
}

#' Validate a NeoIPC dataset against the protocol's validation rules
#'
#' Runs every registered validation rule, or the subset named in `rules`, over
#' the dataset and returns the records each rule flags. [import_dhis2()] runs
#' it by default and removes from the dataset what an error flags — rules
#' 19, 29, 30, 33, 34, 37, 38, and 49 the infection they name, every other
#' error the patient — keeping those only a warning flags (see the section
#' on severities below);
#' call it directly on a dataset imported with `include_invalid_patients =
#' TRUE` to see which records would be flagged and why.
#'
#' No rule judges a cancelled stay or a deleted record, or counts one as another
#' or an earlier stay of its patient, where the dataset holds them
#' (`include_cancelled_enrollments` and `include_deleted` on
#' [dhis2_dataset_options()]): `validate()` runs the rules over the records
#' without these and what is keyed to them, as the import's pass does, and
#' leaves `x` as it is. A patient whose every stay was cancelled has an
#' enrolment, and so gets no finding, not even rule 1's, where the import read
#' the cancelled stays: where it was asked for them or for the open ones
#' (`include_incomplete = "enrollments"`), or ran its validation pass. An import
#' with `include_unenrolled_patients = TRUE` and `include_invalid_patients =
#' TRUE` that asks for neither reads completed stays only. A patient who has
#' none, but an open or a cancelled one, then arrives like one never enrolled,
#' and rule 1 flags the record.
#'
#' A finding is data, never prose: the rule id, the keys that identify the
#' record, and the values the rule compared. The sentence a reader sees is
#' the consumer's, composed from the context fields listed below, so that it
#' is written and translated where the document is rendered.
#'
#' @param x A `neoipcr_ds` object imported with `include_enrollment` and
#'  `include_event` set to `"full"` and `include_patient` set to `"pseudo"` or
#'  `"full"`. Rules 20, 52 to 54, 59, 62, and 63 read the slot of an infectious
#'  agent or a substance, and rule 20 the free-text name of an infectious agent
#'  as well, which the pseudonymized event tier leaves out. Both pseudonymized
#'  tiers also leave out `deleted`, by which the rules pass over a deleted
#'  enrolment or event. A pseudonymized patient tier stands, because the rules
#'  reach the patient only through its key. A dataset that a validated import
#'  returned at a pseudonymized enrolment or event tier is refused like any
#'  other: the import's own pass read the full records, and its findings stand
#'  in the dataset's `validationResults` (see [import_dhis2()]). An exception
#'  list in the form a user writes needs the patient id and a department tier
#'  on top, as [resolve_validation_exceptions()] describes.
#' @param rules Integer vector of rule ids to run; `NULL` (the default) runs all
#'  of them. An id outside [validation_rule_ids()] is an error. A rule's
#'  findings are the same whatever else is selected, so rule 54, which
#'  leaves to rules 62 and 63 a pair of slots whose days prove a mistake
#'  (see the section on context fields), reports no such pair in a selection
#'  that omits either.
#' @param exceptions The records to exempt from the rule that flags them:
#'  either the list a user writes, as [read_validation_exceptions()] returns
#'  it, or its resolved key form as [resolve_validation_exceptions()] returns
#'  it (`rule_id`, `patient_key`, `enrollment_key`, `event_key`). `NULL`
#'  exempts nothing, and neither does a record that names a cancelled stay,
#'  which no rule flags; [validation_exception_usage()] shows it.
#' @param as_of The date the data was read, a `Date`, against which rules 43
#'  and 44 measure how long an enrolment has been open; `NULL` (the default)
#'  takes the calendar day of the DHIS2 server's own clock when the import
#'  read the data, recorded on `metadata$system$server_date` — the calendar
#'  the enrolment dates are on. A dataset that records no such day, validated
#'  without `as_of`, cannot run those two rules: that is an error of class
#'  `neoipcr_validation_needs_facts` when either of them is selected, the
#'  default selection included, while a selection that leaves both out runs
#'  without a date. A value that is not a single `Date` is an error whatever
#'  rules are selected.
#'
#' @returns A tibble with one row per finding — a flagged record, or one of
#'  the several findings a rule records on one record: for rule 17 one of
#'  the two enrolments of an overlapping pair, for rules 51 to 54, 62, 63, 74,
#'  and 75 one per count, slot, pair of slots, substance, or answer: `rule_id`;
#'  `patient_key`, `enrollment_key` and
#'  `event_key`, each naming the record the finding refers to at that level
#'  and `NA` where there is none (an enrolment-level rule that compared a
#'  form names that form's event, so a consumer can show the finding under
#'  it; the level a rule is recorded and exempted on is the one the table
#'  below names); and `context`, a list column holding a one-row tibble of
#'  the values the finding refers to (`NULL` where the rule records none).
#'  Zero rows when nothing is flagged. Three attributes describe the run:
#'  `rules_run` names the selected rules that ran, and `rules_skipped` those
#'  that could not because the dataset lacks a column they read (integer
#'  vectors, `rules_skipped` empty when every rule ran); a skipped rule logs
#'  a warning and flags nothing, so a caller stating which rules a result
#'  rests on reads `rules_run` rather than the selection.
#'  `findings_exempted` holds, in the same shape, the findings the rules
#'  that ran make without `exceptions` and not with them, zero rows when
#'  nothing was exempted; [validation_summary()] counts both in records. The
#'  attributes stay unchanged on a subset of the rows, and
#'  `dplyr::bind_rows()` keeps those of its first input, so they are read
#'  from the result as `validate()` returned it.
#'
#' @section Severities:
#' An error flags a record the analyses cannot use as recorded. A warning
#' flags one they can, although it may hide a mistake the record cannot prove;
#' [validation_rule_severities()] gives each rule's severity: a few rules are
#' warnings, and every other rule is an error. `validate()` reports both alike;
#' the import's validation pass removes what an error flags — rules 19, 29,
#' 30, 33, 34, 37, 38, and 49 the infection they name, every other error the
#' patient — and keeps those only a warning flags, counting both in its
#' `validationSummary` (see [import_dhis2()]). An exception exempts a
#' record from a warning as from an error.
#'
#' @section Context fields:
#' Each rule records the fields below in `context`, identifies its finding by
#' the key named as its level, and is exempted by an exception record written
#' at that level: the patient alone for rules 1, 56–58, 65, and 73, the
#' patient and the enrolment date for an enrolment-level rule, and the event's
#' type and date as well for an event-level rule, the type being one the rule
#' concerns (rules 7, 12, 27–30 and 59 sepsis, 8, 13, 35–38 and 60 necrotizing
#' enterocolitis, 9, 14 and 31–34 pneumonia, 10, 15, 22–24, 39 and 40 surgical
#' procedures, 11, 19, 41, 42, 61 and 70 to 72 surgical site infections, 20
#' and 49 any infection, 50 sepsis or pneumonia, 55 necrotizing enterocolitis,
#' pneumonia or a surgical site infection, 64 and 75 any form; rules 70 to 72
#' name the SSI event itself, the procedures they ask about travel in the
#' context). An
#' enrolment-level rule that compares a form carries that form's event on its
#' finding, so a document shows the finding on the form; a record for such a
#' rule may name that form's type and date as well, or leave them empty, and
#' is refused naming any other type (rules 3, 5, and 45–47 the admission form,
#' 2, 4, 6, 18, 21, 44, 51–54, 62, 63, and 74 the surveillance-end form; 17,
#' 25, 26, 43, and 48 carry no event).
#' Dates are `Date`, statuses factors, counts integers. A dataset imported
#' without incomplete enrolments or events (`include_incomplete`) carries no
#' `status` column for them; the rules then treat every such record as
#' completed, which is what the import's request filter made it.
#'
#' In the `validationResults` of an import at the pseudonymized event tier, the
#' fields that hold what this tier leaves out are `NA`: `index` of rules 20 and
#' 52 to 54, `index_other` of rule 54, and `name` of rule 20. The free text
#' `procedure_description` of rules 22 to 24 and 69 to 72 stays, also where
#' the procedure stands on no table of the dataset, its stay lying outside the
#' reporting period or its patient having been removed.
#'
#' Rules 43 and 44 question an enrolment still active more than 120 days
#' after its enrolment date, measured against `as_of`: 43 one without a
#' surveillance-end form, 44 one whose surveillance-end form is not
#' completed. A neonatal stay that long is exceptional, so such a record is
#' most often one nobody closed once the infant left; but the infant may
#' still be admitted, in which case the finding is to be ignored, so both
#' rules are warnings, and an exception record keeps the enrolment out of the
#' findings while the stay lasts. `days_open` is the whole days from the
#' enrolment date to `as_of`.
#' A dataset imported with the enrolments that are not completed but only
#' the completed events holds no end form that is not completed, so on it a
#' missing form and an open one look alike; where an active enrolment stands on
#' that shape, rule 43 is skipped (named in `rules_skipped`), and an import
#' with the validation pass on refuses. A cancelled stay alone, asked for
#'  with `include_cancelled_enrollments` and no incomplete enrolment, is no such
#'  shape — it holds no ACTIVE stay, so rule 43 runs and finds nothing and the
#'  import completes. A dataset imported with a surveillance-end
#' date filter holds no active enrolment without a surveillance-end form,
#' such a stay having ended in no window, so rule 43 finds nothing on it,
#' while an active enrolment whose surveillance-end form is dated in the
#' window stays for rules 2 and 44; a consumer that wants the open stays
#' judged sets no period. A tier without the enrolments' link to their
#' events is not narrowed by the period at all.
#'
#' Rules 45 to 47 read the admission form. Rule 45 flags an infant
#' transferred or readmitted the day after birth or later (admission type 3)
#' whose day of life at admission is above 120, the last day on which an
#' infant is eligible, the day of birth being day 1; the other two types
#' have day 1 assigned by the client whenever it processes a form while it
#' can still be edited, and saves it, so a higher value stored there is one
#' the team never chose, and the NeoIPC coordinating centre's to mend (see
#' `reconcile` on [dhis2_dataset_options()]). It is an eligibility
#' rule: the import's own eligibility filter removes such admissions before
#' the pass unless `include_ineligible_patients` is set, and then the pass
#' leaves the rule out rather than remove what that option keeps, so the
#' rule acts where `validate()` runs on a dataset that keeps them, as the
#' Validation Report does. Rule 46 flags an infant of
#' that type whose day of life at admission is missing or below 2. It is not
#' an eligibility rule: the eligibility filter keeps an admission form
#' without a day of life, so the pass reports it here under either setting of
#' `include_ineligible_patients`. Rule 47
#' flags an enrolment whose admission type says the infant was admitted from
#' the delivery room or on the day of birth (types 1 and 2) while the patient
#' has an earlier enrolment, naming the latest earlier enrolment's date. Rule
#' 48 flags an
#' enrolment dated on or after the patient's death, the date of a
#' surveillance-end form of another enrolment of the patient whose reason
#' is death; where several forms give death, the earliest is the death, and
#' every enrolment whose own form records a death on that day is the record
#' of it rather than a stay after it. An event dated after the death is
#' caught through its enrolment — rules 12 to 15 for a sepsis, necrotizing
#' enterocolitis, pneumonia or procedure of the death enrolment, this rule
#' or 17 for another enrolment — except a surgical site infection, which no
#' rule places against the death. Rules 47 to 49 read the patient's other
#' enrolments. [import_dhis2()] fetches the patient's every stay before the
#' reporting period narrows the dataset and judges rules 19 and 49, and the
#' attribution warnings 70 to 72, over all of them, so a repeat's 14 days
#' and a surgical site infection's window and attribution are settled even
#' by an infection or a procedure of another period's or a
#' not-yet-completed stay; the returned dataset holds neither that stay nor
#' a finding flagged on an event of it, the import keeping a wide finding
#' where the event it flags stands in the dataset — while the context of
#' warnings 70 to 72 can name a procedure of a stay it does not hold.
#' Rules 47 and 48
#' judge the dataset after the narrowing, and a later `validate()` sees
#' only the stays the dataset holds: under a surveillance-end period, a
#' finding that needs an earlier stay, a death recorded on it or an
#' infection on it is lost with that stay. The Validation Report sets no
#' period and judges every stay.
#'
#' Rule 49 flags an infection event that begins fewer than 14 days after the
#' patient's previous infection of the same type that is itself no repeat,
#' across the patient's enrolments, with both dates and `days_between`: a
#' failing repeat resets nothing, while an infection another rule leaves out
#' starts the 14 days. Of two infections of one type on one date, the one
#' without a microbiologically confirmed infectious agent fails, and of two
#' alike the one created later, by the `infection_rank` the import gives the
#' infection forms; an undated event is not placed in the sequence. A repeat
#' an exception keeps counts as a base like any infection that passes, so the
#' infection after it is judged from that repeat's date; the excepted repeat
#' itself stays unreported. Rules 19 and 49, and warnings 70 to 72, read
#' only completed forms: a form not yet completed is neither judged nor a
#' base nor a window.
#' Rule 50 flags a device-associated sepsis or
#' pneumonia on an enrolment whose completed surveillance-end form counts no
#' day of that device, `device` being `cvc`, `pvc`, `niv` or `inv` and
#' `device_days` the count; an enrolment without a completed
#' surveillance-end form is not judged. Rule 51 flags each cumulative count
#' of the surveillance-end form that exceeds the patient days, one finding
#' per count, `count` being the count's column name (`cvc_days`, `pvc_days`,
#' `inv_days`, `niv_days`, `vs_days` for the invasive and non-invasive
#' ventilation days together, `ab_days`, `human_milk_days`,
#' `kangaroo_care_days` or `probiotic_days`). Rules 52 to 54, 62, and 63 read
#' the antibiotic substance slots, one finding per slot, pair, or substance,
#' naming the substance by the option code the form stores
#' (`substance_code`) and by the name the form shows (`substance`, `NA` for
#' a code the option set does not carry): 52 flags a slot
#' holding a substance without its days (a count of zero counting as none)
#' or days without a substance, 53 one whose days exceed the form's
#' antibiotic days or patient days, 54 a substance recorded in two slots of
#' one form, one finding per pair with the lower slot as `index`. Two slots
#' of one substance may hold one treatment course each, which the analyses
#' add up correctly, or one course entered twice, which they count twice,
#' and the record cannot tell which, so rule 54 is a warning; to help tell
#' these apart, it records each slot's days as stored (`days`,
#' `days_other`; `NA` where the slot holds no value, while a zero, which
#' rule 52 counts as none, is recorded as 0), their sum over all the
#' substance's slots on the form (`substance_days`, `NA` when none of them
#' holds a value), and the form's antibiotic days (`ab_days`). `ab_days` is
#' `NA` where the form holds no value, where the surveillance-end event has
#' no form data, and where the dataset lacks the column; unlike rules 21 and
#' 53, rule 54 is not skipped for want of it. Separate courses cannot add up
#' to more than the antibiotic days, so rule 62, an error, flags a substance
#' whose slots that hold days add up to more (`substance_days`, beside
#' `ab_days`), one finding per substance and form, and rule 54 leaves to it,
#' whether rule 62 runs or not, a pair whose two slots hold days while the
#' substance's slots add up to more. Rule
#' 62 judges only a substance in two or more slots that hold days, a slot
#' alone above the antibiotic days being rule 53's; it is skipped without
#' the antibiotic days, and a form without a value or without form data is
#' not judged. A substance day is an antibiotic day and an antibiotic day a
#' patient day, so rule 63, an error, applies the same test against the
#' form's patient days: it flags a substance whose slots that hold days add
#' up to more than `patient_days` (`substance_days`, beside `patient_days`),
#' one finding per substance and form, judged over the same two-or-more slots
#' that hold days and skipped without the patient days. It bounds the sum
#' where rule 62 does not: a form whose antibiotic days go unrecorded has no
#' antibiotic bound but still this one, and a form whose antibiotic days
#' themselves stand above the patient days lets the substance days pass the
#' antibiotic days yet exceed the patient days. A pair this bound proves a
#' mistake is rule 63's own, not rule 54's, which leaves it whether rule 63
#' runs or not. Rule 55
#' flags a necrotizing enterocolitis, pneumonia or surgical site infection
#' form whose secondary-BSI item is Yes without a secondary-BSI organism,
#' and a necrotizing enterocolitis or pneumonia form with secondary-BSI
#' organisms under an item that is not Yes, `organisms` being their number;
#' an organism is a finding that names a concept, so a resistance or name
#' companion stored on its own counts as none, and an item never answered is
#' an answer other than Yes. Rule 56 flags a patient recorded as part of a
#' multiple birth whose number of infants at birth is below two; the number
#' counts every infant of the pregnancy, the patient included. It reads the
#' two patient attributes `multiple_birth` and `siblings`, which the import
#' fetches for its pass whatever `patient_columns` selects and drops again
#' unless selected (see [dhis2_dataset_options()]); a dataset validated
#' without them skips the rule. `siblings` is the number as stored; in the
#' import's `validationResults` it is `NA` wherever the attribute is left out of
#' `patient_columns` and so the returned patients do not carry it: the
#' selection decides, not the tier.
#'
#' Rule 57 flags a patient whose record holds neither a birth weight nor a
#' gestational age in either of its forms, the total gestation days or the
#' text in weeks and days, so that whether the infant is
#' eligible cannot be established. The registration form refuses such a
#' record in every department, one of the two being compulsory wherever the
#' other is empty, so one reaches the dataset around the form: imported
#' through the API, or registered before that requirement existed. It
#' records no context. It is not an eligibility rule:
#' the eligibility filter keeps such a patient for the pass rather than
#' remove it unreported, and the pass reports it under either setting of
#' `include_ineligible_patients`. A patient with one of the two values
#' recorded is not its concern: the eligibility filter judges that patient
#' on the value it has. A text that is not empty is a recorded gestational
#' age even in the wrong format, which rule 58 reports. Like rule 56 it
#' reads patient attributes, `birth_weight`, `total_gestation_days` and
#' `gest_age`, which the import fetches for its pass whatever
#' `patient_columns` selects; a dataset validated without them skips the
#' rule.
#'
#' Rule 58 flags a patient whose gestational-age text is not in the format
#' the registration form requires: two digits for the completed weeks, 20 to
#' 49, a plus sign, and one digit for the days, 0 to 6, with nothing before
#' or after, as in `25+4`. The form refuses any other text, so one reaches
#' the dataset around the form. An empty text is no text and not its
#' concern. `gest_age` is the text as stored; in the import's
#' `validationResults` it is `NA` wherever `"gestational_age"` is left out of
#' `patient_columns` and so the returned patients do not carry it: the
#' selection decides, not the tier. It is not an
#' eligibility rule, and it reads `gest_age` as rule 57 does.
#'
#' Rule 73 flags a patient with no recorded birth weight beside a recorded
#' gestational age, in either of its forms. The registration form of a site
#' outside the NeoDeco trial requires a birth weight only where the
#' gestational age is missing, so it records such a patient as the form
#' allows. The birth weight divides the reports: a patient without one falls
#' outside each birth-weight range and leaves the reports of those ranges,
#' while the overall report and the gestational-age reports keep it. The
#' Validation Report queries the missing value so the team can record it if
#' the infant has one; the query removes nothing, since these infants stay in
#' the surveillance. Rule 73 records no context and is a warning: the pass
#' keeps the patient. It reads the gestational age only to stay disjoint from
#' rule 57, which flags the record holding no gestational age either and is
#' an error: no patient is flagged by both. It reads the three patient
#' attributes rule 57 reads, which the import fetches for its pass whatever
#' `patient_columns` selects; a dataset validated without them skips the
#' rule.
#'
#' Rule 74 flags each day count a completed surveillance-end form leaves
#' blank among the eight the usage tables read, one finding per count, `count`
#' being the count's column name (`cvc_days`, `pvc_days`, `inv_days`,
#' `niv_days`, `ab_days`, `human_milk_days`, `probiotic_days` or
#' `kangaroo_care_days`). The form makes all eight compulsory, so a blank
#' reached the dataset around it: imported through the API, or from a form
#' completed before it asked for the count. A stated 0 is no blank, and
#' missing patient days are rule 18's, an error. The rule is a warning, whose
#' query lets the team complete the form: the pass keeps the patient, whose
#' other counts stand, while the usage and device-associated figures of the
#' blank count cannot count the stay, nor can those of any ventilatory support
#' without the days of either ventilation.
#'
#' Rule 75 flags each other compulsory answer that a completed form leaves blank
#' and that the analyses read, one finding per answer, `item` naming it by the
#' form's event type and the column of the form's table:
#' - `adm_type`, the admission type, without which rules 29, 33, and 37 count the
#'   stay from day of life 1, so that an infection on the third day of an older
#'   infant's stay leaves as an early one;
#' - `pro_main_procedure_code`, without which and without a side code the
#'   procedure counts nowhere, and voids the attribution of a surgical site
#'   infection in its window to an earlier procedure (see rules 70 to 72);
#' - `pro_wound_class`, `pro_implant` and `pro_primary_closure`, without which a
#'   procedure stands in no infection-risk stratum, the last two for a clean wound
#'   alone;
#' - `pro_implant` and `pro_revision_procedure`, whose blank the attribution of
#'   the surgical site infections takes for a No;
#' - `bsi_dev_ass` and `hap_dev_ass`, the device association of a sepsis or
#'   pneumonia, without which the infection counts for no device;
#' - `nec_sec_bsi`, `hap_sec_bsi` and `ssi_sec_bsi`, the follow-up for a secondary
#'   bloodstream infection, whose blank counts as "no follow-up";
#' - `hap_microbiological_test_result`, without which a pneumonia counts as not
#'   tested and the infectious agents from its respiratory tract for nothing;
#' - `ssi_infection_type`, without which a surgical site infection counts at no
#'   depth and as not tested;
#' - `ssi_infection_present`, whose blank is taken for a No, so that an infection
#'   present at surgery counts in the rate;
#' - `end_reason`, without which a death stays unknown to the surgical site
#'   infection rate and to rule 48.
#'
#' The forms make these answers compulsory, so a blank reached the dataset around
#' them, as one of rule 74 does. A stated No, 0, "not tested", or "no follow-up"
#' is an answer. The rule is a warning: the pass removes nothing for it, and the
#' query lets the team complete the form. The other compulsory answers, which no
#' figure reads, are not judged: the day of life on the infection forms, a
#' procedure's description, ASA score, duration, and endoscopic flag, and a
#' pneumonia's imaging findings and respiratory support.
#'
#' A completed form that stores no value, or infectious agents alone, has no row
#' in its table and leaves all its answers blank. Some figures and rules read a
#' missing row otherwise than a blank answer. For instance, a procedure without
#' one neither holds a surgical site infection in its window nor voids an
#' attribution; a surgical site infection without one stands in no surgical site
#' infection rate; and an admission form without one takes its stay out of every
#' import without `include_invalid_patients = TRUE`. An admission form that the
#' import's eligibility filter took out is not judged.
#'
#' Rules 59 to 61 hold a completed infection form to the case definition the
#' client checks when the form is completed and without which it refuses to
#' complete it, so a form they flag reached the dataset around that check:
#' imported through the API, completed before the check existed, or changed
#' after completion. They read the form as the client does: an item left
#' empty is not present, an empty `organisms_*` item reads as none identified,
#' and a form of which only infectious agents are stored reads every item as
#' empty. A form that is not completed is not judged. Rule 59 flags a sepsis
#' form that records no infectious agent in its three agent slots and does
#' not meet the clinical-sepsis definition: no positive culture, systemic
#' antibiotic therapy for five days or more initiated, and at least two
#' features of generalized infection, `findings` being their number, each
#' clinical sign present counting one and the laboratory findings one
#' together, however many are present. That includes a form that records
#' neither a negative culture nor an agent, which the client refuses only by
#' making the first agent mandatory while the culture is not recorded as
#' negative. An agent is a slot that names a
#' concept, "Not listed" included; a resistance or name companion stored on
#' its own records none. Rule 60 flags a necrotizing enterocolitis form that
#' records neither at least one imaging and one clinical finding nor at least
#' one surgical finding, with the three counts. Rule 61 flags a surgical site
#' infection form that does not meet the definition of the depth it records,
#' `infection_type` being that depth (1 superficial incisional, 2 deep
#' incisional, 3 organ/space). A form that records no depth is not flagged:
#' the client judges it against none of the three definitions, the depth
#' being a compulsory value of the form, whose blank rule 75 flags.
#'
#' Rules 64 and 65 compare a record's department with its stay's, and both
#' are warnings that remove nothing: the counts already answer to the stay's
#' department wherever the record was recorded, so what the two rules find
#' is a record the team will want to look at, not a misread figure. Rule 64
#' flags an event recorded under a department other than its stay's
#' (`event_department_key`, beside `enrollment_department_key`); an empty
#' side of the pair proves no difference, and the import leaves a side empty
#' where the department it names is not among the imported departments.
#' Rule 65
#' flags a patient whose own department differs from the department of every
#' stay of the patient that is not cancelled (`department_key`, beside
#' `enrollment_department_key`, one context row per stay): a cancelled stay
#' covers no department, and a patient whose record sits in the department
#' of one of its stays that are not cancelled stays silent even where
#' another stay sits elsewhere, which is what a transfer within the network
#' looks like; a patient with no stay that is not cancelled or without a
#' department of its own has nothing to compare. A period-limited import
#' makes the comparison on the stays it read before the period narrowed the
#' dataset, so a transfer within the network stays silent there too.
#'
#' Rules 70 to 72 report what the attribution of the surgical site infections
#' could not settle, and are warnings that remove nothing: the SSI form names
#' neither a procedure nor a site, so an SSI is attributed by date to the most
#' recent surgical procedure of the patient's record, in any of its stays,
#' whose follow-up window of 30 or 90 days holds it. A procedure recorded as a
#' revision ends the windows of the procedures before it. A procedure of the
#' same or a later date that has no code, or only codes that no procedure group
#' takes, voids the attribution where its own window would hold the SSI.
#' Rule 70 flags an SSI an earlier procedure's window
#' holds beside the one it is attributed to: the record cannot tell which
#' procedure opened the infected site, which an organ/space infection's
#' definition asks of it (`procedure_description`, `procedure_code`, one
#' context row per other holding procedure). Rule 71 flags an SSI two or more
#' procedures of the most recent date hold together — the rate counts it once,
#' in their group's row where they share a group and otherwise in the overall
#' row alone (`procedure_description`, `procedure_code`, one context row per
#' procedure of that date). Rule 72 flags an SSI no eligible procedure
#' receives although a procedure form holds it in its window: rule 19's error
#' condemns an infection no form holds at all, while an attribution voided by
#' a procedure whose codes no group takes or which carries no code, a form
#' holding nothing but needle punctures, an unplaced code, no code at all, or
#' a procedure on the date of death leaves this infection held yet
#' unattributable; it leaves the surgical-site-infection rate alone and counts
#' wherever else SSIs count (`procedure_description`, `procedure_code`,
#' `reason`, one context row per holding procedure). The `reason` says
#' which of these leaves the infection without a procedure: 1 `voided`,
#' 2 `ungrouped`, 3 `revision_closed_window`, 4 `procedure_on_death_date`,
#' 5 `puncture`: an attribution was voided, its codes would have let a
#' holding form take the infection, a revision closed the window, the
#' infection belongs with the surgery the date of death records, where
#' the infection is dated after the death the mark "present at surgery"
#' changes nothing and the infection's own date is the other thing to
#' check, or nothing but punctures hold it. Where several fit one
#' infection the lowest number of the five that holds stands: it names
#' what to look at first, and a repair of that procedure can bring the
#' finding back under another reason. The procedure the reason is about —
#' the most recent that fits, one off the date of death before one on it,
#' the lower key on one date — leads the finding's context rows, and the
#' revision that closed a window travels into them from outside the
#' holding forms when its own window reaches the infection no longer.
#' Findings stored by an earlier version carry the two procedure fields
#' without the `reason`, the holding forms oldest first. The SSI recorded as
#' present at the surgery on the date of death leaves with the procedure
#' placed there, and none of the three asks; where only a puncture stands on
#' that date, no pair forms: the infection is attributed to the most recent
#' earlier window that holds it, and only where no window does it is warning
#' 72's case.
#'
#' | Rules | Level | Context fields |
#' |---|---|---|
#' | 1 | `patient_key` | none |
#' | 2 | `enrollment_key` | none |
#' | 3 | `enrollment_key` | `enrolledAt`, `occurredAt` |
#' | 4 | `enrollment_key` | `admOccurredAt`, `endOccurredAt` |
#' | 5, 6 | `enrollment_key` | `status` |
#' | 7, 8, 9, 10, 11 | `event_key` | `enrollment_status`, `end_status`, and the form's own status as `bsi_status`, `nec_status`, `hap_status`, `pro_status` or `ssi_status` |
#' | 12, 13, 14, 15 | `event_key` | `enrolledAt`, `admOccurredAt` (missing when the stay has no admission date), `endOccurredAt` (missing when the stay has no surveillance-end date), and the event's date as `bsiOccurredAt`, `necOccurredAt`, `hapOccurredAt`, or `proOccurredAt` |
#' | 17 | `enrollment_key` | `enrolledAt_this`, `endOccurredAt_this`, `enrolledAt_other`, `endOccurredAt_other` — one finding for each enrolment of an overlapping pair, naming the other's dates, so each overlap appears once from either side and an enrolment that overlaps two others appears twice |
#' | 18 | `enrollment_key` | `patient_days`, `patient_days_calculated` |
#' | 19 | `event_key` | `infection_type` |
#' | 20 | `event_key` | `index`, `secondary_bsi`, `name` |
#' | 21 | `enrollment_key` | `ab_substance_days`, `ab_days` |
#' | 22, 23, 24 | `event_key` | `procedure_description`, `procedure_code` |
#' | 25, 26 | `enrollment_key` | none |
#' | 27, 31, 35, 39, 41 | `event_key` | `dol`, `dol_calc` |
#' | 28, 32, 36, 40, 42 | `event_key` | `los`, `los_calc` |
#' | 29, 33, 37 | `event_key` | `dol`, the day of life derived from the dates and the admission form, counted from 1; the stored `dol` beside `dol_calc` is rules 27, 31, 35, 39, and 41's |
#' | 30, 34, 38 | `event_key` | `dos`, the day of the stay derived from the dates, counted from 1; the stored `los` beside `los_calc` is rules 28, 32, 36, 40, and 42's |
#' | 43 | `enrollment_key` | `enrolledAt`, `days_open` |
#' | 44 | `enrollment_key` | `enrolledAt`, `days_open`, `status` |
#' | 45, 46 | `enrollment_key` | `dol` |
#' | 47 | `enrollment_key` | `type`, `enrolledAt`, `enrolledAt_previous` |
#' | 48 | `enrollment_key` | `enrolledAt`, `death_date` |
#' | 49 | `event_key` | `occurredAt`, `occurredAt_previous`, `days_between` |
#' | 50 | `event_key` | `device`, `device_days` |
#' | 51 | `enrollment_key` | `count`, `days`, `patient_days` — one finding per count that exceeds the patient days |
#' | 52 | `enrollment_key` | `index`, `substance_code`, `substance`, `days` — one finding per slot |
#' | 53 | `enrollment_key` | `index`, `substance_code`, `substance`, `days`, `ab_days`, `patient_days` — one finding per slot |
#' | 54 | `enrollment_key` | `substance_code`, `substance`, `index`, `index_other`, `days`, `days_other`, `ab_days`, `substance_days` — one finding per pair of slots |
#' | 55 | `event_key` | `sec_bsi`, `organisms` |
#' | 56 | `patient_key` | `siblings` |
#' | 57 | `patient_key` | none |
#' | 58 | `patient_key` | `gest_age` |
#' | 59 | `event_key` | `findings` |
#' | 60 | `event_key` | `imaging_count`, `clinical_count`, `surgical_count` |
#' | 61 | `event_key` | `infection_type` |
#' | 62 | `enrollment_key` | `substance_code`, `substance`, `substance_days`, `ab_days` — one finding per substance and form |
#' | 63 | `enrollment_key` | `substance_code`, `substance`, `substance_days`, `patient_days` — one finding per substance and form |
#' | 64 | `event_key` | `event_department_key`, `enrollment_department_key` — one finding per drifted event |
#' | 65 | `patient_key` | `department_key`, `enrollment_department_key` — one finding per patient, one row per stay |
#' | 66 | `event_key` | `wound_class`, `procedure_code` — the code whose tract the class I wound on the form contradicts |
#' | 67 | `event_key` | `procedure_code` — the approach code that places the procedure alone |
#' | 68 | `event_key` | `procedure_code` — the code no group takes, or whose group the partners queried |
#' | 69 | `event_key` | `procedure_description`, `procedure_code` — the percutaneous drainage the procedure carries |
#' | 70 | `event_key` | `procedure_description`, `procedure_code` — one row per procedure whose window also holds the infection, besides the one it is attributed to |
#' | 71 | `event_key` | `procedure_description`, `procedure_code` — one row per procedure of the most recent date holding the infection |
#' | 72 | `event_key` | `procedure_description`, `procedure_code`, `reason` — one row per procedure form whose window holds the infection, the procedure the reason is about first |
#' | 73 | `patient_key` | none |
#' | 74 | `enrollment_key` | `count` — one finding per blank count |
#' | 75 | `event_key` | `item` — one finding per blank answer |
#'
#' @family validation
#' @export
validate <- function(x, rules = NULL, exceptions = NULL, as_of = NULL)
{
  check_neoipcr_ds(x)
  # Rules 20, 52 to 54, 59, 62, and 63 read the slot of an infectious agent or
  # a substance, rule 20 the free-text name as well, and the drop of deleted
  # records below the `deleted` column of the enrolments and events; only the
  # "full" event and enrolment tiers carry these. The patient tier may stand at
  # "pseudo": the rules reach the patient through its key, and a patient-level
  # rule skips where a pseudonymized read leaves out the attribute it reads.
  assert_options_for(x, required = list(
    include_patient    = c("pseudo", "full"),
    include_enrollment = "full",
    include_event      = "full"
  ), fn_name = "validate")

  # The pass reads deletions from each entity's `deleted` column, which the
  # pseudonymized patient tier does not carry: a patient read at "pseudo" hides a
  # deleted patient from every rule, so the pass cannot promise it judges no
  # deleted record. Refuse the shape it cannot clean rather than judge a deleted
  # patient unseen; `assert_options_for()` allows "pseudo" for the other rules, so
  # this is asked here, where the deletion is read. Enrolments and events are
  # required full, so their `deleted` column is always present to drop by.
  if (isTRUE(x$metadata$dataset_options$include_deleted) &&
      !"deleted" %in% names(x$patients))
    rlang::abort(
      c(gettext(
        "`validate()` reads deleted records from the patient table, which the pseudonymized patient tier does not carry."),
        "i" = gettextf(
          "Re-import via %s with %s at %s, or with %s unset.",
          "`import_dhis2(dhis2_dataset_options(...))`",
          "`include_patient`", "`\"full\"`", "`include_deleted`")),
      class = "neoipcr_unmet_import_options")

  # The pass judges no deleted record: every deleted patient, enrolment, and
  # event, with the records keyed to them, leaves the working copy the rules
  # run on. The import's wide and narrow passes drop them before this point; a
  # direct call needs the same, so a dataset kept with `include_deleted`
  # answers as one imported without it.
  x <- .drop_deleted_records(x)
  # Nor does it judge a cancelled stay or build on one: these leave the copy here,
  # once for every rule, so that a dataset that holds them answers as one whose
  # import read them and left them out.
  x <- .drop_cancelled_records(x)

  ids <- validation_rule_ids()
  if (!is.null(rules)) {
    if (!is.numeric(rules) || anyNA(rules) || !.whole_or_na(rules))
      rlang::abort(
        gettextf("%s must be a vector of whole numbers naming validation rules.", "`rules`"),
        class = "neoipcr_unknown_validation_rule")
    rules <- as.integer(rules)
    unknown <- setdiff(rules, ids)
    if (length(unknown) > 0L)
      rlang::abort(c(
        gettextf("%s names validation rules that do not exist.", "`rules`"),
        x = if (length(unknown) == 1L)
              gettextf("Unknown rule id: %s.", unknown)
            else
              gettextf("Unknown rule ids: %s.", paste(unknown, collapse = ", ")),
        i = gettextf("The rules are numbered %d to %d; see %s.",
                     min(ids), max(ids), "`validation_rule_ids()`")),
        class = "neoipcr_unknown_validation_rule")
  }
  exceptions <- .exceptions_in_key_form(x, exceptions)

  # A rule returns `NULL` when it cannot run for want of a column the dataset
  # does not hold; it has logged that, but a caller reporting which rules a
  # result rests on needs the ids, so the rules that ran and those that did
  # not ride along as attributes.
  selected <- Filter(\(r) is.null(rules) || r$id %in% rules, validation_rules)
  # The reference date is resolved only when a dated rule is selected, so a
  # dataset without one still runs a selection that leaves those rules out.
  .check_as_of(as_of)
  dated <- vapply(selected, \(r) isTRUE(r$dated), logical(1))
  if (any(dated))
    as_of <- .reference_date(x, as_of)
  run <- function(rule, exceptions)
    if (isTRUE(rule$dated)) rule$fun(x, exceptions, as_of) else rule$fun(x, exceptions)
  results  <- lapply(selected, run, exceptions = exceptions)
  ran      <- !vapply(results, is.null, logical(1))
  findings <- .bind_findings(results, x)

  # A finding carries the fields its rule's registry entry declares — the
  # contract a consumer's sentences are written against — so a drift
  # between a rule and its declaration surfaces here, not in a document.
  .assert_declared_context(findings, validation_rule_context_fields())

  # The findings the list exempted are the ones its rules make without it
  # and not with it, so the rules it names run again, those that ran: a
  # skipped rule would only skip, and log so, a second time.
  named <- Filter(\(r) r$id %in% exceptions$rule_id, selected[ran])
  exempted <- if (length(named) == 0L) findings[0L, ] else
    dplyr::anti_join(
      .bind_findings(lapply(named, run, exceptions = .exception_keys()), x),
      findings,
      dplyr::join_by("rule_id", "patient_key", "enrollment_key", "event_key"))

  selected_ids <- vapply(selected, \(r) r$id, integer(1))
  attr(findings, "rules_run") <- unname(selected_ids[ran])
  attr(findings, "rules_skipped") <- unname(selected_ids[!ran])
  attr(findings, "findings_exempted") <- exempted
  findings
}

# The rules' results bound into one tibble of the finding shape. The shape is
# the same whatever ran: `bind_rows()` takes its class, grouping and column
# types from the first rule's result, so the results are bound onto a plain
# template instead, and a rule that skips itself, records no context or
# returns a grouped tibble, or a selection that flags nothing, still yields
# exactly these five columns with integer keys.
.bind_findings <- function(results, x)
{
  template <- tibble::tibble(
    rule_id        = integer(),
    patient_key    = integer(),
    enrollment_key = integer(),
    event_key      = integer(),
    context        = list())
  dplyr::bind_rows(template, dplyr::ungroup(dplyr::bind_rows(results))) |>
    dplyr::mutate(dplyr::across(
      c("rule_id", "patient_key", "enrollment_key", "event_key"),
      as.integer)) |>
    finalize_to_schema(
      validation_finding_atoms, x$metadata$dataset_options)
}

# Refuse findings whose context fields are not the ones `declared` names for
# their rule, `declared` being a list by rule id as
# `validation_rule_context_fields()` returns it.
.assert_declared_context <- function(findings, declared)
{
  fields_of <- function(context)
    if (is.null(names(context))) character() else names(context)
  undeclared <- purrr::map2_lgl(
    findings$rule_id, findings$context,
    \(id, context) !setequal(fields_of(context), declared[[as.character(id)]]))
  if (any(undeclared))
    rlang::abort(c(
      "A validation rule recorded context fields its registry entry does not declare.",
      x = sprintf("Rule(s): %s.",
                  paste(sort(unique(findings$rule_id[undeclared])), collapse = ", "))),
      .internal = TRUE)
  invisible(findings)
}
