# Fixture builders for the SSI attribution core (R/ssi-attribution.R), the
# validation rules that rest on it, and the SSI rate table: used by
# test-ssi-attribution.R, the tests of warnings 70 to 72 in
# test-validation-rules-surgical.R, and the SSI rate table's numerator,
# exclusions, and cancelled-stay tests (test-calc-*-ssi*.R).

attrib_ssi_type <- function(x)
  factor(x, levels = c("1", "2", "3"))

attrib_event_status <- function(x)
  factor(x, levels = c("ACTIVE", "COMPLETED", "VISITED", "SCHEDULE",
                       "OVERDUE", "SKIPPED"))

attrib_enrollment_status <- function(x)
  factor(x, levels = c("ACTIVE", "COMPLETED", "CANCELLED"))

# One patient's record as the attribution sees it: `procedures` holds one
# list per surgery form (its day, main and side codes, revision and implant
# flags, description, and the enrolment it stands on), `ssis` one list per
# SSI form (its day, infection type, infection-present flag, and
# enrolment), and `death` is a vector of days of completed surveillance-end
# forms recording death (or the reason `end_reason` names), each form standing on
# the stay `end_enrollment`
# names for it — so where `death` names several days, `end_enrollment`
# names one stay per form, as the stage holds no more than one end form
# per stay. Event keys run over
# the surgery forms first (1..k), then the SSI forms, then the end forms.
# The date origin is 2024-01-01, so a day is its offset from it.
attrib_procedure <- function(day = 0L, main = "PAM.MK.AA",
                             side1 = NA_character_, side2 = NA_character_,
                             revision = FALSE, implant = FALSE,
                             description = "Test procedure",
                             enrollment = 1L)
  list(day = day, main = main, side1 = side1, side2 = side2,
       revision = revision, implant = implant, description = description,
       enrollment = enrollment)

attrib_ssi <- function(day = 10L, type = "1", present = FALSE,
                       enrollment = 1L)
  list(day = day, type = type, present = present, enrollment = enrollment)

attrib_ds <- function(procedures = list(), ssis = list(), death = NULL,
                      n_enrollments = 1L, enrollment_st = NULL,
                      event_st = NULL, end_enrollment = 1L, end_reason = "2") {
  pro <- lapply(procedures, function(p)
    modifyList(list(day = 0L, main = "PAM.MK.AA", side1 = NA_character_,
                    side2 = NA_character_, revision = FALSE, implant = FALSE,
                    description = "Test procedure", enrollment = 1L), p))
  ssi <- lapply(ssis, function(s)
    modifyList(list(day = 10L, type = "1", present = FALSE,
                    enrollment = 1L), s))
  n_pro <- length(pro)
  n_ssi <- length(ssi)
  n_end <- length(death)
  n <- n_pro + n_ssi + n_end
  if (is.null(event_st)) event_st <- rep("COMPLETED", n)
  if (is.null(enrollment_st)) enrollment_st <- rep("COMPLETED", n_enrollments)
  make_test_ds(
    patients = make_test_patients(1),
    enrollments = make_test_enrollments(n_enrollments,
      patient_keys = rep(1L, n_enrollments),
      status = attrib_enrollment_status(enrollment_st)),
    events = make_test_events(n,
      enrollment_keys = c(vapply(pro, `[[`, integer(1), "enrollment"),
                          vapply(ssi, `[[`, integer(1), "enrollment"),
                          if (n_end) rep_len(end_enrollment, n_end)),
      patient_keys = rep(1L, n),
      event_type_keys = c(rep("pro", n_pro), rep("ssi", n_ssi),
                          if (n_end) rep("end", n_end)),
      occurredAt = as.Date("2024-01-01") +
        c(vapply(pro, `[[`, integer(1), "day"),
          vapply(ssi, `[[`, integer(1), "day"),
          if (n_end) as.integer(death)),
      status = attrib_event_status(event_st)),
    surgeryData = if (n_pro)
      make_test_surgery_data(seq_len(n_pro),
        main_procedure_code   = vapply(pro, `[[`, character(1), "main"),
        side_procedure_code_1 = vapply(pro, `[[`, character(1), "side1"),
        side_procedure_code_2 = vapply(pro, `[[`, character(1), "side2"),
        revision_procedure    = vapply(pro, `[[`, logical(1), "revision"),
        implant               = vapply(pro, `[[`, logical(1), "implant"),
        procedure_description = vapply(pro, `[[`, character(1), "description"))
      else
        make_test_surgery_data(integer(0)),
    ssiData = if (n_ssi)
      make_test_ssi_data(n_pro + seq_len(n_ssi),
        infection_type    = attrib_ssi_type(vapply(ssi, `[[`, character(1), "type")),
        infection_present = vapply(ssi, `[[`, logical(1), "present"))
      else
        make_test_ssi_data(integer(0)),
    surveillanceEndData = if (n_end)
      make_test_surveillance_end_data(
        n_pro + n_ssi + seq_len(n_end),
        reason = factor(rep(end_reason, n_end), levels = c("1", "2")))
      else
        make_test_surveillance_end_data(integer(0)))
}

# One row of the stored SSI attribution slot, for a dataset assembled by hand.
# It carries every column the stored slot has, the shared verdict (group,
# stratum, remainder) and the patient's stored death date included, as a stored
# row written by the import does. Each defaults to the value a row that names no
# placement holds — the shared verdict `NA`, the death date `NA`, and the
# attributed-outside flag `FALSE` — and a test overrides one when it means to
# exercise that stored placement. The slot is
# part of the persisted dataset format,
# so a test may build it as an input the way it builds any other stored
# member. `day` and `attributed_day` are the SSI's and the attributed
# procedure's offsets from the same 2024-01-01 origin `attrib_ds()` uses;
# `flagged` holds the rule ids the import found against the SSI form; the
# form fields and the named-agent flags stand where the form recorded them,
# and `named_agent_keys` holds the infectious-agent codes of the form's
# findings with `named_agent_secondary` saying, per code, whether the finding
# stood in the form's secondary-BSI slot — both parallel to one another.
attrib_slot_row <- function(event_key, day, attributed_key,
                            attributed_day = day, patient_key = 1L,
                            type = "1", present = FALSE,
                            sec_bsi = NULL, organisms_superf = NULL,
                            named_agent = FALSE, named_own_agent = FALSE,
                            named_sec_agent = FALSE,
                            named_agent_keys = NULL,
                            named_agent_secondary = NULL,
                            eligible = TRUE, flagged = integer(),
                            voided = FALSE,
                            from_other_period = TRUE) {
  # A blank item is `NA`, not no rows: an empty factor here would make the
  # one row shrink to none, as the size-1 columns recycle down to it.
  yes_no <- \(v) factor(if (is.null(v)) NA_character_ else as.character(v),
                        levels = c("1", "0", "-1"))
  date <- as.Date("2024-01-01") + day
  tibble::tibble(
    patient_key = as.integer(patient_key),
    event_key = as.integer(event_key),
    occurredAt = date,
    infection_type = attrib_ssi_type(type),
    infection_present = present,
    sec_bsi = yes_no(sec_bsi),
    organisms_superf = yes_no(organisms_superf),
    organisms_deep = yes_no(NULL),
    organisms_organ = yes_no(NULL),
    named_agent = named_agent,
    named_own_agent = named_own_agent,
    named_sec_agent = named_sec_agent,
    named_agent_keys = list(as.integer(named_agent_keys)),
    named_agent_secondary = list(as.logical(named_agent_secondary)),
    held_by_form = TRUE,
    form_holder_keys = list(as.integer(attributed_key)),
    holder_keys = list(as.integer(attributed_key)),
    attributed_key = as.integer(attributed_key),
    attributed_date = as.Date("2024-01-01") + attributed_day,
    same_date_keys = list(as.integer(attributed_key)),
    other_holder_keys = list(integer(0)),
    voided = voided,
    voided_by_key = NA_integer_,
    eligible = eligible,
    attributed_is_death_procedure = FALSE,
    patient_death_date = as.Date(NA),
    shared_group = factor(NA_character_, levels = .procedure_group_levels),
    shared_stratum = factor(NA_character_, levels = .ssi_stratum_levels),
    all_in_remainder = FALSE,
    flagged_rule_ids = list(as.integer(flagged)),
    from_other_period = from_other_period,
    attributed_outside_period = FALSE)
}

# A full-tier dataset the cells build, so that only a lowered import option can
# refuse it: the guard sits ahead of the cache and the hierarchy check. Both SSI
# rate editions test their tier guard by lowering one option of this dataset.
ssi_guard_ds <- function() {
  make_test_ds(
    patients = make_test_patients(1),
    enrollments = make_test_enrollments(1),
    events = make_test_events(
      n = 9, enrollment_keys = rep(1L, 9), patient_keys = rep(1L, 9),
      event_type_keys = c(rep("pro", 5), rep("ssi", 4)),
      occurredAt = as.Date("2024-01-01") +
        c(5L, 5L, 5L, 20L, 60L, 10L, 10L, 25L, 65L),
      enrollment_department_key = rep(1L, 9)),
    surgeryData = make_test_surgery_data(
      1:5,
      main_procedure_code = c("PAK.FC.AA", "PAK.FC.AA", "PAK.FC.AA",
                              "PAK.FC.AA", "PAM.MK.AA"),
      wound_class       = factor(c("2", "2", "2", "1", "1"),
                                 levels = c("1", "2", "3", "4")),
      primary_closure   = c(TRUE, TRUE, TRUE, FALSE, FALSE),
      implant           = rep(FALSE, 5)),
    ssiData = make_test_ssi_data(
      6:9, infection_type = attrib_ssi_type(c("1", "1", "2", "3")),
      infection_present = rep(FALSE, 4)))
}
