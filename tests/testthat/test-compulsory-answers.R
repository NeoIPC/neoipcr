# Tests that hold the answers rule 75 asks for to the program's metadata and to
# the analyses: a rule asks for every answer that the metadata make compulsory,
# but for those that no calculation reads, and each answer rule 75 asks for moves
# a figure where it is blank or, for the admission type, what the import's
# validation pass removes.

answer_tables <- c(
  adm = "admissionData", pro = "surgeryData", bsi = "sepsisData", nec = "necData",
  hap = "pneumoniaData", ssi = "ssiData", end = "surveillanceEndData")

# The table and the column of an answer that is named as rule 75 names it, by the
# form's event type and the column (`bsi_dev_ass`).
answer_table <- function(answer) answer_tables[[substr(answer, 1L, 3L)]]
answer_column <- function(answer) substring(answer, 5L)

# The compulsory answers of the NeoIPC Core program.
compulsory_answers <- function() {
  stages <- jsonlite::fromJSON(
    read_fixture_text("compulsory-answers.json"), simplifyVector = FALSE)$programStages
  stage_names <- vapply(.tier_stages, \(stage) stage[["name"]], character(1))
  unlist(lapply(stages, \(stage) {
    type <- names(stage_names)[match(stage$name, stage_names)]
    columns <- neoipcr:::schema_codes(
      neoipcr:::event_data_cols_for(type), dhis2_dataset_options(include_event = "full"))
    codes <- vapply(columns, \(column) .tier_item_code(type, column), character(1))
    asked <- vapply(
      stage$programStageDataElements, \(element) element$dataElement$code, character(1))
    paste(type, columns[match(asked, codes)], sep = "_")
  }))
}

# The answers rule 75 asks for.
asked_answers <- function()
  unlist(purrr::imap(neoipcr:::.compulsory_answers, \(answers, type)
    paste(type, answers, sep = "_")), use.names = FALSE)

# The compulsory answers that no rule asks for, since no calculation and no
# removal reads them.
unread_answers <- c(
  "bsi_dol", "nec_dol", "hap_dol", "ssi_dol",
  "pro_procedure_description", "pro_asa_score", "pro_duration",
  "pro_endoscopic_procedure",
  "hap_imaging_findings", "hap_respiratory_support")

# A network whose figures read every answer: the sound stays of its departments,
# and beside them a revision that ends the follow-up of an earlier procedure with
# an implant before a late infection, an infection present at surgery, and a
# procedure on the date of death. The import runs no validation pass, so the
# attribution of the surgical site infections is calculated from the forms.
answered_network <- function() {
  procedure <- function(day, implant = FALSE, revision = FALSE)
    tier_form("pro", day, los = day - 1L, dol = day,
              main_procedure_code = "PAM.MK.AA", procedure_description = "A procedure",
              asa_score = "2", wound_class = "1", duration = 60L,
              endoscopic_procedure = TRUE, implant = implant,
              primary_closure = TRUE, revision_procedure = revision)
  infection <- function(day, present = FALSE)
    tier_form("ssi", day, los = day - 1L, dol = day, infection_type = "2",
              sec_bsi = "0", infection_present = present, organisms_deep = "0",
              purulent_drainage_deep = TRUE)
  import_tier(
    tier_opts("full", include_invalid_patients = TRUE),
    tier_fixtures(c(.tier_sound_stays(), list(
      tier_stay("REVISED", 1L, "2024-01-02", 58L, procedure(2L, implant = TRUE),
                procedure(6L, revision = TRUE), infection(50L)),
      tier_stay("PRESENT", 2L, "2024-01-02", 20L, procedure(4L),
                infection(4L, present = TRUE)),
      tier_stay("DIED", 3L, "2024-01-02", 20L, procedure(20L),
                end = list(reason = "2"))))))
}

test_that("a rule asks for every compulsory answer but those no figure reads", {
  day_counts <- paste0(
    "end_", c("patient_days", neoipcr:::exposure_factor_day_columns))
  sorted <- c(asked_answers(), day_counts, unread_answers)
  expect_identical(anyDuplicated(sorted), 0L)
  expect_setequal(compulsory_answers(), sorted)
})

test_that("each answer rule 75 asks for moves a figure where it is blank", {
  # The table that shows it, one of them where the answer moves several.
  shown_by <- list(
    pro_main_procedure_code         = get_surgery_rate_table,
    pro_wound_class                 = get_ssi_rate_table,
    pro_implant                     = get_ssi_rate_table,
    pro_primary_closure             = get_ssi_rate_table,
    pro_revision_procedure          = get_ssi_rate_table,
    bsi_dev_ass                     = get_dev_ass_incidence_density_rate_table,
    nec_sec_bsi                     = get_secondary_bsi_rate_table,
    hap_dev_ass                     = get_dev_ass_incidence_density_rate_table,
    hap_sec_bsi                     = get_secondary_bsi_rate_table,
    hap_microbiological_test_result = get_infectious_agent_detection_rate_per_inf_type_table,
    ssi_infection_type              = get_infectious_agent_detection_rate_per_inf_type_table,
    ssi_sec_bsi                     = get_secondary_bsi_rate_table,
    ssi_infection_present           = get_ssi_rate_table,
    end_reason                      = get_ssi_rate_table)
  # The admission type acts through the validation pass alone, which the test of
  # the import holds.
  expect_setequal(names(shown_by), setdiff(asked_answers(), "adm_type"))
  ds <- answered_network()
  for (answer in names(shown_by)) {
    table <- shown_by[[answer]]
    blank <- ds
    blank[[answer_table(answer)]][[answer_column(answer)]][] <- NA
    answered <- table(ds, use_cache = FALSE)
    # The table is the same each time it is calculated, so that a difference is
    # the blank's.
    expect_identical(table(ds, use_cache = FALSE), answered, label = answer)
    expect_false(identical(table(blank, use_cache = FALSE), answered), label = answer)
  }
})

test_that("no calculation reads a compulsory answer that no rule asks for", {
  # The columns are taken out rather than blanked, so that a calculation that
  # reads one fails also where the figure it reads it for is withheld, as most
  # are in a small network's edition of a class or a range. The admission type
  # stands among them, since it moves no figure of its own.
  ds <- answered_network()
  without <- ds
  for (answer in c(unread_answers, "adm_type")) {
    expect_true(answer_column(answer) %in% names(without[[answer_table(answer)]]))
    without[[answer_table(answer)]][[answer_column(answer)]] <- NULL
  }
  calculations <- list(
    department = calculate_department_data,
    reference  = calculate_unwithheld_reference_data,
    class      = \(x, ...) calculate_unwithheld_reference_data(
      x, edition = list(birth_weight_from = 500L, birth_weight_to = 999L), ...),
    range      = \(x, ...) calculate_unwithheld_reference_data(
      x, edition = list(gestational_age_from = 28L, gestational_age_to = 31L), ...))
  for (name in names(calculations)) {
    figures <- lapply(list(ds, without), \(x) {
      calculated <- calculations[[name]](x, use_cache = FALSE)
      calculated$metadata$calculated <- NULL
      calculated
    })
    for (slot in names(figures[[1L]]))
      expect_identical(figures[[2L]][[slot]], figures[[1L]][[slot]],
                       label = paste(name, slot))
    # Every table over all infants holds a figure, so that no comparison rests on
    # an empty one.
    if (name %in% c("department", "reference"))
      for (table in grep("_table$", names(figures[[1L]]), value = TRUE))
        expect_true(
          any(vapply(Filter(is.numeric, figures[[1L]][[table]]),
                     \(column) any(column > 0, na.rm = TRUE), logical(1))),
          label = paste(name, table))
  }
})

test_that("a validated import warns of each blank answer and keeps the patient", {
  # A sepsis on the third day of the stay of an infant admitted on day of life 19.
  # Without the admission's type, the onset rule takes the stay to begin on day of
  # life 1 and removes the infection as an early one; the warning names the cause.
  sepsis <- function(...)
    tier_form("bsi", 3L, los = 2L, dol = 21L, agents = list(list(1L, 9L)), ...)
  untyped <- function(stay) {
    stay$forms[[1L]] <- tier_form("adm", 1L, dol = 19L)
    stay
  }
  procedure <- tier_form(
    "pro", 4L, los = 3L, dol = 4L, main_procedure_code = "PAM.MK.AA",
    procedure_description = "A procedure", implant = FALSE, revision_procedure = FALSE)
  stays <- list(
    tier_stay("TYPED", 1L, "2024-01-02", 20L, sepsis(dev_ass = "0"), readmitted_on = 19L),
    untyped(tier_stay("UNTYPED", 1L, "2024-01-02", 20L, sepsis(dev_ass = "0"))),
    tier_stay("DEVICE", 2L, "2024-01-02", 20L, sepsis(), readmitted_on = 19L),
    tier_stay("PROCEDURE", 3L, "2024-01-02", 20L, procedure),
    # The same form on a cancelled stay.
    tier_stay("CANCELLED", 4L, "2024-01-02", 20L, procedure, status = "CANCELLED"))
  for (tier in c("full", "pseudo")) {
    ds <- import_tier(
      tier_opts(tier, include_invalid_patients = FALSE,
                include_incomplete = c("enrollments", "events"),
                include_cancelled_enrollments = TRUE),
      tier_fixtures(stays))
    blank <- ds$validationResults[ds$validationResults$rule_id == 75L, ]
    expect_setequal(
      vapply(blank$context, \(context) context$item, character(1)),
      c("adm_type", "bsi_dev_ass", "pro_wound_class", "pro_primary_closure"))
    # Every patient stays, and of the infections only the one that counts as early
    # without its admission's type leaves.
    expect_equal(nrow(ds$patients), length(stays))
    expect_equal(nrow(ds$sepsisData), 2L)
    early <- ds$validationResults[ds$validationResults$rule_id == 29L, ]
    expect_equal(early$patient_key, blank$patient_key[
      vapply(blank$context, \(context) context$item == "adm_type", logical(1))])
    # Two blank answers of one form count the form once.
    counted <- ds$validationSummary[ds$validationSummary$rule_id %in% 75L, ]
    expect_equal(as.character(counted$record_kind), "events")
    expect_equal(counted$n_warned, 3L)
    expect_equal(counted$n_removed, 0L)
  }
})

# Stays whose admission form the eligibility filter meets: of an infant
# transferred on day of life 130 and on day 120, one stored on day 130 without its
# type, and a completed form that stores nothing.
late_admissions <- function() {
  admitted <- function(patient, dept, form) {
    stay <- tier_stay(patient, dept, "2024-01-02", 20L)
    stay$forms[[1L]] <- form
    stay
  }
  list(
    admitted("LATE", 1L, tier_form("adm", 1L, type = "3", dol = 130L)),
    admitted("LAST", 2L, tier_form("adm", 1L, type = "3", dol = 120L)),
    admitted("LATE_UNTYPED", 3L, tier_form("adm", 1L, dol = 130L)),
    admitted("EMPTY", 4L, tier_form("adm", 1L)))
}

# The patients, by their ids, whose admission form the findings of rule 75 call
# untyped.
untyped_patients <- function(findings, ds) {
  findings <- findings[findings$rule_id == 75L, ]
  untyped <- vapply(findings$context, \(context) context$item == "adm_type", logical(1))
  sort(as.character(ds$patients$patient_id[
    match(findings$patient_key[untyped], ds$patients$patient_key)]))
}

test_that("an admission form the eligibility filter takes out is no form without an answer", {
  fixtures <- tier_fixtures(late_admissions())
  opts <- function(...) tier_opts(
    "full", patient_columns = c("id", "birth_weight", "gestational_age"), ...)

  # The dataset that keeps what the pass would remove, judged afterwards: under
  # the default eligibility, the forms of day 130 are gone and their events are
  # not, and only the form that stores nothing leaves its answer blank.
  kept <- import_tier(opts(include_invalid_patients = TRUE), fixtures)
  expect_equal(nrow(kept$enrollments), 4L)
  expect_equal(untyped_patients(neoipcr::validate(kept), kept), "PAT_EMPTY")
  filtered <- kept$events$enrollment_key[
    match(kept$filteredAdmissions$event_key, kept$events$event_key)]
  expect_setequal(
    as.character(kept$patients$patient_id[match(
      kept$enrollments$patient_key[match(filtered, kept$enrollments$enrollment_key)],
      kept$patients$patient_key)]),
    c("PAT_LATE", "PAT_LATE_UNTYPED"))

  # With the ineligible patients asked for, the late form without its type stays
  # and is one that lacks it.
  all_ages <- import_tier(
    opts(include_invalid_patients = TRUE, include_ineligible_patients = TRUE), fixtures)
  expect_equal(untyped_patients(neoipcr::validate(all_ages), all_ages),
               c("PAT_EMPTY", "PAT_LATE_UNTYPED"))
  expect_null(all_ages$filteredAdmissions)

  # The import's own pass finds the same at both tiers and counts it. It drops
  # the stays without an admission form, so that no event of a filtered form is
  # left to name.
  for (tier in c("full", "pseudo")) {
    passed <- import_tier(tier_opts(tier, include_invalid_patients = FALSE), fixtures)
    counted <- passed$validationSummary[passed$validationSummary$rule_id %in% 75L, ]
    expect_equal(counted$n_warned, 1L)
    expect_equal(nrow(passed$enrollments), 1L)
    expect_equal(nrow(passed$filteredAdmissions), 0L)
    passed <- import_tier(
      tier_opts(tier, include_invalid_patients = FALSE,
                include_ineligible_patients = TRUE), fixtures)
    counted <- passed$validationSummary[passed$validationSummary$rule_id %in% 75L, ]
    expect_equal(counted$n_warned, 2L)
  }
})
