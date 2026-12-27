# Tests for R/validation.R — validate() orchestrator and validation_rules registry.

test_that("validation_rules registry gives every rule an id, a level and a function", {
  expect_equal(length(neoipcr:::validation_rules), 74L)
  for (entry in neoipcr:::validation_rules) {
    expect_true(all(c("id", "level", "fun") %in% names(entry)))
    expect_true(is.integer(entry$id))
    expect_true(entry$level %in% c("patient", "enrollment", "event"))
    # A rule is an error unless the registry marks it as a warning.
    expect_true(is.null(entry$severity) || identical(entry$severity, "warning"))
    # An event-level rule names the event types it concerns; an
    # enrolment-level rule names the form its finding is shown on, or none;
    # the patient-level rule names none.
    if (entry$level == "event")
      expect_true(length(entry$event_types) > 0L)
    if (entry$level == "enrollment")
      expect_true(length(entry$event_types) <= 1L)
    if (entry$level == "patient")
      expect_false("event_types" %in% names(entry))
    expect_true(all(entry$event_types %in% neoipcr:::.exception_event_types))
    expect_true(is.function(entry$fun))
  }
  levels <- neoipcr:::.rule_levels()
  expect_equal(unname(levels["1"]), "patient")
  expect_equal(unname(levels["3"]), "enrollment")
  expect_equal(unname(levels["12"]), "event")
  expect_equal(neoipcr:::.rule_event_types(20L), c("bsi", "nec", "hap", "ssi"))
  # The enrolment-level rules that compare a form name it; the ones that
  # compare enrolments alone name none.
  expect_equal(neoipcr:::.rule_event_types(5L), "adm")
  expect_equal(neoipcr:::.rule_event_types(18L), "end")
  expect_null(neoipcr:::.rule_event_types(17L))
  expect_null(neoipcr:::.rule_event_types(25L))
  expect_null(neoipcr:::.rule_event_types(43L))
  expect_equal(neoipcr:::.rule_event_types(44L), "end")
  expect_equal(neoipcr:::.rule_event_types(45L), "adm")
  expect_null(neoipcr:::.rule_event_types(48L))
  expect_equal(neoipcr:::.rule_event_types(49L), c("bsi", "nec", "hap", "ssi"))
  expect_equal(neoipcr:::.rule_event_types(50L), c("bsi", "hap"))
  expect_equal(neoipcr:::.rule_event_types(51L), "end")
  expect_equal(neoipcr:::.rule_event_types(55L), c("nec", "hap", "ssi"))
  expect_null(neoipcr:::.rule_event_types(56L))
  expect_equal(unname(levels["57"]), "patient")
  expect_null(neoipcr:::.rule_event_types(57L))
  expect_equal(unname(levels["58"]), "patient")
  expect_null(neoipcr:::.rule_event_types(58L))
  # The definition rules each concern the one form whose definition they
  # hold it to.
  expect_equal(unname(levels[c("59", "60", "61")]), rep("event", 3L))
  expect_equal(neoipcr:::.rule_event_types(59L), "bsi")
  expect_equal(neoipcr:::.rule_event_types(60L), "nec")
  expect_equal(neoipcr:::.rule_event_types(61L), "ssi")
  expect_equal(unname(levels["62"]), "enrollment")
  expect_equal(neoipcr:::.rule_event_types(62L), "end")
  # The department warnings: 64 runs over every event, 65 over the patient.
  expect_equal(unname(levels["64"]), "event")
  expect_equal(neoipcr:::.rule_event_types(64L),
               c("adm", "pro", "bsi", "nec", "ssi", "hap", "end"))
  expect_equal(unname(levels["65"]), "patient")
  expect_null(neoipcr:::.rule_event_types(65L))
  # The four procedure-placement warnings each concern the procedure form.
  expect_equal(unname(levels[c("66", "67", "68", "69")]), rep("event", 4L))
  expect_equal(neoipcr:::.rule_event_types(66L), "pro")
  expect_equal(neoipcr:::.rule_event_types(67L), "pro")
  expect_equal(neoipcr:::.rule_event_types(68L), "pro")
  expect_equal(neoipcr:::.rule_event_types(69L), "pro")
  expect_equal(unname(levels["73"]), "patient")
  expect_null(neoipcr:::.rule_event_types(73L))
  # The blank day counts are the surveillance-end form's.
  expect_equal(unname(levels["74"]), "enrollment")
  expect_equal(neoipcr:::.rule_event_types(74L), "end")
  # The other blank answers stand on every form.
  expect_equal(unname(levels["75"]), "event")
  expect_equal(neoipcr:::.rule_event_types(75L),
               c("adm", "pro", "bsi", "nec", "ssi", "hap", "end"))
  # Only the rules that measure an enrolment's age take the reference date.
  dated <- vapply(neoipcr:::validation_rules, \(r) isTRUE(r$dated), logical(1))
  expect_equal(neoipcr::validation_rule_ids()[dated], c(43L, 44L))
})

test_that("validate measures an open enrolment against the import's server date, or as_of", {
  # The fixture metadata reads the server date 2024-11-08.
  ds <- make_test_ds(
    patients    = make_test_patients(1),
    enrollments = make_test_enrollments(1,
      patient_keys = 1L,
      enrolledAt = as.Date("2024-01-01"),
      status = factor("ACTIVE", levels = c("ACTIVE", "COMPLETED", "CANCELLED"))),
    events = make_test_events(1,
      enrollment_keys = 1L,
      patient_keys    = 1L,
      event_type_keys = "adm"))
  result <- neoipcr::validate(ds, rules = 43L)
  expect_equal(nrow(result), 1L)
  expect_equal(result$context[[1]]$days_open,
               as.integer(as.Date("2024-11-08") - as.Date("2024-01-01")))
  # An explicit reading stands in for the recorded one.
  expect_equal(nrow(neoipcr::validate(ds, rules = 43L, as_of = as.Date("2024-03-01"))), 0L)
  # A value that is not a Date is refused whether or not a selected rule reads it.
  expect_error(neoipcr::validate(ds, rules = 43L, as_of = "2024-03-01"), "as_of")
  expect_error(neoipcr::validate(ds, rules = 3L, as_of = "2024-03-01"), "as_of")
  # NEOIPC-PERMANENT(dataset-format): see `.reference_date()`. A dataset
  # restored from a serialization carries the day as text.
  ds$metadata$system$server_date <- "2024-11-08"
  expect_equal(nrow(neoipcr::validate(ds, rules = 43L)), 1L)
  # With the events' status left out beside active enrolments, rule 43 is
  # among the rules skipped; rule 44 reads the completed-only events as such.
  without_event_status <- ds
  without_event_status$events$status <- NULL
  skipped <- neoipcr::validate(without_event_status, rules = c(43L, 44L))
  expect_equal(nrow(skipped), 0L)
  expect_identical(attr(skipped, "rules_skipped"), 43L)
  # Without either the dated rules cannot run, the default selection included;
  # a selection that leaves them out still does.
  ds$metadata$system <- NULL
  expect_error(neoipcr::validate(ds), class = "neoipcr_validation_needs_facts")
  expect_error(neoipcr::validate(ds, rules = 43L), class = "neoipcr_validation_needs_facts")
  expect_equal(nrow(neoipcr::validate(ds, rules = c(3L, 25L))), 0L)
})

test_that("validation_rule_ids is exported and lists the registry in order", {
  namespace <- readLines(system.file("NAMESPACE", package = "neoipcr"))
  expect_true("export(validation_rule_ids)" %in% namespace)
  # Rule 16 is retired, and the ids skip those not in use.
  expect_identical(neoipcr::validation_rule_ids(), c(1:15, 17:75L))
  expect_true("export(validation_rule_context_fields)" %in% namespace)
  fields <- neoipcr::validation_rule_context_fields()
  expect_identical(names(fields), as.character(neoipcr::validation_rule_ids()))
  expect_identical(fields[["1"]], character())
  expect_identical(fields[["57"]], character())
  expect_identical(fields[["58"]], "gest_age")
  expect_identical(fields[["59"]], "findings")
  expect_setequal(fields[["60"]],
                  c("imaging_count", "clinical_count", "surgical_count"))
  expect_identical(fields[["61"]], "infection_type")
  expect_setequal(fields[["62"]], c("substance_code", "substance", "substance_days", "ab_days"))
  expect_setequal(fields[["63"]], c("substance_code", "substance", "substance_days", "patient_days"))
  expect_setequal(fields[["64"]], c("event_department_key", "enrollment_department_key"))
  expect_setequal(fields[["65"]], c("department_key", "enrollment_department_key"))
  expect_setequal(fields[["66"]], c("wound_class", "procedure_code"))
  expect_identical(fields[["67"]], "procedure_code")
  expect_identical(fields[["68"]], "procedure_code")
  expect_setequal(fields[["69"]], c("procedure_description", "procedure_code"))
  # The birth-weight query names no field: the finding is the missing value.
  expect_identical(fields[["73"]], character())
  expect_identical(fields[["74"]], "count")
  expect_identical(fields[["75"]], "item")
  expect_setequal(fields[["3"]], c("enrolledAt", "occurredAt"))
  expect_setequal(fields[["20"]], c("index", "secondary_bsi", "name"))
})

test_that("validation_rule_severities is exported and marks the warning rules", {
  namespace <- readLines(system.file("NAMESPACE", package = "neoipcr"))
  expect_true("export(validation_rule_severities)" %in% namespace)
  severities <- neoipcr::validation_rule_severities()
  expect_type(severities, "character")
  expect_identical(names(severities), as.character(neoipcr::validation_rule_ids()))
  # Rule 73 queries a missing birth weight without removing the record: the
  # infants it finds stay in every report but those of a birth-weight class.
  # Rules 74 and 75 ask for a blank day count and for another blank answer,
  # beside which the form's others stand.
  expect_identical(names(severities)[severities == "warning"],
                    c("43", "44", "54", "64", "65", "66", "67", "68", "69",
                      "70", "71", "72", "73", "74", "75"))
  expect_true(all(severities[severities != "warning"] == "error"))
  # Rule 54's pairs that prove a mistake are rule 62's, an error.
  expect_identical(severities[["62"]], "error")
})

# The populated fixture with its surveillance-end forms made consistent: the
# patient days as the enrolment dates and end events imply them, and no
# antibiotic days for the substance days to fall short of.
clean_ds <- function() {
  ds <- make_populated_test_ds()
  ds$surveillanceEndData$patient_days <- 15L
  ds$surveillanceEndData$ab_days      <- 0L
  ds
}

# A dataset that triggers two rules: its admission event is dated a day after
# the enrolment (rule 3, at the enrolment level), and its completed enrolment
# has no surveillance-end event (rule 25).
rule_3_flagged_ds <- function()
  make_test_ds(
    patients    = make_test_patients(1),
    enrollments = make_test_enrollments(1,
      patient_keys = 1L,
      enrolledAt = as.Date("2024-01-01")),
    events = make_test_events(1,
      enrollment_keys = 1L,
      patient_keys    = 1L,
      event_type_keys = "adm",
      occurredAt = as.Date("2024-01-02")),
    admissionData = make_test_admission_data(1L))

test_that("validate returns a zero-row tibble on consistent data", {
  result <- neoipcr::validate(clean_ds())
  expect_s3_class(result, "tbl_df")
  expect_equal(nrow(result), 0L)
  expect_named(result, c("rule_id", "patient_key", "enrollment_key", "event_key", "context"))
})

test_that("validate runs only the rules named", {
  ds <- rule_3_flagged_ds()
  expect_setequal(neoipcr::validate(ds)$rule_id, c(3L, 25L))
  result <- neoipcr::validate(ds, rules = 3L)
  expect_equal(result$rule_id, 3L)
})

test_that("validate refuses a rule id it does not know", {
  ds <- make_populated_test_ds()
  expect_error(
    neoipcr::validate(ds, rules = 99L),
    class = "neoipcr_unknown_validation_rule")
  expect_error(
    neoipcr::validate(ds, rules = c(1L, 999L)),
    regexp = "999")
  expect_error(
    neoipcr::validate(ds, rules = 1.5),
    class = "neoipcr_unknown_validation_rule")
  expect_error(
    neoipcr::validate(ds, rules = "1"),
    class = "neoipcr_unknown_validation_rule")
  # An infinite id is refused outright, not cast to `NA` with a warning
  # first: the first condition signalled is the classed error.
  cnd <- rlang::catch_cnd(neoipcr::validate(ds, rules = Inf))
  expect_s3_class(cnd, "neoipcr_unknown_validation_rule")
  # A double that is a whole number names a rule.
  expect_s3_class(neoipcr::validate(ds, rules = 1), "tbl_df")
})

test_that("validate names one unknown rule id in the singular and several in the plural", {
  ds <- make_populated_test_ds()
  cnd <- expect_error(neoipcr::validate(ds, rules = 999L), class = "neoipcr_unknown_validation_rule")
  expect_match(conditionMessage(cnd), "Unknown rule id: 999.", fixed = TRUE)
  cnd <- expect_error(neoipcr::validate(ds, rules = c(998L, 999L)), class = "neoipcr_unknown_validation_rule")
  expect_match(conditionMessage(cnd), "Unknown rule ids: 998, 999.", fixed = TRUE)
})

test_that("validate is exported and returns its result visibly", {
  # Read the NAMESPACE file rather than getNamespaceExports(): under
  # devtools::load_all() every object is exported, which would make the
  # check pass whether or not the roxygen `@export` tag is present.
  # `system.file()` resolves the right copy in both workflows: pkgload's shim
  # points it at this checkout under load_all(), and R CMD check at the copy
  # installed from it (the checkout is not present there, so a path relative
  # to the test tree would not be either).
  namespace <- readLines(system.file("NAMESPACE", package = "neoipcr"))
  expect_true("export(validate)" %in% namespace)
  ds <- make_populated_test_ds()
  expect_true(withVisible(neoipcr::validate(ds))$visible)
})

test_that("validate requires the full enrollment and event tiers, whose columns the rules read", {
  ds <- make_populated_test_ds()

  pseudo_events <- ds
  pseudo_events$metadata$dataset_options$include_event <- "pseudo"
  expect_error(neoipcr::validate(pseudo_events), "include_event")

  pseudo_enrollments <- ds
  pseudo_enrollments$metadata$dataset_options$include_enrollment <- "pseudo"
  expect_error(neoipcr::validate(pseudo_enrollments), "include_enrollment")
})

test_that("validate always carries its five columns, whatever ran", {
  ds <- make_populated_test_ds()
  shape <- c("rule_id", "patient_key", "enrollment_key", "event_key", "context")
  # Rule 1 records no context; the column is part of the shape regardless.
  r <- neoipcr::validate(ds, rules = 1L)
  expect_named(r, shape)
  expect_type(r$context, "list")
  expect_named(neoipcr::validate(ds), shape)
  # Every enrolment in this dataset is completed, so rule 2 finds no active
  # one; the shape still holds, with zero rows.
  r <- neoipcr::validate(ds, rules = 2L)
  expect_named(r, shape)
  expect_equal(nrow(r), 0L)
  expect_type(r$rule_id, "integer")
  # Rule 3 nests its context; the keys are integer, and the class is a plain
  # tibble.
  r <- neoipcr::validate(ds, rules = 3L)
  expect_named(r, shape)
  expect_false(dplyr::is_grouped_df(r))
  expect_type(r$enrollment_key, "integer")
  expect_identical(class(r), c("tbl_df", "tbl", "data.frame"))
  # A rule that skips itself for want of a column contributes nothing; the
  # shape still holds, and the result names the rule it could not run.
  skipping <- ds
  skipping$surveillanceEndData$patient_days <- NULL
  r <- neoipcr::validate(skipping, rules = 18L)
  expect_named(r, shape)
  expect_equal(nrow(r), 0L)
  expect_identical(attr(r, "rules_skipped"), 18L)
  r <- neoipcr::validate(skipping, rules = c(3L, 18L))
  expect_identical(attr(r, "rules_skipped"), 18L)
  # A run in which every selected rule ran says so with an empty vector.
  expect_identical(attr(neoipcr::validate(ds, rules = 18L), "rules_skipped"),
                   integer(0))
})

test_that("a finding whose fields differ from the registry's declaration is refused", {
  # The declaration is the contract consumers write against, so a rule that
  # drifts from it must fail rather than reach a rendered document. The
  # check validate() runs with the registry's declaration is exercised on
  # its own, with a declaration that drops a field of rule 3.
  findings <- neoipcr::validate(rule_3_flagged_ds(), rules = 3L)
  declared <- neoipcr::validation_rule_context_fields()
  expect_invisible(neoipcr:::.assert_declared_context(findings, declared))
  declared[["3"]] <- "enrolledAt"
  expect_error(
    neoipcr:::.assert_declared_context(findings, declared),
    "Rule\\(s\\): 3")
  # A rule that declares no fields takes a finding without context.
  none <- findings
  none$rule_id <- 1L
  none$context <- list(NULL)
  expect_invisible(neoipcr:::.assert_declared_context(none, declared))
})

test_that("a pass that could not run a rule is refused where it must read as complete", {
  # The import stores a pass without its `rules_skipped` bookkeeping, so it
  # refuses one that skipped a rule rather than storing it as complete; the
  # check is exercised on the result validate() returns, with and without
  # a skipped rule recorded on it.
  findings <- neoipcr::validate(rule_3_flagged_ds(), rules = 3L)
  expect_identical(attr(findings, "rules_skipped"), integer())
  expect_invisible(neoipcr:::.assert_no_rule_skipped(findings))
  attr(findings, "rules_skipped") <- c(18L, 19L)
  expect_error(
    neoipcr:::.assert_no_rule_skipped(findings),
    class = "neoipcr_validation_rule_skipped")
  expect_error(
    neoipcr:::.assert_no_rule_skipped(findings),
    "Rules 18, 19 did not run: the dataset lacks what they read")
  attr(findings, "rules_skipped") <- 18L
  expect_error(
    neoipcr:::.assert_no_rule_skipped(findings),
    "Rule 18 did not run: the dataset lacks what it reads")
  # The one skip an option brings about names that option, and no other skip
  # does. Neither sends the caller to the full tiers, which the import reads
  # for its pass at every tier.
  message_for <- function(skipped) {
    attr(findings, "rules_skipped") <- skipped
    conditionMessage(expect_error(neoipcr:::.assert_no_rule_skipped(findings)))
  }
  expect_match(message_for(43L), "`include_incomplete`", fixed = TRUE)
  expect_no_match(message_for(18L), "include_incomplete", fixed = TRUE)
  expect_no_match(message_for(c(18L, 43L)), "full", fixed = TRUE)
})

test_that("validate carries a rule's values as a one-row tibble in context", {
  r <- neoipcr::validate(rule_3_flagged_ds(), rules = 3L)
  expect_equal(nrow(r), 1L)
  expect_s3_class(r$context[[1]], "tbl_df")
  expect_equal(nrow(r$context[[1]]), 1L)
  expect_named(r$context[[1]], c("enrolledAt", "occurredAt"))
  expect_setequal(
    names(r$context[[1]]), neoipcr::validation_rule_context_fields()[["3"]])
})

test_that("validate exempts records named in key form", {
  ds <- rule_3_flagged_ds()
  expect_equal(nrow(neoipcr::validate(ds, rules = 3L)), 1L)
  # The key an exception is matched on is the rule's level; a record on
  # another level, or for another rule, exempts nothing.
  expect_equal(nrow(neoipcr::validate(
    ds, rules = 3L, exceptions = tibble::tibble(rule_id = 3L, enrollment_key = 1L))), 0L)
  expect_equal(nrow(neoipcr::validate(
    ds, rules = 3L, exceptions = tibble::tibble(rule_id = 4L, enrollment_key = 1L))), 1L)
  expect_equal(nrow(neoipcr::validate(
    ds, rules = 3L, exceptions = tibble::tibble(rule_id = 3L, event_key = 1L))), 1L)
})

test_that("validate resolves an exception list written in the user's form", {
  ds <- rule_3_flagged_ds()
  ds$metadata$departments <- make_test_metadata_departments(n = 1)
  written <- tibble::tibble(
    RULE_ID           = 3L,
    NEOIPC_PATIENT_ID = "PAT_1",
    ENROLMENT_DATE    = as.Date("2024-01-01"),
    EVENT_TYPE        = NA_character_,
    EVENT_DATE        = as.Date(NA))
  expect_equal(nrow(neoipcr::validate(ds, rules = 3L, exceptions = written)), 0L)
  # A record naming a patient the dataset does not hold exempts nothing.
  expect_equal(nrow(neoipcr::validate(
    ds, rules = 3L,
    exceptions = written |> dplyr::mutate(NEOIPC_PATIENT_ID = "PAT_9"))), 1L)
  # Rule 3 is recorded on the enrolment and shows its finding on the
  # admission form: a record naming that form, as a reader of the report
  # writes it, exempts the enrolment like one leaving the event empty.
  expect_equal(nrow(neoipcr::validate(
    ds, rules = 3L,
    exceptions = written |>
      dplyr::mutate(EVENT_TYPE = "adm", EVENT_DATE = as.Date("2024-01-02")))), 0L)
  # Naming another form is written at the wrong level and refused rather
  # than resolved.
  expect_error(
    neoipcr::validate(ds, rules = 3L,
      exceptions = written |>
        dplyr::mutate(EVENT_TYPE = "end", EVENT_DATE = as.Date("2024-01-02"))),
    regexp = "level",
    class = "neoipcr_invalid_exception_list")
})

test_that("validate returns the findings its exceptions exempted", {
  ds <- rule_3_flagged_ds()
  # Without a list, or with one that exempts nothing, the attribute holds no
  # finding, in the finding shape.
  none <- attr(neoipcr::validate(ds, rules = 3L), "findings_exempted")
  expect_named(none, c("rule_id", "patient_key", "enrollment_key", "event_key", "context"))
  expect_equal(nrow(none), 0L)
  kept <- neoipcr::validate(
    ds, rules = 3L, exceptions = tibble::tibble(rule_id = 3L, event_key = 1L))
  expect_equal(nrow(kept), 1L)
  expect_equal(nrow(attr(kept, "findings_exempted")), 0L)
  # Nor does a record for a rule the selection leaves out, though that rule
  # would flag the enrolment it names.
  unselected <- neoipcr::validate(
    ds, rules = 3L, exceptions = tibble::tibble(rule_id = 25L, enrollment_key = 1L))
  expect_equal(nrow(attr(unselected, "findings_exempted")), 0L)
  # An exempted finding moves from the result to the attribute, its context
  # with it, while another rule's finding on the same enrolment stays.
  result <- neoipcr::validate(
    ds, exceptions = tibble::tibble(rule_id = 3L, enrollment_key = 1L))
  expect_false(3L %in% result$rule_id)
  expect_true(25L %in% result$rule_id)
  exempted <- attr(result, "findings_exempted")
  expect_equal(exempted$rule_id, 3L)
  expect_equal(exempted$enrollment_key, 1L)
  expect_named(exempted$context[[1]], c("enrolledAt", "occurredAt"))
})

test_that("validate names the rules it ran and runs a skipped rule once", {
  ds <- make_populated_test_ds()
  expect_identical(attr(neoipcr::validate(ds, rules = c(18L, 3L)), "rules_run"), c(3L, 18L))
  # Rule 18 skips for want of the patient days. A list naming it does not run
  # it again for the findings the list exempted, so its warning appears once.
  ds$surveillanceEndData$patient_days <- NULL
  threshold <- logger::log_threshold(namespace = "neoipcr")
  withr::defer(logger::log_threshold(threshold, namespace = "neoipcr"))
  logger::log_threshold(logger::WARN, namespace = "neoipcr")
  lines <- utils::capture.output(
    result <- neoipcr::validate(
      ds, rules = c(3L, 18L), exceptions = tibble::tibble(rule_id = 18L, enrollment_key = 1L)),
    type = "message")
  expect_identical(attr(result, "rules_run"), 3L)
  expect_identical(attr(result, "rules_skipped"), 18L)
  expect_equal(sum(grepl("Validation rule 18 skipped", lines, fixed = TRUE)), 1L)
})

test_that("validation_summary counts flagged and exempted records", {
  namespace <- readLines(system.file("NAMESPACE", package = "neoipcr"))
  expect_true("export(validation_summary)" %in% namespace)
  result <- neoipcr::validate(
    rule_3_flagged_ds(), exceptions = tibble::tibble(rule_id = 3L, enrollment_key = 1L))
  summary <- neoipcr::validation_summary(result)
  expect_named(summary, c("rule_id", "record_kind", "n_flagged", "n_exempted"))
  rule_3 <- summary[summary$rule_id %in% 3L, ]
  expect_equal(as.character(rule_3$record_kind), "enrollments")
  expect_equal(rule_3$n_flagged, 0L)
  expect_equal(rule_3$n_exempted, 1L)
  rule_25 <- summary[summary$rule_id %in% 25L, ]
  expect_equal(rule_25$n_flagged, 1L)
  expect_equal(rule_25$n_exempted, 0L)
  # A warning's records count among the flagged ones as an error's do: an
  # enrolment still active 312 days after its enrolment date on the fixture's
  # server date is rule 43's.
  open_ds <- make_test_ds(
    patients    = make_test_patients(1),
    enrollments = make_test_enrollments(1,
      patient_keys = 1L,
      enrolledAt = as.Date("2024-01-01"),
      status = factor("ACTIVE", levels = c("ACTIVE", "COMPLETED", "CANCELLED"))),
    events = make_test_events(1,
      enrollment_keys = 1L,
      patient_keys    = 1L,
      event_type_keys = "adm"))
  warned <- neoipcr::validation_summary(neoipcr::validate(open_ds, rules = 43L))
  expect_named(warned, c("rule_id", "record_kind", "n_flagged", "n_exempted"))
  expect_equal(warned$n_flagged[warned$rule_id %in% 43L], 1L)
  # A result that lost an attribute is not one `validate()` returned.
  without_run <- result
  attr(without_run, "rules_run") <- NULL
  expect_error(neoipcr::validation_summary(without_run), "rules_run",
               class = "neoipcr_invalid_validation_result")
  attr(result, "findings_exempted") <- NULL
  cnd <- expect_error(neoipcr::validation_summary(result),
                      class = "neoipcr_invalid_validation_result")
  expect_identical(rlang::call_name(cnd$call), "validation_summary")
})

test_that("validate refuses exceptions that are neither form", {
  ds <- rule_3_flagged_ds()
  expect_error(
    neoipcr::validate(ds, exceptions = tibble::tibble(patient_key = 1L)),
    class = "neoipcr_invalid_exception_list")
  expect_error(
    neoipcr::validate(ds, exceptions = "PAT_1"),
    class = "neoipcr_invalid_exception_list")
  # A key-form record without any record key could name nothing and is
  # refused rather than carried along; an empty key-form table is fine.
  expect_error(
    neoipcr::validate(ds, rules = 3L, exceptions = tibble::tibble(rule_id = 3L)),
    regexp = "patient_key",
    class = "neoipcr_invalid_exception_list")
  expect_equal(nrow(neoipcr::validate(
    ds, rules = 3L, exceptions = tibble::tibble(rule_id = integer()))), 1L)
})

test_that("validate checks a key-form list as it checks the written form", {
  ds <- rule_3_flagged_ds()
  # A rule id no rule carries, or a key that is not an integer, is refused
  # rather than carried along as an exception that exempts nothing.
  expect_error(
    neoipcr::validate(ds, rules = 3L,
      exceptions = tibble::tibble(rule_id = 99L, enrollment_key = 1L)),
    regexp = "`rule_id` names a rule that does not exist, first on record 1",
    class = "neoipcr_invalid_exception_list")
  expect_error(
    neoipcr::validate(ds, rules = 3L,
      exceptions = tibble::tibble(rule_id = 3L, enrollment_key = "1")),
    regexp = "enrollment_key",
    class = "neoipcr_invalid_exception_list")
  expect_error(
    neoipcr::validate(ds, rules = 3L,
      exceptions = tibble::tibble(rule_id = NA_integer_, enrollment_key = 1L)),
    class = "neoipcr_invalid_exception_list")
  # A fraction would be truncated onto another record's key, an infinity
  # onto `NA`; both are refused rather than cast.
  expect_error(
    neoipcr::validate(ds, rules = 3L,
      exceptions = tibble::tibble(rule_id = 3L, enrollment_key = 1.5)),
    regexp = "enrollment_key",
    class = "neoipcr_invalid_exception_list")
  expect_error(
    neoipcr::validate(ds, rules = 3L,
      exceptions = tibble::tibble(rule_id = 3L, enrollment_key = Inf)),
    class = "neoipcr_invalid_exception_list")
  expect_error(
    neoipcr::validate(ds, rules = 3L,
      exceptions = tibble::tibble(rule_id = Inf, enrollment_key = 1L)),
    class = "neoipcr_invalid_exception_list")
  # A whole number beyond R's integer range, or `NaN`, would become `NA` in
  # the cast.
  expect_error(
    neoipcr::validate(ds, rules = 3L,
      exceptions = tibble::tibble(rule_id = 3L, enrollment_key = 2147483648)),
    regexp = "enrollment_key",
    class = "neoipcr_invalid_exception_list")
  expect_error(
    neoipcr::validate(ds, rules = 3L,
      exceptions = tibble::tibble(rule_id = 3L, enrollment_key = NaN)),
    regexp = "enrollment_key",
    class = "neoipcr_invalid_exception_list")
  # An `NA` of a type that cannot be bound onto the integer keys is refused
  # under the same class; a bare `NA` is accepted.
  expect_error(
    neoipcr::validate(ds, rules = 3L,
      exceptions = tibble::tibble(rule_id = 3L, enrollment_key = 1L, event_key = NA_character_)),
    regexp = "event_key",
    class = "neoipcr_invalid_exception_list")
  expect_equal(nrow(neoipcr::validate(
    ds, rules = 3L, exceptions = tibble::tibble(rule_id = 3L, enrollment_key = 1L, event_key = NA))), 0L)
  # Whole-number doubles are integers in disguise and are accepted.
  expect_equal(nrow(neoipcr::validate(
    ds, rules = 3L, exceptions = tibble::tibble(rule_id = 3, enrollment_key = 1))), 0L)
})

test_that("validate judges no deleted record", {
  # An open enrolment is measured against the server date (rule 43), which the
  # fixture metadata reads as 2024-11-08. A deleted record stands in no rule, so
  # flagging the stay deleted leaves rule 43 nothing to measure. The first
  # assertion is the positive control: the same stay, not deleted, does trip.
  ds <- make_test_ds(
    patients    = make_test_patients(1),
    enrollments = make_test_enrollments(1,
      patient_keys = 1L,
      enrolledAt = as.Date("2024-01-01"),
      status = factor("ACTIVE", levels = c("ACTIVE", "COMPLETED", "CANCELLED"))),
    events = make_test_events(1,
      enrollment_keys = 1L,
      patient_keys    = 1L,
      event_type_keys = "adm"))
  expect_equal(nrow(neoipcr::validate(ds, rules = 43L)), 1L)

  ds$enrollments$deleted <- TRUE
  expect_equal(nrow(neoipcr::validate(ds, rules = 43L)), 0L)
})

test_that("validate refuses an import that asked for deleted records but read the patient at the pseudonymized tier", {
  # The pass judges no deleted record, but a patient read at "pseudo" carries no
  # `deleted` column, so a deleted patient the import kept would hide from every
  # rule. `validate()` refuses that shape rather than judge a deleted patient
  # unseen, and points at a re-import with the patient tier at full. An import may
  # still ask for the combination — only the pass refuses it.
  ds <- make_test_ds(
    patients    = make_test_patients(2),
    enrollments = make_test_enrollments(2, patient_keys = c(1L, 2L)),
    events      = make_test_events(
      n = 2, enrollment_keys = c(1L, 2L), patient_keys = c(1L, 2L),
      event_type_keys = c("adm", "adm")))
  ds$metadata$dataset_options$include_patient <- "pseudo"
  ds$metadata$dataset_options$include_deleted <- TRUE
  ds$patients$deleted <- NULL

  cnd <- expect_error(neoipcr::validate(ds, rules = 43L),
                      class = "neoipcr_unmet_import_options")
  expect_match(conditionMessage(cnd), "include_patient", fixed = TRUE)
  expect_match(conditionMessage(cnd), "full", fixed = TRUE)
  expect_match(conditionMessage(cnd), "include_deleted", fixed = TRUE)
})

# What the Validation Report imports of the network's `stays`: every record of
# every status, unjudged, with or without the cancelled stays. The keys are the
# same for the same record in both, as `import_tier()` draws them, so that the
# findings compare key by key.
validation_report_import <- function(stays, cancelled, unenrolled = character()) {
  fixtures <- tier_fixtures(stays)
  # Patients of the program's records whom no stay names.
  if (length(unenrolled)) {
    patients <- jsonlite::fromJSON(fixtures$trackedEntities, simplifyVector = FALSE)
    patients$trackedEntities <- c(patients$trackedEntities, lapply(unenrolled, \(patient) {
      record <- patients$trackedEntities[[1L]]
      record$trackedEntity <- paste0("TE_", patient)
      record
    }))
    fixtures$trackedEntities <- as.character(jsonlite::toJSON(
      patients, auto_unbox = TRUE, null = "null"))
  }
  import_tier(tier_opts(
    "full", surveillance_end_from = NULL, surveillance_end_to = NULL,
    patient_columns = c("id", "birth_weight", "gestational_age", "multiple_birth",
                        "siblings"),
    include_incomplete = c("enrollments", "events"),
    include_cancelled_enrollments = cancelled,
    include_unenrolled_patients = TRUE, include_ineligible_patients = TRUE,
    include_invalid_patients = TRUE, reconcile = FALSE), fixtures)
}

# The findings of a result in one order, without the run's attributes.
findings_of <- function(result)
  tibble::tibble(!!!as.list(result)[c(
    "rule_id", "patient_key", "enrollment_key", "event_key", "context")]) |>
    dplyr::arrange(.data$rule_id, .data$patient_key, .data$enrollment_key,
                   .data$event_key)

cancelled_enrollments <- function(ds)
  ds$enrollments$enrollment_key[ds$enrollments$status %in% "CANCELLED"]

test_that("validate() finds nothing in a sound stay beside a cancelled one, nor in a cancelled stay alone", {
  # Each patient is named by what a rule would make of the cancelled stay: an
  # earlier stay, before which no infant is admitted from the delivery room (rule
  # 47); one that overlaps (rule 17); a death before the stay (rule 48); a form
  # still open on a completed or cancelled stay (rule 5).
  open_admission <- function(stay) {
    stay$forms[[1L]]$status <- "ACTIVE"
    stay
  }
  stays <- list(
    tier_stay("EARLIER", 1L, "2024-01-02", 20L, label = "EARLIER_C", status = "CANCELLED"),
    tier_stay("EARLIER", 1L, "2024-02-05", 20L, label = "EARLIER_OK"),
    tier_stay("OVERLAP", 2L, "2024-01-02", 20L, label = "OVERLAP_C", status = "CANCELLED"),
    tier_stay("OVERLAP", 2L, "2024-01-02", 20L, label = "OVERLAP_OK"),
    tier_stay("DEATH", 3L, "2024-01-02", 20L, end = list(reason = "2"),
              label = "DEATH_C", status = "CANCELLED"),
    tier_stay("DEATH", 3L, "2024-02-05", 20L, readmitted_on = 35L, label = "DEATH_OK"),
    tier_stay("DRAFT", 4L, "2024-01-02", 20L, label = "DRAFT_OK"),
    open_admission(tier_stay("DRAFT", 4L, "2024-02-05", 20L, readmitted_on = 35L,
                             label = "DRAFT_C", status = "CANCELLED")),
    open_admission(tier_stay("ALONE", 5L, "2024-01-02", 20L, status = "CANCELLED")))
  held <- validation_report_import(stays, cancelled = TRUE, unenrolled = "NONE")
  expect_length(cancelled_enrollments(held), 5L)
  before <- held

  findings <- neoipcr::validate(held)
  # The patient without any stay is the only finding: the one whose only stay was
  # cancelled has an enrolment.
  none <- held$patients$patient_key[!held$patients$patient_key %in%
                                      held$enrollments$patient_key]
  expect_length(none, 1L)
  expect_equal(findings$rule_id, 1L)
  expect_equal(findings$patient_key, none)
  expect_equal(attr(findings, "rules_run"), neoipcr::validation_rule_ids())
  # The dataset itself keeps its cancelled stays.
  expect_identical(held, before)
  expect_length(cancelled_enrollments(held), 5L)

  left_out <- validation_report_import(stays, cancelled = FALSE, unenrolled = "NONE")
  expect_length(cancelled_enrollments(left_out), 0L)
  expect_equal(findings_of(findings), findings_of(neoipcr::validate(left_out)))
})

test_that("validate() makes the same findings, rule by rule, whether or not the dataset holds cancelled stays", {
  # Every stay with a defect stands a second time, cancelled, once in the record
  # of the same patient and once in that of a patient who has no other stay.
  defects <- .tier_defective_stays()
  as_cancelled <- function(stay, patient = stay$patient) {
    stay$label <- paste0(stay$label, "_C_", patient)
    stay$patient <- patient
    stay$status <- "CANCELLED"
    stay
  }
  stays <- c(defects, lapply(defects, as_cancelled),
             lapply(defects, \(stay) as_cancelled(stay, paste0("C_", stay$patient))))
  held <- validation_report_import(stays, cancelled = TRUE)
  left_out <- validation_report_import(stays, cancelled = FALSE)
  expect_length(cancelled_enrollments(held), 2L * length(defects))

  findings <- neoipcr::validate(held)
  expect_gt(length(unique(findings$rule_id)), 10L)
  expect_equal(findings_of(findings), findings_of(neoipcr::validate(left_out)))
  # Each rule alone finds what it finds among all.
  for (id in unique(findings$rule_id))
    expect_equal(findings_of(neoipcr::validate(held, rules = id)),
                 findings_of(findings[findings$rule_id == id, ]), label = id)
})

test_that("validate() hands no rule of the registry a cancelled stay or what is keyed to it", {
  # The rules run as the registry has them and are watched for the dataset they
  # get, so a rule that joins the registry is held to it as well.
  sepsis <- tier_form("bsi", 6L, los = 5L, dol = 6L, dev_ass = "0", agents = list(
    list(1L, 9L), list(2L, 0L, name = "An agent the list lacks")))
  stays <- list(
    tier_stay("BOTH", 1L, "2024-01-02", 20L, sepsis, label = "BOTH_OK"),
    tier_stay("BOTH", 1L, "2024-02-05", 20L, sepsis, readmitted_on = 35L,
              label = "BOTH_C", status = "CANCELLED"),
    tier_stay("ALONE", 2L, "2024-01-02", 20L, sepsis, status = "CANCELLED"))
  fixtures <- tier_fixtures(stays)
  held <- import_tier(tier_opts(
    "full", surveillance_end_from = NULL, surveillance_end_to = NULL,
    include_incomplete = c("enrollments", "events"),
    include_cancelled_enrollments = TRUE, include_invalid_patients = TRUE,
    include_notes = c("enrollments", "events")), fixtures)
  cancelled <- cancelled_enrollments(held)
  expect_length(cancelled, 2L)
  completed <- setdiff(held$enrollments$enrollment_key, cancelled)
  events <- held$events$event_key[held$events$enrollment_key %in% completed]
  agents <- held$infectiousAgentFindings$agent_finding_key[
    held$infectiousAgentFindings$event_key %in% events]

  handed <- list()
  registry <- lapply(neoipcr:::validation_rules, \(rule) {
    judge <- rule$fun
    rule$fun <- function(x, ...) {
      handed[[as.character(rule$id)]] <<- x
      judge(x, ...)
    }
    rule
  })
  testthat::local_mocked_bindings(validation_rules = registry, .package = "neoipcr")
  neoipcr::validate(held)

  expect_setequal(names(handed), as.character(neoipcr::validation_rule_ids()))
  # Every table that is keyed to a stay or an event, whatever it is called, holds
  # the completed stay's rows, all of them, and no other.
  keyed <- list(enrollment_key = completed, event_key = events, agent_finding_key = agents)
  tables <- purrr::keep(held, is.data.frame)
  expect_true(all(c("enrollments", "events", "sepsisData", "admissionData",
                    "surveillanceEndData", "infectiousAgentFindings",
                    "unknownPathogenNames", "substanceDays", "eventNotes",
                    "enrollment_notes") %in% names(purrr::keep(tables, \(t) nrow(t) > 0L))))
  for (id in names(handed)) {
    x <- handed[[id]]
    expect_equal(x$patients$patient_key,
                 held$enrollments$patient_key[held$enrollments$enrollment_key == completed],
                 label = paste("rule", id, "patients"))
    for (table in names(tables)) for (key in intersect(names(keyed), names(tables[[table]])))
      expect_equal(x[[table]][[key]],
                   tables[[table]][[key]][tables[[table]][[key]] %in% keyed[[key]]],
                   label = paste("rule", id, table, key))
  }
})

test_that("validate() judges a deleted stay beside a cancelled one as before", {
  # A deletion leaves its patient to rule 1 where no other stay stands, and a
  # cancellation does not, whether the deleted stay stands beside it or not.
  ds <- make_test_ds(
    patients    = make_test_patients(3),
    enrollments = make_test_enrollments(4,
      patient_keys = c(1L, 2L, 3L, 3L),
      status = factor(c("COMPLETED", "CANCELLED", "COMPLETED", "CANCELLED"),
                      levels = c("ACTIVE", "COMPLETED", "CANCELLED"))),
    events = make_test_events(4,
      enrollment_keys = 1:4, patient_keys = c(1L, 2L, 3L, 3L),
      event_type_keys = "adm"))
  ds$enrollments$deleted <- c(TRUE, FALSE, TRUE, FALSE)
  expect_equal(neoipcr::validate(ds, rules = 1L)$patient_key, 1L)
})

test_that("an exception that names a cancelled stay exempts nothing and counts as unused", {
  # The list keeps the record of a stay that was cancelled since: it is no error,
  # and its upkeep shows in the usage, where it matches a record and exempts none.
  sepsis <- tier_form("bsi", 6L, los = 5L, dol = 6L, dev_ass = "0", agents = list(
    list(1L, 9L), list(97L, 0L, name = "An agent the list lacks")))
  stays <- list(
    tier_stay("OK", 1L, "2024-01-02", 20L, sepsis),
    tier_stay("GONE", 2L, "2024-01-02", 20L, sepsis, status = "CANCELLED"))
  held <- validation_report_import(stays, cancelled = TRUE)
  exceptions <- tibble::tibble(
    RULE_ID = 20L, DEPARTMENT_CODE = c("DEPT_01", "DEPT_02"),
    NEOIPC_PATIENT_ID = c("PAT_OK", "PAT_GONE"),
    ENROLMENT_DATE = as.Date("2024-01-02"), EVENT_TYPE = "bsi",
    EVENT_DATE = as.Date("2024-01-07"))
  findings <- neoipcr::validate(held, exceptions = exceptions)
  expect_equal(nrow(findings), 0L)
  usage <- neoipcr::validation_exception_usage(held, exceptions, findings)
  expect_equal(usage$matched, c(TRUE, TRUE))
  expect_equal(usage$n_exempted, c(1L, 0L))
})
