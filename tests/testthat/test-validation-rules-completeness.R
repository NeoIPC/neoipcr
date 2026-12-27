# Tests for R/validation-rules-completeness.R — rules 5-11 and 75.
# Rules 5 to 11 check for forms that are not completed on records that are, rule
# 75 for a compulsory answer that a completed form leaves blank.

enrollment_status <- function(x)
  factor(x, levels = c("ACTIVE", "COMPLETED", "CANCELLED"))

event_status <- function(x)
  factor(x, levels = c("ACTIVE", "COMPLETED", "VISITED", "SCHEDULE", "OVERDUE", "SKIPPED"))

# One enrolment with one event of `event_type`; with `end_status` set, a
# surveillance-end event of that status as well (event key 2).
completeness_ds <- function(event_type, event_status_value = "ACTIVE",
                            enrollment_status_value = "COMPLETED",
                            end_status = NULL) {
  types    <- c(event_type, if (!is.null(end_status)) "end")
  statuses <- c(event_status_value, end_status)
  n <- length(types)
  make_test_ds(
    patients    = make_test_patients(1),
    enrollments = make_test_enrollments(1,
      patient_keys = 1L,
      status = enrollment_status(enrollment_status_value)),
    events = make_test_events(n,
      enrollment_keys = rep(1L, n),
      patient_keys    = rep(1L, n),
      event_type_keys = types,
      status = event_status(statuses)))
}

# --- Rule 5: incomplete admission event ---

test_that("rule 5 detects an admission event that is not completed", {
  # The enrolment's own status does not matter for the admission form.
  ds <- completeness_ds("adm", "ACTIVE", "ACTIVE")
  result <- neoipcr:::validation_rule_5(ds, NULL)
  expect_equal(nrow(result), 1L)
  expect_declared_context(result)
  expect_declared_form(result, ds)
  expect_equal(result$rule_id, 5L)
  expect_equal(result$event_key, 1L)
  expect_named(result$context[[1]], "status")
  expect_equal(as.character(result$context[[1]]$status), "ACTIVE")
})

test_that("rule 5 returns no rows on completed admission", {
  expect_equal(nrow(neoipcr:::validation_rule_5(completeness_ds("adm", "COMPLETED"), NULL)), 0L)
})

test_that("rule 5 honours exceptions", {
  result <- neoipcr:::validation_rule_5(
    completeness_ds("adm", "ACTIVE"), make_test_exceptions(5L, enrollment_key = 1L))
  expect_equal(nrow(result), 0L)
})

test_that("rule 5 treats events without a status column as completed", {
  # The column is absent when only completed events were imported, so no
  # form is open and the rule finds nothing — without a warning.
  ds <- completeness_ds("adm", "ACTIVE")
  ds$events$status <- NULL
  expect_no_warning(result <- neoipcr:::validation_rule_5(ds, NULL))
  expect_equal(nrow(result), 0L)
})

# --- Rule 6: completed enrollment with incomplete surveillance-end event ---

test_that("rule 6 detects an open surveillance-end form on a completed enrolment", {
  ds <- completeness_ds("end", "ACTIVE", "COMPLETED")
  result <- neoipcr:::validation_rule_6(ds, NULL)
  expect_equal(nrow(result), 1L)
  expect_declared_context(result)
  expect_declared_form(result, ds)
  expect_equal(result$rule_id, 6L)
  expect_named(result$context[[1]], "status")
})

test_that("rule 6 returns no rows when the form is completed or the enrolment is open", {
  expect_equal(nrow(neoipcr:::validation_rule_6(completeness_ds("end", "COMPLETED", "COMPLETED"), NULL)), 0L)
  expect_equal(nrow(neoipcr:::validation_rule_6(completeness_ds("end", "ACTIVE", "ACTIVE"), NULL)), 0L)
})

test_that("rule 6 honours exceptions", {
  result <- neoipcr:::validation_rule_6(
    completeness_ds("end", "ACTIVE", "COMPLETED"), make_test_exceptions(6L, enrollment_key = 1L))
  expect_equal(nrow(result), 0L)
})

test_that("rule 6 treats records without a status column as completed", {
  ds <- completeness_ds("end", "ACTIVE", "COMPLETED")
  ds$events$status <- NULL
  expect_no_warning(result <- neoipcr:::validation_rule_6(ds, NULL))
  expect_equal(nrow(result), 0L)
  # Without the enrolment status every enrolment counts as completed, so an
  # open surveillance-end form is a finding whatever the enrolment says.
  ds <- completeness_ds("end", "ACTIVE", "ACTIVE")
  ds$enrollments$status <- NULL
  expect_equal(nrow(neoipcr:::validation_rule_6(ds, NULL)), 1L)
})

# --- Rules 7-11: infection or surgery form not completed on a completed record ---
# Rule 7 = bsi, 8 = nec, 9 = hap, 10 = pro, 11 = ssi. Either the enrolment or
# its surveillance-end form being completed closes the record.

form_rules <- list(
  list(rule = 7L,  type = "bsi", fun = neoipcr:::validation_rule_7),
  list(rule = 8L,  type = "nec", fun = neoipcr:::validation_rule_8),
  list(rule = 9L,  type = "hap", fun = neoipcr:::validation_rule_9),
  list(rule = 10L, type = "pro", fun = neoipcr:::validation_rule_10),
  list(rule = 11L, type = "ssi", fun = neoipcr:::validation_rule_11)
)

for (entry in form_rules) {
  local({
    r <- entry$rule
    t <- entry$type
    f <- entry$fun
    status_col <- paste0(t, "_status")

    test_that(paste0("rule ", r, " detects an open ", t, " form on a completed enrolment"), {
      result <- f(completeness_ds(t, "ACTIVE", "COMPLETED"), NULL)
      expect_equal(nrow(result), 1L)
      expect_declared_context(result)
      expect_equal(result$rule_id, r)
      expect_equal(result$event_key, 1L)
      expect_named(result$context[[1]], c("enrollment_status", "end_status", status_col))
      expect_equal(as.character(result$context[[1]][[status_col]]), "ACTIVE")
      # No surveillance-end event: its status is absent, not a value.
      expect_true(is.na(result$context[[1]]$end_status))
    })

    test_that(paste0("rule ", r, " detects an open ", t, " form on an active enrolment whose surveillance end is completed"), {
      result <- f(completeness_ds(t, "ACTIVE", "ACTIVE", end_status = "COMPLETED"), NULL)
      expect_equal(nrow(result), 1L)
      expect_equal(as.character(result$context[[1]]$enrollment_status), "ACTIVE")
      expect_equal(as.character(result$context[[1]]$end_status), "COMPLETED")
    })

    test_that(paste0("rule ", r, " returns no rows while the record is still open"), {
      expect_equal(nrow(f(completeness_ds(t, "ACTIVE", "ACTIVE"), NULL)), 0L)
      expect_equal(nrow(f(completeness_ds(t, "ACTIVE", "ACTIVE", end_status = "ACTIVE"), NULL)), 0L)
    })

    test_that(paste0("rule ", r, " returns no rows when the ", t, " form is completed"), {
      expect_equal(nrow(f(completeness_ds(t, "COMPLETED", "COMPLETED"), NULL)), 0L)
    })

    test_that(paste0("rule ", r, " finds each open ", t, " form of an enrolment on its own"), {
      # Two forms of one type on a completed enrolment, one of them
      # completed: one finding, naming the open form's event.
      ds <- make_test_ds(
        patients    = make_test_patients(1),
        enrollments = make_test_enrollments(1,
          patient_keys = 1L,
          status = enrollment_status("COMPLETED")),
        events = make_test_events(2,
          enrollment_keys = c(1L, 1L),
          patient_keys    = c(1L, 1L),
          event_type_keys = c(t, t),
          status = event_status(c("COMPLETED", "ACTIVE"))))
      result <- f(ds, NULL)
      expect_equal(nrow(result), 1L)
      expect_equal(result$event_key, 2L)
    })

    test_that(paste0("rule ", r, " honours exceptions on the event"), {
      result <- f(completeness_ds(t, "ACTIVE", "COMPLETED"), make_test_exceptions(r, event_key = 1L))
      expect_equal(nrow(result), 0L)
    })

    test_that(paste0("rule ", r, " treats records without a status column as completed"), {
      ds <- completeness_ds(t, "ACTIVE", "COMPLETED")
      ds$events$status <- NULL
      expect_no_warning(result <- f(ds, NULL))
      expect_equal(nrow(result), 0L)
      # Without the enrolment status every enrolment counts as completed.
      ds <- completeness_ds(t, "ACTIVE", "ACTIVE")
      ds$enrollments$status <- NULL
      result <- f(ds, NULL)
      expect_equal(nrow(result), 1L)
      expect_equal(as.character(result$context[[1]]$enrollment_status), "COMPLETED")
    })
  })
}

# --- Rule 75: a blank compulsory answer ---

# The form table of each event type.
form_tables <- c(
  adm = "admissionData", pro = "surgeryData", bsi = "sepsisData", nec = "necData",
  hap = "pneumoniaData", ssi = "ssiData", end = "surveillanceEndData")

# The answers the rule judges, each named by the form's event type and the column
# of its table.
judged_answers <- c(
  "adm_type",
  "pro_main_procedure_code", "pro_wound_class", "pro_implant",
  "pro_primary_closure", "pro_revision_procedure",
  "bsi_dev_ass",
  "nec_sec_bsi",
  "hap_dev_ass", "hap_sec_bsi", "hap_microbiological_test_result",
  "ssi_infection_type", "ssi_sec_bsi", "ssi_infection_present",
  "end_reason")

# One stay with a completed form of every type, whose compulsory answers are
# stated, those that can deny something as denied: No, no device, not tested, or
# no follow-up. `blank` names the answers left blank.
answered_ds <- function(blank = character()) {
  types <- names(form_tables)
  ds <- make_test_ds(
    patients    = make_test_patients(1),
    enrollments = make_test_enrollments(1, patient_keys = 1L),
    events      = make_test_events(length(types),
      enrollment_keys = rep(1L, length(types)),
      patient_keys    = rep(1L, length(types)),
      event_type_keys = types,
      status          = event_status(rep("COMPLETED", length(types)))),
    admissionData       = make_test_admission_data(1L),
    surgeryData         = make_test_surgery_data(2L),
    sepsisData          = make_test_sepsis_data(
      3L, dev_ass = factor("0", levels = c("0", "1", "2"))),
    necData             = make_test_nec_data(
      4L, sec_bsi = factor("-1", levels = c("1", "0", "-1"))),
    pneumoniaData       = make_test_pneumonia_data(
      5L, dev_ass = factor("0", levels = c("0", "1", "2")),
      microbiological_test_result = factor("-1", levels = c("1", "0", "-1"))),
    ssiData             = make_test_ssi_data(6L),
    surveillanceEndData = make_test_surveillance_end_data(7L))
  for (answer in blank)
    ds[[form_tables[[substr(answer, 1L, 3L)]]]][[substring(answer, 5L)]][] <- NA
  ds
}

# The answers a result's findings name.
named_answers <- function(result)
  vapply(result$context, \(ctx) ctx$item, character(1))

test_that("rule 75 detects each blank answer of a completed form and names it", {
  for (answer in judged_answers) {
    result <- neoipcr:::validation_rule_75(answered_ds(answer), NULL)
    expect_equal(nrow(result), 1L, info = answer)
    expect_declared_context(result)
    expect_equal(result$rule_id, 75L)
    expect_equal(result$patient_key, 1L)
    expect_equal(result$enrollment_key, 1L)
    expect_equal(result$event_key, match(substr(answer, 1L, 3L), names(form_tables)))
    expect_named(result$context[[1]], "item")
    expect_equal(result$context[[1]]$item, answer)
  }
  expect_setequal(neoipcr:::.rule_event_types(75L), names(form_tables))
})

test_that("rule 75 takes a denial for an answer", {
  expect_equal(nrow(neoipcr:::validation_rule_75(answered_ds(), NULL)), 0L)
})

test_that("rule 75 records one finding per blank answer of a form", {
  blank <- c("pro_wound_class", "pro_implant", "hap_sec_bsi")
  result <- neoipcr:::validation_rule_75(answered_ds(blank), NULL)
  expect_setequal(named_answers(result), blank)
  expect_true(all(vapply(result$context, nrow, integer(1)) == 1L))
  expect_equal(sort(result$event_key), c(2L, 2L, 5L))
})

test_that("rule 75 names every answer of a completed form that stores none of its values", {
  ds <- answered_ds()
  for (table in form_tables)
    ds[[table]] <- ds[[table]][0, ]
  expect_setequal(named_answers(neoipcr:::validation_rule_75(ds, NULL)), judged_answers)
})

test_that("rule 75 judges only completed forms", {
  ds <- answered_ds(judged_answers)
  ds$events$status[] <- "ACTIVE"
  expect_equal(nrow(neoipcr:::validation_rule_75(ds, NULL)), 0L)
  ds$events$status[3] <- "COMPLETED"
  expect_equal(named_answers(neoipcr:::validation_rule_75(ds, NULL)), "bsi_dev_ass")
})

test_that("rule 75 exempts the form an exception names, and no other form of the stay", {
  result <- neoipcr:::validation_rule_75(
    answered_ds(c("pro_wound_class", "pro_implant", "ssi_sec_bsi")),
    make_test_exceptions(75L, enrollment_key = 1L, event_key = 2L))
  expect_equal(named_answers(result), "ssi_sec_bsi")
})

test_that("rule 75 skips without a warning when a judged column is absent", {
  for (answer in judged_answers) {
    ds <- answered_ds()
    ds[[form_tables[[substr(answer, 1L, 3L)]]]][[substring(answer, 5L)]] <- NULL
    expect_no_warning(result <- neoipcr:::validation_rule_75(ds, NULL))
    expect_null(result)
  }
})

test_that("rule 75 takes an admission without a form for a blank one only where no filter took the form", {
  without_form <- function(include_ineligible = FALSE, filtered = NULL, blank = character()) {
    ds <- answered_ds(blank)
    ds$admissionData <- ds$admissionData[0, ]
    ds$metadata$dataset_options$include_ineligible_patients <- include_ineligible
    ds$filteredAdmissions <- filtered
    named_answers(neoipcr:::validation_rule_75(ds, NULL))
  }
  key <- \(event_key) tibble::tibble(event_key = event_key)
  expect_equal(without_form(filtered = key(1L)), character())
  expect_equal(without_form(filtered = key(integer())), "adm_type")
  expect_equal(without_form(include_ineligible = TRUE), "adm_type")
  # NEOIPC-PERMANENT(dataset-format): see .filtered_admission_keys(). A dataset
  # stored without the slot cannot tell the two cases apart. Its other forms are
  # judged all the same.
  expect_equal(without_form(), character())
  expect_equal(without_form(blank = "bsi_dev_ass"), "bsi_dev_ass")
})
