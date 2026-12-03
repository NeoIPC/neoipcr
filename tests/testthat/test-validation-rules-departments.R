# Tests for R/validation-rules-departments.R — rules 64 and 65.

# One patient whose stays sit in `stay_departments` and whose events were
# recorded under `event_departments`, one stay and one event per pair, all
# of the patient and of type `event_type_keys`.
pair_events_ds <- function(stay_departments, event_departments,
                           event_type_keys = rep("adm", length(event_departments))) {
  n <- length(event_departments)
  make_test_ds(
    patients = make_test_patients(1),
    enrollments = make_test_enrollments(n,
      patient_keys   = rep(1L, n),
      department_key = stay_departments),
    events = make_test_events(n,
      enrollment_keys             = seq_len(n),
      patient_keys                = rep(1L, n),
      event_type_keys             = event_type_keys,
      event_department_key        = event_departments,
      enrollment_department_key   = stay_departments))
}

test_that("rule 64 flags an event recorded under another department than its stay's", {
  result <- neoipcr:::validation_rule_64(
    pair_events_ds(c(1L, 2L), c(1L, 3L), event_type_keys = c("adm", "bsi")), NULL)
  expect_equal(nrow(result), 1L)
  expect_declared_context(result)
  expect_equal(result$rule_id, 64L)
  expect_equal(result$event_key, 2L)
  expect_equal(result$patient_key, 1L)
  expect_equal(result$enrollment_key, 2L)
  expect_named(result$context[[1]],
               c("event_department_key", "enrollment_department_key"))
  expect_equal(result$context[[1]]$event_department_key, 3L)
  expect_equal(result$context[[1]]$enrollment_department_key, 2L)
})

test_that("rule 64 leaves an event recorded under its stay's department alone", {
  expect_equal(nrow(neoipcr:::validation_rule_64(
    pair_events_ds(c(1L, 2L), c(1L, 2L)), NULL)), 0L)
})

test_that("rule 64 leaves a missing department on either side alone", {
  # The recording side comes back empty when the unit the event was recorded
  # under was not among the imported departments; an empty side proves no
  # difference, whichever of the pair it is.
  expect_equal(nrow(neoipcr:::validation_rule_64(
    pair_events_ds(2L, NA_integer_), NULL)), 0L)
  expect_equal(nrow(neoipcr:::validation_rule_64(
    pair_events_ds(NA_integer_, 2L), NULL)), 0L)
})

test_that("rule 64 honours exceptions", {
  expect_equal(nrow(neoipcr:::validation_rule_64(
    pair_events_ds(c(1L, 2L), c(1L, 3L)),
    make_test_exceptions(64L, event_key = 2L))), 0L)
})

test_that("rule 64 skips when the events lack the department pair", {
  ds <- pair_events_ds(c(1L, 2L), c(1L, 3L))
  for (col in c("event_department_key", "enrollment_department_key")) {
    without <- ds
    without$events[[col]] <- NULL
    expect_no_warning(result <- neoipcr:::validation_rule_64(without, NULL))
    expect_null(result)
  }
})

# One patient per entry of `patient_departments`, with one stay per entry of
# `stay_departments` belonging to the patient named by `patient_keys`.
patient_stays_ds <- function(patient_departments, stay_departments,
                             patient_keys = rep(1L, length(stay_departments)))
  make_test_ds(
    patients = make_test_patients(length(patient_departments),
      department_key = patient_departments),
    enrollments = make_test_enrollments(length(stay_departments),
      patient_keys   = patient_keys,
      department_key = stay_departments))

test_that("rule 65 flags a patient whose record sits in no stay's department", {
  result <- neoipcr:::validation_rule_65(
    patient_stays_ds(1L, c(2L, 3L)), NULL)
  expect_equal(nrow(result), 1L)
  expect_declared_context(result)
  expect_equal(result$rule_id, 65L)
  expect_equal(result$patient_key, 1L)
  # A patient-level finding names no enrolment or event.
  expect_true(is.na(result$enrollment_key))
  expect_true(is.na(result$event_key))
  # One context row per stay, each naming the patient's own department.
  expect_named(result$context[[1]],
               c("department_key", "enrollment_department_key"))
  expect_equal(nrow(result$context[[1]]), 2L)
  expect_equal(result$context[[1]]$department_key, c(1L, 1L))
  expect_equal(result$context[[1]]$enrollment_department_key, c(2L, 3L))
})

test_that("rule 65 leaves a patient whose record sits in one of its stays' departments", {
  # A transfer within the network: the record stands under one stay's unit
  # while another stay sits elsewhere. The rule asks for a difference from
  # every stay, so the transfer is not its concern.
  expect_equal(nrow(neoipcr:::validation_rule_65(
    patient_stays_ds(2L, c(2L, 3L)), NULL)), 0L)
})

test_that("rule 65 compares each patient against its own stays alone", {
  # Patient 1's stays both sit elsewhere and patient 2 sits in the
  # department of one of its stays; comparing the two patients' stays
  # together instead of per patient would let patient 2's matching stay
  # silence patient 1's finding.
  result <- neoipcr:::validation_rule_65(
    patient_stays_ds(c(1L, 2L), c(2L, 3L, 2L), patient_keys = c(1L, 1L, 2L)),
    NULL)
  expect_equal(nrow(result), 1L)
  expect_equal(result$patient_key, 1L)
  expect_equal(nrow(result$context[[1]]), 2L)
})

test_that("rule 65 flags where only some stays carry a department and none matches", {
  # A stay whose department is missing proves neither side; the one
  # comparable stay differs, so the patient is flagged and the context still
  # holds one row per stay.
  result <- neoipcr:::validation_rule_65(
    patient_stays_ds(1L, c(NA_integer_, 2L)), NULL)
  expect_equal(nrow(result), 1L)
  expect_equal(nrow(result$context[[1]]), 2L)
})

test_that("rule 65 leaves a missing department or no comparable stay alone", {
  expect_equal(nrow(neoipcr:::validation_rule_65(
    patient_stays_ds(NA_integer_, 2L), NULL)), 0L)
  # Stays without a department leave the rule nothing to compare to.
  expect_equal(nrow(neoipcr:::validation_rule_65(
    patient_stays_ds(1L, NA_integer_), NULL)), 0L)
  # A patient with no stays has none to differ from.
  expect_equal(nrow(neoipcr:::validation_rule_65(
    make_test_ds(
      patients    = make_test_patients(1, department_key = 1L),
      enrollments = make_test_enrollments(0)), NULL)), 0L)
})

test_that("rule 65 honours exceptions", {
  expect_equal(nrow(neoipcr:::validation_rule_65(
    patient_stays_ds(1L, c(2L, 3L)),
    make_test_exceptions(65L, patient_key = 1L))), 0L)
})

test_that("rule 65 skips when the patients or the enrolments lack their department", {
  ds <- patient_stays_ds(1L, c(2L, 3L))
  for (table in c("patients", "enrollments")) {
    without <- ds
    without[[table]]$department_key <- NULL
    expect_no_warning(result <- neoipcr:::validation_rule_65(without, NULL))
    expect_null(result)
  }
})

test_that("validate reports both department warnings on one drifted record", {
  ds <- make_test_ds(
    patients = make_test_patients(1, department_key = 1L),
    enrollments = make_test_enrollments(1, patient_keys = 1L,
      department_key = 2L),
    events = make_test_events(1, enrollment_keys = 1L, patient_keys = 1L,
      event_type_keys           = "adm",
      event_department_key      = 3L,
      enrollment_department_key = 2L))
  result <- neoipcr::validate(ds, rules = c(64L, 65L))
  expect_equal(sort(result$rule_id), c(64L, 65L))
})
