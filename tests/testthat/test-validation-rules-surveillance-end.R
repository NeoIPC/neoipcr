# Tests for R/validation-rules-surveillance-end.R — rules 18, 21, 51–54, 62, 63, and 74.

# One enrolment from 2024-01-01 with an admission event (key 1) and an end
# event on 2024-01-11 (key 2), whose surveillance-end form takes `...`.
surveillance_end_ds <- function(..., substance_days = NULL)
  make_test_ds(
    patients    = make_test_patients(1),
    enrollments = make_test_enrollments(1,
      patient_keys = 1L,
      enrolledAt = as.Date("2024-01-01")),
    events = make_test_events(2,
      enrollment_keys = c(1L, 1L),
      patient_keys    = c(1L, 1L),
      event_type_keys = c("adm", "end"),
      occurredAt = as.Date(c("2024-01-01", "2024-01-11"))),
    surveillanceEndData = make_test_surveillance_end_data(event_keys = 2L, ...),
    substanceDays = if (is.null(substance_days))
      make_test_substance_days(integer(0))
    else
      make_test_substance_days(rep(2L, length(substance_days)), days = substance_days))

# --- Rule 18: patient days validation ---

test_that("rule 18 detects patient_days mismatch", {
  # Formula: patient_days_calculated = 1 + (end_date - enrollment_date)
  # enrollment Jan 1 → end Jan 11 → 1 + 10 = 11
  ds <- surveillance_end_ds(patient_days = 999L)
  result <- neoipcr:::validation_rule_18(ds, NULL)
  expect_equal(nrow(result), 1L)
  expect_declared_context(result)
  expect_declared_form(result, ds)
  expect_equal(result$rule_id, 18L)
  expect_equal(result$event_key, 2L)
  expect_named(result$context[[1]], c("patient_days", "patient_days_calculated"))
  expect_equal(result$context[[1]]$patient_days_calculated, 11L)
})

test_that("rule 18 returns no rows when patient_days is correct", {
  expect_equal(nrow(neoipcr:::validation_rule_18(surveillance_end_ds(patient_days = 11L), NULL)), 0L)
})

test_that("rule 18 detects missing (NA) patient_days", {
  # patient_days is compulsory + auto-calculated in DHIS2; a missing value
  # bypassed that calculation and must be flagged. Without the is.na() guard
  # the `NA != calculated` comparison is NA and filter() would drop it.
  result <- neoipcr:::validation_rule_18(surveillance_end_ds(patient_days = NA_integer_), NULL)
  expect_equal(nrow(result), 1L)
  expect_equal(result$rule_id, 18L)
  expect_true(1L %in% result$patient_key)
})

test_that("rule 18 detects a completed form that stores no value, and no other empty form", {
  ds <- surveillance_end_ds()
  ds$surveillanceEndData <- ds$surveillanceEndData[0, ]
  result <- neoipcr:::validation_rule_18(ds, NULL)
  expect_equal(nrow(result), 1L)
  expect_declared_context(result)
  expect_equal(result$enrollment_key, 1L)
  expect_equal(result$event_key, 2L)
  expect_true(is.na(result$context[[1]]$patient_days))
  expect_equal(result$context[[1]]$patient_days_calculated, 11L)
  ds$events$status <- factor(c("COMPLETED", "ACTIVE"), levels = neoipcr:::.event_status_levels)
  expect_equal(nrow(neoipcr:::validation_rule_18(ds, NULL)), 0L)
})

test_that("rule 18 judges the patient days of a form not yet completed", {
  ds <- surveillance_end_ds(patient_days = 999L)
  ds$events$status <- factor(c("COMPLETED", "ACTIVE"), levels = neoipcr:::.event_status_levels)
  expect_equal(nrow(neoipcr:::validation_rule_18(ds, NULL)), 1L)
})

test_that("rule 18 honours exceptions", {
  result <- neoipcr:::validation_rule_18(
    surveillance_end_ds(patient_days = 999L), make_test_exceptions(18L, enrollment_key = 1L))
  expect_equal(nrow(result), 0L)
})

test_that("rule 18 skips without a warning when patient_days is absent", {
  ds <- surveillance_end_ds(patient_days = 999L)
  ds$surveillanceEndData$patient_days <- NULL
  expect_no_warning(result <- neoipcr:::validation_rule_18(ds, NULL))
  expect_null(result)
})

# --- Rule 21: substance days sum to less than the antibiotic days ---

test_that("rule 21 detects substance days short of the antibiotic days", {
  ds <- surveillance_end_ds(ab_days = 5L, substance_days = c(2L, 2L))
  result <- neoipcr:::validation_rule_21(ds, NULL)
  expect_equal(nrow(result), 1L)
  expect_declared_context(result)
  expect_declared_form(result, ds)
  expect_equal(result$rule_id, 21L)
  expect_equal(result$event_key, 2L)
  expect_named(result$context[[1]], c("ab_substance_days", "ab_days"))
  expect_equal(result$context[[1]]$ab_substance_days, 4L)
  expect_equal(result$context[[1]]$ab_days, 5L)
})

test_that("rule 21 counts antibiotic days with no substance recorded as a shortfall", {
  result <- neoipcr:::validation_rule_21(surveillance_end_ds(ab_days = 5L), NULL)
  expect_equal(nrow(result), 1L)
  expect_equal(result$context[[1]]$ab_substance_days, 0L)
})

test_that("rule 21 returns no rows when the substance days reach or exceed the antibiotic days", {
  # Combination therapy: several substances on one day exceed the count.
  expect_equal(nrow(neoipcr:::validation_rule_21(
    surveillance_end_ds(ab_days = 5L, substance_days = c(3L, 2L)), NULL)), 0L)
  expect_equal(nrow(neoipcr:::validation_rule_21(
    surveillance_end_ds(ab_days = 5L, substance_days = c(5L, 5L)), NULL)), 0L)
})

test_that("rule 21 does not check a record without antibiotic days", {
  expect_equal(nrow(neoipcr:::validation_rule_21(surveillance_end_ds(ab_days = 0L), NULL)), 0L)
})

test_that("rule 21 honours exceptions", {
  result <- neoipcr:::validation_rule_21(
    surveillance_end_ds(ab_days = 5L, substance_days = c(2L, 2L)),
    make_test_exceptions(21L, enrollment_key = 1L))
  expect_equal(nrow(result), 0L)
})

test_that("rule 21 skips without a warning when the substance days or the antibiotic days are absent", {
  ds <- surveillance_end_ds(ab_days = 5L, substance_days = c(2L, 2L))
  ds$substanceDays$days <- NULL
  expect_no_warning(result <- neoipcr:::validation_rule_21(ds, NULL))
  expect_null(result)
  ds <- surveillance_end_ds(ab_days = 5L, substance_days = c(2L, 2L))
  ds$surveillanceEndData$ab_days <- NULL
  expect_no_warning(result <- neoipcr:::validation_rule_21(ds, NULL))
  expect_null(result)
})

# --- Rule 51: a cumulative count above the patient days ---

# The fixture's counts (3 CVC, 2 PVC, 1 INV, 1 NIV, 2 ventilation, 5
# antibiotic, 8 human milk, 4 kangaroo care, 6 probiotic days) all fit in the
# 11 patient days the enrolment's dates imply.
counts_ds <- function(...)
  surveillance_end_ds(patient_days = 11L, ...)

test_that("rule 51 detects a count above the patient days", {
  ds <- counts_ds(cvc_days = 12L)
  result <- neoipcr:::validation_rule_51(ds, NULL)
  expect_equal(nrow(result), 1L)
  expect_declared_context(result)
  expect_declared_form(result, ds)
  expect_equal(result$rule_id, 51L)
  expect_equal(result$enrollment_key, 1L)
  expect_equal(result$event_key, 2L)
  expect_named(result$context[[1]], c("count", "days", "patient_days"))
  expect_equal(result$context[[1]]$count, "cvc_days")
  expect_equal(result$context[[1]]$days, 12L)
  expect_equal(result$context[[1]]$patient_days, 11L)
})

test_that("rule 51 bounds every cumulative count", {
  for (count in c("cvc_days", "pvc_days", "inv_days", "niv_days", "vs_days", "ab_days",
                  "human_milk_days", "kangaroo_care_days", "probiotic_days")) {
    result <- neoipcr:::validation_rule_51(
      do.call(counts_ds, rlang::set_names(list(20L), count)), NULL)
    expect_equal(nrow(result), 1L, info = count)
    expect_equal(result$context[[1]]$count, count)
  }
})

test_that("rule 51 records one finding per count that exceeds the patient days", {
  result <- neoipcr:::validation_rule_51(counts_ds(cvc_days = 12L, ab_days = 20L), NULL)
  expect_equal(nrow(result), 2L)
  expect_equal(result$enrollment_key, c(1L, 1L))
  expect_true(all(vapply(result$context, nrow, integer(1)) == 1L))
  expect_setequal(vapply(result$context, \(ctx) ctx$count, character(1)), c("cvc_days", "ab_days"))
})

test_that("rule 51 bounds the invasive and non-invasive ventilation days together", {
  # Six days of each fit the patient days, twelve of ventilation do not.
  result <- neoipcr:::validation_rule_51(
    counts_ds(inv_days = 6L, niv_days = 6L, vs_days = 12L), NULL)
  expect_equal(nrow(result), 1L)
  expect_equal(result$context[[1]]$count, "vs_days")
  expect_equal(result$context[[1]]$days, 12L)
})

test_that("rule 51 accepts a count equal to the patient days and does not judge a missing one", {
  expect_equal(nrow(neoipcr:::validation_rule_51(counts_ds(cvc_days = 11L), NULL)), 0L)
  expect_equal(nrow(neoipcr:::validation_rule_51(counts_ds(cvc_days = NA_integer_), NULL)), 0L)
  # Without patient days there is nothing to compare with: rule 18's finding.
  expect_equal(nrow(neoipcr:::validation_rule_51(
    surveillance_end_ds(patient_days = NA_integer_, cvc_days = 12L), NULL)), 0L)
})

test_that("rule 51 honours exceptions", {
  result <- neoipcr:::validation_rule_51(
    counts_ds(cvc_days = 12L, ab_days = 20L), make_test_exceptions(51L, enrollment_key = 1L))
  expect_equal(nrow(result), 0L)
})

test_that("rule 51 skips without a warning when the patient days or a count is absent", {
  for (col in c("patient_days", "vs_days", "probiotic_days")) {
    ds <- counts_ds(cvc_days = 12L)
    ds$surveillanceEndData[[col]] <- NULL
    expect_no_warning(result <- neoipcr:::validation_rule_51(ds, NULL))
    expect_null(result)
  }
})

# --- Rules 52 to 54: the antibiotic substance slots ---

# The `surveillance_end_ds()` enrolment with one substance slot per element
# of `codes` and `days`, in slot order, and a surveillance-end form taking
# `...` with 11 patient days. The patient days are an argument of their own
# because a rule of this family is bounded by them, and the fixture reads
# its overrides by name: a `patient_days` arriving through `...` would share
# the name with the explicit argument below, and the name-subscript returns
# the first match, so it would be silently ignored.
substance_slots_ds <- function(codes, days, patient_days = 11L, ...)
  make_test_ds(
    patients    = make_test_patients(1),
    enrollments = make_test_enrollments(1,
      patient_keys = 1L,
      enrolledAt = as.Date("2024-01-01")),
    events = make_test_events(2,
      enrollment_keys = c(1L, 1L),
      patient_keys    = c(1L, 1L),
      event_type_keys = c("adm", "end"),
      occurredAt = as.Date(c("2024-01-01", "2024-01-11"))),
    surveillanceEndData = make_test_surveillance_end_data(
      event_keys = 2L, patient_days = patient_days, ...),
    substanceDays = make_test_substance_days(
      rep(2L, length(codes)),
      index = seq_along(codes), substance_code = codes, days = as.integer(days)))

slot_contexts <- function(result)
  dplyr::bind_rows(result$context)

test_that("rule 52 detects days recorded without a substance", {
  ds <- substance_slots_ds(c("J01CA04", NA), c(3L, 2L))
  result <- neoipcr:::validation_rule_52(ds, NULL)
  expect_equal(nrow(result), 1L)
  expect_declared_context(result)
  expect_declared_form(result, ds)
  expect_equal(result$rule_id, 52L)
  expect_equal(result$enrollment_key, 1L)
  expect_equal(result$event_key, 2L)
  expect_named(result$context[[1]], c("index", "substance_code", "substance", "days"))
  expect_equal(result$context[[1]]$index, 2L)
  expect_true(is.na(result$context[[1]]$substance_code))
  expect_true(is.na(result$context[[1]]$substance))
  expect_equal(result$context[[1]]$days, 2L)
})

test_that("rule 52 detects a substance recorded without its days", {
  result <- neoipcr:::validation_rule_52(
    substance_slots_ds(c("J01CA04", "J01CR02"), c(3L, NA)), NULL)
  expect_equal(nrow(result), 1L)
  expect_equal(result$context[[1]]$index, 2L)
  expect_equal(result$context[[1]]$substance_code, "J01CR02")
  # The substance is named as the form shows it, from the option set.
  expect_equal(result$context[[1]]$substance, "Amoxicillin/Clavulanic-acid")
  expect_true(is.na(result$context[[1]]$days))
  # Zero days are no days.
  result <- neoipcr:::validation_rule_52(
    substance_slots_ds(c("J01CA04", "J01CR02"), c(3L, 0L)), NULL)
  expect_equal(nrow(result), 1L)
  expect_equal(result$context[[1]]$days, 0L)
})

test_that("rules 52 to 54 name a substance the option set does not carry by its code alone", {
  # A code outside the option set is the NeoIPC coordinating centre's
  # problem; the finding still shows the slot, with the code and no name.
  result <- neoipcr:::validation_rule_52(
    substance_slots_ds("J99XX99", NA_integer_), NULL)
  expect_equal(nrow(result), 1L)
  expect_equal(result$context[[1]]$substance_code, "J99XX99")
  expect_true(is.na(result$context[[1]]$substance))
})

test_that("rule 52 records one finding per slot", {
  result <- neoipcr:::validation_rule_52(
    substance_slots_ds(c("J01CA04", NA, "J01CR02"), c(3L, 2L, NA)), NULL)
  expect_equal(nrow(result), 2L)
  expect_true(all(vapply(result$context, nrow, integer(1)) == 1L))
  expect_equal(slot_contexts(result)$index, c(2L, 3L))
})

test_that("rule 52 returns no rows for complete slots or no slots", {
  expect_equal(nrow(neoipcr:::validation_rule_52(
    substance_slots_ds(c("J01CA04", "J01CR02"), c(3L, 2L)), NULL)), 0L)
  # One day is the smallest count the form admits, and a complete slot.
  expect_equal(nrow(neoipcr:::validation_rule_52(
    substance_slots_ds("J01CA04", 1L), NULL)), 0L)
  expect_equal(nrow(neoipcr:::validation_rule_52(
    substance_slots_ds(character(), integer()), NULL)), 0L)
  # A slot empty on both sides holds nothing to be incomplete.
  expect_equal(nrow(neoipcr:::validation_rule_52(
    substance_slots_ds(c(NA, NA), c(NA, 0L)), NULL)), 0L)
})

test_that("rule 52 honours exceptions", {
  result <- neoipcr:::validation_rule_52(
    substance_slots_ds(c("J01CA04", NA), c(3L, 2L)),
    make_test_exceptions(52L, enrollment_key = 1L))
  expect_equal(nrow(result), 0L)
})

test_that("rule 53 detects a substance's days above the antibiotic days", {
  ds <- substance_slots_ds(c("J01CA04", "J01CR02"), c(2L, 5L), ab_days = 4L)
  result <- neoipcr:::validation_rule_53(ds, NULL)
  expect_equal(nrow(result), 1L)
  expect_declared_context(result)
  expect_declared_form(result, ds)
  expect_equal(result$rule_id, 53L)
  expect_equal(result$enrollment_key, 1L)
  expect_equal(result$event_key, 2L)
  expect_named(result$context[[1]],
               c("index", "substance_code", "substance", "days", "ab_days", "patient_days"))
  expect_equal(result$context[[1]]$index, 2L)
  expect_equal(result$context[[1]]$substance_code, "J01CR02")
  expect_equal(result$context[[1]]$substance, "Amoxicillin/Clavulanic-acid")
  expect_equal(result$context[[1]]$days, 5L)
  expect_equal(result$context[[1]]$ab_days, 4L)
  expect_equal(result$context[[1]]$patient_days, 11L)
})

test_that("rule 53 detects a substance's days above the patient days and a substance without antibiotic days", {
  result <- neoipcr:::validation_rule_53(
    substance_slots_ds("J01CA04", 12L, ab_days = 12L), NULL)
  expect_equal(nrow(result), 1L)
  expect_equal(result$context[[1]]$days, 12L)
  # A substance on a form with no antibiotic days exceeds them with its
  # first day.
  result <- neoipcr:::validation_rule_53(
    substance_slots_ds("J01CA04", 1L, ab_days = 0L), NULL)
  expect_equal(nrow(result), 1L)
  expect_equal(result$context[[1]]$ab_days, 0L)
})

test_that("rule 53 records one finding per slot", {
  result <- neoipcr:::validation_rule_53(
    substance_slots_ds(c("J01CA04", "J01CR02", "J01DH02"), c(5L, 5L, 1L), ab_days = 4L), NULL)
  expect_equal(nrow(result), 2L)
  expect_true(all(vapply(result$context, nrow, integer(1)) == 1L))
  expect_equal(slot_contexts(result)$index, c(1L, 2L))
})

test_that("rule 53 accepts days equal to either bound and leaves a slot without days to rule 52", {
  expect_equal(nrow(neoipcr:::validation_rule_53(
    substance_slots_ds("J01CA04", 4L, ab_days = 4L), NULL)), 0L)
  expect_equal(nrow(neoipcr:::validation_rule_53(
    substance_slots_ds("J01CA04", 11L, ab_days = 11L), NULL)), 0L)
  expect_equal(nrow(neoipcr:::validation_rule_53(
    substance_slots_ds("J01CA04", NA, ab_days = 4L), NULL)), 0L)
  # Without antibiotic days the patient days still bound the slot.
  expect_equal(nrow(neoipcr:::validation_rule_53(
    substance_slots_ds("J01CA04", 4L, ab_days = NA_integer_), NULL)), 0L)
  expect_equal(nrow(neoipcr:::validation_rule_53(
    substance_slots_ds("J01CA04", 12L, ab_days = NA_integer_), NULL)), 1L)
})

test_that("rule 53 honours exceptions", {
  result <- neoipcr:::validation_rule_53(
    substance_slots_ds("J01CA04", 5L, ab_days = 4L),
    make_test_exceptions(53L, enrollment_key = 1L))
  expect_equal(nrow(result), 0L)
})

test_that("rule 54 detects a substance recorded in two slots", {
  ds <- substance_slots_ds(c("J01CA04", "J01CR02", "J01CA04"), c(1L, 1L, 1L))
  result <- neoipcr:::validation_rule_54(ds, NULL)
  expect_equal(nrow(result), 1L)
  expect_declared_context(result)
  expect_declared_form(result, ds)
  expect_equal(result$rule_id, 54L)
  expect_equal(result$enrollment_key, 1L)
  expect_equal(result$event_key, 2L)
  expect_named(result$context[[1]], c("substance_code", "substance", "index", "index_other",
                                      "days", "days_other", "ab_days", "substance_days"))
  expect_equal(result$context[[1]]$substance_code, "J01CA04")
  expect_equal(result$context[[1]]$substance, "Amoxicillin")
  expect_equal(result$context[[1]]$index, 1L)
  expect_equal(result$context[[1]]$index_other, 3L)
})

test_that("rule 54 records both slots' days, the substance's total and the antibiotic days", {
  result <- neoipcr:::validation_rule_54(
    substance_slots_ds(c("J01CA04", "J01CR02", "J01CA04"), c(3L, 2L, 4L), ab_days = 7L), NULL)
  context <- result$context[[1]]
  expect_equal(context$days, 3L)
  expect_equal(context$days_other, 4L)
  # The total takes the substance's slots only, not the other substance.
  expect_equal(context$substance_days, 7L)
  expect_equal(context$ab_days, 7L)
})

test_that("rule 54 totals every slot of the substance on each of its pairs", {
  result <- neoipcr:::validation_rule_54(
    substance_slots_ds(c("J01CA04", "J01CA04", "J01CA04"), c(2L, 3L, 4L), ab_days = 9L), NULL)
  expect_equal(slot_contexts(result)$substance_days, c(9L, 9L, 9L))
})

test_that("rule 54 leaves to rule 62 a pair whose slots both hold days beyond the antibiotic days", {
  ds <- substance_slots_ds(c("J01CA04", "J01CA04"), c(3L, 4L), ab_days = 6L)
  expect_equal(nrow(neoipcr:::validation_rule_54(ds, NULL)), 0L)
  expect_equal(nrow(neoipcr:::validation_rule_62(ds, NULL)), 1L)
  # A slot without days, or with a zero, proves nothing about the other's
  # days, so its pairs stay rule 54's while the two slots that hold days go
  # to rule 62.
  ds <- substance_slots_ds(c("J01CA04", "J01CA04", "J01CA04"), c(3L, NA, 4L), ab_days = 6L)
  pairs <- slot_contexts(neoipcr:::validation_rule_54(ds, NULL))
  expect_equal(pairs$index,       c(1L, 2L))
  expect_equal(pairs$index_other, c(2L, 3L))
  expect_equal(pairs$substance_days, c(7L, 7L))
  expect_equal(nrow(neoipcr:::validation_rule_62(ds, NULL)), 1L)
  ds <- substance_slots_ds(c("J01CA04", "J01CA04"), c(0L, 7L), ab_days = 6L)
  expect_equal(nrow(neoipcr:::validation_rule_54(ds, NULL)), 1L)
  expect_equal(nrow(neoipcr:::validation_rule_62(ds, NULL)), 0L)
})

test_that("rule 54 counts a slot without days as none and records no total when no slot has days", {
  context <- neoipcr:::validation_rule_54(
    substance_slots_ds(c("J01CA04", "J01CA04"), c(3L, NA)), NULL)$context[[1]]
  expect_equal(context$days, 3L)
  expect_true(is.na(context$days_other))
  expect_equal(context$substance_days, 3L)
  context <- neoipcr:::validation_rule_54(
    substance_slots_ds(c("J01CA04", "J01CA04"), c(NA, NA)), NULL)$context[[1]]
  expect_true(is.na(context$substance_days))
})

test_that("rule 54 records a zero as stored", {
  context <- neoipcr:::validation_rule_54(
    substance_slots_ds(c("J01CA04", "J01CA04"), c(0L, 3L), ab_days = 0L), NULL)$context[[1]]
  expect_equal(context$days, 0L)
  expect_equal(context$substance_days, 3L)
  expect_equal(context$ab_days, 0L)
})

test_that("rule 54 totals each form's slots beside that form's antibiotic days", {
  # Two enrolments, each with a surveillance-end form recording the substance
  # twice: 3 and 3 days of 6 antibiotic days, and 4 and 4 days of 9.
  ds <- make_test_ds(
    patients    = make_test_patients(2),
    enrollments = make_test_enrollments(2,
      patient_keys = 1:2,
      enrolledAt = as.Date(c("2024-01-01", "2024-01-01"))),
    events = make_test_events(4,
      enrollment_keys = c(1L, 1L, 2L, 2L),
      patient_keys    = c(1L, 1L, 2L, 2L),
      event_type_keys = c("adm", "end", "adm", "end"),
      occurredAt = as.Date(c("2024-01-01", "2024-01-11", "2024-01-01", "2024-01-11"))),
    surveillanceEndData = make_test_surveillance_end_data(
      event_keys = c(2L, 4L), patient_days = c(11L, 11L), ab_days = c(6L, 9L)),
    substanceDays = make_test_substance_days(
      c(2L, 2L, 4L, 4L),
      index = c(1L, 2L, 1L, 2L), substance_code = rep("J01CA04", 4L),
      days = c(3L, 3L, 4L, 4L)))
  result <- neoipcr:::validation_rule_54(ds, NULL)
  expect_equal(nrow(result), 2L)
  by_form <- slot_contexts(result)[order(result$event_key), ]
  expect_equal(by_form$substance_days, c(6L, 8L))
  expect_equal(by_form$ab_days, c(6L, 9L))
})

test_that("rule 54 reports a pair whatever the form's antibiotic days", {
  # No antibiotic days recorded on the form.
  ds <- substance_slots_ds(c("J01CA04", "J01CA04"), c(1L, 1L), ab_days = NA_integer_)
  expect_true(is.na(neoipcr:::validation_rule_54(ds, NULL)$context[[1]]$ab_days))
  # No form data for the end event at all.
  ds <- substance_slots_ds(c("J01CA04", "J01CA04"), c(1L, 1L))
  ds$surveillanceEndData <- ds$surveillanceEndData[0L, ]
  result <- neoipcr:::validation_rule_54(ds, NULL)
  expect_equal(nrow(result), 1L)
  expect_true(is.na(result$context[[1]]$ab_days))
  # A dataset without the column runs the rule rather than skipping it.
  ds <- substance_slots_ds(c("J01CA04", "J01CA04"), c(1L, 1L))
  ds$surveillanceEndData$ab_days <- NULL
  expect_no_warning(result <- neoipcr:::validation_rule_54(ds, NULL))
  expect_equal(nrow(result), 1L)
  expect_declared_context(result)
  expect_true(is.na(result$context[[1]]$ab_days))
})

test_that("a pair the patient days prove a mistake goes to rule 63, not rule 54", {
  # Rule 63's case: the substance's slots sum above the form's patient days
  # while its antibiotic days go unrecorded, so rule 62 cannot judge them.
  # The pair proves a mistake through the patient days, and the same run of
  # validate() must not report it as the warning's as well.
  ds <- substance_slots_ds(c("J01CA04", "J01CA04"), c(7L, 7L),
                           ab_days = NA_integer_)
  expect_equal(nrow(neoipcr:::validation_rule_63(ds, NULL)), 1L)
  expect_equal(nrow(neoipcr:::validation_rule_54(ds, NULL)), 0L)
  findings <- neoipcr::validate(ds)
  expect_equal(nrow(findings[findings$rule_id == 63L, ]), 1L)
  expect_equal(nrow(findings[findings$rule_id == 54L, ]), 0L)
  expect_equal(nrow(findings[findings$rule_id == 62L, ]), 0L)
  # A sum the patient days do not bound stays the warning's.
  ds <- substance_slots_ds(c("J01CA04", "J01CA04"), c(5L, 5L),
                           ab_days = NA_integer_)
  expect_equal(nrow(neoipcr:::validation_rule_63(ds, NULL)), 0L)
  expect_equal(nrow(neoipcr:::validation_rule_54(ds, NULL)), 1L)
})

test_that("rule 54 records one finding per pair of slots", {
  result <- neoipcr:::validation_rule_54(
    substance_slots_ds(c("J01CA04", "J01CA04", "J01CA04"), c(1L, 1L, 1L)), NULL)
  expect_equal(nrow(result), 3L)
  expect_true(all(vapply(result$context, nrow, integer(1)) == 1L))
  pairs <- slot_contexts(result)
  expect_equal(pairs$index,       c(1L, 1L, 2L))
  expect_equal(pairs$index_other, c(2L, 3L, 3L))
})

test_that("rule 54 returns no rows for distinct substances or for slots without a substance", {
  expect_equal(nrow(neoipcr:::validation_rule_54(
    substance_slots_ds(c("J01CA04", "J01CR02"), c(1L, 1L)), NULL)), 0L)
  # Two slots holding days alone are rule 52's, not a substance twice.
  expect_equal(nrow(neoipcr:::validation_rule_54(
    substance_slots_ds(c(NA, NA), c(1L, 1L)), NULL)), 0L)
})

test_that("rule 54 pairs the slots of one form only", {
  # The same substance on the surveillance-end forms of two enrolments, in
  # different slots, is once per form.
  ds <- make_test_ds(
    patients    = make_test_patients(1),
    enrollments = make_test_enrollments(2, patient_keys = c(1L, 1L)),
    events = make_test_events(2,
      enrollment_keys = c(1L, 2L),
      event_type_keys = c("end", "end")),
    substanceDays = make_test_substance_days(
      c(1L, 2L), index = c(1L, 2L), substance_code = c("J01CA04", "J01CA04"), days = c(2L, 2L)))
  expect_equal(nrow(neoipcr:::validation_rule_54(ds, NULL)), 0L)
})

test_that("rule 54 honours exceptions", {
  result <- neoipcr:::validation_rule_54(
    substance_slots_ds(c("J01CA04", "J01CA04"), c(1L, 1L)),
    make_test_exceptions(54L, enrollment_key = 1L))
  expect_equal(nrow(result), 0L)
})

test_that("rule 62 detects a substance whose slots add up to more than the antibiotic days", {
  ds <- substance_slots_ds(c("J01CA04", "J01CR02", "J01CA04"), c(3L, 2L, 4L), ab_days = 6L)
  result <- neoipcr:::validation_rule_62(ds, NULL)
  expect_equal(nrow(result), 1L)
  expect_declared_context(result)
  expect_declared_form(result, ds)
  expect_equal(result$rule_id, 62L)
  expect_equal(result$patient_key, 1L)
  expect_equal(result$enrollment_key, 1L)
  expect_equal(result$event_key, 2L)
  expect_named(result$context[[1]], c("substance_code", "substance", "substance_days", "ab_days"))
  expect_equal(result$context[[1]]$substance_code, "J01CA04")
  expect_equal(result$context[[1]]$substance, "Amoxicillin")
  # The total takes the substance's slots only, not the other substance.
  expect_equal(result$context[[1]]$substance_days, 7L)
  expect_equal(result$context[[1]]$ab_days, 6L)
})

test_that("rule 62 accepts a total equal to the antibiotic days", {
  expect_equal(nrow(neoipcr:::validation_rule_62(
    substance_slots_ds(c("J01CA04", "J01CA04"), c(3L, 3L), ab_days = 6L), NULL)), 0L)
})

test_that("rule 62 records one finding per substance and form", {
  result <- neoipcr:::validation_rule_62(
    substance_slots_ds(c("J01CA04", "J01CA04", "J01CR02", "J01CA04", "J01CR02"),
                       c(2L, 3L, 3L, 4L, 3L), ab_days = 5L), NULL)
  expect_equal(nrow(result), 2L)
  expect_true(all(vapply(result$context, nrow, integer(1)) == 1L))
  by_substance <- slot_contexts(result)
  by_substance <- by_substance[order(by_substance$substance_code), ]
  expect_equal(by_substance$substance_code, c("J01CA04", "J01CR02"))
  expect_equal(by_substance$substance_days, c(9L, 6L))
})

test_that("rule 62 judges only a substance in two or more slots that hold days", {
  # A slot alone above the antibiotic days is rule 53's.
  expect_equal(nrow(neoipcr:::validation_rule_62(
    substance_slots_ds("J01CA04", 7L, ab_days = 6L), NULL)), 0L)
  # A slot without days, or with a zero, adds nothing and makes no second
  # slot.
  expect_equal(nrow(neoipcr:::validation_rule_62(
    substance_slots_ds(c("J01CA04", "J01CA04"), c(7L, NA), ab_days = 6L), NULL)), 0L)
  expect_equal(nrow(neoipcr:::validation_rule_62(
    substance_slots_ds(c("J01CA04", "J01CA04"), c(7L, 0L), ab_days = 6L), NULL)), 0L)
  result <- neoipcr:::validation_rule_62(
    substance_slots_ds(c("J01CA04", "J01CA04", "J01CA04"), c(3L, NA, 4L), ab_days = 6L), NULL)
  expect_equal(result$context[[1]]$substance_days, 7L)
  # Days without a substance are rule 52's.
  expect_equal(nrow(neoipcr:::validation_rule_62(
    substance_slots_ds(c(NA, NA), c(4L, 4L), ab_days = 6L), NULL)), 0L)
})

test_that("rule 62 totals each form's slots against that form's antibiotic days", {
  # Two enrolments, each with a surveillance-end form recording the substance
  # twice: 3 and 3 days of 5 antibiotic days, and 4 and 4 days of 9.
  ds <- make_test_ds(
    patients    = make_test_patients(2),
    enrollments = make_test_enrollments(2,
      patient_keys = 1:2,
      enrolledAt = as.Date(c("2024-01-01", "2024-01-01"))),
    events = make_test_events(4,
      enrollment_keys = c(1L, 1L, 2L, 2L),
      patient_keys    = c(1L, 1L, 2L, 2L),
      event_type_keys = c("adm", "end", "adm", "end"),
      occurredAt = as.Date(c("2024-01-01", "2024-01-11", "2024-01-01", "2024-01-11"))),
    surveillanceEndData = make_test_surveillance_end_data(
      event_keys = c(2L, 4L), patient_days = c(11L, 11L), ab_days = c(5L, 9L)),
    substanceDays = make_test_substance_days(
      c(2L, 2L, 4L, 4L),
      index = c(1L, 2L, 1L, 2L), substance_code = rep("J01CA04", 4L),
      days = c(3L, 3L, 4L, 4L)))
  result <- neoipcr:::validation_rule_62(ds, NULL)
  expect_equal(nrow(result), 1L)
  expect_equal(result$event_key, 2L)
  expect_equal(result$context[[1]]$substance_days, 6L)
  expect_equal(result$context[[1]]$ab_days, 5L)
})

test_that("rule 62 does not judge a form without antibiotic days", {
  ds <- substance_slots_ds(c("J01CA04", "J01CA04"), c(3L, 4L), ab_days = NA_integer_)
  expect_equal(nrow(neoipcr:::validation_rule_62(ds, NULL)), 0L)
  # No form data for the end event at all.
  ds <- substance_slots_ds(c("J01CA04", "J01CA04"), c(3L, 4L), ab_days = 6L)
  ds$surveillanceEndData <- ds$surveillanceEndData[0L, ]
  expect_equal(nrow(neoipcr:::validation_rule_62(ds, NULL)), 0L)
})

test_that("rule 62 honours exceptions", {
  result <- neoipcr:::validation_rule_62(
    substance_slots_ds(c("J01CA04", "J01CA04"), c(3L, 4L), ab_days = 6L),
    make_test_exceptions(62L, enrollment_key = 1L))
  expect_equal(nrow(result), 0L)
})

# --- Rule 63: a substance's days beyond the patient days ---

test_that("rule 63 detects a substance whose slots add up to more than the patient days", {
  # The gap this rule closes: rule 62 does not judge a form whose antibiotic
  # days go unrecorded, and rule 53 bounds each slot alone, not the slots
  # together.
  ds <- substance_slots_ds(c("J01CA04", "J01CR02", "J01CA04"), c(6L, 2L, 6L),
                           ab_days = NA_integer_)
  expect_equal(nrow(neoipcr:::validation_rule_62(ds, NULL)), 0L)
  result <- neoipcr:::validation_rule_63(ds, NULL)
  expect_equal(nrow(result), 1L)
  expect_declared_context(result)
  expect_declared_form(result, ds)
  expect_equal(result$rule_id, 63L)
  expect_equal(result$patient_key, 1L)
  expect_equal(result$enrollment_key, 1L)
  expect_equal(result$event_key, 2L)
  expect_named(result$context[[1]], c("substance_code", "substance", "substance_days", "patient_days"))
  expect_equal(result$context[[1]]$substance_code, "J01CA04")
  expect_equal(result$context[[1]]$substance, "Amoxicillin")
  # The total takes the substance's slots only, not the other substance.
  expect_equal(result$context[[1]]$substance_days, 12L)
  expect_equal(result$context[[1]]$patient_days, 11L)
})

test_that("rule 63 accepts a total equal to the patient days", {
  expect_equal(nrow(neoipcr:::validation_rule_63(
    substance_slots_ds(c("J01CA04", "J01CA04"), c(6L, 5L)), NULL)), 0L)
})

test_that("rule 63 judges a form that records antibiotic days too", {
  # The sum stays within the form's 13 antibiotic days, so rule 62 is
  # silent, yet it passes the 11 patient days, which it may not.
  ds <- substance_slots_ds(c("J01CA04", "J01CA04"), c(6L, 6L), ab_days = 13L)
  expect_equal(nrow(neoipcr:::validation_rule_62(ds, NULL)), 0L)
  expect_equal(nrow(neoipcr:::validation_rule_63(ds, NULL)), 1L)
})

test_that("rule 63 records one finding per substance and form", {
  result <- neoipcr:::validation_rule_63(
    substance_slots_ds(c("J01CA04", "J01CA04", "J01CR02", "J01CA04", "J01CR02"),
                       c(4L, 5L, 7L, 5L, 6L)), NULL)
  # J01CA04 sums to 14 and J01CR02 to 13, both above the 11 patient days.
  expect_equal(nrow(result), 2L)
  expect_true(all(vapply(result$context, nrow, integer(1)) == 1L))
  by_substance <- slot_contexts(result)
  by_substance <- by_substance[order(by_substance$substance_code), ]
  expect_equal(by_substance$substance_code, c("J01CA04", "J01CR02"))
  expect_equal(by_substance$substance_days, c(14L, 13L))
})

test_that("rule 63 judges only a substance in two or more slots that hold days", {
  # A slot alone above the patient days is rule 53's.
  expect_equal(nrow(neoipcr:::validation_rule_63(
    substance_slots_ds("J01CA04", 12L), NULL)), 0L)
  # A slot without days, or with a zero, adds nothing and makes no second
  # slot.
  expect_equal(nrow(neoipcr:::validation_rule_63(
    substance_slots_ds(c("J01CA04", "J01CA04"), c(12L, NA)), NULL)), 0L)
  expect_equal(nrow(neoipcr:::validation_rule_63(
    substance_slots_ds(c("J01CA04", "J01CA04"), c(12L, 0L)), NULL)), 0L)
  result <- neoipcr:::validation_rule_63(
    substance_slots_ds(c("J01CA04", "J01CA04", "J01CA04"), c(5L, NA, 7L)), NULL)
  expect_equal(result$context[[1]]$substance_days, 12L)
  # Days without a substance are rule 52's.
  expect_equal(nrow(neoipcr:::validation_rule_63(
    substance_slots_ds(c(NA, NA), c(6L, 6L)), NULL)), 0L)
})

test_that("rule 63 totals each form's slots against that form's patient days", {
  # Two enrolments, each with a surveillance-end form recording the substance
  # twice: 3 and 5 days of 11 patient days, and 4 and 5 days of 8.
  ds <- make_test_ds(
    patients    = make_test_patients(2),
    enrollments = make_test_enrollments(2,
      patient_keys = 1:2,
      enrolledAt = as.Date(c("2024-01-01", "2024-01-01"))),
    events = make_test_events(4,
      enrollment_keys = c(1L, 1L, 2L, 2L),
      patient_keys    = c(1L, 1L, 2L, 2L),
      event_type_keys = c("adm", "end", "adm", "end"),
      occurredAt = as.Date(c("2024-01-01", "2024-01-11", "2024-01-01", "2024-01-09"))),
    surveillanceEndData = make_test_surveillance_end_data(
      event_keys = c(2L, 4L), patient_days = c(11L, 8L), ab_days = c(10L, 10L)),
    substanceDays = make_test_substance_days(
      c(2L, 2L, 4L, 4L),
      index = c(1L, 2L, 1L, 2L), substance_code = rep("J01CA04", 4L),
      days = c(3L, 5L, 4L, 5L)))
  result <- neoipcr:::validation_rule_63(ds, NULL)
  expect_equal(nrow(result), 1L)
  expect_equal(result$event_key, 4L)
  expect_equal(result$context[[1]]$substance_days, 9L)
  expect_equal(result$context[[1]]$patient_days, 8L)
})

test_that("rule 63 does not judge a form without patient days", {
  ds <- substance_slots_ds(c("J01CA04", "J01CA04"), c(6L, 6L), patient_days = NA_integer_)
  expect_equal(nrow(neoipcr:::validation_rule_63(ds, NULL)), 0L)
  # No form data for the end event at all.
  ds <- substance_slots_ds(c("J01CA04", "J01CA04"), c(6L, 6L))
  ds$surveillanceEndData <- ds$surveillanceEndData[0L, ]
  expect_equal(nrow(neoipcr:::validation_rule_63(ds, NULL)), 0L)
})

test_that("rule 63 honours exceptions", {
  result <- neoipcr:::validation_rule_63(
    substance_slots_ds(c("J01CA04", "J01CA04"), c(6L, 6L)),
    make_test_exceptions(63L, enrollment_key = 1L))
  expect_equal(nrow(result), 0L)
})

test_that("rule 63 judges without an antibiotic days column, which it never reads", {
  ds <- substance_slots_ds(c("J01CA04", "J01CA04"), c(6L, 6L))
  ds$surveillanceEndData$ab_days <- NULL
  expect_no_warning(result <- neoipcr:::validation_rule_63(ds, NULL))
  expect_equal(nrow(result), 1L)
})

test_that("rules 52 to 54, 62, and 63 skip without a warning when a slot column or a bound is absent", {
  slot_rules <- list(neoipcr:::validation_rule_52, neoipcr:::validation_rule_53,
                     neoipcr:::validation_rule_54, neoipcr:::validation_rule_62,
                     neoipcr:::validation_rule_63)
  for (col in c("index", "substance_code", "days")) {
    for (rule in slot_rules) {
      ds <- substance_slots_ds(c("J01CA04", NA), c(3L, 2L))
      ds$substanceDays[[col]] <- NULL
      expect_no_warning(result <- rule(ds, NULL))
      expect_null(result)
    }
  }
  for (col in c("ab_days", "patient_days")) {
    ds <- substance_slots_ds("J01CA04", 5L, ab_days = 4L)
    ds$surveillanceEndData[[col]] <- NULL
    expect_no_warning(result <- neoipcr:::validation_rule_53(ds, NULL))
    expect_null(result)
  }
  ds <- substance_slots_ds(c("J01CA04", "J01CA04"), c(3L, 4L), ab_days = 6L)
  ds$surveillanceEndData$ab_days <- NULL
  expect_no_warning(result <- neoipcr:::validation_rule_62(ds, NULL))
  expect_null(result)
  # Rule 63's bound is the patient days: without that column it skips.
  ds <- substance_slots_ds(c("J01CA04", "J01CA04"), c(6L, 6L), ab_days = 6L)
  ds$surveillanceEndData$patient_days <- NULL
  expect_no_warning(result <- neoipcr:::validation_rule_63(ds, NULL))
  expect_null(result)
  # The option set names the substances; without it the rules cannot.
  for (rule in slot_rules) {
    ds <- substance_slots_ds(c("J01CA04", NA), c(3L, 2L))
    ds$metadata$antimicrobialSubstances$displayName <- NULL
    expect_no_warning(result <- rule(ds, NULL))
    expect_null(result)
  }
})

# --- Rule 74: a blank day count ---

usage_counts <- c("cvc_days", "pvc_days", "inv_days", "niv_days", "ab_days",
                  "human_milk_days", "probiotic_days", "kangaroo_care_days")

# The counts a result's findings name.
named_counts <- function(result)
  vapply(result$context, \(ctx) ctx$count, character(1))

test_that("rule 74 detects each blank day count of a completed form and names it", {
  for (count in usage_counts) {
    ds <- do.call(counts_ds, rlang::set_names(list(NA_integer_), count))
    result <- neoipcr:::validation_rule_74(ds, NULL)
    expect_equal(nrow(result), 1L, info = count)
    expect_declared_context(result)
    expect_declared_form(result, ds)
    expect_equal(result$rule_id, 74L)
    expect_equal(result$patient_key, 1L)
    expect_equal(result$enrollment_key, 1L)
    expect_equal(result$event_key, 2L)
    expect_named(result$context[[1]], "count")
    expect_equal(result$context[[1]]$count, count)
  }
})

test_that("rule 74 records one finding per blank count of a form", {
  result <- neoipcr:::validation_rule_74(
    counts_ds(pvc_days = NA_integer_, ab_days = NA_integer_, kangaroo_care_days = NA_integer_), NULL)
  expect_equal(nrow(result), 3L)
  expect_equal(result$enrollment_key, rep(1L, 3L))
  expect_true(all(vapply(result$context, nrow, integer(1)) == 1L))
  expect_setequal(named_counts(result), c("pvc_days", "ab_days", "kangaroo_care_days"))
})

test_that("rule 74 takes a stated zero for a count", {
  zeros <- rlang::set_names(as.list(rep(0L, length(usage_counts))), usage_counts)
  expect_equal(nrow(neoipcr:::validation_rule_74(do.call(counts_ds, zeros), NULL)), 0L)
})

test_that("rule 74 names every count of a completed form that stores none of its values", {
  ds <- counts_ds()
  ds$surveillanceEndData <- ds$surveillanceEndData[0, ]
  result <- neoipcr:::validation_rule_74(ds, NULL)
  expect_setequal(named_counts(result), usage_counts)
  expect_equal(unique(result$event_key), 2L)
})

test_that("rule 74 judges the counts the usage tables read, and no other value of the form", {
  # The reader's sum of the ventilation days is blank where a part is, and
  # missing patient days are rule 18's.
  expect_setequal(neoipcr:::exposure_factor_day_columns, usage_counts)
  expect_equal(nrow(neoipcr:::validation_rule_74(
    surveillance_end_ds(patient_days = NA_integer_, vs_days = NA_integer_), NULL)), 0L)
})

test_that("rule 74 judges only completed forms", {
  ds <- counts_ds(cvc_days = NA_integer_)
  ds$events$status <- factor(c("COMPLETED", "ACTIVE"), levels = neoipcr:::.event_status_levels)
  expect_equal(nrow(neoipcr:::validation_rule_74(ds, NULL)), 0L)
  ds$events$status[2] <- "COMPLETED"
  expect_equal(nrow(neoipcr:::validation_rule_74(ds, NULL)), 1L)
})

test_that("rule 74 honours exceptions", {
  result <- neoipcr:::validation_rule_74(
    counts_ds(cvc_days = NA_integer_, ab_days = NA_integer_),
    make_test_exceptions(74L, enrollment_key = 1L))
  expect_equal(nrow(result), 0L)
})

test_that("rule 74 skips without a warning when a count is absent", {
  for (count in usage_counts) {
    ds <- counts_ds()
    ds$surveillanceEndData[[count]] <- NULL
    expect_no_warning(result <- neoipcr:::validation_rule_74(ds, NULL))
    expect_null(result)
  }
})
