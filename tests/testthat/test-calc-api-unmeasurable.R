# A stay whose surveillance-end form records no days (a missing `patient_days`)
# counts no measurable patient-days. §13.1.4 item 5 has such a record leave the
# figures that divide by days while §13.1.5 keeps it in every table, so these
# tests drive one such stay through `calculate_reference_data()` and the share
# tables directly.

# Two departments: the first of two patients of a hundred days each, the second
# of one stay of unknown days. The second department counts no measurable
# patient-days, so it stands apart from the patient-day figures of the first.
unknown_days_fixture <- function() {
  stays <- tibble::tibble(
    patient_key    = 1:3L,
    department_key = c(1L, 1L, 2L),
    patient_days   = c(100L, 100L, NA_integer_),
    cvc_days       = rep(0L, 3L),
    ab_days        = rep(0L, 3L))
  make_clustered_calc_test_ds(stays)
}

test_that("calculate_reference_data() completes on a stay of unknown days, leaving it out of the patient-day quartiles", {
  # A stay of unknown days counts no measurable patient-days, and the
  # reference's patient-day total and per-department quartiles stand on the days
  # a stay records (§13.1.4 item 5): such a stay is left out of those quartiles
  # and the calculation still stands, instead of the quantile of a department
  # with no known days ending it. The first department's two stays give two
  # hundred measurable patient-days, the second none, so the quartiles rest on
  # the one measurable department and the total counts only known days.
  ref <- calculate_reference_data(unknown_days_fixture(), use_cache = FALSE)
  days <- ref$n_patient_days
  expect_equal(days$total, 200L)
  expect_equal(days$q1, 200L)
  expect_equal(days$q2, 200L)
  expect_equal(days$q3, 200L)
})
