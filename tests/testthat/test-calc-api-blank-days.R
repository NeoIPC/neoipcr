# The pipeline over datasets whose stay-level patient-day total is blank. The
# patient-day totals sum the days of the stays that record them: a department
# with a known total and blank stays beside them stands on its known days
# alone, and a department whose stays are all blank carries a missing total
# and stands out of the patient-day quartiles rather than coalescing to 0
# (§13.2). A dataset holding no surveillance-end form records no stay at all
# and keeps its known 0. The day totals are the stay forms' `patient_days`; a
# blank imports as a missing integer.

make_blank_days_ds <- function(days) {
  # The calculation fixture's stays in order: the first two in department 1,
  # the third in department 2; their days 15, 16, and 16 without blanks.
  ds <- make_calc_test_ds()
  ds$surveillanceEndData$patient_days <- as.integer(days)
  ds
}

# Six departments of six stays each, every stay 10 patient-days and holding
# its department's number of CVC days: department d stands at ten times its
# department number per 100 patient-days. `blank_department` leaves that department's forms without
# days: its stays hold forms that record none.
make_days_quartiles_ds <- function(blank_department = NULL) {
  md <- read_test_metadata(
    dataset_options = dhis2_dataset_options(
      include_department = "full",
      include_country    = "full"))
  md$departments      <- make_test_metadata_departments(6)
  md$hospitals        <- make_test_metadata_hospitals(6)
  md$countries        <- make_test_metadata_countries(6)
  md$worldBankClasses <- make_test_metadata_wb_classes(6)
  md$eventTypes       <- make_test_metadata_event_types()
  md$dataset_options  <- dhis2_dataset_options(
    include_department = "full",
    include_country    = "full",
    include_patient    = "full",
    include_enrollment = "full",
    include_event      = "full")

  patients <- make_test_patients(36,
    department_key = rep(seq_len(6), each = 6))

  enrollments <- make_test_enrollments(
    n              = 36,
    patient_keys   = seq_len(36),
    department_key = rep(seq_len(6), each = 6))

  events <- make_test_events(
    n               = 72,
    enrollment_keys = rep(seq_len(36), each = 2),
    patient_keys    = rep(seq_len(36), each = 2),
    event_type_keys = rep(c("adm", "end"), 36),
    department_key  = rep(rep(seq_len(6), each = 6), each = 2))

  patient_days <- rep(10L, 36)
  if (!is.null(blank_department))
    patient_days[(blank_department - 1L) * 6L + seq_len(6)] <- NA_integer_

  make_test_ds(
    metadata            = md,
    patients            = patients,
    enrollments         = enrollments,
    events              = events,
    surveillanceEndData = make_test_surveillance_end_data(
      event_keys = seq.int(2, 72, by = 2),
      patient_days = patient_days,
      cvc_days = rep(seq_len(6), each = 6),
      pvc_days = rep(0L, 36),
      vs_days = rep(0L, 36),
      inv_days = rep(0L, 36),
      niv_days = rep(0L, 36),
      ab_days = rep(0L, 36),
      human_milk_days = rep(0L, 36),
      kangaroo_care_days = rep(0L, 36),
      probiotic_days = rep(0L, 36)))
}

test_that("the reference pipeline runs a dataset with a blank stay-level total", {
  ds <- make_blank_days_ds(c(15L, NA, 16L))
  expect_no_warning(
    ref <- calculate_reference_data(ds, use_cache = FALSE))
  t <- ref$n_patient_days
  # The overall total and department 1's stand on the known 15 + 16 and 15
  # days; the quartiles run over the departments' 15 and 16, truncated.
  expect_equal(t$total, 31L)
  expect_equal(t$q1, 15L)
  expect_equal(t$q2, 15L)
  expect_equal(t$q3, 15L)
  expect_equal(t$pooled_mean, 16L)
  expect_equal(t$quartile_departments, 0L)
})

test_that("a department whose stay-days are all blank stands out of the patient-day quartiles", {
  ds <- make_blank_days_ds(c(15L, 16L, NA))
  expect_no_warning(
    ref <- calculate_reference_data(ds, use_cache = FALSE))
  t <- ref$n_patient_days
  # Department 2's total is left out, not coalesced to 0: the quartiles and
  # the pooled mean run over department 1's 31 days alone.
  expect_equal(t$total, 31L)
  expect_equal(t$q1, 31L)
  expect_equal(t$q2, 31L)
  expect_equal(t$q3, 31L)
  expect_equal(t$pooled_mean, 31L)
  expect_equal(t$quartile_departments, 0L)
})

test_that("a blank department at the head of the order stands out of the quartiles too", {
  ds <- make_blank_days_ds(c(NA, NA, 16L))
  expect_no_warning(
    ref <- calculate_reference_data(ds, use_cache = FALSE))
  t <- ref$n_patient_days
  expect_equal(t$total, 16L)
  expect_equal(t$q1, 16L)
  expect_equal(t$pooled_mean, 16L)
})

test_that("a dataset whose every stay-level total is blank runs with quartiles left empty", {
  ds <- make_blank_days_ds(c(NA, NA, NA))
  expect_no_warning(
    ref <- calculate_reference_data(ds, use_cache = FALSE))
  t <- ref$n_patient_days
  # No department stands in, so the quartile block has no number to show,
  # and no day total was recorded: the total is missing too.
  expect_true(is.na(t$total))
  expect_true(is.na(t$q1))
  expect_true(is.na(t$q2))
  expect_true(is.na(t$q3))
  expect_true(is.na(t$pooled_mean))
  expect_equal(t$quartile_departments, 0L)
})

test_that("the department frame runs the same blank-day datasets", {
  ds <- make_blank_days_ds(c(15L, NA, 16L))
  expect_no_warning(
    own <- calculate_department_data(ds, use_cache = FALSE))
  expect_equal(own$n_patient_days$total, 31L)
  all_blank <- make_blank_days_ds(c(NA, NA, NA))
  expect_no_warning(
    own_blank <- calculate_department_data(all_blank, use_cache = FALSE))
  expect_true(is.na(own_blank$n_patient_days$total))
  expect_true(is.na(own_blank$metadata$kish_effective_patients))
  # The use rates are the department's own figures over patient-days, so the
  # missing total leaves their rows no interval (§13.1.4 item 4). The Access
  # share's row stands not in this table but in the usage-density table, and
  # there it keeps its interval: its denominator is substance-days, which the
  # blanks leave untouched (§13.1.4 item 3, §13.6.1).
  util <- own_blank$antibiotic_utilization_table
  expect_gt(nrow(util), 0L)
  expect_true(all(is.na(util$ci_lower)))
  expect_true(all(is.na(util$ci_upper)))
  udr <- own_blank$usage_density_rate_table
  share <- udr[as.character(udr$factor) == usage_density_access_share_level, ]
  expect_identical(nrow(share), 1L)
  expect_false(anyNA(c(share$ci_lower, share$ci_upper)))
})

test_that("the incidence-rate quartiles stand hidden on the blank-day dataset", {
  # The fixture's two departments keep known totals, 15 and 16 days: the
  # blank stay stands in department 1's known sum, and no department carries
  # a missing total here. Both totals stay below the 50 days at which a
  # department enters a row of these day-denominated quartiles, so none
  # enters and the quartiles stand empty; what this run pins is the pipeline
  # reaching the incidence quartile tables over a blank stay. The exclusion
  # of a department with a missing total from the quartiles' departments
  # stands in the usage-density tests over the six-department fixture.
  ds <- make_blank_days_ds(c(15L, NA, 16L))
  expect_no_warning(
    ref <- calculate_reference_data(ds, use_cache = FALSE))
  idrt <- ref$incidence_density_rate_table
  expect_true(all(is.na(idrt$q1)))
  expect_equal(idrt$quartile_departments, rep(0L, nrow(idrt)))
})

test_that("a dataset holding no surveillance-end form keeps its known 0 total", {
  # With no stay holding a form, no stay records days and none records a
  # blank: the total is the known 0 of nothing recorded, and only forms
  # recording blanks leave a total missing (§13.2).
  ds <- make_calc_test_ds()
  ds$surveillanceEndData <- ds$surveillanceEndData[0, ]
  expect_equal(neoipcr:::get_risk_time(ds, use_cache = FALSE)$patient_days, 0L)
  expect_no_warning(
    dep <- calculate_department_data(ds, use_cache = FALSE))
  expect_equal(dep$n_patient_days$total, 0L)
})

test_that("the usage-density quartiles stand over the departments with known days", {
  # The fixture's control: six departments enter, and the quartiles are the
  # type 7 quartiles of their CVC densities 10, 20, 30, 40, 50, and 60.
  ds <- make_days_quartiles_ds()
  t <- get_usage_density_rate_table(ds, use_cache = FALSE)
  row <- t[t$factor == "cvc", ]
  expect_equal(row$quartile_departments, 6L)
  expect_equal(row$q1, 22.5)
  expect_equal(row$q2, 35)
  expect_equal(row$q3, 47.5)
})

test_that("an all-blank department leaves the other departments' quartiles standing", {
  # The blank department's missing total leaves its density unknown, so it
  # drops out of the row's quartile departments; the quartiles of the
  # departments with known days stand (§13.2). The row keys share the
  # mechanism, and what this run pins is the `cvc` row.
  ds <- make_days_quartiles_ds(blank_department = 6L)
  t <- get_usage_density_rate_table(ds, use_cache = FALSE)
  row <- t[t$factor == "cvc", ]
  expect_equal(row$n, 126L)
  expect_equal(row$quartile_departments, 5L)
  expect_equal(row$q1, 20)
  expect_equal(row$q2, 30)
  expect_equal(row$q3, 40)
  expect_false(is.na(row$q1_ci_lower))
})

test_that("grouped incidence density leaves a blank group's days missing, a formless group's at 0", {
  # A group whose forms record no days carries its missing total into the
  # grouped grid: its rows stand without a rate. A group without any
  # surveillance-end form keeps the grid's 0 for an unreported group; the
  # ungrouped grid's missing total reaches its rows uncoalesced (§13.2).
  ds <- make_blank_days_ds(c(NA, NA, NA))
  ds$surveillanceEndData <- ds$surveillanceEndData[1:2, ]
  idr <- neoipcr:::get_incidence_density_rates(
    ds, group_cols = "enrollment_department_key", use_cache = FALSE)
  dept <- as.character(idr$enrollment_department_key)
  expect_equal(sum(dept == "1"), 9L)
  expect_true(all(is.na(idr$patient_days[dept == "1"])))
  expect_equal(as.integer(idr$patient_days[dept == "2"]), rep(0L, 9L))
  all_blank <- neoipcr:::get_incidence_density_rates(
    make_blank_days_ds(c(NA, NA, NA)), use_cache = FALSE)
  expect_equal(nrow(all_blank), 9L)
  expect_true(all(is.na(all_blank$patient_days)))
})

test_that("the resistance-rate table carries the missing patient-day total", {
  # The department leg carries the blank department's missing total into the
  # table's `total`: the all-blank dataset has no known days to show, so the
  # column stands missing as `n_patient_days`' total does, and not as a 0
  # (§13.2). The rate stands missing either way.
  a <- get_abr_infection_rate_table(
    make_blank_days_ds(c(NA, NA, NA)), use_cache = FALSE)
  expect_gt(nrow(a), 0L)
  expect_true(all(is.na(a$total)))
  expect_true(all(is.na(a$pooled)))
})
