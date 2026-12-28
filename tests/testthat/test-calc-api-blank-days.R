# The pipeline over datasets whose stay-level patient-day total is blank. The
# patient-day totals sum the days of the stays that record them: a department
# with a known total and blank stays beside them stands on its known days
# alone, and a department whose stays are all blank carries a missing total
# and enters no quartile of a row over patient-days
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
  # The total stands on the known 15 + 16 days, and neither department reaches
  # the 50 days with which one enters a row's quartiles.
  expect_equal(t$total, 31L)
  expect_equal(t$quartile_departments, 0L)
})

test_that("a department whose stay-days are all blank leaves the other to enter the quartiles", {
  for (days in list(c(30L, 30L, NA), c(NA, NA, 60L))) {
    expect_no_warning(
      ref <- calculate_reference_data(make_blank_days_ds(days),
                                      use_cache = FALSE))
    t <- ref$n_patient_days
    expect_equal(t$total, 60L)
    expect_equal(t$quartile_departments, 1L)
  }
})

test_that("a dataset whose every stay-level total is blank runs without a total", {
  ds <- make_blank_days_ds(c(NA, NA, NA))
  expect_no_warning(
    ref <- calculate_reference_data(ds, use_cache = FALSE))
  t <- ref$n_patient_days
  expect_true(is.na(t$total))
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
  # missing total leaves their rows no interval (§13.1.4 item 4). The Access, the
  # Watch, and the Reserve share stand not in this table but in the usage-density
  # table, and there they keep their intervals: their denominator is
  # substance-days, which the blanks leave untouched (§13.1.4 item 3, §13.6.1).
  util <- own_blank$antibiotic_utilization_table
  expect_gt(nrow(util), 0L)
  expect_true(all(is.na(util$ci_lower)))
  expect_true(all(is.na(util$ci_upper)))
  udr <- own_blank$usage_density_rate_table
  shares <- udr[udr$factor %in% c("access_share", "watch_share",
                                  "reserve_share"), ]
  expect_identical(nrow(shares), 3L)
  expect_false(anyNA(c(shares$ci_lower, shares$ci_upper)))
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
  # The fixture's control: 18 departments enter, and the quartiles are the
  # type 7 quartiles of their CVC densities 10, 20, 30, 40, 50, and 60, each
  # that of 3 departments: the 5th, the mean of the 9th and the 10th, and the
  # 14th in order.
  ds <- repeat_departments(make_days_quartiles_ds())
  t <- get_usage_density_rate_table(ds, use_cache = FALSE)
  row <- t[t$factor == "cvc", ]
  expect_equal(row$quartile_departments, 18L)
  expect_equal(row$q1, 20)
  expect_equal(row$q2, 35)
  expect_equal(row$q3, 50)
})

test_that("an all-blank department leaves the other departments' quartiles standing", {
  # A blank department's missing total leaves its density unknown, so it
  # drops out of the row's quartile departments; the quartiles of the
  # departments with known days stand (§13.2). The row keys share the
  # mechanism, and what this run pins is the `cvc` row. The stay's days are
  # blank, so it leaves this table whole with its central-line days before
  # its sums (§13.1.4 item 5): `n` stands at the 270 days of the 15
  # departments that keep their stays, beside 3 blank ones.
  ds <- repeat_departments(make_days_quartiles_ds(blank_department = 6L))
  t <- get_usage_density_rate_table(ds, use_cache = FALSE)
  row <- t[t$factor == "cvc", ]
  expect_equal(row$n, 270L)
  expect_equal(row$quartile_departments, 15L)
  expect_equal(row$q1, 20)
  expect_equal(row$q2, 30)
  expect_equal(row$q3, 40)
  # The intervals are the engine's order-statistic ones: over 15 entering
  # departments the limit below the first quartile would rest on the lowest
  # of them alone, and stands `NA` with its open-side flag (§13.1.4 item 1).
  expect_true(is.na(row$q1_ci_lower))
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

test_that("a blank stay leaves the resistance-rate table whole, not only its counts", {
  # §13.1.4 item 5 lets the blank stay leave the table with its days, its
  # detections, and its patient's share in the figure: every leg - the days,
  # the tested counts, and the leave-out's counts - reads the narrowed data
  # set, so a patient whose blank stay stands in one department and whose
  # measured stay stands in another keeps the measured days in the figure,
  # and the table over the blank stay present is the table over the stay
  # removed whole.
  blanked <- make_calc_test_ds()
  blanked$enrollments$patient_key[
    blanked$enrollments$enrollment_key == 3L] <- 1L
  blanked$events$patient_key[
    blanked$events$enrollment_key == 3L] <- 1L
  # The calculation refuses a dataset holding a patient without a stay.
  blanked$patients <- blanked$patients[
    blanked$patients$patient_key %in% blanked$enrollments$patient_key, ]
  blanked$surveillanceEndData$patient_days <- c(15L, 16L, NA_integer_)
  # The same fixture with stay 3 removed whole: the same events, forms and
  # substance-days the narrowing's copy of the data set drops.
  whole <- make_calc_test_ds()
  ev3 <- whole$events$event_key[whole$events$enrollment_key == 3L]
  whole$events <- whole$events[!(whole$events$event_key %in% ev3), ]
  whole$surveillanceEndData <- whole$surveillanceEndData[
    !(whole$surveillanceEndData$event_key %in% ev3), ]
  whole$substanceDays <- whole$substanceDays[
    !(whole$substanceDays$event_key %in% ev3), ]

  own <- get_abr_infection_rate_table(
    blanked, include_quartiles = FALSE, use_cache = FALSE)
  totals <- own$level == 0
  # The measured 15 + 16 days of the two patients stand on every Total row.
  expect_identical(unname(own$total[totals]), rep(31L, 5L))
  expect_identical(unname(own$n_contributing_patients[totals]), rep(2L, 5L))
  expect_identical(
    own,
    get_abr_infection_rate_table(
      whole, include_quartiles = FALSE, use_cache = FALSE))
})

test_that("the reference table loses the blank stay's detections with its days", {
  # The same two cases meet in the reference edition, where the leave-out's
  # counts and the tested counts decide the Total's `n_total_only`: a Not
  # listed infection recorded 3GCR-resistant on the blank stay counts in the
  # Total there as nowhere else, and it leaves that count with the stay
  # (§13.1.4 item 5). Department 2 holds only this blank stay, so the
  # department's total stands missing (§13.2) and the department enters
  # neither the figure's day totals nor the counts beside it.
  blanked <- make_calc_test_ds()
  blanked$surveillanceEndData$patient_days <- c(15L, 16L, NA_integer_)
  blanked$infectiousAgentFindings$pathogen_key[
    blanked$infectiousAgentFindings$event_key == 9L] <- 0L
  blanked$infectiousAgentFindings$`3gcr`[
    blanked$infectiousAgentFindings$event_key == 9L] <-
      factor("yes", levels = c("no", "yes", "not_tested"))
  whole <- make_calc_test_ds()
  ev3 <- whole$events$event_key[whole$events$enrollment_key == 3L]
  whole$events <- whole$events[!(whole$events$event_key %in% ev3), ]
  whole$surveillanceEndData <- whole$surveillanceEndData[
    !(whole$surveillanceEndData$event_key %in% ev3), ]
  whole$substanceDays <- whole$substanceDays[
    !(whole$substanceDays$event_key %in% ev3), ]

  # Each department stands three times over, since a resistance that fewer than 3
  # departments found shows no number in a reference.
  ref <- get_abr_infection_rate_table(repeat_departments(blanked), use_cache = FALSE)
  expect_identical(
    ref,
    get_abr_infection_rate_table(repeat_departments(whole), use_cache = FALSE))
  expect_false(any(ref$resistant_in_few_departments))
  # The own edition's leave-out counts read the same narrowed data as its
  # days do, so the identity holds there too and the leg is pinned in both
  # editions (§13.1.4 item 5).
  expect_identical(
    get_abr_infection_rate_table(blanked, include_quartiles = FALSE,
                                 use_cache = FALSE),
    get_abr_infection_rate_table(whole, include_quartiles = FALSE,
                                 use_cache = FALSE))
})

test_that("the department's own table carries the missing patient-day total too", {
  # §13.2 marks a cluster whose stays record nothing in either edition: as the
  # reference's Total keeps the all-blank dataset's total missing, so does a
  # department's own Total over the same stays, where the patients carry the
  # figure's clusters (§13.2).
  own <- get_abr_infection_rate_table(
    make_blank_days_ds(c(NA, NA, NA)), include_quartiles = FALSE,
    use_cache = FALSE)
  expect_gt(nrow(own), 0L)
  expect_true(all(is.na(own$total)))
})

# Department 1 stands mixed and department 2 known: patient 1's stay records
# 20 days with 4 amoxicillin days, patient 2's stay records no day total and
# 6 amoxicillin days beside 4 of a substance the metadata gives no AWaRe
# category for, patient 3's stay records 10 days without substances, and
# patient 4's stay in department 2 records 16 days with 2 amoxicillin days.
# The known patient-days are 46; the substance-days of every stay are known,
# and §13.1.4 item 5 lets the blank stay leave only the figures that divide
# by patient-days.
make_mixed_blank_substance_ds <- function() {
  md <- read_test_metadata(
    dataset_options = dhis2_dataset_options(
      include_department = "full",
      include_country    = "full"))
  md$departments      <- make_test_metadata_departments(2)
  md$hospitals        <- make_test_metadata_hospitals(2)
  md$countries        <- make_test_metadata_countries(2)
  md$worldBankClasses <- make_test_metadata_wb_classes(2)
  md$eventTypes       <- make_test_metadata_event_types()
  md$dataset_options  <- dhis2_dataset_options(
    include_department = "full",
    include_country    = "full",
    include_patient    = "full",
    include_enrollment = "full",
    include_event      = "full")
  departments <- c(1L, 1L, 1L, 2L)
  make_test_ds(
    metadata            = md,
    patients            = make_test_patients(4, department_key = departments),
    enrollments         = make_test_enrollments(
      4, patient_keys = 1:4, department_key = departments),
    events              = make_test_events(
      n = 8, enrollment_keys = rep(seq_len(4), each = 2),
      patient_keys = rep(seq_len(4), each = 2),
      event_type_keys = rep(c("adm", "end"), 4),
      department_key  = rep(departments, each = 2)),
    surveillanceEndData = make_test_surveillance_end_data(
      event_keys = seq.int(2, 8, by = 2),
      patient_days = c(20L, NA_integer_, 10L, 16L),
      cvc_days = rep(0L, 4), pvc_days = rep(0L, 4), vs_days = rep(0L, 4),
      inv_days = rep(0L, 4), niv_days = rep(0L, 4), ab_days = rep(0L, 4),
      human_milk_days = rep(0L, 4), kangaroo_care_days = rep(0L, 4),
      probiotic_days = rep(0L, 4)),
    substanceDays = make_test_substance_days(
      c(2L, 4L, 4L, 8L),
      index = c(1L, 1L, 2L, 1L),
      substance_code = c("J01CA04", "J01CA04", "J01MA17", "J01CA04"),
      days = c(4L, 6L, 4L, 2L)))
}

test_that("the blank stay leaves the day-divided figures and stands in the rest", {
  ds <- make_mixed_blank_substance_ds()
  util <- get_antibiotic_utilization_table(
    ds, include_quartiles = FALSE, use_cache = FALSE)

  # The selection guards against the group of no ATC5 code: the metadata
  # places both substances in no group, so the table's header row carries a
  # missing row_id, and `==` against it is NA, which a row subscript reads
  # as a further, all-missing row.
  util_row <- function(code) {
    util[!is.na(util$row_id) & util$row_id == code, ]
  }

  # Item 1: the use rates are the measured stays' substance-days over the
  # measured patient-days - the blank stay's days leave the numerator with
  # its denominator, so its substance does not raise the mixed department's
  # rates (§13.1.4 item 5, §13.7).
  ca04 <- util_row("J01CA04")
  expect_equal(ca04$n, 6L)
  expect_equal(ca04$pooled, 6 / 46 * 1000)

  # Item 2: the substance used only in the blank stay keeps its row (§13.7),
  # at 0 known days over the known patient-days - not at its own days over
  # days that exclude them.
  ma17 <- util_row("J01MA17")
  expect_identical(nrow(ma17), 1L)
  expect_equal(ma17$n, 0L)
  expect_equal(ma17$pooled, 0)

  # Item 3: the patients-receiving columns rest on the entries, whether or
  # not they record days (§13.7), so the blank stay's patient stands among
  # those receiving its substance and among those given any antibiotic.
  expect_equal(ma17$n_receiving, 1L)
  expect_true(all(util$n_any_antibiotic == 3L))

  udr <- get_usage_density_rate_table(
    ds, include_quartiles = FALSE, use_cache = FALSE)

  # Item 4: the Access row of the exposure table divides patient-days and
  # loses the blank stay's days with it; the Access share's row divides
  # substance-days and counts both stays' (§13.6.1).
  a_row <- udr[udr$factor == "a", ]
  expect_equal(a_row$n, 6L)
  share <- udr[udr$factor == "access_share", ]
  expect_identical(nrow(share), 1L)
  expect_equal(share$n, 12L)
  expect_equal(share$pooled, 12 / 16 * 100)
  expect_false(anyNA(c(share$ci_lower, share$ci_upper)))
})
