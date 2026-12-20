# Tests for R/calc-tables.R — per-table unit tests.
# Uses make_calc_test_ds() from helper-fixtures.R.

calc_ds <- make_calc_test_ds()

# A reference-figure dataset: patient i has birth weight bw[i] and a patient
# record naming department dept[i], with one enrolment per patient. Departments
# are given explicitly so several patients can share one, which is what a
# concentrated (failing) tail needs. Where ga is given, patient i also carries that
# gestational age in days, its gest_age text set to the completed week. The
# stay's department, which the figure's department tests read, is stay[i]; an
# NA there is the import's unimported department: the record is drawn and
# counted, and no test reads it (§13.10.4).
make_fig_trim_ds <- function(bw, dept = seq_along(bw), ga = NULL, stay = dept) {
  n <- length(bw)
  n_dep <- max(dept)
  md <- read_test_metadata(
    dataset_options = dhis2_dataset_options(
      include_department = "full", include_country = "full",
      include_patient = "full", include_enrollment = "full", include_event = "full"))
  md$departments      <- make_test_metadata_departments(n_dep)
  md$hospitals        <- make_test_metadata_hospitals(n)
  md$countries        <- make_test_metadata_countries(n)
  md$worldBankClasses <- make_test_metadata_wb_classes(n)
  md$eventTypes       <- make_test_metadata_event_types()
  ga_arg <- if (is.null(ga)) list() else
    list(total_gestation_days = ga,
         gest_age = paste0(as.integer(ga) %/% 7L, "+0"))
  make_test_ds(
    metadata = md,
    patients = do.call(make_test_patients, c(
      list(n, department_key = dept, birth_weight = bw), ga_arg)),
    enrollments = make_test_enrollments(n,
      patient_keys = seq_len(n), department_key = stay,
      enrolledAt = rep(as.Date("2024-01-01"), n)))
}

# The mass a Gaussian-kernel curve of the records holds between lo and hi:
# the mean over the records of the share of each record's kernel that falls
# between them. A curve stored as the mass on each grid point approximates
# this mass over the interval its grid points cover: the value at a grid
# point is the height of the midpoint-rule rectangle around it, accurate
# to the rule's second order on a curve this smooth. The scale pin of the
# figure tests derives from this, with lo and hi the outer grid points
# extended by half the grid step each.
ref_interval_mass <- function(records, bandwidth, lo, hi) {
  mean(stats::pnorm((hi - records) / bandwidth) -
         stats::pnorm((lo - records) / bandwidth))
}

# --- Figure data builders ---

test_that("get_birthweight_figure_data returns expected structure", {
  result <- neoipcr:::get_birthweight_figure_data(calc_ds)
  expect_type(result, "list")
  expect_true(all(c("density", "frequency", "location_parameters", "scale")
                  %in% names(result)))
  expect_s3_class(result$density, "tbl_df")
  expect_s3_class(result$frequency, "tbl_df")
})

test_that("get_gestational_age_figure_data returns expected structure", {
  result <- neoipcr:::get_gestational_age_figure_data(calc_ds)
  expect_type(result, "list")
  expect_true(all(c("density", "frequency", "location_parameters", "scale")
                  %in% names(result)))
})

test_that("a department figure keeps its frequency piece; a reference stores none", {
  # The department's default figure holds all four pieces.
  bw_dept <- neoipcr:::get_birthweight_figure_data(calc_ds)
  ga_dept <- neoipcr:::get_gestational_age_figure_data(calc_ds)
  expect_named(bw_dept, c("density", "frequency", "location_parameters", "scale"))
  expect_named(ga_dept, c("density", "frequency", "location_parameters", "scale"))

  # A reference dataset stores no counts per bin.
  bw_ref <- neoipcr:::get_birthweight_figure_data(calc_ds, reference = TRUE)
  ga_ref <- neoipcr:::get_gestational_age_figure_data(calc_ds, reference = TRUE)
  expect_named(bw_ref, c("density", "location_parameters", "scale"))
  expect_named(ga_ref, c("density", "location_parameters", "scale"))
})

test_that("the figure counts the records it reads, and reads the text when the total is missing", {
  # n and n_unrecorded in both figures: the records with the variable recorded,
  # and the records left without it.
  expect_equal(neoipcr:::get_birthweight_figure_data(calc_ds)$location_parameters$n, 3L)
  expect_equal(neoipcr:::get_birthweight_figure_data(calc_ds)$location_parameters$n_unrecorded, 0L)
  expect_equal(neoipcr:::get_gestational_age_figure_data(calc_ds)$location_parameters$n, 3L)
  expect_equal(neoipcr:::get_gestational_age_figure_data(calc_ds)$location_parameters$n_unrecorded, 0L)

  # A birth weight left off one record moves it to n_unrecorded.
  ds_bw <- calc_ds
  ds_bw$patients$birth_weight[1] <- NA_integer_
  bw <- neoipcr:::get_birthweight_figure_data(ds_bw)$location_parameters
  expect_equal(bw$n, 2L)
  expect_equal(bw$n_unrecorded, 1L)

  # A record whose only gestational age is the text counts, as the filter reads it.
  ds <- calc_ds
  ds$patients$total_gestation_days[3] <- NA_integer_
  ds$patients$gest_age <- c("25+0", "30+0", "25+4")
  ga <- neoipcr:::get_gestational_age_figure_data(ds)
  expect_equal(ga$location_parameters$n, 3L)
  expect_equal(ga$location_parameters$n_unrecorded, 0L)
})

test_that("the reference axis runs from the outermost bin edges; the department axis stands clear of its records", {
  # birth_weight = c(800, 1200, 2500); total_gestation_days = c(175, 210, 252).
  # Reference birth weight: lowest bin's first gram (800 - 25) to the gram past
  # the highest bin (2500 + 25); a 50 g bin holds centre - 25 to centre + 24.
  bw_ref <- neoipcr:::get_birthweight_figure_data(calc_ds, reference = TRUE)
  expect_equal(bw_ref$scale$min, 775L)
  expect_equal(bw_ref$scale$max, 2525L)

  # Reference gestational age: the first day of the lowest week (7 * (175 %/% 7))
  # to the day past the highest week (7 * (252 %/% 7) + 7).
  ga_ref <- neoipcr:::get_gestational_age_figure_data(calc_ds, reference = TRUE)
  expect_equal(ga_ref$scale$min, 175L)
  expect_equal(ga_ref$scale$max, 259L)

  # A department's axis takes its record extremes and rounds outward to the
  # 50 g grid — the last multiple at least 50 g below the lowest and the
  # first more than 50 g above the highest.
  # These records run 800 to 2500 g; the reference side is pinned above.
  bw_dept <- neoipcr:::get_birthweight_figure_data(calc_ds)
  expect_equal(bw_dept$scale$min, 750L)
  expect_equal(bw_dept$scale$max, 2600L)
})

test_that("the department's axis anchors on the grid, not on its records' extremes", {
  # Records at 810 and 2517 g sit between the grid multiples, so an axis
  # anchored to the exact extremes (810 - 50, 2517 + 100) gives 760 and 2617
  # where the rule of rounding outward to the grid gives 750 and 2600.
  off_grid <- make_fig_trim_ds(c(810L, 810L, 2517L, 2517L))
  bw_dept <- neoipcr:::get_birthweight_figure_data(off_grid)
  expect_equal(bw_dept$scale$min, 750L)
  expect_equal(bw_dept$scale$max, 2600L)

  # The gestational-age twin: 180 and 250 days lie inside their weeks, so an
  # exact-extremes anchor gives 173 and 264 where the grid rule gives 168
  # and 259.
  ga_dept <- neoipcr:::get_gestational_age_figure_data(
    make_fig_trim_ds(c(810L, 810L, 2517L, 2517L),
                     ga = c(180L, 180L, 250L, 250L)))
  expect_equal(ga_dept$scale$min, 168L)
  expect_equal(ga_dept$scale$max, 259L)
})

test_that("a department's near-equal records keep the curve within the bars' height", {
  # Nine records at 1000 g and one at 1001 g: the fallback rule takes its
  # width from the spread, here well under a gram, and a Gaussian that fine
  # stands tens of times above the bar it smooths. One bin's width as floor,
  # as on the reference side, holds the curve within its records' height:
  # the conversion of §13.11.1 turns the stored values back into counts per
  # bin, and no bin's curve may exceed the figure's own record count.
  tight <- make_fig_trim_ds(c(rep(1000L, 9), 1001L), dept = rep(1L, 10L))
  dep <- neoipcr:::get_birthweight_figure_data(tight)
  step <- dep$density$birth_weight[2] - dep$density$birth_weight[1]
  expect_lte(max(dep$density$density / step * 50 * dep$location_parameters$n), 10)
  expect_lte(sum(dep$density$density), 1.001)

  # A tight middle half beside one distant record widens the axis without
  # widening the fallback's rule: there the stored values, each a mass
  # overstated by the grid's coarseness against the width, summed to several
  # ones. The floored width resolves on this axis, so the values stay within
  # the kernel mass the axis holds.
  tight_out <- make_fig_trim_ds(c(1000L, 1000L, 1000L, 1001L, 1001L, 3500L),
                                dept = rep(1L, 6L))
  out_dep <- neoipcr:::get_birthweight_figure_data(tight_out)
  expect_lte(sum(out_dep$density$density), 1.001)

  # The gestational-age twin: nine records at 180 days and one at 181.
  ga_dep <- neoipcr:::get_gestational_age_figure_data(
    make_fig_trim_ds(rep(800L, 10L), dept = rep(1L, 10L),
                     ga = c(rep(180L, 9), 181L)))
  ga_step <- ga_dep$density$gestational_age[2] -
    ga_dep$density$gestational_age[1]
  expect_lte(max(ga_dep$density$density / ga_step * 7 *
                   ga_dep$location_parameters$n), 10)
  expect_lte(sum(ga_dep$density$density), 1.001)
})

test_that("the reference curve is computed from binned values; the department stays exact", {
  # 799 and 800 g share the 800 g bin, so the reference curve is the same as for
  # two records at the bin centre 800; a curve with a bandwidth of at least one
  # bin cannot tell the two 1 g apart. The spread of three 500 g and three 1800 g
  # records over their own departments keeps each tail clear of the trim, so the
  # reference curve holds rows on both sides and the equality below compares two
  # populated curves rather than two empties.
  dep <- c(1L, 2L, 3L, 4L, 5L, 6L, 7L, 8L, 9L)
  bw_apart  <- c(799L, 1200L, 1200L, 500L, 500L, 500L, 1800L, 1800L, 1800L)
  bw_centre <- c(800L, 1200L, 1200L, 500L, 500L, 500L, 1800L, 1800L, 1800L)

  curve_apart <- neoipcr:::get_birthweight_figure_data(
    make_fig_trim_ds(bw_apart, dep), reference = TRUE)$density
  curve_centre <- neoipcr:::get_birthweight_figure_data(
    make_fig_trim_ds(bw_centre, dep), reference = TRUE)$density
  expect_gt(nrow(curve_apart), 0L)
  expect_gt(nrow(curve_centre), 0L)
  # The two datasets bin to the same values, so the reference curve is identical,
  # not merely close; exact equality is what the binned computation guarantees.
  expect_identical(curve_apart, curve_centre)

  # The department's curve is computed from the exact values, so 799 and 800
  # differ from two records at 800.
  dept_apart <- neoipcr:::get_birthweight_figure_data(make_fig_trim_ds(bw_apart, dep))$density
  dept_centre <- neoipcr:::get_birthweight_figure_data(make_fig_trim_ds(bw_centre, dep))$density
  expect_gt(nrow(dept_apart), 0L)
  expect_gt(nrow(dept_centre), 0L)
  expect_false(isTRUE(all.equal(dept_apart, dept_centre, tolerance = 0)))
})

test_that("a reference mark rounds to its bin when that bin holds under 3 departments", {
  # make_fig_trim_ds(bw): patient i in department i, with the given birth weights.

  # Median (the 5th of 9) is 801, in the 800 bin with only two departments
  # (patients 5 and 6), so it rounds to the bin centre 800. Q₁ (670, the 650 bin,
  # three departments) and Q₃ (848, the 850 bin, three departments) keep the value.
  ds7 <- make_fig_trim_ds(c(650L, 660L, 670L, 751L, 801L, 802L, 848L, 849L, 850L))
  lp <- neoipcr:::get_birthweight_figure_data(ds7, reference = TRUE)$location_parameters
  expect_equal(lp$q2, 800)
  expect_equal(lp$q1, 670)
  expect_equal(lp$q3, 848)

  # The same median value in a bin holding ≥3 departments stays exact.
  ds_exact <- make_fig_trim_ds(c(650L, 660L, 670L, 751L, 801L, 802L, 803L, 849L, 850L))
  expect_equal(
    neoipcr:::get_birthweight_figure_data(ds_exact, reference = TRUE)$location_parameters$q2, 801)
})

test_that("a reference quartile and mean round to their bin under 3 departments and keep above", {
  # make_fig_trim_ds(bw): patient i in department i, with the given birth weights.
  # Nine records, one department each. Q₁ lands on the 800 bin, which holds the 776,
  # 800, 802, and 810 g records in four departments, so it keeps its value 802. The
  # median, 851, is in the 850 bin with only the 851 and 855 g records in two
  # departments, and the mean, 1043.78 g, is in the empty 1050 bin, so both round to
  # their centres.
  ds <- make_fig_trim_ds(c(776L, 800L, 802L, 810L, 851L, 855L, 1500L, 1500L, 1500L))
  lp <- neoipcr:::get_birthweight_figure_data(ds, reference = TRUE)$location_parameters
  expect_equal(lp$q1, 802)
  expect_equal(lp$q2, 850)
  expect_equal(lp$q3, 1500)
  expect_equal(lp$mean, 1050)

  # A second sample whose median, 801, sits in the 800 bin with three departments
  # (patients 3, 4, and 5 at 800, 800, and 801 g) keeps that median exact, while Q₃ (848,
  # in the 850 bin holding 840 and 848 g in two departments) and the mean (957.67 g,
  # the empty 950 bin) round to their centres.
  ds_keep <- make_fig_trim_ds(c(760L, 770L, 800L, 800L, 801L, 840L, 848L, 1500L, 1500L))
  lp_keep <- neoipcr:::get_birthweight_figure_data(ds_keep, reference = TRUE)$location_parameters
  expect_equal(lp_keep$q1, 800)
  expect_equal(lp_keep$q2, 801)
  expect_equal(lp_keep$q3, 850)
  expect_equal(lp_keep$mean, 950)
})

test_that("a bin holding one record in three departments does not keep a mark exact", {
  # The builder's marks path end to end: `.department_records_per_bin` decides
  # per bin whether the records span 3 departments and `.reference_mark_or_bin`
  # keeps a mark exact only where the bin passes. The 850 bin here holds one
  # patient's three stay departments and nothing else: counted as departments
  # that is 3, but read as records the bin fails, since leaving any one of the
  # departments out leaves no record of 2 others behind. The mark 848 therefore
  # rounds to the bin's value 850; a build that let the record stand for three
  # departments would keep 848 exact.
  records <- tibble::tibble(
    value = c(850, 850, 850, 700),
    patient_key = c(1, 1, 1, 2),
    enrollment_department_key = c(1L, 2L, 3L, 4L))
  per_bin <- neoipcr:::.department_records_per_bin(
    records, \(v) neoipcr:::bw50(v, as_factor = FALSE))
  expect_false(per_bin$passes[per_bin$bin == 850])
  passes <- stats::setNames(per_bin$passes, as.character(per_bin$bin))
  expect_equal(
    unname(neoipcr:::.reference_mark_or_bin(
      848, \(v) neoipcr:::bw50(v, as_factor = FALSE), passes)),
    850)

  # The same rule read the other way: a bin of 3 records in only 2 departments.
  # All four rows lie at 850 g: patient 1 in department 1, patient 2 in
  # departments 1 and 2, and patient 3 in department 2. A rule counting records
  # sees 3 and would keep the mark 848 exact; the set test needs the records of
  # 3 departments, and these 3 records lie in only 2, so the mark rounds.
  records_rows <- tibble::tibble(
    value = c(850, 850, 850, 850, 700),
    patient_key = c(1, 2, 2, 3, 4),
    enrollment_department_key = c(1L, 1L, 2L, 2L, 4L))
  per_bin_rows <- neoipcr:::.department_records_per_bin(
    records_rows, \(v) neoipcr:::bw50(v, as_factor = FALSE))
  expect_false(per_bin_rows$passes[per_bin_rows$bin == 850])
  passes_rows <- stats::setNames(per_bin_rows$passes, as.character(per_bin_rows$bin))
  expect_equal(
    unname(neoipcr:::.reference_mark_or_bin(
      848, \(v) neoipcr:::bw50(v, as_factor = FALSE), passes_rows)),
    850)
})

test_that("a reference curve is stored only between its trim points, where each tail passes", {
  # A wide core from 800 to 1300 g, one record in each of departments 2 to 12,
  # with a low pair of 500 g records in department 1 and a high pair of 1500 g
  # records in department 10. A tail of the concentrated pair on its own lies in a
  # single department and fails, but the trimmed tails are not the bare pairs: each
  # takes in the records on its side of the core, and the narrowest tail that
  # spreads over three departments passes, so the spread core is kept.
  trim_ds <- make_fig_trim_ds(
    c(500L, 500L, 800L, 850L, 900L, 950L, 1000L, 1050L,
      1100L, 1150L, 1200L, 1250L, 1300L, 1500L, 1500L),
    dept = c(1L, 1L, 2L, 3L, 4L, 5L, 6L, 7L, 8L, 9L, 10L, 11L, 12L, 10L, 10L))
  curve <- neoipcr:::get_birthweight_figure_data(trim_ds, reference = TRUE)$density
  # The lower point is 875 g, the lowest edge below which the records pass: the tail
  # below it holds the two 500 g records in department 1 beside the 800 and 850 g in
  # departments 2 and 3, three departments with department 1 at half; the next lower
  # edge, 825 g, drops the 850 g record, so only departments 1 and 2 remain and the
  # tail fails. The upper point is 1225 g: the records at or above it lie in
  # departments 10, 11, and 12, while at 1275 g only departments 10 and 12 remain. So
  # the curve spans 875 to 1225 g. The grid need not land exactly on a bin edge, so the
  # bounds are pinned to the bin, not a gram: a curve trimmed one bin too far either
  # side would breach these.
  expect_gt(nrow(curve), 0L)
  expect_gte(min(curve$birth_weight), 875)
  expect_lt(min(curve$birth_weight), 925)
  expect_lte(max(curve$birth_weight), 1225)
  expect_gt(max(curve$birth_weight), 1175)
  expect_true(any(curve$birth_weight >= 950 & curve$birth_weight <= 1150))

  # The department's own curve is untrimmed, its axis a bin's width below the
  # last 50 g multiple at or below its lowest record and two past that of its
  # highest, clear of both ends.
  dept_curve <- neoipcr:::get_birthweight_figure_data(trim_ds)$density
  expect_lt(min(dept_curve$birth_weight), 525)
  expect_gt(max(dept_curve$birth_weight), 1475)
})

test_that("a reference curve whose trim points cross stores no curve", {
  # Five 500 g records all in department 1 sit below a well-spread core, the core
  # one record each in departments 2 to 7. The lower point rises to 1125 g, where a
  # tail swallows enough of the core that the 500 g run no longer exceeds half; the
  # upper point reaches its highest at 1025 g, where the records at or above it still
  # spread over three departments, and at 1075 g only departments 6 and 7 are left,
  # below the three the test requires. The lower point lies above the upper and no
  # span remains.
  crossed <- make_fig_trim_ds(
    c(500L, 500L, 500L, 500L, 500L, 900L, 950L, 1000L, 1050L, 1100L, 1150L),
    dept = c(1L, 1L, 1L, 1L, 1L, 2L, 3L, 4L, 5L, 6L, 7L))
  curve <- neoipcr:::get_birthweight_figure_data(crossed, reference = TRUE)$density
  expect_equal(nrow(curve), 0L)

  # The crossing is the empty case of `.density_in_trim`, distinct from the missing
  # point: here both points exist but the lower is not below the upper.
  records <- tibble::tibble(
    patient_key = seq_len(11),
    value = c(500, 500, 500, 500, 500, 900, 950, 1000, 1050, 1100, 1150),
    enrollment_department_key = c(1L, 1L, 1L, 1L, 1L, 2L, 3L, 4L, 5L, 6L, 7L))
  tp <- neoipcr:::.density_trim_points(
    records, c(475, 525, 875, 925, 975, 1025, 1075, 1125, 1175, 1225))
  expect_gte(tp$lower, tp$upper)
  trimmed <- neoipcr:::.density_in_trim(100, 1, tp$lower, tp$upper)
  expect_equal(length(trimmed$x), 0L)

  # The `lower >= upper` clause is only observable where the points are equal and a
  # grid point lies on that value: with a crossed (or strictly ordered) pair no grid
  # point sits between them, so the guard and the range filter agree and the call
  # returns nothing either way. Here `lower == upper == 1025` with grid point 1025:
  # the clause must drop it, and without the clause `1025 >= 1025 & 1025 <= 1025`
  # would keep it.
  equal <- neoipcr:::.density_in_trim(c(1000, 1025, 1050), 1:3, 1025, 1025)
  expect_equal(length(equal$x), 0L)
})

test_that("a reference curve keeps the 50 g bandwidth floor below bw.nrd0", {
  # make_fig_trim_ds(bw, dept): patient i in department dept[i]. A tight weight cluster
  # spread over three departments passes the trim on both tails, so a curve is stored,
  # yet its binned weights are concentrated enough that Silverman's rule gives a
  # bandwidth of 40.86 g, below the 50 g floor. The floor then sets the bandwidth, and
  # with it the curve's shape. The stored curve gives the curve's mass per grid point,
  # so its greatest kept point pins the bandwidth the floor set; the trim points
  # (set by the records, not the bandwidth) fix its place.
  weights <- c(650L, 900L, 900L, 1000L, 600L, 750L, 900L, 1000L, 850L, 1000L, 850L, 850L)
  floor_ds <- make_fig_trim_ds(
    weights,
    dept = c(3L, 1L, 2L, 2L, 1L, 2L, 3L, 1L, 2L, 1L, 1L, 3L))
  curve <- neoipcr:::get_birthweight_figure_data(floor_ds, reference = TRUE)$density
  # The Silverman bandwidth is below the floor, so the test exercises the floor, not the
  # rule: without the floor, the bandwidth of the weights at their bw50 bins is 40.86 g.
  expect_lt(stats::bw.nrd0(neoipcr:::bw50(weights, as_factor = FALSE)), 50)
  # The greatest kept point is the whole curve's at the floor's 50 g bandwidth,
  # times the grid step; the same binned weights under the rule's narrower
  # 40.86 g kernel stand higher over the kept span, well clear of this at the
  # tolerance.
  expect_equal(max(curve$density), 0.00320125006021821, tolerance = 1e-3)
})

test_that("a reference gestational-age curve keeps the one-week floor below bw.nrd0", {
  # The gestational-age twin of the 50 g floor test above: the same records by bin,
  # one completed week per bin, so Silverman's rule is scale-invariant at 7/50 of the
  # birth-weight bandwidth, 5.72 days, below the one-week (7 day) floor. The floor
  # then sets the curve's shape. The stored value is the curve's mass per grid
  # point: the same distribution on a grid 7/50 of the gram's stands at the same
  # mass per point, the density's 50/7 gain cancelled by the step's 7/50, so this
  # twin's greatest kept point is the birth-weight floor's number again. A build
  # that dropped the floor would draw the curve at the rule's 5.72-day bandwidth,
  # which stands higher over the kept span, well clear of the 0.003201250 this
  # pins at the tolerance.
  days <- c(196L, 231L, 231L, 245L, 189L, 210L, 231L, 245L, 224L, 245L, 224L, 224L)
  dept <- c(3L, 1L, 2L, 2L, 1L, 2L, 3L, 1L, 2L, 1L, 1L, 3L)
  curve <- neoipcr:::get_gestational_age_figure_data(
    make_fig_trim_ds(days, dept, ga = days), reference = TRUE)$density
  expect_gt(nrow(curve), 0L)
  # The rule's bandwidth is below the floor, so the test exercises the floor: the
  # completed weeks would otherwise sit at 5.72 days. The greatest kept point is
  # the whole curve's at the floor's one-week bandwidth, times the grid step;
  # the rule's narrower kernel stands higher over the kept span, well clear of
  # this at the tolerance.
  expect_lt(stats::bw.nrd0(neoipcr:::ga7(days)), 7)
  expect_equal(max(curve$density), 0.00320125006021821, tolerance = 1e-3)
})

test_that("a reference gestational-age curve is drawn from completed weeks, not exact days", {
  # make_fig_trim_ds(g, dept, ga = g): patient i in department dept[i], born at g[i]
  # completed days. A reference curve is computed from the gestational ages at their
  # completed week's middle (ga7), so two ages in one completed week sit at the same
  # week middle and draw the same curve. The gestational ages span weeks 27 to 35 and
  # spread over four departments, passing the trim on both tails, so a curve is stored.
  ga <- c(192L, 199L, 199L, 206L, 206L, 206L, 213L, 213L, 220L, 220L, 245L)
  dep <- c(1L, 2L, 3L, 1L, 2L, 3L, 1L, 2L, 3L, 4L, 1L)
  base <- neoipcr:::get_gestational_age_figure_data(
    make_fig_trim_ds(ga, dep, ga = ga), reference = TRUE)$density
  expect_gt(nrow(base), 0L)

  # Days 196 and 199 both fall in the 28th completed week (196..202, middle 199.5), so
  # moving a record within its own week leaves the curve unchanged. A curve drawn from
  # the exact days would move with this change.
  same_week <- ga
  same_week[2] <- 196L
  expect_equal(
    neoipcr:::get_gestational_age_figure_data(
      make_fig_trim_ds(same_week, dep, ga = same_week), reference = TRUE)$density,
    base)

  # A record moved into another week changes the curve: day 245 is in week 35 (middle
  # 248.5) and day 252 in week 36 (middle 255.5), so the highest week, its edge, and the
  # axis shift. The curve is thus governed by the week, not the day.
  other_week <- ga
  other_week[11] <- 252L
  expect_false(isTRUE(all.equal(
    neoipcr:::get_gestational_age_figure_data(
      make_fig_trim_ds(other_week, dep, ga = other_week), reference = TRUE)$density,
    base)))
})

test_that("a reference gestational-age mark rounds to its week under 3 departments", {
  # make_fig_trim_ds(g, dept, ga = g): patient i in department dept[i], born at g[i]
  # days. A reference mark keeps its exact value only where its completed week holds
  # records from at least 3 departments, else it takes that week's middle. The exact
  # quartiles here are Q₁ = 202.5, median = 206, Q₃ = 216.5 days, and the mean = 210.8:
  # the median is 206 days, which lies in week 29 (203..209, middle 206.5), whose
  # records span 3 departments, so it keeps its exact value and not the week's middle;
  # the other three marks round to the middles of their weeks (199.5, 213.5, and
  # 213.5), each week holding records from under 3 departments.
  ga <- c(192L, 199L, 199L, 206L, 206L, 206L, 213L, 213L, 220L, 220L, 245L)
  dep <- c(1L, 2L, 3L, 1L, 2L, 3L, 1L, 2L, 3L, 4L, 1L)
  lp <- neoipcr:::get_gestational_age_figure_data(
    make_fig_trim_ds(ga, dep, ga = ga), reference = TRUE)$location_parameters
  expect_equal(lp$q1, 199.5)
  expect_equal(lp$q2, 206)
  expect_equal(lp$q3, 213.5)
  expect_equal(lp$mean, 213.5)
})

test_that("a reference gestational-age curve is stored only between its trim points", {
  # make_fig_trim_ds(g, dept, ga = g): a wide core over the weeks 32 to 37, one record
  # in each of departments 2 to 7, with a low pair of 210-day records in department 1
  # and a high pair of 273-day records in department 1. A bare concentrated pair lies in
  # a single department and fails, but a trimmed tail takes in the core records on its
  # side; the narrowest tail spreading over three departments passes, so the core is kept
  # and the 210- and 273-day runs, whose only department would hold more than half,
  # drop out. The trim reads the tails as records in sets, the same test the birth-weight
  # curve uses, so a record lying in two departments cannot open a tail on its own.
  ga <- c(210L, 210L, 224L, 231L, 238L, 245L, 252L, 259L, 266L, 273L, 273L)
  dep <- c(1L, 1L, 2L, 3L, 4L, 5L, 6L, 7L, 2L, 1L, 1L)
  curve <- neoipcr:::get_gestational_age_figure_data(
    make_fig_trim_ds(ga, dep, ga = ga), reference = TRUE)$density
  # The curve lies within the core weeks, between the dropped 210-day (week 30, middle
  # 213.5) and 273-day (week 39, middle 276.5) runs. Bounds pinned to a week, not a day,
  # since the grid need not land on a week edge: a curve trimmed one week too far either
  # side would breach these.
  expect_gt(nrow(curve), 0L)
  expect_gte(min(curve$gestational_age), 234.5)
  expect_lt(min(curve$gestational_age), 241.5)
  expect_lte(max(curve$gestational_age), 262.5)
  expect_gt(max(curve$gestational_age), 255.5)
})

test_that("a trimmed reference birth-weight curve keeps its values where trim points differ", {
  # The same fifteen records under two department assignments. The narrow
  # assignment trims to 875.7 to 1225 g, dropping the 500 and 1500 g runs;
  # the wide assignment spreads those runs over more departments, passes the
  # department test deeper into both tails, and trims wider, to 826.4 to
  # 1274.3 g. Both curves hold every grid point of the narrower span, and
  # those points carry the same records' kernel mass in either run, so the
  # curves agree on all of them. A curve rescaled to sum one over its own
  # kept span would store one grid point at two heights, one per run, by the
  # ratio of the runs' kept sums. The equality on the shared grid points
  # holds for any scale that reads the record set as a whole, so each run's
  # kept values are further pinned to the mass of the records' kernel
  # mixture over the interval the kept grid points cover: a rescaling to any
  # share, of the kept span, the whole axis, or the dataset, moves the sum
  # off that mass.
  bw <- c(500L, 500L, 800L, 850L, 900L, 950L, 1000L, 1050L,
          1100L, 1150L, 1200L, 1250L, 1300L, 1500L, 1500L)
  dep_narrow <- c(1L, 1L, 2L, 3L, 4L, 5L, 6L, 7L, 8L, 9L, 10L, 11L, 12L, 10L, 10L)
  dep_wide <- c(1L, 2L, 3L, 4L, 5L, 6L, 7L, 8L, 9L, 10L, 11L, 12L, 1L, 2L, 3L)
  narrow <- neoipcr:::get_birthweight_figure_data(
    make_fig_trim_ds(bw, dep_narrow), reference = TRUE)$density
  wide <- neoipcr:::get_birthweight_figure_data(
    make_fig_trim_ds(bw, dep_wide), reference = TRUE)$density
  expect_gt(nrow(narrow), 0L)
  expect_gt(nrow(wide), 0L)
  # The trims genuinely differ, at both ends.
  expect_lt(min(wide$birth_weight), min(narrow$birth_weight))
  expect_gt(max(wide$birth_weight), max(narrow$birth_weight))
  shared <- intersect(narrow$birth_weight, wide$birth_weight)
  expect_gt(length(shared), 0L)
  expect_equal(
    narrow$density[match(shared, narrow$birth_weight)],
    wide$density[match(shared, wide$birth_weight)])
  binned <- neoipcr:::bw50(bw, as_factor = FALSE)
  bandwidth <- if (length(unique(binned)) > 1L) max(stats::bw.nrd0(binned), 50) else 50
  expect_lt(sum(narrow$density), 1 - sqrt(.Machine$double.eps))
  expect_lt(sum(wide$density), 1 - sqrt(.Machine$double.eps))
  for (curve in list(narrow, wide)) {
    step <- curve$birth_weight[2] - curve$birth_weight[1]
    expect_equal(
      sum(curve$density),
      ref_interval_mass(binned, bandwidth,
                        min(curve$birth_weight) - step / 2,
                        max(curve$birth_weight) + step / 2),
      tolerance = 1e-3)
  }
})

test_that("a trimmed reference gestational-age curve keeps its values where trim points differ", {
  # The gestational-age twin of the test above: the same eleven records. The
  # narrow assignment trims to the core weeks; the wide assignment spreads
  # the runs near each end over more departments and trims wider, into both.
  # The curves agree on every grid point of the narrower span, and each
  # run's kept values are pinned to the kernel mixture's mass over the
  # interval they cover, as in the test above.
  ga <- c(210L, 210L, 224L, 231L, 238L, 245L, 252L, 259L, 266L, 273L, 273L)
  dep_narrow <- c(1L, 1L, 2L, 3L, 4L, 5L, 6L, 7L, 2L, 1L, 1L)
  dep_wide <- c(1L, 2L, 3L, 4L, 5L, 6L, 7L, 8L, 9L, 1L, 2L)
  narrow <- neoipcr:::get_gestational_age_figure_data(
    make_fig_trim_ds(ga, dep_narrow, ga = ga), reference = TRUE)$density
  wide <- neoipcr:::get_gestational_age_figure_data(
    make_fig_trim_ds(ga, dep_wide, ga = ga), reference = TRUE)$density
  expect_gt(nrow(narrow), 0L)
  expect_gt(nrow(wide), 0L)
  expect_lt(min(wide$gestational_age), min(narrow$gestational_age))
  expect_gt(max(wide$gestational_age), max(narrow$gestational_age))
  shared <- intersect(narrow$gestational_age, wide$gestational_age)
  expect_gt(length(shared), 0L)
  expect_equal(
    narrow$density[match(shared, narrow$gestational_age)],
    wide$density[match(shared, wide$gestational_age)])
  binned <- neoipcr:::ga7(ga)
  bandwidth <- if (length(unique(binned)) > 1L) max(stats::bw.nrd0(binned), 7) else 7
  expect_lt(sum(narrow$density), 1 - sqrt(.Machine$double.eps))
  expect_lt(sum(wide$density), 1 - sqrt(.Machine$double.eps))
  for (curve in list(narrow, wide)) {
    step <- curve$gestational_age[2] - curve$gestational_age[1]
    expect_equal(
      sum(curve$density),
      ref_interval_mass(binned, bandwidth,
                        min(curve$gestational_age) - step / 2,
                        max(curve$gestational_age) + step / 2),
      tolerance = 1e-3)
  }
})

test_that("a department's case-mix curves store their mass per grid point", {
  # The Gaussian kernel reaches several bandwidths past the records, beyond
  # the axis's clearance of 50 to 100 g or 7 to 14 days, so the axis holds
  # only part of the kernel mass: over the records below it keeps 0.92 of
  # the birth-weight mass of the fifteen and 0.91 of the gestational-age
  # mass of the eleven (observed on this dataset). Stored as the mass on
  # its grid point, as the reference curve is, the department's curve sums
  # to that part, below one, stands beside the reference curve on the same
  # scale, and is pinned to the kernel mixture's mass over the interval its
  # grid points cover, as the reference tests pin the trimmed curve.
  bw <- c(500L, 500L, 800L, 850L, 900L, 950L, 1000L, 1050L,
          1100L, 1150L, 1200L, 1250L, 1300L, 1500L, 1500L)
  curve_bw <- neoipcr:::get_birthweight_figure_data(
    make_fig_trim_ds(bw))$density
  step_bw <- curve_bw$birth_weight[2] - curve_bw$birth_weight[1]
  expect_lt(sum(curve_bw$density), 1 - sqrt(.Machine$double.eps))
  expect_equal(
    sum(curve_bw$density),
    ref_interval_mass(bw, stats::bw.nrd0(bw),
                      min(curve_bw$birth_weight) - step_bw / 2,
                      max(curve_bw$birth_weight) + step_bw / 2),
    tolerance = 1e-3)

  ga <- c(210L, 210L, 224L, 231L, 238L, 245L, 252L, 259L, 266L, 273L, 273L)
  curve_ga <- neoipcr:::get_gestational_age_figure_data(
    make_fig_trim_ds(ga, ga = ga))$density
  step_ga <- curve_ga$gestational_age[2] - curve_ga$gestational_age[1]
  expect_lt(sum(curve_ga$density), 1 - sqrt(.Machine$double.eps))
  expect_equal(
    sum(curve_ga$density),
    ref_interval_mass(ga, stats::bw.nrd0(ga),
                      min(curve_ga$gestational_age) - step_ga / 2,
                      max(curve_ga$gestational_age) + step_ga / 2),
    tolerance = 1e-3)
})

test_that("a department whose records share one value keeps one bin's bandwidth", {
  # Where every record of the department holds the same value, the default
  # bandwidth falls back to 0.9 times that value times n^-0.2 — 783 g for two
  # infants of 1000 g, 141 days for two of 180 days — and the curve flattens
  # to a few hundredths beside its bar. The department branch takes one bin's
  # width there, as the reference branch does where its records fall into one
  # bin; smoothing two equal records over one bin peaks at 2 times
  # dnorm(0), 0.8 records per bin, beside the bar of two.
  ds <- make_fig_trim_ds(c(1000L, 1000L), dept = c(1L, 1L),
                         ga = c(180L, 180L))
  curve_bw <- neoipcr:::get_birthweight_figure_data(ds)$density
  step_bw <- curve_bw$birth_weight[2] - curve_bw$birth_weight[1]
  peak_bw <- max(curve_bw$density) / step_bw * 50 * 2
  expect_equal(peak_bw, 2 * stats::dnorm(0), tolerance = 1e-2)

  curve_ga <- neoipcr:::get_gestational_age_figure_data(ds)$density
  step_ga <- curve_ga$gestational_age[2] - curve_ga$gestational_age[1]
  peak_ga <- max(curve_ga$density) / step_ga * 7 * 2
  expect_equal(peak_ga, 2 * stats::dnorm(0), tolerance = 1e-2)
})

test_that("a record sitting on a bin's edge counts in the upper tail, not the lower", {
  # A 50 g bin holds its first gram, so a record on a bin's edge belongs to the
  # upper tail (value >= edge). Three records at the 825 g edge spread over three
  # departments, so that edge passes as an upper trim point; a strict `>` would drop
  # them and leave no upper point.
  records <- tibble::tibble(
    patient_key = c(1L, 2L, 3L, 4L),
    value = c(700, 825, 825, 825),
    enrollment_department_key = c(1L, 2L, 3L, 4L))
  expect_true(neoipcr:::.tail_department_test(records[records$value >= 825, ]))
  tp <- neoipcr:::.density_trim_points(records, c(675, 725, 825, 875, 925))
  expect_equal(tp$upper, 825)
})

test_that("a record lying in two departments does not open the tail test on its own", {
  # The join of `.figure_record_departments` yields one row per record-and-stay pair.
  # Patient 1 lies in departments 1 and 2, patient 2 in department 1, patient 3 in
  # department 3. Read as sets, patient 1 is one record lying in two departments; leaving
  # department 1's records (patients 1 and 2) out leaves only patient 3 in department 3,
  # the records of one other department, not the two the rule needs. The second stay adds
  # department 2 to patient 1's set but adds no record that stands apart from it, so the
  # tail fails: the rule counts records, and a stay only speaks for its own record.
  records <- tibble::tibble(
    patient_key = c(1L, 1L, 2L, 3L),
    value = c(700, 800, 800, 800),
    enrollment_department_key = c(1L, 2L, 1L, 3L))
  expect_false(neoipcr:::.tail_department_test(records))

  # Without the second stay the records lie in departments 1 and 3 alone, two departments,
  # which fails as well.
  one_stay <- records[!(records$patient_key == 1L & records$enrollment_department_key == 2L), ]
  expect_false(neoipcr:::.tail_department_test(one_stay))
})

test_that("a second stay in another department does not pull a record out of its department", {
  # Three 500 g records sit in department 1 and one in department 2, over a well-spread
  # core. The tail below the core is concentrated: department 1 holds 3 of its 4 distinct
  # records, more than half, so it fails and the curve starts above it. Patient 1 carries
  # a second stay in department 3. Read as sets that stay adds department 3 to patient 1's
  # record but leaves that record in department 1, so department 1 still holds 3 of the
  # records below the core, more than half, and the 500 g tail stays trimmed: the curve
  # read through the builder is the same as with the single stay.
  bw <- c(500L, 500L, 500L, 500L, 800L, 850L, 900L, 950L, 1000L, 1050L, 1100L, 1150L, 1500L)
  dept <- c(1L, 1L, 1L, 2L, 4L, 5L, 6L, 7L, 8L, 9L, 10L, 11L, 12L)
  base_ds <- make_fig_trim_ds(bw, dept)

  single <- neoipcr:::get_birthweight_figure_data(base_ds, reference = TRUE)$density
  # The well-spread core survives the trim, so the curve is non-empty and its lower edge
  # is compared against a real value, not `min(numeric(0))`.
  expect_gt(nrow(single), 0L)
  expect_gte(min(single$birth_weight), 850)

  two_stay <- base_ds
  two_stay$enrollments <- dplyr::bind_rows(
    two_stay$enrollments,
    two_stay$enrollments[1, ] |>
      dplyr::mutate(enrollment_key = 14L, department_key = 3L))
  lower <- neoipcr:::get_birthweight_figure_data(two_stay, reference = TRUE)$density
  expect_gt(nrow(lower), 0L)
  # The second stay does not move the record out of department 1, so the 500 g tail is
  # still trimmed and the lower edge is unchanged: it does not reach toward the 500 g run.
  expect_equal(min(lower$birth_weight), min(single$birth_weight))
})

# The joined record-and-stay frame is the builder's own view of the data: it drops
# a record with no enrolment and yields one row per stay department.
test_that(".figure_record_departments joins records to their stay departments", {
  ds <- make_fig_trim_ds(c(500L, 600L, 700L), dept = c(1L, 2L, 3L))
  joined <- neoipcr:::.figure_record_departments(ds, ds$patients$birth_weight)
  expect_equal(nrow(joined), 3L)
  expect_equal(sum(joined$patient_key == 1L), 1L)

  # A record with no enrolment is dropped, not carried with a missing department.
  dropped <- ds
  dropped$enrollments <- dropped$enrollments[dropped$enrollments$patient_key != 1L, ]
  joined2 <- neoipcr:::.figure_record_departments(dropped, dropped$patients$birth_weight)
  expect_equal(sum(joined2$patient_key == 1L), 0L)
  expect_equal(nrow(joined2), 2L)

  # A patient in two departments appears as two rows, one per stay.
  both <- make_fig_trim_ds(c(500L, 600L), dept = c(1L, 2L))
  both$enrollments <- dplyr::bind_rows(
    both$enrollments,
    both$enrollments[1, ] |>
      dplyr::mutate(enrollment_key = 3L, department_key = 2L))
  joined3 <- neoipcr:::.figure_record_departments(both, both$patients$birth_weight)
  expect_equal(sum(joined3$patient_key == 1L), 2L)

  # A stay without a department is dropped the same way: its record draws the
  # curve and counts in n, and the frame the department tests read never
  # carries it (§13.10.4).
  unkeyed <- make_fig_trim_ds(c(500L, 600L, 700L), stay = c(1L, NA, 3L))
  joined4 <- neoipcr:::.figure_record_departments(unkeyed, unkeyed$patients$birth_weight)
  expect_equal(sum(joined4$patient_key == 2L), 0L)
  expect_equal(nrow(joined4), 2L)

  # A patient with one named stay and one stay without a department keeps the
  # named row: the drop takes the join row, not the whole record (§13.10.4).
  mixed <- make_fig_trim_ds(c(500L, 600L), dept = c(1L, 2L))
  mixed$enrollments <- dplyr::bind_rows(
    mixed$enrollments,
    mixed$enrollments[1, ] |>
      dplyr::mutate(enrollment_key = 3L, department_key = NA_integer_))
  joined5 <- neoipcr:::.figure_record_departments(mixed, mixed$patients$birth_weight)
  expect_equal(sum(joined5$patient_key == 1L), 1L)
  expect_equal(nrow(joined5), 2L)
})

# The unknown stay department, which the import leaves where the stay's
# organisation unit is not among the imported departments and validation
# warnings 64 and 65 skip without a word, reaches the reference build. The
# figures draw and count such a record as they do a record whose patient has
# no enrolment at all; the trim and marks tests read only the records with a
# known department (§13.10.4).

test_that("a stay without a department draws the curve and never a department test", {
  # The trim fixture of "a reference curve is stored only between its trim
  # points, where each tail passes" beside one more record at 450 g whose stay
  # carries no department. The reference axis takes the outermost bin edges of
  # all the records: with the added record the lowest centre is the 450 g bin,
  # so the axis min sits 25 g below it, and the record counts in n.
  named <- c(1L, 1L, 2L, 3L, 4L, 5L, 6L, 7L, 8L, 9L, 10L, 11L, 12L, 10L, 10L)
  ref <- neoipcr:::get_birthweight_figure_data(
    make_fig_trim_ds(c(450L, 500L, 500L, 800L, 850L, 900L, 950L, 1000L,
                       1050L, 1100L, 1150L, 1200L, 1250L, 1300L, 1500L, 1500L),
                     dept = c(1L, named), stay = c(NA, named)),
    reference = TRUE)
  expect_equal(ref$location_parameters$n, 16L)
  expect_equal(ref$scale$min, 425)
  # The trim tests see the fifteen records with a department: the lower tail
  # is the baseline's, passing at the 875 g edge, so the stored curve keeps
  # the baseline's bounds.
  curve <- ref$density
  expect_gt(nrow(curve), 0L)
  expect_gte(min(curve$birth_weight), 875)
  expect_lt(min(curve$birth_weight), 925)
  expect_lte(max(curve$birth_weight), 1225)
  expect_gt(max(curve$birth_weight), 1175)

  # The tail the record cannot open, read on its own: the 450 and 800 g
  # records beside the two 500 g ones. Out of the test, the tail lies in
  # departments 1 and 2, spans no 3 departments, and stays trimmed.
  below <- tibble::tibble(
    patient_key = c(1L, 2L, 3L, 4L),
    value = c(450, 500, 500, 800),
    enrollment_department_key = c(NA, 1L, 1L, 2L))
  known <- below[!is.na(below$enrollment_department_key), ]
  expect_false(neoipcr:::.tail_department_test(known))
  # Read into the test as a department of its own, the same tail spans three
  # departments, its largest at half of its 4 records and the 1 beyond the
  # two largest past 10% of that: the test would pass, and a build that let
  # the record stand there would trim from 825 g, one edge lower.
  bucketed <- below
  bucketed$enrollment_department_key <- as.character(below$enrollment_department_key)
  bucketed$enrollment_department_key[is.na(below$enrollment_department_key)] <-
    "no department"
  expect_true(neoipcr:::.tail_department_test(bucketed))
})

test_that("a stay without a department does not open its mark's bin", {
  # Three 1010 g records, their stays in departments 1, 2 and no department,
  # above a 710 g and a 1310 g record: the quartiles and the mean all sit at
  # 1010 g, in the 1000 g bin, whose known records span 2 departments. The
  # bucket read as a third department would open the bin and keep every mark
  # exact; out of the test, all four marks round to the bin's centre (§13.10.4).
  marks <- neoipcr:::get_birthweight_figure_data(
    make_fig_trim_ds(c(710L, 1010L, 1010L, 1010L, 1310L),
                     dept = c(3L, 1L, 2L, 4L, 5L),
                     stay = c(3L, 1L, 2L, NA, 5L)),
    reference = TRUE)$location_parameters
  expect_equal(marks$n, 5L)
  expect_equal(marks$q1, 1000)
  expect_equal(marks$q2, 1000)
  expect_equal(marks$q3, 1000)
  expect_equal(marks$mean, 1000)
})

test_that("a stay without a department does not open its gestational-age mark's bin", {
  # Three 210-day records, their stays in departments 1, 2 and no department,
  # above a 150-day and a 270-day record: the quartiles and the mean all sit
  # at 210 days, inside the 30-week bin, whose known records span 2
  # departments. The stay read as a third department would open the bin and
  # keep every mark exact at 210 days; out of the test, all four marks round
  # to the middle of their completed week, 213.5 days (§13.10.4).
  marks <- neoipcr:::get_gestational_age_figure_data(
    make_fig_trim_ds(rep(2800L, 5L), ga = c(150L, 210L, 210L, 210L, 270L),
                     dept = c(3L, 1L, 2L, 4L, 5L),
                     stay = c(3L, 1L, 2L, NA, 5L)),
    reference = TRUE)$location_parameters
  expect_equal(marks$n, 5L)
  expect_equal(marks$q1, 213.5)
  expect_equal(marks$q2, 213.5)
  expect_equal(marks$q3, 213.5)
  expect_equal(marks$mean, 213.5)
})

test_that("the whole reference build completes over a stay without a department holding no procedure", {
  # The min-cell pool fixture beside one more record: patient 33 carries
  # 450 g and 150 days, its only stay stands without a department and holds
  # no procedure, so §13.10.4's refusal of a dataset counting a procedure on
  # an unmapped stay stands aside and the build runs. The record counts in
  # `n` and extends both figures' axes down to its bins; the marks stay exact
  # on the named records' 1500 g and 210 days, no curve is stored where the
  # pool's records store none, and the stored table stays the pool's — the
  # record's stay adds no procedure to any cell (§13.10.4).
  ds <- make_ssi_min_ds(
    code = c(rep("MAA.FA.AA", 16L), rep("PAK.FC.AA", 10L), rep("PAM.MK.AA", 6L)),
    department = c(rep(1L, 6L), rep(2L, 5L), rep(3L, 5L),
                   rep(1L, 5L), rep(2L, 3L), rep(3L, 2L),
                   rep(1L, 3L), rep(2L, 2L), rep(3L, 1L)),
    ssi_cases = c(17L, 18L, 22L, 27L, 30L))
  pool_table <- get_ref_ssi_rate_table(ds, use_cache = FALSE)
  ds$patients <- dplyr::bind_rows(
    ds$patients,
    make_test_patients(1L, patient_key = 33L, trackedEntity = "TE_33",
                       patient_id = "PAT_33", birth_weight = 450L,
                       total_gestation_days = 150L, gest_age = "21+0"))
  ds$enrollments <- dplyr::bind_rows(
    ds$enrollments,
    make_test_enrollments(1L, patient_keys = 33L, enrollment_key = 33L,
                          enrollment = "ENR_33",
                          department_key = NA_integer_))
  ref <- calculate_reference_data(ds, use_cache = FALSE)
  bw <- ref$birth_weight_figure
  expect_identical(bw$location_parameters$n, 33L)
  # The axis takes the outermost bin edges of all the records: with the
  # added record the lowest centre is the 450 g bin, so the min sits 25 g
  # below it; the marks read the named records alone and stay exact.
  expect_equal(bw$scale$min, 425)
  expect_equal(bw$location_parameters$q1, 1500)
  expect_equal(bw$location_parameters$q2, 1500)
  expect_equal(bw$location_parameters$q3, 1500)
  expect_equal(nrow(bw$density), 0L)
  ga <- ref$gestational_age_figure
  expect_identical(ga$location_parameters$n, 33L)
  # The 150 days draw the axis down to the day its completed week starts,
  # less the days from its middle.
  expect_equal(ga$scale$min, 147)
  expect_equal(ga$location_parameters$q2, 210)
  expect_equal(nrow(ga$density), 0L)
  expect_identical(ref$ssi_rate_table, pool_table)
})

test_that("the whole reference build completes when no stay carries a department", {
  # The five-procedure fixture emptied of its procedures and of every stay's
  # department: no procedure is counted on any unmapped stay, so the refusal
  # stands aside and the build completes. The records stand in the figures
  # with no department test reading them: their marks round to the centres of
  # their bins — the 210 days print at the middle of their completed week,
  # 213.5 days — and no curve is stored (§13.10.4).
  ds <- make_ssi_min_ds(code = rep("PAK.FC.AA", 5L), department = rep(1L, 5L),
                        ssi_cases = c(1L, 2L))
  ds$events <- ds$events[ds$events$event_type_key %in% c("adm", "end"), ]
  ds$surgeryData <- ds$surgeryData[0L, ]
  ds$ssiData <- ds$ssiData[0L, ]
  ds$enrollments$department_key[] <- NA_integer_
  ds$events$event_department_key[] <- NA_integer_
  ds$events$enrollment_department_key[] <- NA_integer_
  ref <- calculate_reference_data(ds, use_cache = FALSE)
  bw <- ref$birth_weight_figure
  expect_identical(bw$location_parameters$n, 5L)
  expect_equal(nrow(bw$density), 0L)
  ga <- ref$gestational_age_figure
  expect_identical(ga$location_parameters$n, 5L)
  expect_equal(ga$location_parameters$q2, 213.5)
  # No department stands in the dataset counts either: these stays record
  # their days, but the build leaves every blank key out of the per-department
  # patient-day distribution, so nothing enters its quartiles.
  expect_identical(ref$n_patient_days$quartile_departments, 0L)
  expect_identical(ref$n_patient_days$pooled_mean, NA_integer_)
})

test_that("a stay without a department stands in none of the build's department counts", {
  # The min-cell pool fixture once as built and once with patient 33's stay
  # added without a department: the record counts in the totals that are not
  # per department, as it counts in `n`, and stands in none of the build's
  # per-department counts and distributions (§13.10.4, §13.11.1) — it opens
  # no count of the departments, shifts no pooled mean and no quartile, and
  # adds no row to the surgical join.
  base <- make_ssi_min_ds(
    code = c(rep("MAA.FA.AA", 16L), rep("PAK.FC.AA", 10L), rep("PAM.MK.AA", 6L)),
    department = c(rep(1L, 6L), rep(2L, 5L), rep(3L, 5L),
                   rep(1L, 5L), rep(2L, 3L), rep(3L, 2L),
                   rep(1L, 3L), rep(2L, 2L), rep(3L, 1L)),
    ssi_cases = c(17L, 18L, 22L, 27L, 30L))
  with <- base
  with$patients <- dplyr::bind_rows(
    with$patients,
    make_test_patients(1L, patient_key = 33L, trackedEntity = "TE_33",
                       patient_id = "PAT_33", birth_weight = 450L,
                       total_gestation_days = 150L, gest_age = "21+0"))
  with$enrollments <- dplyr::bind_rows(
    with$enrollments,
    make_test_enrollments(1L, patient_keys = 33L, enrollment_key = 33L,
                          enrollment = "ENR_33",
                          department_key = NA_integer_))
  ref <- calculate_reference_data(with, use_cache = FALSE)
  ref_without <- calculate_reference_data(base, use_cache = FALSE)
  dist <- c("pooled_mean", "q1", "q2", "q3")
  expect_identical(ref$n_departments, 3L)
  expect_identical(ref$n_departments, ref_without$n_departments)
  expect_identical(ref$n_surgical_departments, ref_without$n_surgical_departments)
  expect_identical(ref$n_patients[dist], ref_without$n_patients[dist])
  expect_identical(ref$n_enrollments[dist], ref_without$n_enrollments[dist])
  expect_identical(
    ref$n_patient_days[c(dist, "quartile_departments")],
    ref_without$n_patient_days[c(dist, "quartile_departments")])
  expect_identical(ref$n_surgical_patients[dist],
                   ref_without$n_surgical_patients[dist])
  expect_identical(ref$n_surgical_procedures[dist],
                   ref_without$n_surgical_procedures[dist])
  expect_identical(ref$n_infections, ref_without$n_infections)
  # The stay stands in the totals that hold it: one patient and one
  # enrolment more than the same dataset without the stay.
  expect_identical(ref$n_patients$total, ref_without$n_patients$total + 1L)
  expect_identical(ref$n_enrollments$total, ref_without$n_enrollments$total + 1L)
})

test_that("a procedure on a cancelled stay without a department stands in none of the build's surgical department counts", {
  # The min-cell pool fixture once as built and once with patient 33's
  # cancelled stay added without a department, carrying one procedure — a
  # stay a dataset can hold outright, and one an import can hold as
  # completed when it does not keep the incomplete enrolments that report
  # their status (R/calc-tables.R, `.ssi_rate_option_check`). The procedure
  # counts in the totals: `get_surgery_counts()` reads no enrolment status,
  # and §13.9 takes the totals from that denominator's overall row. It
  # stands in no department count and no distribution: the stay records no
  # department, and the §13.10.1 denominator behind the SSI rate table
  # skips a cancelled stay's procedure outright.
  base <- make_ssi_min_ds(
    code = c(rep("MAA.FA.AA", 16L), rep("PAK.FC.AA", 10L), rep("PAM.MK.AA", 6L)),
    department = c(rep(1L, 6L), rep(2L, 5L), rep(3L, 5L),
                   rep(1L, 5L), rep(2L, 3L), rep(3L, 2L),
                   rep(1L, 3L), rep(2L, 2L), rep(3L, 1L)),
    ssi_cases = c(17L, 18L, 22L, 27L, 30L))
  with <- base
  with$patients <- dplyr::bind_rows(
    with$patients,
    make_test_patients(1L, patient_key = 33L, trackedEntity = "TE_33",
                       patient_id = "PAT_33"))
  with$enrollments <- dplyr::bind_rows(
    with$enrollments,
    make_test_enrollments(1L, patient_keys = 33L, enrollment_key = 33L,
                          enrollment = "ENR_33", department_key = NA_integer_,
                          status = factor("CANCELLED",
                            levels = c("ACTIVE", "COMPLETED", "CANCELLED"))))
  stay_event <- make_test_events(
    1L, enrollment_keys = 33L, patient_keys = 33L,
    event_type_keys = "pro", occurredAt = as.Date("2024-01-06"),
    department_key = NA_integer_)
  stay_event$event_key <- 200L
  stay_event$event <- "EVT_200"
  with$events <- dplyr::bind_rows(with$events, stay_event)
  with$surgeryData <- dplyr::bind_rows(
    with$surgeryData,
    make_test_surgery_data(
      200L, main_procedure_code = "PAM.MK.AA",
      wound_class = factor("1", levels = c("1", "2", "3", "4")),
      primary_closure = FALSE, implant = FALSE))
  ref <- calculate_reference_data(with, use_cache = FALSE)
  ref_without <- calculate_reference_data(base, use_cache = FALSE)
  dist <- c("pooled_mean", "q1", "q2", "q3")
  expect_identical(ref$n_surgical_departments,
                   ref_without$n_surgical_departments)
  expect_identical(ref$n_surgical_patients[dist],
                   ref_without$n_surgical_patients[dist])
  expect_identical(ref$n_surgical_procedures[dist],
                   ref_without$n_surgical_procedures[dist])
  # The procedure keeps its place in the totals that count it apart from the
  # departments' distribution: one operated patient and one operation more.
  expect_identical(ref$n_surgical_patients$total,
                   ref_without$n_surgical_patients$total + 1L)
  expect_identical(ref$n_surgical_procedures$total,
                   ref_without$n_surgical_procedures$total + 1L)
})

# The counts form `.passes_department_test` and the record form are tested together in
# `test-calc-ssi-rate.R`, the file of §13.10.4's one department test.

# --- Rate tables: each must return a non-empty tibble ---

table_fns <- list(
  list(name = "get_usage_density_rate_table",
       fn = get_usage_density_rate_table, has_q = TRUE),
  list(name = "get_patients_exposed_table",
       fn = \(x, ...) neoipcr:::get_patients_exposed_table(x, ...),
       has_q = TRUE),
  list(name = "get_antibiotic_utilization_table",
       fn = get_antibiotic_utilization_table, has_q = TRUE),
  list(name = "get_incidence_density_rate_table",
       fn = get_incidence_density_rate_table, has_q = TRUE),
  list(name = "get_dev_ass_incidence_density_rate_table",
       fn = get_dev_ass_incidence_density_rate_table, has_q = TRUE),
  list(name = "get_infectious_agent_detection_rate_per_inf_type_table",
       fn = get_infectious_agent_detection_rate_per_inf_type_table, has_q = TRUE),
  list(name = "get_infectious_agent_detection_rate_per_agent_table",
       fn = get_infectious_agent_detection_rate_per_agent_table, has_q = TRUE),
  list(name = "get_infectious_agent_detection_rate_per_agent_table over the full ontology",
       fn = \(x, ...) get_infectious_agent_detection_rate_per_agent_table(
         x, ..., rows = "ontology"),
       has_q = TRUE),
  list(name = "get_abr_infection_rate_table",
       fn = get_abr_infection_rate_table, has_q = TRUE),
  list(name = "get_abr_infection_rate_table over the full ontology",
       fn = \(x, ...) get_abr_infection_rate_table(x, ..., rows = "ontology"),
       has_q = TRUE),
  list(name = "get_infectious_agent_resistance_rate_table",
       fn = get_infectious_agent_resistance_rate_table, has_q = TRUE),
  list(name = "get_infectious_agent_resistance_rate_table over the full ontology",
       fn = \(x, ...) get_infectious_agent_resistance_rate_table(
         x, ..., rows = "ontology"),
       has_q = TRUE),
  list(name = "get_resistance_test_rate_table",
       fn = get_resistance_test_rate_table, has_q = TRUE),
  list(name = "get_secondary_bsi_rate_table",
       fn = get_secondary_bsi_rate_table, has_q = TRUE)
)

for (entry in table_fns) {
  local({
    nm <- entry$name
    fn <- entry$fn
    hq <- entry$has_q

    test_that(paste0(nm, " returns a tibble"), {
      if (hq)
        result <- fn(calc_ds, use_cache = FALSE, include_quartiles = FALSE)
      else
        result <- fn(calc_ds, use_cache = FALSE)
      expect_s3_class(result, "tbl_df")
      expect_true(ncol(result) > 0L)
    })
  })
}

test_that("the infectious-agent table builders refuse pseudonymized events, and the others take them", {
  # The findings carry `pathogen_key` and `secondary_bsi` only under the full
  # event tier; the fixture's tibbles are full, so only the precondition can
  # refuse the dataset.
  ds <- calc_ds
  ds$metadata$dataset_options$include_event <- "pseudo"
  needs_full_events <- c(
    "get_incidence_density_rate_table",
    "get_infectious_agent_detection_rate_per_inf_type_table",
    "get_infectious_agent_detection_rate_per_agent_table",
    "get_infectious_agent_detection_rate_per_agent_table over the full ontology",
    "get_abr_infection_rate_table",
    "get_abr_infection_rate_table over the full ontology",
    "get_infectious_agent_resistance_rate_table",
    "get_infectious_agent_resistance_rate_table over the full ontology",
    "get_resistance_test_rate_table",
    "get_secondary_bsi_rate_table")
  for (entry in table_fns) {
    build <- if (entry$has_q)
      \() entry$fn(ds, use_cache = FALSE, include_quartiles = FALSE)
    else
      \() entry$fn(ds, use_cache = FALSE)
    if (entry$name %in% needs_full_events) {
      cnd <- expect_error(build(), class = "neoipcr_unmet_import_options")
      expect_match(conditionMessage(cnd), "`pathogen_key`", fixed = TRUE)
    } else {
      expect_no_error(build(), class = "neoipcr_unmet_import_options")
    }
  }
})

test_that("a table builder refuses a dataset stored before the hierarchy pair", {
  # The shared chokepoint of `check_ds_and_try_get_table()` and the two
  # builders that compute outside it each carry the precondition and
  # name the table; every cache lookup sits ahead of it, so a table
  # already computed for the dataset, even one stored before the pair,
  # is still served from the cache.
  cnd <- expect_error(
    get_usage_density_rate_table(make_stale_import_ds(),
                                 use_cache = FALSE,
                                 include_quartiles = FALSE),
    class = "neoipcr_missing_hierarchy_pair")
  # The shared branch names the table by its slot, as the refusal of
  # the options already does.
  expect_match(conditionMessage(cnd),
               "usage_density_rate_table() needs a dataset imported by",
               fixed = TRUE)
  cnd <- expect_error(
    get_surgery_rate_table(make_stale_import_ds(), use_cache = FALSE),
    class = "neoipcr_missing_hierarchy_pair")
  expect_match(conditionMessage(cnd),
               "get_surgery_rate_table() needs a dataset imported by",
               fixed = TRUE)
  cnd2 <- expect_error(
    get_ref_surgery_rate_table(make_stale_import_ds(), use_cache = FALSE),
    class = "neoipcr_missing_hierarchy_pair")
  expect_match(conditionMessage(cnd2),
               "get_ref_surgery_rate_table() needs a dataset imported by",
               fixed = TRUE)
})

test_that("a table builder still serves a cached table from a dataset stored before the hierarchy pair", {
  # The refusal guards recomputation, not the stored result: the stale
  # copy shares its source's cache, so the table computed once for the
  # dataset is served from it untouched.
  ds <- make_calc_test_ds()
  computed <- get_usage_density_rate_table(ds, use_cache = TRUE,
                                           include_quartiles = FALSE)
  expect_identical(
    get_usage_density_rate_table(make_stale_import_ds(ds), use_cache = TRUE,
                                 include_quartiles = FALSE),
    computed)
})

# --- Numerical spot-check: usage density CVC ---

test_that("usage_density_rate_table CVC days match fixture", {
  result <- get_usage_density_rate_table(calc_ds, use_cache = FALSE,
    include_quartiles = FALSE)
  cvc_row <- result[result$factor == "cvc", ]
  # 3 enrollments × 3 cvc_days each = 9
  expect_equal(cvc_row$n, 9L)
})

test_that("usage_density_rate_table has 14 factor rows", {
  result <- get_usage_density_rate_table(calc_ds, use_cache = FALSE,
    include_quartiles = FALSE)
  expect_equal(nrow(result), 14L)
})

test_that("the usage density table holds the not-classified factor at 0 with its interval", {
  # The fixture's substances all carry an AWaRe category: the factor holds
  # 0 days over the fixture's 47 patient-days, and the row stands there with
  # the exact Poisson interval of that zero.
  result <- get_usage_density_rate_table(calc_ds, use_cache = FALSE,
    include_quartiles = FALSE)
  row <- result[result$factor == "nc", ]
  expect_equal(nrow(row), 1L)
  expect_equal(row$n, 0L)
  expect_equal(row$ci_lower, 0)
  expect_equal(row$ci_upper, qgamma(0.975, 1) / 47 * 100)
})

# --- Numerical spot-checks per table ---

# Fixture: 3 enrollments, patient_days = 15+16+16 = 47
# Surveillance end data: cvc=3*3=9, pvc=3*2=6, ab=3*5=15
# Events: 2 BSI (events 3,9), 1 surgery (event 6)
# SepsisData: dev_ass = factor("1","0") → 1 CVC-associated BSI
# IAF: 2 entries, all resistance = "no"
# SubstanceDays: 3 entries × 3 days = 9 days of J01CA04

test_that("usage_density_rate_table PVC days match fixture", {
  result <- get_usage_density_rate_table(calc_ds, use_cache = FALSE,
    include_quartiles = FALSE)
  pvc_row <- result[result$factor == "pvc", ]
  # 3 enrollments × 2 pvc_days each = 6

  expect_equal(pvc_row$n, 6L)
  # rate = 6 / 47 * 100
  expect_equal(pvc_row$pooled, 6 / 47 * 100, tolerance = 0.01)
})

test_that("antibiotic_utilization_table substance days match fixture", {
  result <- get_antibiotic_utilization_table(calc_ds, use_cache = FALSE,
    include_quartiles = FALSE)
  # 2 rows: 1 atc5-level + 1 substance-level for J01CA04
  expect_equal(nrow(result), 2L)
  j01_row <- result[result$row_type == "substance", ]
  expect_equal(j01_row$row_id, "J01CA04")
  # 3 enrollments × 3 days = 9 total substance-days
  expect_equal(j01_row$n, 9L)
  # rate = 9 / 47 * 1000
  expect_equal(j01_row$pooled, 9 / 47 * 1000, tolerance = 0.01)
})

test_that("the utilization table stands the substances without an ATC group beneath a last group row", {
  # The fixture's metadata gives J01CR02 the group J01CR and J01CA04 none:
  # the group of no code stands last, displayed "No ATC group" with its
  # `atc5_group` missing, and every substance stands beneath its own group.
  ds <- make_calc_test_ds()
  ds$substanceDays <- make_test_substance_days(
    c(2L, 5L, 8L), substance_code = c("J01CR02", "J01CA04", "J01CR02"))
  result <- get_antibiotic_utilization_table(ds, use_cache = FALSE,
    include_quartiles = FALSE)
  expect_equal(as.character(result$row_type),
               c("atc5", "substance", "atc5", "substance"))
  expect_equal(as.character(result$atc5_group), c("J01CR", "J01CR", NA, NA))
  expect_equal(as.character(result$row_id), c("J01CR", "J01CR02", NA, "J01CA04"))
  expect_equal(result$display_name[3L], "No ATC group")
  expect_equal(result$n[c(3L, 4L)], c(3L, 3L))
})

test_that("the utilization table gives the use rates per 1000 patient-days, the group row's interval by gamma on the effective count and the substance row's by Clopper-Pearson on the effective days", {
  # Six departments of 100 patient-days, entries of 2 to 6 days of J01CR02 -
  # the fixture's metadata gives it the ATC5 group J01CR - in departments 1
  # to 5, department 6 without an entry: the 20 days cluster in five of the
  # six departments, so the CR2 design effect over the departments exceeds 1
  # for both families and each row's interval divides its counts by it. The
  # group counts the same days as a ratio over the patient-days and takes
  # the gamma interval; the substance counts them as a share of the
  # patient-days and takes Clopper-Pearson - and neither row's interval is
  # the exact Poisson of the raw counts.
  ds <- make_risk_time_test_ds(
    n_dep = 6L, patient_days = rep(100L, 6L),
    entry_departments = 1:5, entry_days = c(2L, 3L, 4L, 5L, 6L),
    substance_code = "J01CR02")
  t <- get_antibiotic_utilization_table(ds, use_cache = FALSE,
    include_quartiles = FALSE)
  group <- t[t$row_type == "atc5", ]
  substance <- t[t$row_type == "substance", ]
  expect_equal(group$row_id, "J01CR")
  expect_equal(group$n, 20L)
  expect_equal(group$pooled, 20 / 600 * 1000)
  expect_equal(substance$pooled, 20 / 600 * 1000)
  days <- rep(100, 6)
  entered <- c(2, 3, 4, 5, 6, 0)
  poisson <- neoipcr:::.design_effect(entered, days, family = "poisson")
  binomial <- neoipcr:::.design_effect(entered, days, family = "binomial")
  expect_equal(poisson$status, "ok")
  expect_equal(binomial$status, "ok")
  expect_gt(poisson$effect, 1)
  expect_gt(binomial$effect, 1)
  gamma <- neoipcr:::.gamma_rate_ci(
    20 / poisson$effect, 600 / poisson$effect, multiplier = 1000)
  cp <- neoipcr:::.clopper_pearson_ci(
    20 / binomial$effect, 600 / binomial$effect, scale = 1000)
  exact <- neoipcr:::neoipc_poisson_ci(20, 600, multiplier = 1000)
  expect_equal(group$ci_lower, gamma$lower)
  expect_equal(group$ci_upper, gamma$upper)
  expect_equal(substance$ci_lower, cp$lower)
  expect_equal(substance$ci_upper, cp$upper)
  # The effective counts, not the raw ones: the exact Poisson of the raw 20
  # days stands narrower here, and it is what these two methods replace.
  expect_false(isTRUE(all.equal(group$ci_upper, exact$upper)))
  expect_false(isTRUE(all.equal(substance$ci_upper, exact$upper)))
  # The same days, two kinds: the group's ratio and the substance's share
  # fall on their own two intervals.
  expect_false(isTRUE(all.equal(group$ci_upper, substance$ci_upper)))
})

test_that("the utilization table's substance interval and group interval both fall back to Kish's effective number where the departments leave no design effect", {
  # One department of 100 patient-days and its one patient's entry of 3
  # days: a single department leaves no CR2 design effect to estimate from.
  # Both intervals then stand on Kish's effective number of the dataset's
  # patients, here 100^2 / 100^2 = 1, which counts the patient's days as
  # one cluster: the group's gamma interval on the days of therapy divided
  # by that number, over the one effective patient, the substance's
  # Clopper-Pearson interval on the same effective counts (API design
  # §13.1.4 item 4).
  ds <- make_risk_time_test_ds(
    n_dep = 1L, patient_days = 100L,
    entry_departments = 1L, entry_days = 3L)
  t <- get_antibiotic_utilization_table(ds, use_cache = FALSE,
    include_quartiles = FALSE)
  group <- t[t$row_type == "atc5", ]
  substance <- t[t$row_type == "substance", ]
  kish <- neoipcr:::.kish_effective_number(100)
  gamma <- neoipcr:::.gamma_rate_ci(3 * kish / 100, kish,
                                    multiplier = 1000)
  expect_equal(group$ci_lower, gamma$lower)
  expect_equal(group$ci_upper, gamma$upper)
  cp <- neoipcr:::.clopper_pearson_ci(3 * kish / 100, kish, scale = 1000)
  expect_equal(substance$ci_lower, cp$lower)
  expect_equal(substance$ci_upper, cp$upper)
  # The effective number of 1 leaves the group's gamma bounds standing
  # far wider than the exact Poisson of the raw 3 days over 100
  # patient-days, and the substance's Clopper-Pearson bounds differ from
  # that interval too: the Kish fallback replaces it with the intervals
  # on the effective counts (§13.1.4 item 4).
  exact <- neoipcr:::neoipc_poisson_ci(3, 100, multiplier = 1000)
  expect_false(isTRUE(all.equal(group$ci_upper, exact$upper)))
  expect_gt(group$ci_upper, exact$upper)
  expect_false(isTRUE(all.equal(substance$ci_upper, exact$upper)))
})

test_that("the department edition's group of substances takes the gamma interval on the Kish effective number those substances take", {
  # One department of six infants, every stay 40 patient-days: three
  # infants given 5 days of the Access substance J01CA04 and three given
  # 5 days of J01XA02, which the fixture's metadata gives no ATC5 code.
  # The group of no code sums both substances' days: 30 over the 240
  # patient-days, the rate of 125 per 1000 no longer counting every day
  # of therapy as its own independent event. Its interval stands on the
  # counts divided by Kish's effective number of the department's
  # patients, 240^2 / (6 * 40^2) = 6, the number its substances' shares
  # stand on (API design §13.1.4 item 4).
  ds <- make_patient_entry_test_ds(
    n_dep = 1L, patients_per_department = 6L, stay_days = 40L,
    entries = tibble::tibble(
      patient_key = 1:6,
      substance_code = c(rep("J01CA04", 3), rep("J01XA02", 3)),
      days = 5L))
  t <- get_antibiotic_utilization_table(ds, use_cache = FALSE,
    include_quartiles = FALSE)
  group <- t[t$row_type == "atc5", ]
  substance <- t[t$row_type == "substance" & t$row_id == "J01CA04", ]
  expect_equal(nrow(group), 1L)
  expect_equal(group$n, 30L)
  expect_equal(group$pooled, 125)
  kish <- 240^2 / (6 * 40^2)
  expect_equal(kish, 6)
  gamma <- neoipcr:::.gamma_rate_ci(30 * kish / 240, kish,
                                    multiplier = 1000)
  expect_equal(group$ci_lower, gamma$lower)
  expect_equal(group$ci_upper, gamma$upper)
  # The bounds on the effective denominator, against the exact Poisson of
  # the raw 30 days over 240 patient-days (84.3 to 178.4), which stood
  # here before: the effective denominator widens the group's bounds past
  # it on both sides.
  exact <- neoipcr:::neoipc_poisson_ci(30, 240, multiplier = 1000)
  expect_equal(exact$upper, 178.4, tolerance = 0.1)
  expect_lt(group$ci_lower, 2)
  expect_gt(group$ci_upper, 800)
  # The substances keep Clopper-Pearson on the same effective counts:
  # 62.5 per 1000 with 0.006 to 535.1.
  expect_equal(substance$pooled, 62.5)
  cp <- neoipcr:::.clopper_pearson_ci(15 * kish / 240, kish, scale = 1000)
  expect_equal(substance$ci_lower, cp$lower)
  expect_equal(substance$ci_upper, cp$upper)
  expect_equal(substance$ci_upper, 535.1, tolerance = 0.05)
})

test_that("surgery_rate_table counts match fixture", {
  result <- get_surgery_rate_table(calc_ds, use_cache = FALSE)
  # Nine rows: the overall row plus the eight groups, each standing even
  # where the fixture holds no procedure of it.
  expect_equal(nrow(result), 9L)
  overall <- result[result$pro_cat == "overall", ]
  expect_equal(overall$n_operations, 1L)
  expect_equal(overall$n_patients_operated, 1L)
  # 1 patient operated on among 3 patients of the risk population
  expect_equal(overall$n_patients, 3L)
  expect_equal(overall$pooled_share, 1 / 3 * 100)
  expect_equal(overall$pooled_operations, 1)
})

test_that("the surgery table holds no share where the dataset has no patients", {
  # The share counts patients operated on per patient of the risk
  # population; a dataset that holds no patient divides the count over
  # none of them. The counts stand as recorded, the interval of an
  # absent denominator is already empty, and the share stands empty too.
  # The operations per patient operated on stands: its own denominator
  # is the patients operated on, which the procedure's own record
  # supplies no matter whether the patient table holds them.
  ds <- make_calc_test_ds()
  ds$patients <- ds$patients[0L, ]
  result <- get_surgery_rate_table(ds, use_cache = FALSE)
  # Every row stands on the fixed vocabulary; the share is empty for all of
  # them, and only the overall and the hernia repair rows hold an operation.
  expect_equal(as.character(result$pro_cat),
               c("overall", as.character(neoipcr:::.procedure_group_levels)))
  operated <- result$n_operations > 0L
  expect_identical(as.character(result$pro_cat[operated]),
                   c("overall", "inguinal_umbilical_hernia_repair"))
  expect_identical(result$pooled_share, rep(NA_real_, nrow(result)))
  expect_equal(result$pooled_operations[operated], c(1, 1))
  expect_true(all(is.na(result$pooled_operations[!operated])))
})

test_that("a procedure held by a pending code stays out of the surgical counts", {
  # The classifier places a procedure holding a pending code that names no
  # operation nowhere, and the counts hold it out too: the table counts the
  # procedures the classifier places.
  held <- calc_ds
  held$surgeryData$side_procedure_code_1 <- "NMR.MK.AB"
  expect_equal(get_procedures(held, use_cache = FALSE)$n, 0L)
  expect_equal(get_surgery_counts(held, use_cache = FALSE)$n_operations, 0L)
  # With its codes alone the procedure counts, so it is the held code that
  # leaves it out.
  expect_equal(get_procedures(calc_ds, use_cache = FALSE)$n, 1L)
  expect_equal(get_surgery_counts(calc_ds, use_cache = FALSE)$n_operations, 1L)
})

test_that("a procedure no group places stays out of the surgical counts", {
  # A procedure only of codes no group takes asks what was done (rule 68);
  # until its codes are placed, neither counting path counts it as a
  # surgical procedure.
  ungrouped <- calc_ds
  ungrouped$surgeryData$main_procedure_code <- "PZX.AA.JA"
  expect_equal(get_procedures(ungrouped, use_cache = FALSE)$n, 0L)
  expect_equal(
    get_surgery_counts(ungrouped, use_cache = FALSE)$n_operations, 0L)
  # The fixture's own code places, so it is the ungrouped code that leaves
  # the procedure out.
  expect_equal(get_procedures(calc_ds, use_cache = FALSE)$n, 1L)
  expect_equal(get_surgery_counts(calc_ds, use_cache = FALSE)$n_operations, 1L)
})

test_that("a procedure its side code places counts in both paths", {
  # Both counts judge the procedure over all three of its codes, as the
  # classifier does: a main code no group takes beside a placing side
  # code is a placed procedure and counts in each path alike.
  sided <- calc_ds
  sided$surgeryData$main_procedure_code <- "ZZZ.ZZ.ZZ"
  sided$surgeryData$side_procedure_code_1 <- "PAM.MK.AA"
  expect_equal(get_procedures(sided, use_cache = FALSE)$n, 1L)
  expect_equal(get_surgery_counts(sided, use_cache = FALSE)$n_operations, 1L)
  # And the group it counts in is the classifier's over all its codes, not
  # the main code's own: the procedure joins the hernia repair's row.
  by_cat <- get_procedures(sided, group_cols = "pro_cat", use_cache = FALSE)
  expect_identical(as.character(by_cat$pro_cat),
                   "inguinal_umbilical_hernia_repair")
  table <- get_surgery_rate_table(sided, use_cache = FALSE)
  expect_true("inguinal_umbilical_hernia_repair" %in%
                as.character(table$pro_cat))
  expect_false("no_group" %in% as.character(table$pro_cat))
})

test_that("procedures count for the stay's department, not the recording desk's", {
  # The split fixture: the patient record stands in department 1, the stay
  # in department 2, and its procedure is recorded at department 3's desk.
  # The surgical figures follow the stay's side through the pipeline, as
  # the sepsis and the patient-days do in the split-stay test of
  # calculate_department_data() in test-calc-api.R; a grouping by the
  # event's side would attribute the procedure to the desk's department,
  # which holds no stay.
  ds <- make_split_department_calc_ds()
  dept_table <- get_surgery_rate_table(ds, use_cache = FALSE)
  expect_equal(
    dept_table$n_operations[dept_table$pro_cat == "overall"], 1L)
  ref_table <- get_ref_surgery_rate_table(ds, use_cache = FALSE)
  expect_equal(
    ref_table$n_operations[ref_table$pro_cat == "overall"], 1L)
  ref <- calculate_reference_data(ds, use_cache = FALSE)
  expect_equal(as.integer(ref$n_surgical_departments), 1L)
  expect_equal(ref$n_surgical_procedures$total, 1L)
  # The one stay's department is the single unit the quartiles stand over.
  expect_equal(ref$n_surgical_procedures$q1, 1L)
  expect_equal(ref$n_surgical_procedures$q3, 1L)
  counts <- get_surgery_counts(
    ds, group_cols = "enrollment_department_key", use_cache = FALSE)
  expect_equal(as.integer(counts$enrollment_department_key), 2L)
  expect_equal(counts$n_operations, 1L)
})

test_that("surgical cache entries carry the definitions version", {
  ds <- make_calc_test_ds()
  invisible(get_procedures(ds, use_cache = TRUE))
  invisible(get_surgery_counts(ds, use_cache = TRUE))
  invisible(get_surgery_rate_table(ds, use_cache = TRUE))
  v <- paste0("[.]v",
              as.character(neoipcr:::.surgical_definitions_version()), "$")
  # The tag carries each of the four surgical definitions, so one of them
  # rising alone retires the entries too.
  expect_equal(
    length(strsplit(as.character(
      neoipcr:::.surgical_definitions_version()), ".", fixed = TRUE)[[1]]),
    4L)
  keys <- ls(ds$.cache)
  surgical <- keys[grepl(
    "^(procedures|surgery_counts|surgery_rate_table)", keys)]
  expect_true(length(surgical) >= 3L)
  expect_true(all(grepl(v, surgical)))
  # An entry restored with its dataset under the old untagged key answers
  # nothing after the bump: the counts are recomputed, not mislabelled.
  stale <- tibble::tibble(n = 999L)
  ds$.cache$procedures <- stale
  expect_false(identical(get_procedures(ds, use_cache = TRUE), stale))
})

test_that("the surgical counts take a surgery form without the side codes", {
  # A dataset taken from a form version that carries no side codes counts
  # by the codes it does carry, standing in missing values row by row.
  ds <- calc_ds
  ds$surgeryData$side_procedure_code_1 <- NULL
  ds$surgeryData$side_procedure_code_2 <- NULL
  expect_equal(get_procedures(ds, use_cache = FALSE)$n, 1L)
  expect_equal(get_surgery_counts(ds, use_cache = FALSE)$n_operations, 1L)
})

test_that("incidence_density_rate_table BSI count matches fixture", {
  result <- get_incidence_density_rate_table(calc_ds, use_cache = FALSE,
    include_quartiles = FALSE)
  # 9 rows: si, bsi and its kinds, hap, nec and its kinds
  expect_equal(nrow(result), 9L)
  bsi_row <- result[result$inf == "bsi", ]
  expect_equal(bsi_row$n, 2L)
  # rate = 2 / 47 * 1000
  expect_equal(bsi_row$pooled, 2 / 47 * 1000, tolerance = 0.01)
  # si = bsi + hap = 2 + 0 = 2
  si_row <- result[result$inf == "si", ]
  expect_equal(si_row$n, 2L)
})

test_that("the incidence-density table carries the sepsis and NEC kinds and the unclassified on the bsi row", {
  result <- get_incidence_density_rate_table(make_infection_kinds_test_ds(),
    include_quartiles = FALSE, use_cache = FALSE)
  # The kinds ride beneath their parents in the table's own row order.
  expect_equal(as.character(result$inf),
               c("si", "bsi", "bsi_recognized", "bsi_commensal",
                 "bsi_clinical", "hap", "nec", "nec_surgical",
                 "nec_medical"))
  n_of <- function(inf) result$n[result$inf == inf]
  expect_equal(n_of("bsi"), 9L)
  expect_equal(n_of("bsi_recognized"), 7L)
  expect_equal(n_of("bsi_commensal"), 1L)
  expect_equal(n_of("bsi_clinical"), 1L)
  expect_equal(n_of("nec"), 5L)
  expect_equal(n_of("nec_surgical"), 3L)
  expect_equal(n_of("nec_medical"), 2L)
  # The kinds divide their parents over the same pooled denominator: the
  # commensal's one infection over the fixture's 400 patient-days.
  expect_equal(result$pooled[result$inf == "bsi_commensal"],
               1 / 400 * 1000, tolerance = 0.01)
  # The unclassified count rides only on the bsi row: one row of the nine
  # carries it, the other eight hold NA.
  expect_equal(result$n_agent_unclassified[result$inf == "bsi"], 4L)
  expect_equal(sum(is.na(result$n_agent_unclassified)), 8L)
  # The kinds enter the quartiles on the same footing as their parents: the
  # table counts each row's quartiles over the departments holding enough
  # patient-days, and every row — the kinds among them — holds the fixture's
  # four.
  q <- get_incidence_density_rate_table(make_infection_kinds_test_ds(),
    include_quartiles = TRUE, use_cache = FALSE)
  expect_equal(q$quartile_departments, rep(4L, 9L))
})

test_that("the kinds' quartiles show where their counts carry them past the gate", {
  # Five departments of 100 patient-days each, eight sepsis among them and a
  # pneumonia in the first: every department enters every row's quartiles.
  q <- get_incidence_density_rate_table(
    make_infection_kinds_quartiles_test_ds(), use_cache = FALSE)
  row <- function(inf) q[q$inf == inf, ]
  expect_equal(q$quartile_departments, rep(5L, 9L))
  # The sepsis (three, two, one, one, one infections per department), the
  # recognized-pathogen sepses (two, two, none, one, one), and the composite
  # (four, two, one, one, one) pass the gate; over 100 patient-days each,
  # their rates per 1000 patient-days quartile at 10, 10, 20.
  interval_cols <- c("q1_ci_lower", "q1_ci_upper", "q2_ci_lower",
                    "q2_ci_upper", "q3_ci_lower", "q3_ci_upper")
  for (inf in c("bsi", "bsi_recognized", "si")) {
    expect_equal(row(inf)$q1, 10, tolerance = 1e-8)
    expect_equal(row(inf)$q2, 10, tolerance = 1e-8)
    expect_equal(row(inf)$q3, 20, tolerance = 1e-8)
    for (col in interval_cols)
      expect_false(is.na(row(inf)[[col]]), info = paste(inf, col))
  }
  # The lone commensal, the lone recorded culture-negative, the pneumonia,
  # and the NEC rows without infections fall below the gate, quartiles and
  # intervals `NA` though their departments enter.
  for (inf in c("bsi_commensal", "bsi_clinical", "hap", "nec",
                "nec_surgical", "nec_medical")) {
    expect_true(is.na(row(inf)$q1))
    expect_true(is.na(row(inf)$q2))
    expect_true(is.na(row(inf)$q3))
    for (col in interval_cols)
      expect_true(is.na(row(inf)[[col]]), info = paste(inf, col))
  }
})

# --- Patients exposed and their days of exposure ---
#
# `make_exposure_patients_test_ds()`: 16 patients in three departments of 6,
# 6 and 4. Exposed patients over days: CVC 7 over 31, PVC 2 over 5, INV 1
# over 4, NIV 2 over 7, any antibiotic 3 over 12, human milk 8 over 55,
# probiotics none, kangaroo care 2 over 17.

exposure_ds <- make_exposure_patients_test_ds()

test_that("patients_exposed_table gives the exposed patients and their mean days", {
  result <- get_patients_exposed_table(exposure_ds, use_cache = FALSE)
  expect_equal(
    levels(result$factor),
    c("cvc", "pvc", "inv", "niv", "ab", "human_milk", "probiotic",
      "kangaroo_care"))
  expect_equal(levels(result$measure), c("patients_exposed", "mean_days"))
  # One row per factor and measure.
  expect_equal(nrow(result), 16L)

  cvc <- result[result$factor == "cvc" & result$measure == "patients_exposed", ]
  # Patient 1's two stays count it once among the seven exposed to a CVC;
  # were they counted apart, the row would hold eight.
  expect_equal(cvc$n, 7L)
  expect_equal(cvc$pooled, 7 / 16 * 100, tolerance = 0.01)
  # The share's interval is Clopper-Pearson's, as the API design's table for
  # this reference (§13.6.2) gives it: the exact beta quantiles on 7 of 16,
  # qbeta(0.025, 7, 10) and qbeta(0.975, 8, 9), in percent.
  expect_equal(cvc$ci_lower, 19.75341, tolerance = 1e-6)
  expect_equal(cvc$ci_upper, 70.12231, tolerance = 1e-6)

  cvc_days <- result[result$factor == "cvc" & result$measure == "mean_days", ]
  expect_equal(cvc_days$n, 31L)
  expect_equal(cvc_days$pooled, 31 / 7, tolerance = 0.01)
  # This table gives the mean days no interval: a Poisson interval on the
  # exposed patients as exposures treats every day of one stay as an
  # independent event.
  expect_true(is.na(cvc_days$ci_lower))
  expect_true(is.na(cvc_days$ci_upper))

  hm <- result[result$factor == "human_milk" & result$measure == "patients_exposed", ]
  hm_days <- result[result$factor == "human_milk" & result$measure == "mean_days", ]
  expect_equal(hm$n, 8L)
  expect_equal(hm$ci_lower, 24.65101, tolerance = 1e-6)
  expect_equal(hm$ci_upper, 75.34899, tolerance = 1e-6)
  expect_equal(hm_days$n, 55L)
  expect_equal(hm_days$pooled, 55 / 8, tolerance = 0.01)
})

test_that("patients_exposed_table keeps a factor without exposed patients, at zero and without a mean", {
  result <- get_patients_exposed_table(exposure_ds, use_cache = FALSE)
  share <- result[result$factor == "probiotic" &
                    result$measure == "patients_exposed", ]
  expect_equal(share$n, 0L)
  expect_equal(share$pooled, 0)
  # A share of none stands at its lower bound of zero, with the exact upper
  # on 0 of 16: qbeta(0.975, 1, 16), in percent.
  expect_equal(share$ci_lower, 0)
  expect_equal(share$ci_upper, 20.590721, tolerance = 1e-6)
  mean_days <- result[result$factor == "probiotic" &
                        result$measure == "mean_days", ]
  expect_equal(mean_days$n, 0L)
  # Days over no exposed patient give no mean, and no interval.
  expect_true(is.na(mean_days$pooled))
  expect_true(is.na(mean_days$ci_lower))
  expect_true(is.na(mean_days$ci_upper))
})

test_that("patients_exposed_table counts the departments that enter each row's quartiles", {
  result <- get_patients_exposed_table(exposure_ds, use_cache = FALSE)
  # A share's row takes the departments of at least 5 patients: the two of
  # 6 enter for every factor, the one of 4 does not, at a rate of 0 included.
  shares <- result[result$measure == "patients_exposed", ]
  expect_equal(unique(shares$quartile_departments), 2L)
  # The mean days' row takes the departments of at least 5 exposed patients:
  # only department 1, with 5 exposed to human milk, enters.
  hm_mean <- result[result$factor == "human_milk" &
                      result$measure == "mean_days", ]
  expect_equal(hm_mean$quartile_departments, 1L)
  other_means <- result[result$measure == "mean_days" &
                          result$factor != "human_milk", ]
  expect_equal(unique(other_means$quartile_departments), 0L)
  # Too few departments enter to show a row's quartiles.
  expect_true(all(is.na(result$q1)))
  expect_true(all(is.na(result$q1_ci_lower)))
})

test_that("patients_exposed_table without quartiles drops their columns", {
  result <- get_patients_exposed_table(
    exposure_ds, use_cache = FALSE, include_quartiles = FALSE)
  expect_false("q1" %in% names(result))
  expect_false("quartile_departments" %in% names(result))
})

test_that("patients_exposed_table of an empty dataset holds every factor at no exposed patient", {
  result <- get_patients_exposed_table(
    make_empty_calc_test_ds(), use_cache = FALSE)
  expect_equal(nrow(result), 16L)
  expect_equal(
    result$n[result$measure == "patients_exposed"],
    rep(0L, 8L))
  # No patient gives no share: the percent is `NA`, not the `NaN` of a
  # zero divided by zero, and its interval bounds stay empty with it.
  expect_false(any(is.nan(result$pooled)))
  expect_true(all(is.na(result$pooled)))
  expect_true(all(is.na(result$ci_lower)))
  expect_true(all(is.na(result$ci_upper)))
})

test_that("patients_exposed_table gives the departments' quartiles where five enter", {
  quart_ds <- make_exposure_quartiles_test_ds()
  result <- get_patients_exposed_table(quart_ds, use_cache = FALSE)
  # The CVC share: departments of six patients exposing one, two, three,
  # four and five of them enter, and their shares, a third, a half and
  # two thirds of a hundred percent, are the quartiles.
  cvc_share <- result[result$factor == "cvc" &
                        result$measure == "patients_exposed", ]
  expect_equal(cvc_share$quartile_departments, 5L)
  expect_equal(c(cvc_share$q1, cvc_share$q2, cvc_share$q3),
               100 * c(2, 3, 4) / 6, tolerance = 0.01)
  expect_lt(cvc_share$q1_ci_lower, cvc_share$q1)
  expect_gt(cvc_share$q1_ci_upper, cvc_share$q1)
  # The CVC mean days enter only in the one department of five exposed
  # patients, so too few departments show it.
  cvc_mean <- result[result$factor == "cvc" &
                      result$measure == "mean_days", ]
  expect_equal(cvc_mean$quartile_departments, 1L)
  expect_true(all(is.na(cvc_mean[c("q1", "q2", "q3")])))
  # Human milk: the mean days one to five by department, over five exposed
  # patients or more in every department, give the quartiles 2, 3 and 4;
  # its shares, 83 1/3, 83 1/3 and 100 percent.
  hm_share <- result[result$factor == "human_milk" &
                       result$measure == "patients_exposed", ]
  expect_equal(hm_share$quartile_departments, 5L)
  expect_equal(c(hm_share$q1, hm_share$q2, hm_share$q3),
               c(100 * 5 / 6, 100 * 5 / 6, 100), tolerance = 0.01)
  hm_mean <- result[result$factor == "human_milk" &
                      result$measure == "mean_days", ]
  expect_equal(hm_mean$quartile_departments, 5L)
  expect_equal(c(hm_mean$q1, hm_mean$q2, hm_mean$q3), c(2, 3, 4))
  # A shown quartile of the mean days still carries no interval: the
  # bootstrap would treat the departments' exposed patients as independent.
  expect_true(is.na(hm_mean$ci_lower))
  expect_true(all(is.na(hm_mean[c("q1_ci_lower", "q1_ci_upper",
                                  "q2_ci_lower", "q2_ci_upper",
                                  "q3_ci_lower", "q3_ci_upper")])))
  # A share's quartiles keep their intervals.
  expect_lt(hm_share$q1_ci_lower, hm_share$q1)
  # The pooled figures the quartiles sit beside.
  expect_equal(cvc_share$pooled, 15 / 30 * 100)
  expect_equal(cvc_mean$pooled, 56 / 15, tolerance = 0.01)
  expect_equal(hm_share$pooled, 27 / 30 * 100)
  expect_equal(hm_mean$pooled, 3)
})

test_that("patients_exposed_table counts a patient of the pseudo tier once in the pooled figures", {
  result <- get_patients_exposed_table(
    make_exposure_pseudo_patient_test_ds(), use_cache = FALSE)
  # Patient 1 has a stay in each of the two departments and stands in two
  # rows of the per-department figures; the pooled figures count it once:
  # two of two patients exposed, which counting its rows apart would give
  # as three, and days nine over those two patients, which it would give
  # as a mean over three.
  share <- result[result$factor == "cvc" &
                    result$measure == "patients_exposed", ]
  expect_equal(share$n, 2L)
  expect_equal(share$pooled, 100)
  mean_days <- result[result$factor == "cvc" &
                        result$measure == "mean_days", ]
  expect_equal(mean_days$n, 9L)
  expect_equal(mean_days$pooled, 9 / 2)
  # Two departments enter nothing.
  expect_equal(unique(result$quartile_departments), 0L)
})

test_that("the departments' quartiles follow the stays when patient records stand in other departments", {
  # Department 1's patient records moved to department 2's unit while every
  # stay stands unchanged: a figure that grouped by the record's own key
  # would empty department 1 and show four entering departments of six
  # patients instead of five, with the CVC share's quartiles gone NA.
  moved_ds <- make_exposure_quartiles_test_ds()
  moved_ds$patients$department_key[
    moved_ds$patients$department_key == 1L] <- 2L
  result <- get_patients_exposed_table(moved_ds, use_cache = FALSE)
  cvc_share <- result[result$factor == "cvc" &
                        result$measure == "patients_exposed", ]
  expect_equal(cvc_share$quartile_departments, 5L)
  expect_equal(c(cvc_share$q1, cvc_share$q2, cvc_share$q3),
               100 * c(2, 3, 4) / 6, tolerance = 0.01)
})

test_that("dev_ass_incidence_density_rate_table CVC event matches fixture", {
  result <- get_dev_ass_incidence_density_rate_table(calc_ds,
    use_cache = FALSE, include_quartiles = FALSE)
  # 5 devices: cvc, pvc, vs, inv, niv
  expect_equal(nrow(result), 5L)
  cvc_row <- result[result$dev == "cvc", ]
  # 1 CVC-associated BSI (dev_ass = "1" on event 3)
  expect_equal(cvc_row$n, 1L)
  # rate = 1 / 9 cvc_days * 1000
  expect_equal(cvc_row$pooled, 1 / 9 * 1000, tolerance = 0.01)
})

test_that("infectious_agent_detection_per_inf_type all BSI have pathogens", {
  result <- get_infectious_agent_detection_rate_per_inf_type_table(
    calc_ds, use_cache = FALSE, include_quartiles = FALSE)
  # 3 rows: bsi, hap, ssi; none for all types together.
  expect_equal(as.character(result$inf), c("bsi", "hap", "ssi"))
  # Both episodes name an infectious agent, over every episode.
  bsi_row <- result[result$inf == "bsi", ]
  expect_equal(bsi_row$n, 2L)
  expect_equal(bsi_row$tested, 2L)
  expect_equal(bsi_row$pooled, 100)
})

test_that("infectious_agent_detection_per_agent has Total row", {
  result <- get_infectious_agent_detection_rate_per_agent_table(
    calc_ds, use_cache = FALSE, include_quartiles = FALSE)
  expect_equal(result$group[1], "Total")
  expect_equal(result$n[1], 2L)
  expect_equal(result$total[1], 2L)
  expect_equal(result$pooled[1], 100)
})

# calc_ds's two sepsis name Azorhizobium caulinodans (1), a Gram-negative
# aerobic non-fermenting bacillus to which the list applies no resistance
# category, and the genus Enterococcus (503), Gram-positive and
# facultatively anaerobic, to which it applies vancomycin resistance alone;
# each slot records every category as not resistant. A value recorded for a
# category that cannot apply still opens the rows above its infectious agent
# that lie on the paths of those the list applies the category to.

# The rows of each category's block over the reporting groups, by its Total.
calc_ds_block_rows <- tibble::tribble(
  ~abr,   ~group,                                         ~level,
  "3gcr", "Total",                                            0L,
  "3gcr", "Gram-negative",                                    1L,
  "3gcr", "Aerobic",                                          1L,
  "3gcr", "Facultatively anaerobic",                          1L,
  "3gcr", "Bacteria",                                         1L,
  "3gcr", "Gram-negative bacilli, not Enterobacterales",      2L,
  "3gcr", "Non-fermenting Gram-negative bacilli",             3L,
  "car",  "Total",                                            0L,
  "car",  "Gram-positive",                                    1L,
  "car",  "Gram-negative",                                    1L,
  "car",  "Aerobic",                                          1L,
  "car",  "Facultatively anaerobic",                          1L,
  "car",  "Bacteria",                                         1L,
  "car",  "Gram-negative bacilli, not Enterobacterales",      2L,
  "car",  "Non-fermenting Gram-negative bacilli",             3L,
  "cor",  "Total",                                            0L,
  "cor",  "Gram-negative",                                    1L,
  "cor",  "Aerobic",                                          1L,
  "cor",  "Facultatively anaerobic",                          1L,
  "cor",  "Bacteria",                                         1L,
  "cor",  "Gram-negative bacilli, not Enterobacterales",      2L,
  "cor",  "Non-fermenting Gram-negative bacilli",             3L,
  "mrsa", "Total",                                            0L,
  "mrsa", "Gram-positive",                                    1L,
  "mrsa", "Facultatively anaerobic",                          1L,
  "mrsa", "Bacteria",                                         1L,
  "mrsa", "Gram-positive cocci",                              2L,
  "vre",  "Total",                                            0L,
  "vre",  "Gram-positive",                                    1L,
  "vre",  "Facultatively anaerobic",                          1L,
  "vre",  "Bacteria",                                         1L,
  "vre",  "Gram-positive cocci",                              2L)

test_that("abr_infection_rate_table has a Total per category, and rows only on the paths of the infectious agents it applies to, all zero", {
  result <- get_abr_infection_rate_table(calc_ds, use_cache = FALSE,
    include_quartiles = FALSE)
  # The genus Enterococcus gives the carbapenem block its Gram-positive row,
  # since the list applies carbapenem resistance to some Gram-positive
  # bacteria, but no row of the Gram-positive cocci, to none of which it
  # applies it.
  expect_equal(paste(result$abr, result$group),
               paste(calc_ds_block_rows$abr, calc_ds_block_rows$group))
  expect_equal(result$level, calc_ds_block_rows$level)
  expect_true(all(result$n == 0L))
  # Over all 47 patient-days.
  expect_true(all(result$total == 47L))
  expect_true(all(result$pooled == 0))

  result <- get_abr_infection_rate_table(calc_ds, use_cache = FALSE,
    include_quartiles = FALSE, rows = "ontology")
  # The genus Enterococcus, which no other infectious agent of the dataset
  # lies beneath, has a residual row in the block of vancomycin-resistant
  # Enterococcus (VRE).
  expect_equal(
    paste(result$abr, result$group),
    c("3gcr Total", "3gcr Bacteria", "3gcr Pseudomonadati",
      "3gcr Pseudomonadota",
      "car Total", "car Bacteria", "car Bacillati", "car Bacillota",
      "car Pseudomonadati", "car Pseudomonadota",
      "cor Total", "cor Bacteria", "cor Pseudomonadati", "cor Pseudomonadota",
      "mrsa Total", "mrsa Bacteria", "mrsa Bacillati", "mrsa Bacillota",
      "mrsa Bacilli",
      "vre Total", "vre Bacteria", "vre Bacillati", "vre Bacillota",
      "vre Bacilli", "vre Lactobacillales", "vre Enterococcaceae",
      "vre Enterococcus", "vre Enterococcus n.o.s."))
  expect_true(all(result$n == 0L))
})

test_that("the resistance rates per infectious agent have rows only on the paths of the infectious agents a category applies to, all zero", {
  result <- get_infectious_agent_resistance_rate_table(calc_ds,
    use_cache = FALSE, include_quartiles = FALSE)
  expect_s3_class(result, "neoipcr_tbl_iarr")
  rows <- calc_ds_block_rows[calc_ds_block_rows$group != "Total", ]
  expect_equal(paste(result$abr, result$group), paste(rows$abr, rows$group))
  expect_true(all(result$n == 0L))
  # The Bacteria rows count both infections' results, recorded for a
  # category the list does not apply to their infectious agent but for
  # vancomycin resistance and the genus Enterococcus, while the Tested share
  # takes the infectious agents the category applies to alone.
  expect_equal(result$total, ifelse(rows$group == "Bacteria", 2L, 1L))
  expect_true(all(result$pooled == 0))
  vre <- rows$abr == "vre"
  expect_equal(result$tested_n, ifelse(vre, 1L, 0L))
  expect_equal(result$tested_total, ifelse(vre, 1L, 0L))
  expect_equal(result$tested_pooled, ifelse(vre, 100, NA_real_))
})

test_that("resistance_test_rate_table has 7 rows, each over the detections the list applies its category to", {
  result <- get_resistance_test_rate_table(calc_ds, use_cache = FALSE,
    include_quartiles = FALSE)
  expect_equal(
    names(result),
    c("abr", "cond", "n", "total", "pooled", "ci_lower", "ci_upper"))
  expect_equal(
    paste(result$abr, result$cond),
    c("3gcr routine", "car routine", "car if_3gcr", "cor routine",
      "cor if_3gcr&car", "mrsa routine", "vre routine"))
  # Only vancomycin resistance applies, to the genus Enterococcus, whose
  # result is recorded; the values recorded for Azorhizobium count nowhere.
  expect_equal(result$n, c(0L, 0L, 0L, 0L, 0L, 0L, 1L))
  expect_equal(result$total, c(0L, 0L, 0L, 0L, 0L, 0L, 1L))
  expect_equal(result$pooled, c(NA, NA, NA, NA, NA, NA, 100))
})

test_that("secondary_bsi_rate_table has 3 types, all zero", {
  result <- get_secondary_bsi_rate_table(calc_ds, use_cache = FALSE,
    include_quartiles = FALSE)
  # nec, hap, ssi — no secondary BSI data in fixture
  expect_equal(nrow(result), 3L)
  expect_true(all(result$n == 0L))
  expect_identical(result$pooled, rep(NA_real_, 3L))
})

# --- Reference surgery rate table ---

test_that("get_ref_surgery_rate_table returns tibble with quartile columns", {
  result <- get_ref_surgery_rate_table(calc_ds, use_cache = FALSE)
  expect_s3_class(result, "tbl_df")
  expect_true(all(c("pro_cat", "n_patients", "n_patients_operated",
    "n_operations", "pooled_share", "pooled_operations",
    "q1_share", "q2_share", "q3_share",
    "q1_operations", "q2_operations", "q3_operations") %in%
    names(result)))
  # Same base data as surgery_rate_table: the nine standing rows.
  expect_equal(nrow(result), 9L)
  overall <- result[result$pro_cat == "overall", ]
  expect_equal(overall$n_operations, 1L)
  # No department reaches the five-patient entry → both quartile families
  # stand dropped
  expect_true(is.na(overall$q1_share))
  expect_true(is.na(overall$q3_share))
  expect_true(is.na(overall$q1_operations))
})

# --- Figure data numerical checks ---

test_that("get_birthweight_figure_data location parameters match fixture", {
  result <- neoipcr:::get_birthweight_figure_data(calc_ds)
  # Patients: birth_weight = c(800, 1200, 2500)
  lp <- result$location_parameters
  expect_equal(lp$mean, as.integer(mean(c(800L, 1200L, 2500L))))
  q <- quantile(c(800L, 1200L, 2500L), names = FALSE)
  expect_equal(lp$q1, as.integer(q[2]))
  expect_equal(lp$q2, as.integer(q[3]))
  expect_equal(lp$q3, as.integer(q[4]))
})

test_that("get_gestational_age_figure_data location parameters match fixture", {
  result <- neoipcr:::get_gestational_age_figure_data(calc_ds)
  # Patients: total_gestation_days = c(175, 210, 252)
  lp <- result$location_parameters
  expect_equal(lp$mean, as.integer(mean(c(175L, 210L, 252L))))
  q <- quantile(c(175L, 210L, 252L), names = FALSE)
  expect_equal(lp$q1, as.integer(q[2]))
  expect_equal(lp$q2, as.integer(q[3]))
  expect_equal(lp$q3, as.integer(q[4]))
})

test_that("figure builders drop NA optional attributes", {
  # birth_weight and gestational age are optional TEAs (mandatory = false);
  # a patient can be missing either one. The distribution figures cover only
  # recorded values, so an NA must be excluded, not crash the quantile.
  ds <- make_calc_test_ds()
  ds$patients$birth_weight[1]         <- NA_integer_
  ds$patients$total_gestation_days[2] <- NA_integer_
  # The figure reads the gestational age from the text when the stored total is
  # missing (as the filter does), so the text goes too — this record now has no
  # gestational age at all, which is what the test's name and its assertions say.
  ds$patients$gest_age[2]             <- NA_character_

  present_bw <- ds$patients$birth_weight[!is.na(ds$patients$birth_weight)]
  bw <- neoipcr:::get_birthweight_figure_data(ds)$location_parameters
  expect_equal(bw$mean, as.integer(mean(present_bw)))
  expect_equal(bw$q2, as.integer(quantile(present_bw, names = FALSE)[3]))

  present_ga <- ds$patients$total_gestation_days[
    !is.na(ds$patients$total_gestation_days)]
  ga <- neoipcr:::get_gestational_age_figure_data(ds)$location_parameters
  expect_equal(ga$mean, as.integer(mean(present_ga)))
  expect_equal(ga$q2, as.integer(quantile(present_ga, names = FALSE)[3]))
})

# --- Empty-data resilience ---

empty_ds <- make_empty_calc_test_ds()

# Without quartiles

for (entry in table_fns) {
  local({
    nm <- entry$name
    fn <- entry$fn
    hq <- entry$has_q

    test_that(paste0(nm, " survives empty data (no quartiles)"), {
      if (hq)
        result <- fn(empty_ds, use_cache = FALSE, include_quartiles = FALSE)
      else
        result <- fn(empty_ds, use_cache = FALSE)
      expect_s3_class(result, "tbl_df")
      expect_true("ci_lower" %in% names(result))
      expect_true("ci_upper" %in% names(result))
    })
  })
}

# With quartiles

for (entry in table_fns) {
  local({
    nm <- entry$name
    fn <- entry$fn
    hq <- entry$has_q

    if (!hq) return()

    test_that(paste0(nm, " survives empty data (with quartiles)"), {
      result <- fn(empty_ds, use_cache = FALSE, include_quartiles = TRUE)
      expect_s3_class(result, "tbl_df")
      expect_true("q1" %in% names(result))
    })
  })
}

# Ref surgery (always with quartiles)

test_that("get_ref_surgery_rate_table survives empty data", {
  result <- get_ref_surgery_rate_table(empty_ds, use_cache = FALSE)
  expect_s3_class(result, "tbl_df")
  expect_true("q1_share" %in% names(result))
})

# Figure data

test_that("get_birthweight_figure_data survives empty data", {
  result <- neoipcr:::get_birthweight_figure_data(empty_ds)
  expect_type(result, "list")
  expect_named(result, c("density", "frequency", "location_parameters", "scale"))
})

test_that("get_gestational_age_figure_data survives empty data", {
  result <- neoipcr:::get_gestational_age_figure_data(empty_ds)
  expect_type(result, "list")
  expect_named(result, c("density", "frequency", "location_parameters", "scale"))
})

test_that("an empty reference figure stores its scale as one row of NA", {
  # With no records a reference stores no curve; its scale keeps a one-row NA scale
  # rather than the 0×0 a NULL min/max would give, so it serialises to nulls in the
  # JSON rather than an empty list.
  bw <- neoipcr:::get_birthweight_figure_data(empty_ds, reference = TRUE)
  ga <- neoipcr:::get_gestational_age_figure_data(empty_ds, reference = TRUE)
  expect_named(bw, c("density", "location_parameters", "scale"))
  expect_named(ga, c("density", "location_parameters", "scale"))
  expect_identical(bw$scale, tibble::tibble(min = NA_real_, max = NA_real_))
  expect_identical(ga$scale, tibble::tibble(min = NA_real_, max = NA_real_))
})

# Orchestrators

test_that("calculate_department_data survives empty data", {
  result <- calculate_department_data(empty_ds, use_cache = FALSE)
  expect_s3_class(result, "neoipcr_rep_ds")
})

test_that("calculate_reference_data survives empty data", {
  result <- calculate_reference_data(empty_ds, use_cache = FALSE)
  expect_s3_class(result, "neoipcr_ref_ds")
})

test_that("a table builder refuses a calculated dataset that lacks its table", {
  # NEOIPC-PERMANENT(dataset-format): see check_ds_and_try_get_table(). A
  # calculated dataset written before a table existed has no slot for it, and
  # a calculated dataset holds nothing the table could be computed from.
  ds <- make_calc_test_ds()
  calculated <- calculate_department_data(ds, use_cache = FALSE)
  calculated$infectious_agent_detection_rate_per_agent_ontology_table <- NULL
  cnd <- expect_error(
    get_infectious_agent_detection_rate_per_agent_table(
      calculated, include_quartiles = FALSE, rows = "ontology"),
    class = "neoipcr_table_not_in_dataset")
  expect_match(conditionMessage(cnd),
               "infectious_agent_detection_rate_per_agent_ontology_table",
               fixed = TRUE)

  reference <- calculate_reference_data(ds, use_cache = FALSE)
  reference$abr_infection_rate_ontology_table <- NULL
  for (include_quartiles in c(TRUE, FALSE))
    expect_error(
      get_abr_infection_rate_table(
        reference, include_quartiles = include_quartiles, rows = "ontology"),
      class = "neoipcr_table_not_in_dataset")
})

# --- get_cumulative_incidence_table ---
#
# calc_ds: department 1 admits patients 1 (2024-01-01, BSI on 2024-01-08) and
# 2 (2024-01-05, no infection); department 2 admits patient 3 (2024-01-10,
# BSI on 2024-01-18).

january_window <- function(department_key)
  tibble::tibble(
    department_key = department_key,
    window = "jan",
    start  = as.Date("2024-01-01"),
    end    = as.Date("2024-01-31"))

test_that("get_cumulative_incidence_table counts admissions and infections inside each window", {
  result <- get_cumulative_incidence_table(calc_ds, january_window(c(1L, 2L)))

  expect_s3_class(result, "neoipcr_tbl_cuminc")
  expect_named(result, c(
    "department_key", "window", "start", "end",
    "n_patients", "n_enrollments", "n_infected_patients", "n_infected_enrollments",
    "n", "n_infected", "proportion", "ci_lower", "ci_upper"))

  d1 <- result[result$department_key == 1L, ]
  expect_equal(d1$n_patients, 2L)
  expect_equal(d1$n_enrollments, 2L)
  expect_equal(d1$n_infected_patients, 1L)
  expect_equal(d1$n, 2L)
  expect_equal(d1$n_infected, 1L)
  expect_equal(d1$proportion, 50)
  ci <- neoipc_wilson_ci(1, 2)
  expect_equal(d1$ci_lower, ci$lower * 100)
  expect_equal(d1$ci_upper, ci$upper * 100)

  d2 <- result[result$department_key == 2L, ]
  expect_equal(d2$n, 1L)
  expect_equal(d2$n_infected, 1L)
  expect_equal(d2$proportion, 100)
})

test_that("get_cumulative_incidence_table refuses a dataset stored before the hierarchy pair", {
  # This entry checks the options itself rather than through the shared
  # raw-dataset branch, so it needs the pair precondition in its own
  # assertion list.
  cnd <- expect_error(
    get_cumulative_incidence_table(make_stale_import_ds(),
                                   january_window(c(1L, 2L))),
    class = "neoipcr_missing_hierarchy_pair")
  expect_match(conditionMessage(cnd),
               "get_cumulative_incidence_table() needs a dataset imported by",
               fixed = TRUE)
})

test_that("get_cumulative_incidence_table keeps a window with no admissions, with zero counts and NA interval", {
  windows <- tibble::tibble(
    department_key = 1L, window = "feb",
    start = as.Date("2024-02-01"), end = as.Date("2024-02-29"))
  result <- get_cumulative_incidence_table(calc_ds, windows)

  expect_equal(nrow(result), 1L)
  expect_equal(result$n, 0L)
  expect_equal(result$n_infected, 0L)
  expect_true(is.na(result$proportion))
  expect_true(is.na(result$ci_lower))
  expect_true(is.na(result$ci_upper))
})

test_that("get_cumulative_incidence_table ignores an infection that falls outside the window", {
  # Both department-1 admissions fall in the window, but the BSI on
  # 2024-01-08 is after its end.
  windows <- tibble::tibble(
    department_key = 1L, window = "early",
    start = as.Date("2024-01-01"), end = as.Date("2024-01-05"))
  result <- get_cumulative_incidence_table(calc_ds, windows)

  expect_equal(result$n_patients, 2L)
  expect_equal(result$n_infected_patients, 0L)
  expect_equal(result$proportion, 0)
})

test_that("get_cumulative_incidence_table counts a patient admitted twice in one window once", {
  ds <- make_calc_test_ds()
  ds$enrollments <- make_test_enrollments(2,
    patient_keys   = c(1L, 1L),
    department_key = c(1L, 1L),
    enrolledAt     = as.Date(c("2024-01-01", "2024-01-20")))
  ds$events <- make_test_events(
    n               = 4,
    enrollment_keys = c(1L, 1L, 2L, 2L),
    patient_keys    = c(1L, 1L, 1L, 1L),
    event_type_keys = c("adm", "bsi", "adm", "bsi"),
    occurredAt      = as.Date(c("2024-01-01", "2024-01-08",
                                "2024-01-20", "2024-01-25")),
    department_key  = c(1L, 1L, 1L, 1L))

  by_patient <- get_cumulative_incidence_table(ds, january_window(1L))
  expect_equal(by_patient$n_patients, 1L)
  expect_equal(by_patient$n_enrollments, 2L)
  expect_equal(by_patient$n_infected_patients, 1L)
  expect_equal(by_patient$n_infected_enrollments, 2L)
  expect_equal(by_patient$n, 1L)
  expect_equal(by_patient$proportion, 100)

  by_enrollment <- get_cumulative_incidence_table(
    ds, january_window(1L), unit = "enrollments")
  expect_equal(by_enrollment$n, 2L)
  expect_equal(by_enrollment$n_infected, 2L)
})

test_that("get_cumulative_incidence_table counts infections only on the window department's own admissions", {
  # Department 2's window must not pick up the department-1 BSI.
  result <- get_cumulative_incidence_table(calc_ds, january_window(2L))
  expect_equal(result$n_infected, 1L)
  expect_equal(result$n, 1L)
})

test_that("get_cumulative_incidence_table ties an infection to the admission it belongs to, not to the patient", {
  # Patient 1 is admitted to department 1 inside the window and later to
  # department 2; the only BSI sits on the department-2 admission. A join
  # through the patient would count it for department 1.
  ds <- make_calc_test_ds()
  ds$enrollments <- make_test_enrollments(2,
    patient_keys   = c(1L, 1L),
    department_key = c(1L, 2L),
    enrolledAt     = as.Date(c("2024-01-01", "2024-01-10")))
  ds$events <- make_test_events(
    n               = 3,
    enrollment_keys = c(1L, 2L, 2L),
    patient_keys    = c(1L, 1L, 1L),
    event_type_keys = c("adm", "adm", "bsi"),
    occurredAt      = as.Date(c("2024-01-01", "2024-01-10", "2024-01-15")),
    department_key  = c(1L, 2L, 2L))

  d1 <- get_cumulative_incidence_table(ds, january_window(1L))
  expect_equal(d1$n_patients, 1L)
  expect_equal(d1$n_infected_patients, 0L)

  d2 <- get_cumulative_incidence_table(ds, january_window(2L))
  expect_equal(d2$n_patients, 1L)
  expect_equal(d2$n_infected_patients, 1L)
})

test_that("get_cumulative_incidence_table ignores an infection dated before its admission", {
  # Patient 2 (department 1, admitted 2024-01-05, no infection) gets a BSI
  # dated 2024-01-03: inside the window, but before the admission — a
  # validation error that only `include_invalid_patients = TRUE` lets in.
  ds <- make_calc_test_ds()
  early <- ds$events[ds$events$event_type_key == "bsi" & ds$events$enrollment_key == 1L, ][1, ]
  early$event_key <- 99L
  early$enrollment_key <- 2L
  early$patient_key <- 2L
  early$occurredAt <- as.Date("2024-01-03")
  ds$events <- dplyr::bind_rows(ds$events, early)

  result <- get_cumulative_incidence_table(ds, january_window(1L))
  expect_equal(result$n_patients, 2L)
  expect_equal(result$n_infected_patients, 1L)
})

test_that("get_cumulative_incidence_table counts an admission in every window it falls into", {
  windows <- tibble::tibble(
    department_key = c(1L, 1L),
    window = c("jan", "early-jan"),
    start  = as.Date(c("2024-01-01", "2024-01-01")),
    end    = as.Date(c("2024-01-31", "2024-01-15")))
  result <- get_cumulative_incidence_table(calc_ds, windows)

  # Both windows hold both admissions and the BSI of 2024-01-08.
  expect_equal(result$window, c("jan", "early-jan"))
  expect_equal(result$n_patients, c(2L, 2L))
  expect_equal(result$n_infected_patients, c(1L, 1L))
})

test_that("get_cumulative_incidence_table honours event_types and conf.level", {
  none <- get_cumulative_incidence_table(
    calc_ds, january_window(1L), event_types = "nec")
  expect_equal(none$n_infected, 0L)

  ci95 <- get_cumulative_incidence_table(calc_ds, january_window(1L))
  ci99 <- get_cumulative_incidence_table(
    calc_ds, january_window(1L), conf.level = 0.99)
  expect_true(ci99$ci_lower < ci95$ci_lower)
  expect_true(ci99$ci_upper > ci95$ci_upper)
})

test_that("get_cumulative_incidence_table numbers the windows on the ungrouped rows, so a grouped input does not pool departments", {
  # The idiomatic construction of the input leaves it grouped; a numbering
  # that restarted per group would give both departments the pooled counts.
  grouped <- january_window(c(1L, 2L)) |>
    dplyr::group_by(department_key)
  result <- get_cumulative_incidence_table(calc_ds, grouped)

  expect_false(dplyr::is_grouped_df(result))
  expect_equal(result$department_key, c(1L, 2L))
  expect_equal(result$n_patients, c(2L, 1L))
  expect_equal(result$n_infected_patients, c(1L, 1L))
})

test_that("get_cumulative_incidence_table returns a tibble for a plain data frame and drops the caller's other columns", {
  plain <- as.data.frame(january_window(1L))
  plain$n_patients <- 99L
  plain$note <- "kept nowhere"
  result <- get_cumulative_incidence_table(calc_ds, plain)

  expect_s3_class(result, "tbl_df")
  expect_false(dplyr::is_grouped_df(result))
  expect_equal(result$n_patients, 2L)
  expect_false("note" %in% names(result))
})

test_that("get_cumulative_incidence_table accepts a pseudonymized department tier", {
  ds <- make_calc_test_ds()
  ds$metadata$dataset_options <- dhis2_dataset_options(
    include_department = "pseudo",
    include_country    = "full",
    include_patient    = "full",
    include_enrollment = "full",
    include_event      = "full")
  result <- get_cumulative_incidence_table(ds, january_window(1L))
  expect_equal(result$n_patients, 2L)
  expect_equal(result$n_infected_patients, 1L)
})

test_that("get_cumulative_incidence_table rejects malformed windows, unknown event types and narrowed datasets", {
  windows <- january_window(1L)

  no_end <- windows[, c("department_key", "window", "start")]
  expect_error(get_cumulative_incidence_table(calc_ds, no_end), "end")
  cnd <- expect_error(get_cumulative_incidence_table(calc_ds, no_end))
  expect_match(conditionMessage(cnd), "`windows` lacks a required column:", fixed = TRUE)
  no_dates <- windows[, c("department_key", "window")]
  cnd <- expect_error(get_cumulative_incidence_table(calc_ds, no_dates))
  expect_match(conditionMessage(cnd), "`windows` lacks required columns:", fixed = TRUE)

  no_department <- windows
  no_department$department_key <- NA_integer_
  expect_error(get_cumulative_incidence_table(calc_ds, no_department), "department_key")

  text_dates <- windows
  text_dates$start <- as.character(text_dates$start)
  expect_error(get_cumulative_incidence_table(calc_ds, text_dates), "Date")

  reversed <- windows
  reversed$end <- reversed$start - 1L
  expect_error(get_cumulative_incidence_table(calc_ds, reversed), "start <= end")

  expect_error(get_cumulative_incidence_table(calc_ds, windows, event_types = "adm"))

  narrowed <- calc_ds
  narrowed$metadata$dataset_options <- dhis2_dataset_options(
    include_department = "full",
    include_country    = "full",
    include_patient    = "full",
    include_enrollment = "pseudo",
    include_event      = "full")
  expect_error(
    get_cumulative_incidence_table(narrowed, windows), "include_enrollment")
})

# --- Infectious-agent tables on infection forms -----------------------------
#
# make_infection_calc_test_ds() builds the infection forms; the form items
# are the stored option codes: 1 Yes, 0 No, -1 Not tested or No follow-up.

infectious_agent_tables <- function(ds) list(
  per_agent = get_infectious_agent_detection_rate_per_agent_table(
    ds, use_cache = FALSE, include_quartiles = FALSE),
  per_inf_type = get_infectious_agent_detection_rate_per_inf_type_table(
    ds, use_cache = FALSE, include_quartiles = FALSE),
  abr_infection = get_abr_infection_rate_table(
    ds, use_cache = FALSE, include_quartiles = FALSE),
  abr_infection_ontology = get_abr_infection_rate_table(
    ds, use_cache = FALSE, include_quartiles = FALSE, rows = "ontology"),
  resistance = get_infectious_agent_resistance_rate_table(
    ds, use_cache = FALSE, include_quartiles = FALSE),
  resistance_ontology = get_infectious_agent_resistance_rate_table(
    ds, use_cache = FALSE, include_quartiles = FALSE, rows = "ontology"),
  resistance_test = get_resistance_test_rate_table(
    ds, use_cache = FALSE, include_quartiles = FALSE),
  secondary_bsi = get_secondary_bsi_rate_table(
    ds, use_cache = FALSE, include_quartiles = FALSE))

resistance_levels <- c("no", "yes", "not_tested")

test_that("a slot without an infectious agent leaves every infectious-agent figure unchanged", {
  # The sepsis of form 1 names Staphylococcus aureus (934) as methicillin
  # resistant; form 7 is a NEC answered Yes whose secondary-BSI slots name no
  # infectious agent.
  forms <- tibble::tibble(
    event_type_key              = c("bsi", "bsi", "hap", "hap", "nec", "ssi",
                                    "nec"),
    sec_bsi                     = c(NA, NA, "1", "0", "1", "0", "1"),
    microbiological_test_result = c(NA, NA, "1", "1", NA, NA, NA))
  agents <- tibble::tibble(
    form          = c(1L, 3L, 3L, 5L, 6L),
    secondary_bsi = c(FALSE, FALSE, TRUE, TRUE, FALSE),
    pathogen_key  = c(934L, 503L, 503L, 1L, 1L),
    source        = c("B", "L", NA, NA, NA),
    multiple      = FALSE,
    mrsa          = factor(c("yes", "no", "no", "no", "no"),
                           levels = resistance_levels))
  # The slots of a second sepsis, a pneumonia answered No, the SSI, and the
  # NEC of form 7, each holding a source, the "recovered multiple times" item,
  # or a resistance category, and no infectious agent.
  companions <- tibble::tibble(
    form          = c(2L, 4L, 4L, 6L, 7L),
    secondary_bsi = c(FALSE, FALSE, TRUE, TRUE, TRUE),
    pathogen_key  = NA_integer_,
    source        = c("B", "U", NA, NA, NA),
    multiple      = c(TRUE, NA, NA, NA, NA),
    mrsa          = factor(c("yes", "yes", "not_tested", "yes", "yes"),
                           levels = resistance_levels))

  base    <- make_infection_calc_test_ds(forms, agents)
  variant <- make_infection_calc_test_ds(forms, dplyr::bind_rows(agents, companions))

  expect_equal(infectious_agent_tables(variant), infectious_agent_tables(base))
})

test_that("the share of pneumonias tested counts a test recorded positive or negative, over every pneumonia", {
  # Pneumonias 1-3 are not tested: their test is recorded "Not tested"
  # (pneumonia 1, which holds an infectious agent in the slots the form does
  # not ask for), left blank (pneumonia 2), or recorded "Not tested" on a form
  # followed up for a secondary BSI and answered No (pneumonia 3). Pneumonia 4
  # is tested negative, pneumonia 5 positive with an infectious agent.
  ds <- make_infection_calc_test_ds(
    forms = tibble::tibble(
      event_type_key              = "hap",
      microbiological_test_result = c("-1", NA, "-1", "0", "1"),
      sec_bsi                     = c("-1", "-1", "0", "-1", "-1")),
    findings = tibble::tibble(
      form = c(1L, 5L), secondary_bsi = FALSE, pathogen_key = 1L))

  r <- get_infectious_agent_detection_rate_per_inf_type_table(
    ds, use_cache = FALSE, include_quartiles = FALSE)
  hap <- r[r$inf == "hap", ]

  expect_equal(hap$total, 5L)
  expect_equal(hap$tested, 2L)
  expect_equal(hap$tested_pooled, 40)
  ci <- neoipc_wilson_ci(2L, 5L)
  expect_equal(c(hap$tested_ci_lower, hap$tested_ci_upper),
               c(ci$lower, ci$upper) * 100)
  expect_equal(hap$n, 1L)
  expect_equal(hap$pooled, 50)
  ci <- neoipc_wilson_ci(1L, 2L)
  expect_equal(c(hap$ci_lower, hap$ci_upper), c(ci$lower, ci$upper) * 100)
  # No row gives all types together.
  expect_false("all" %in% r$inf)
})

test_that("the share of SSIs tested counts the culture at the depth the infection type records", {
  # SSIs 1-4 are not tested at their depth: the culture there is recorded
  # "Not tested" (SSI 1, followed up for a secondary BSI and answered No),
  # left blank (SSI 2), tested only at another depth (SSI 3, whose positive
  # deep culture shows the slots that name an infectious agent), or no depth
  # is recorded (SSI 4, cultured positive at every depth). SSI 5 is tested
  # negative at its depth, SSI 6 positive with an infectious agent.
  ds <- make_infection_calc_test_ds(
    forms = tibble::tibble(
      event_type_key   = "ssi",
      infection_type   = c("1", "2", "3", NA, "2", "3"),
      organisms_superf = c("-1", NA, NA, "1", NA, NA),
      organisms_deep   = c(NA, NA, "1", "1", "0", NA),
      organisms_organ  = c(NA, NA, "-1", "1", NA, "1"),
      sec_bsi          = c("0", "-1", "-1", "-1", "-1", "-1")),
    findings = tibble::tibble(
      form = c(3L, 6L), secondary_bsi = FALSE, pathogen_key = 1L))

  r <- get_infectious_agent_detection_rate_per_inf_type_table(
    ds, use_cache = FALSE, include_quartiles = FALSE)
  ssi <- r[r$inf == "ssi", ]

  expect_equal(ssi$total, 6L)
  expect_equal(ssi$tested, 2L)
  expect_equal(ssi$tested_pooled, 100 / 3)
  expect_equal(ssi$n, 1L)
  expect_equal(ssi$pooled, 50)
})

test_that("the table has a row each for sepsis/BSI, pneumonia, and SSI, none for NEC or all types, and counts no slot its form does not ask for", {
  # NEC 1 is followed up and answered Yes with an infectious agent in its
  # secondary-BSI slots, NEC 2 answered No with one left there, NEC 3 not
  # followed up. Pneumonia 4, not tested, and sepsis 5, recorded
  # culture-negative, hold one in the slots their forms do not ask for.
  ds <- make_infection_calc_test_ds(
    forms = tibble::tibble(
      event_type_key              = c("nec", "nec", "nec", "hap", "bsi"),
      sec_bsi                     = c("1", "0", "-1", "-1", NA),
      microbiological_test_result = c(NA, NA, NA, "-1", NA),
      no_pos_culture              = c(NA, NA, NA, NA, TRUE)),
    findings = tibble::tibble(
      form          = c(1L, 2L, 4L, 5L),
      secondary_bsi = c(TRUE, TRUE, FALSE, FALSE),
      pathogen_key  = 1L))

  r <- get_infectious_agent_detection_rate_per_inf_type_table(
    ds, use_cache = FALSE, include_quartiles = FALSE)

  expect_equal(as.character(r$inf), c("bsi", "hap", "ssi"))
  expect_equal(levels(r$inf), c("bsi", "hap", "ssi"))
  # Sepsis 5 is in its denominator, not positive; pneumonia 4 is in the
  # tested share's denominator, not tested.
  bsi <- r[r$inf == "bsi", ]
  expect_equal(c(bsi$n, bsi$tested, bsi$total), c(0L, 1L, 1L))
  expect_equal(bsi$pooled, 0)
  hap <- r[r$inf == "hap", ]
  expect_equal(c(hap$n, hap$tested, hap$total), c(0L, 0L, 1L))
  expect_true(is.na(hap$pooled))
  expect_equal(hap$tested_pooled, 0)
  # A type without infections has its counts at 0 and no share.
  ssi <- r[r$inf == "ssi", ]
  expect_equal(c(ssi$n, ssi$tested, ssi$total), c(0L, 0L, 0L))
  expect_true(all(is.na(c(ssi$pooled, ssi$tested_pooled))))
})

test_that("primary sepsis/BSI has a positive share over every episode and no tested share", {
  # Episode 1 is recorded culture-negative with an infectious agent left in
  # its slots, which the form does not ask for. Episodes 2 and 3 leave the
  # culture item unticked, which DHIS2 stores as no value, since the item
  # takes only "true": episode 2 names no infectious agent, episode 3 names
  # one.
  ds <- make_infection_calc_test_ds(
    forms = tibble::tibble(
      event_type_key = "bsi",
      no_pos_culture = c(TRUE, NA, NA)),
    findings = tibble::tibble(
      form = c(1L, 3L), secondary_bsi = FALSE, pathogen_key = 1L))

  r <- get_infectious_agent_detection_rate_per_inf_type_table(
    ds, use_cache = FALSE, include_quartiles = FALSE)
  bsi <- r[r$inf == "bsi", ]

  expect_equal(bsi$n, 1L)
  expect_equal(bsi$tested, 3L)
  expect_equal(bsi$pooled, 100 / 3)
  expect_equal(bsi$total, 3L)
  expect_true(all(is.na(
    c(bsi$tested_pooled, bsi$tested_ci_lower, bsi$tested_ci_upper))))
})

test_that("an infection without a form row stays in its type's denominators", {
  # The reader keeps no form row for an event whose stored values are only
  # infectious-agent slots. Pneumonia 1 is tested positive with an
  # infectious agent and keeps its row; pneumonia 2, SSI 3, and sepsis 4 name
  # one in an own slot and lose their rows, and sepsis 5 names none.
  ds <- make_infection_calc_test_ds(
    forms = tibble::tibble(
      event_type_key              = c("hap", "hap", "ssi", "bsi", "bsi"),
      microbiological_test_result = c("1", "1", NA, NA, NA),
      infection_type              = c(NA, NA, "1", NA, NA),
      organisms_superf            = c(NA, NA, "1", NA, NA),
      no_pos_culture              = NA),
    findings = tibble::tibble(
      form = 1:4, secondary_bsi = FALSE, pathogen_key = 1L))
  # The events of forms 2-4, whose findings are rows 2-4.
  without_row <- ds$infectiousAgentFindings$event_key[2:4]
  ds$pneumoniaData <- ds$pneumoniaData[
    !ds$pneumoniaData$event_key %in% without_row, ]
  ds$ssiData <- ds$ssiData[!ds$ssiData$event_key %in% without_row, ]
  ds$sepsisData <- ds$sepsisData[!ds$sepsisData$event_key %in% without_row, ]

  r <- get_infectious_agent_detection_rate_per_inf_type_table(
    ds, use_cache = FALSE, include_quartiles = FALSE)
  counts <- function(type)
    unlist(r[r$inf == type, c("n", "tested", "total")], use.names = FALSE)

  # Pneumonia 2 and SSI 3 count as not tested, sepsis 4 as positive.
  expect_equal(counts("hap"), c(1L, 1L, 2L))
  expect_equal(counts("ssi"), c(0L, 0L, 1L))
  expect_equal(counts("bsi"), c(1L, 2L, 2L))
})

test_that("the positive share counts a test recorded positive with an own slot naming an infectious agent", {
  # Every pneumonia and SSI is tested. Pneumonia 1 and SSI 6 are tested
  # positive with an infectious agent in an own slot. Pneumonias 2-4 and
  # SSIs 7-8 are tested positive without one: no slot (2, 7), an own slot
  # holding only companion values (3), or an infectious agent only in a
  # secondary-BSI slot, the follow-up answered Yes (4, 8). Pneumonia 5 is
  # tested negative with an infectious agent in the slots the form does not
  # ask for, and SSI 9 is tested negative at its depth with one in the slots
  # that a positive culture at another depth shows.
  ds <- make_infection_calc_test_ds(
    forms = tibble::tibble(
      event_type_key              = c(rep("hap", 5), rep("ssi", 4)),
      microbiological_test_result = c("1", "1", "1", "1", "0", rep(NA, 4)),
      sec_bsi                     = c("-1", "-1", "-1", "1", "-1",
                                      "-1", "-1", "1", "-1"),
      infection_type              = c(rep(NA, 5), rep("1", 4)),
      organisms_superf            = c(rep(NA, 5), "1", "1", "1", "0"),
      organisms_deep              = c(rep(NA, 8), "1"),
      organisms_organ             = NA),
    findings = tibble::tibble(
      form          = c(1L, 3L, 4L, 5L, 6L, 8L, 9L),
      secondary_bsi = c(FALSE, FALSE, TRUE, FALSE, FALSE, TRUE, FALSE),
      pathogen_key  = c(1L, NA, 1L, 1L, 1L, 1L, 1L)))

  r <- get_infectious_agent_detection_rate_per_inf_type_table(
    ds, use_cache = FALSE, include_quartiles = FALSE)
  hap <- r[r$inf == "hap", ]
  ssi <- r[r$inf == "ssi", ]

  expect_equal(c(hap$n, hap$tested, hap$total), c(1L, 5L, 5L))
  expect_equal(hap$pooled, 20)
  expect_equal(hap$tested_pooled, 100)
  expect_equal(c(ssi$n, ssi$tested, ssi$total), c(1L, 4L, 4L))
  expect_equal(ssi$pooled, 25)
  expect_equal(ssi$tested_pooled, 100)
  # No row gives all types together.
  expect_false("all" %in% r$inf)
})

test_that("the follow-up for a secondary BSI moves neither share", {
  # Two departments of 10 pneumonias each, 5 of them tested and 2 of these
  # positive with an infectious agent in an own slot. Department 1 follows
  # every pneumonia up for a secondary BSI, pneumonia 10, not tested, answered
  # Yes with an infectious agent in its secondary-BSI slots; department 2
  # follows none up.
  pneumonias <- function(sec_bsi)
    tibble::tibble(
      event_type_key              = "hap",
      microbiological_test_result = rep(c("1", "0", "-1"), c(2, 3, 5)),
      sec_bsi                     = sec_bsi)
  followed_up <- make_infection_calc_test_ds(
    forms    = pneumonias(c(rep("0", 9), "1")),
    findings = tibble::tibble(
      form          = c(1L, 2L, 10L),
      secondary_bsi = c(FALSE, FALSE, TRUE),
      pathogen_key  = 1L))
  not_followed_up <- make_infection_calc_test_ds(
    forms    = pneumonias("-1"),
    findings = tibble::tibble(
      form = 1:2, secondary_bsi = FALSE, pathogen_key = 1L))
  shares <- function(ds) {
    r <- get_infectious_agent_detection_rate_per_inf_type_table(
      ds, use_cache = FALSE, include_quartiles = FALSE)
    r[r$inf == "hap", c("n", "tested", "pooled", "ci_lower", "ci_upper",
                        "total", "tested_pooled", "tested_ci_lower",
                        "tested_ci_upper")]
  }

  expect_equal(shares(followed_up), shares(not_followed_up))
  expect_equal(shares(not_followed_up)$tested_pooled, 50)
  expect_equal(shares(not_followed_up)$pooled, 40)
})

test_that("the positive share counts \"Not listed\", \"Unidentifiable\", and a code the list lacks", {
  # Sepsis 1-3, pneumonias 4-6 and SSIs 7-9 tested positive, and NECs 10-12
  # answered Yes name "Not listed" (0), "Unidentifiable" (3561), and a code
  # the list lacks, in their own and the NECs' secondary-BSI slots.
  ds <- make_infection_calc_test_ds(
    forms = tibble::tibble(
      event_type_key              = rep(c("bsi", "hap", "ssi", "nec"),
                                        each = 3),
      microbiological_test_result = rep(c(NA, "1", NA, NA), each = 3),
      infection_type              = rep(c(NA, NA, "1", NA), each = 3),
      organisms_superf            = rep(c(NA, NA, "1", NA), each = 3),
      sec_bsi                     = rep(c(NA, "-1", "-1", "1"), each = 3)),
    findings = tibble::tibble(
      form          = 1:12,
      secondary_bsi = rep(c(FALSE, TRUE), c(9, 3)),
      pathogen_key  = rep(c(0L, 3561L, 99999999L), 4)))

  r <- get_infectious_agent_detection_rate_per_inf_type_table(
    ds, use_cache = FALSE, include_quartiles = FALSE)

  for (type in c("bsi", "hap", "ssi")) {
    expect_equal(r$n[r$inf == type], 3L)
    expect_equal(r$pooled[r$inf == type], 100)
  }
  # The NECs' secondary-BSI slots count in no row, and no row gives all types
  # together.
  expect_equal(as.character(r$inf), c("bsi", "hap", "ssi"))
})

tested_quartile_cols <- c(
  "tested_q1", "tested_q2", "tested_q3",
  "tested_q1_ci_lower", "tested_q1_ci_upper",
  "tested_q2_ci_lower", "tested_q2_ci_upper",
  "tested_q3_ci_lower", "tested_q3_ci_upper",
  "tested_quartile_departments")

# Each department has `size` pneumonias: `tested[d]` of department d are
# tested, `positive[d]` of these positive with an infectious agent in an own
# slot, and every pneumonia is followed up for a secondary BSI and answered
# No. `keys` gives the departments' keys; its default numbers them 1, 2, 4,
# 5, and so on, and a variant enumerates its departments in another order by
# passing keys.
hap_departments <- function(tested, positive, size = 20L,
                        keys = seq_along(tested) + (seq_along(tested) >= 3L)) {
  size <- rep_len(size, length(tested))
  forms <- dplyr::bind_rows(lapply(seq_along(tested), \(d) tibble::tibble(
    department_key              = keys[[d]],
    microbiological_test_result = rep(
      c("1", "0", "-1"),
      c(positive[d], tested[d] - positive[d], size[d] - tested[d])),
    sec_bsi                     = "0")))
  make_infection_calc_test_ds(
    forms    = dplyr::mutate(forms, event_type_key = "hap"),
    findings = tibble::tibble(
      form          = which(forms$microbiological_test_result == "1"),
      secondary_bsi = FALSE,
      pathogen_key  = 1L))
}
quartiles <- function(row, prefix = "")
  unlist(row[paste0(prefix, c("q1", "q2", "q3"))], use.names = FALSE)
intervals <- function(row, prefix = "")
  unlist(row[paste0(prefix, c("q1_ci_lower", "q1_ci_upper", "q2_ci_lower",
                              "q2_ci_upper", "q3_ci_lower", "q3_ci_upper"))],
         use.names = FALSE)
binomial_intervals <- function(events, denominators)
  unlist(bootstrap_quantile_ci(events, denominators, type = "binomial",
                               multiplier = 100), use.names = FALSE)

# The positions of `department_keys` in the order the builder feeds its
# department rows to the quartile bootstrap: `.infectious_agent_rate_columns()`
# summarizes the counts per department and `dplyr::arrange()`s ascending over
# the integer `department_key` before handing the events and denominators to
# `.department_quartiles()`. `bootstrap_quantile_ci()` pairs its seeded
# per-replicate draws with the departments by position, so its realized limits
# depend on that order and a recomputation must be fed in it. The permutation
# covers every key given, so it is the feed order only where all those
# departments enter the quartiles; a test using it pins the entering count.
builder_row_order <- function(department_keys) {
  (data.frame(pos = seq_along(department_keys), key = department_keys) |>
     dplyr::arrange(key))$pos
}

test_that("the reference per-type table gives each share the departments' quartiles over its own denominator", {
  # Departments 1-5 have 20 pneumonias each and test 25, 50, 75, 100, and
  # 100% of them, and find an infectious agent in 40, 0, 60, 25, and 100% of
  # the tested, department 2 entering the positive share's quartiles at 0.
  # Department 6 has 4 pneumonias, all tested positive, below the minimum of
  # 5 of either share's denominator: it enters neither share's quartiles,
  # while its pneumonias count in the pooled shares, 74 of 104 tested and 40
  # of these positive. Each pooled share passes the display test, against a
  # median of 20 pneumonias and of 15 tested ones.
  tested   <- c(5L, 10L, 15L, 20L, 20L, 4L)
  positive <- c(2L, 0L, 9L, 5L, 20L, 4L)
  ds <- hap_departments(tested, positive, size = c(rep(20L, 5), 4L))
  r <- get_infectious_agent_detection_rate_per_inf_type_table(
    ds, use_cache = TRUE)
  expect_equal(
    names(r),
    c("inf", "n", "tested", "pooled", "ci_lower", "ci_upper",
      "q1", "q2", "q3", "q1_ci_lower", "q1_ci_upper", "q2_ci_lower",
      "q2_ci_upper", "q3_ci_lower", "q3_ci_upper", "quartile_departments",
      "total", "tested_pooled", "tested_ci_lower", "tested_ci_upper",
      tested_quartile_cols))
  hap <- r[r$inf == "hap", ]
  expect_equal(c(hap$n, hap$tested, hap$total), c(40L, 74L, 104L))
  expect_equal(hap$tested_pooled, 7400 / 104)
  expect_equal(hap$pooled, 4000 / 74)
  expect_equal(quartiles(hap, "tested_"), c(50, 75, 100))
  expect_equal(intervals(hap, "tested_"),
               binomial_intervals(tested[1:5], rep(20L, 5)))
  expect_equal(hap$tested_quartile_departments, 5L)
  expect_equal(quartiles(hap), c(25, 40, 60))
  expect_equal(intervals(hap), binomial_intervals(positive[1:5], tested[1:5]))
  expect_equal(hap$quartile_departments, 5L)
  # Sepsis/BSI has no tested share, and no row gives all types together.
  expect_equal(as.character(r$inf), c("bsi", "hap", "ssi"))
  expect_true(all(is.na(unlist(r[r$inf == "bsi", tested_quartile_cols]))))
  # A table without quartiles leaves out both shares' quartiles and the
  # departments that enter them.
  without <- get_infectious_agent_detection_rate_per_inf_type_table(
    ds, use_cache = TRUE, include_quartiles = FALSE)
  expect_false(any(c("q1", "quartile_departments", tested_quartile_cols) %in%
                     names(without)))

  # Department 5 tests none of its pneumonias: it enters the tested share's
  # quartiles at 0, and the positive share's 4 departments are too few,
  # their number given all the same.
  hap <- (\(r) r[r$inf == "hap", ])(
    get_infectious_agent_detection_rate_per_inf_type_table(
      hap_departments(c(5L, 10L, 15L, 20L, 0L), c(2L, 0L, 9L, 5L, 0L)),
      use_cache = FALSE))
  expect_equal(quartiles(hap, "tested_"), c(25, 50, 75))
  expect_equal(hap$tested_quartile_departments, 5L)
  expect_true(all(is.na(c(quartiles(hap), intervals(hap)))))
  expect_equal(hap$quartile_departments, 4L)

  # Every department tests all its 8 pneumonias and finds an infectious
  # agent in 1: at the pooled share of 12.5%, 8 tested pneumonias give 1
  # positive one, and the departments' median of 8 tested pneumonias does not
  # exceed them, though all 5 enter.
  hap <- (\(r) r[r$inf == "hap", ])(
    get_infectious_agent_detection_rate_per_inf_type_table(
      hap_departments(rep(8L, 5), rep(1L, 5), size = 8L), use_cache = FALSE))
  expect_equal(quartiles(hap, "tested_"), c(100, 100, 100))
  expect_true(all(is.na(c(quartiles(hap), intervals(hap)))))
  expect_equal(hap$quartile_departments, 5L)

  # 4 departments are too few for either share's quartiles.
  hap <- (\(r) r[r$inf == "hap", ])(
    get_infectious_agent_detection_rate_per_inf_type_table(
      hap_departments(tested[1:4], positive[1:4]), use_cache = FALSE))
  expect_true(all(is.na(c(quartiles(hap), intervals(hap)))))
  expect_true(all(is.na(unlist(hap[tested_quartile_cols[1:9]]))))
  expect_equal(c(hap$quartile_departments, hap$tested_quartile_departments),
               c(4L, 4L))

  # Sepsis/BSI's positive share takes every episode. Each department has 5
  # episodes, of which 1, 2, 2, 3, and 5 name an infectious agent, the pooled
  # 52% passing the display test against a median of 5 episodes.
  episodes <- c(1L, 2L, 2L, 3L, 5L)
  bsi <- (\(r) r[r$inf == "bsi", ])(
    get_infectious_agent_detection_rate_per_inf_type_table(
      make_infection_calc_test_ds(
        forms    = tibble::tibble(
          event_type_key = "bsi",
          department_key = rep(1:5, each = 5),
          no_pos_culture = NA),
        findings = tibble::tibble(
          form          = which(sequence(rep(5L, 5)) <=
                                  rep(episodes, each = 5)),
          secondary_bsi = FALSE,
          pathogen_key  = 1L)),
      use_cache = FALSE))
  expect_equal(quartiles(bsi), c(40, 40, 60))
  expect_equal(intervals(bsi), binomial_intervals(episodes, rep(5L, 5)))
  expect_equal(bsi$quartile_departments, 5L)
  expect_equal(bsi$total, 25L)
  expect_true(all(is.na(unlist(bsi[c("tested_pooled", "tested_ci_lower",
                                     "tested_ci_upper",
                                     tested_quartile_cols)]))))
})

test_that("the per-type table's share quartiles stand on the departments in the builder's key order", {
  # Six departments with 20 pneumonias each, all tested, finding an
  # infectious agent in 9, 0, 18, 1, 4, and 14 of them — shares of 45, 0,
  # 90, 5, 20, and 70% — enumerated under the keys 4, 10, 1, 11, 3, and 2.
  # All six enter the positive share's quartiles, at 8.75, 32.5, and 63.75.
  # These shares stand far enough apart that the seeded bootstrap's interval
  # limits respond to the feed order in all three quartile intervals, and
  # the key order is no order of the events or the shares — not ascending,
  # not descending, not the enumeration's — so an arrangement feeding the
  # departments in another order pairs the seeded draws differently.
  tested   <- rep(20L, 6L)
  positive <- c(9L, 0L, 18L, 1L, 4L, 14L)
  keys     <- c(4L, 10L, 1L, 11L, 3L, 2L)
  hap <- (\(r) r[r$inf == "hap", ])(
    get_infectious_agent_detection_rate_per_inf_type_table(
      hap_departments(tested, positive, keys = keys), use_cache = FALSE))
  expect_identical(hap$quartile_departments, 6L)
  expect_equal(quartiles(hap), c(8.75, 32.5, 63.75))
  # The premise this pin rests on: these keys sort out of their enumeration
  # order, so the builder's feed is an order the fixture itself does not
  # present.
  pos <- builder_row_order(keys)
  expect_false(identical(pos, seq_along(keys)))
  expect_equal(intervals(hap), binomial_intervals(positive[pos], tested[pos]))
  # Three orders a dropped or wrong arrangement would feed instead, each
  # realizing other limits: 1 the fixture's enumeration, 2 an arrangement
  # by descending events, and 3 the same keys sorted as character.
  expect_false(isTRUE(all.equal(intervals(hap),
                               binomial_intervals(positive, tested))))
  pos_desc <- order(positive, decreasing = TRUE)
  expect_false(isTRUE(all.equal(intervals(hap),
                               binomial_intervals(positive[pos_desc],
                                                  tested[pos_desc]))))
  pos_char <- order(as.character(keys))
  expect_false(isTRUE(all.equal(intervals(hap),
                               binomial_intervals(positive[pos_char],
                                                  tested[pos_char]))))
})

# --- Infectious agents detected: golden tests --------------------------------
#
# make_infectious_agent_calc_test_ds() describes the 17 infections. Forms 8,
# 16, and 17 name no infectious agent in a slot the form asks for, so 14 are
# confirmed: sepsis 1-4, 10, 11, 13, and 14, pneumonias 5, 6, and 12, NEC 7,
# and SSIs 9 and 15. Forms 13 and 15 are confirmed only by "Not listed" and a
# code the list lacks, so 12 have an infectious agent in the tree: 7 sepsis,
# 3 pneumonias, 1 NEC, and 1 SSI.

golden_ds <- make_infectious_agent_calc_test_ds()

# The ontology version's rows of the golden fixture: the infections with an
# infectious agent at or beneath each node.
golden_ontology_rows <- tibble::tribble(
  ~group,                             ~level, ~n,
  "Total",                                0L, 18L,
  "Bacteria",                             1L,  7L,
  "Bacillati",                            2L,  4L,
  "Bacillota",                            3L,  4L,
  "Bacilli",                              4L,  4L,
  "Caryophanales",                        5L,  3L,
  "Staphylococcaceae",                    6L,  3L,
  "Staphylococcus",                       7L,  3L,
  "Coagulase-positive staphylococci",     8L,  2L,
  "Staphylococcus aureus complex",        9L,  2L,
  "Staphylococcus aureus",               10L,  2L,
  "Coagulase-negative staphylococci",     8L,  1L,
  "Staphylococcus epidermidis",           9L,  1L,
  "Staphylococcus n.o.s.",                8L,  1L,
  "Lactobacillales",                      5L,  1L,
  "Enterococcaceae",                      6L,  1L,
  "Enterococcus",                         7L,  1L,
  "Enterococcus faecalis",                8L,  1L,
  "Pseudomonadati",                       2L,  3L,
  "Pseudomonadota",                       3L,  3L,
  "Gammaproteobacteria",                  4L,  3L,
  "Enterobacterales",                     5L,  2L,
  "Enterobacteriaceae",                   6L,  2L,
  "Escherichia",                          7L,  1L,
  "Escherichia coli",                     8L,  1L,
  "Klebsiella",                           7L,  1L,
  "Klebsiella pneumoniae",                8L,  1L,
  "Pseudomonadales",                      5L,  1L,
  "Pseudomonadaceae",                     6L,  1L,
  "Pseudomonas",                          7L,  1L,
  "Pseudomonas aeruginosa",               8L,  1L,
  "Fungi",                                1L,  3L,
  "Dikarya",                              2L,  3L,
  "Ascomycota",                           3L,  3L,
  "Saccharomycotina",                     4L,  2L,
  "Pichiomycetes",                        5L,  2L,
  "Serinales",                            6L,  2L,
  "Debaryomycetaceae",                    7L,  2L,
  "Candida",                              8L,  2L,
  "Candida albicans",                     9L,  1L,
  "Candida n.o.s.",                       9L,  1L,
  "Pezizomycotina",                       4L,  1L,
  "Eurotiomycetes",                       5L,  1L,
  "Eurotiomycetidae",                     6L,  1L,
  "Eurotiales",                           7L,  1L,
  "Aspergillaceae",                       8L,  1L,
  "Aspergillus",                          9L,  1L,
  "Aspergillus fumigatus",               10L,  1L,
  "Viruses",                              1L,  3L,
  "Duplodnaviria",                        2L,  1L,
  "Heunggongvirae",                       3L,  1L,
  "Peploviricota",                        4L,  1L,
  "Herviviricetes",                       5L,  1L,
  "Herpesvirales",                        6L,  1L,
  "Orthoherpesviridae",                   7L,  1L,
  "Alphaherpesvirinae",                   8L,  1L,
  "Simplexvirus",                         9L,  1L,
  "Human herpes simplex virus",          10L,  1L,
  "Simplexvirus humanalpha1",            11L,  1L,
  "Riboviria",                            2L,  1L,
  "Orthornavirae",                        3L,  1L,
  "Pisuviricota",                         4L,  1L,
  "Pisoniviricetes",                      5L,  1L,
  "Picornavirales",                       6L,  1L,
  "Picornaviridae",                       7L,  1L,
  "Ensavirinae",                          8L,  1L,
  "Enterovirus",                          9L,  1L,
  "Enterovirus betacoxsackie",           10L,  1L,
  "Varidnaviria",                         2L,  1L,
  "Bamfordvirae",                         3L,  1L,
  "Preplasmiviricota",                    4L,  1L,
  "Polisuviricotina",                     5L,  1L,
  "Pharingeaviricetes",                   6L,  1L,
  "Rowavirales",                          7L,  1L,
  "Adenoviridae",                         8L,  1L,
  "Mastadenovirus",                       9L,  1L,
  "Human adenovirus",                    10L,  1L,
  "Mastadenovirus adami",                11L,  1L,
  "Protozoa",                             1L,  1L,
  "Myxomycota",                           2L,  1L,
  "Prototheca",                           3L,  1L,
  "Prototheca zopfii",                    4L,  1L)

test_that("the Total counts every infectious agent once per infection, those outside the tree included", {
  for (rows in c("groups", "ontology")) {
    r <- get_infectious_agent_detection_rate_per_agent_table(
      golden_ds, use_cache = FALSE, include_quartiles = FALSE, rows = rows)
    total <- r[1, ]
    expect_equal(total$level, 0L)
    expect_equal(total$group, "Total")
    expect_true(is.na(total$node_id))
    # 18 infectious agents in 14 confirmed infections: forms 1, 6, 9, and 14
    # hold 2 each, form 5 one in two slots, and form 10 two synonyms of one
    # concept.
    expect_equal(total$n, 18L)
    expect_equal(total$total, 14L)
    expect_equal(total$pooled, 18 / 14 * 100)
    ci <- neoipc_poisson_ci(18, 14, multiplier = 100)
    expect_equal(c(total$ci_lower, total$ci_upper), c(ci$lower, ci$upper))
    # "Not listed", "Unidentifiable", and the code the list lacks, which no
    # row counts.
    expect_equal(total$n_total_only, 3L)
    # Per type, infectious agents per 100 confirmed infections of the type.
    expect_equal(
      unlist(total[c("n_bsi", "n_hap", "n_nec", "n_ssi")], use.names = FALSE),
      c(10L, 4L, 1L, 3L))
    expect_equal(
      unlist(total[c("total_bsi", "total_hap", "total_nec", "total_ssi")],
             use.names = FALSE),
      c(8L, 3L, 1L, 2L))
    expect_equal(total$pooled_hap, 4 / 3 * 100)
    ci <- neoipc_poisson_ci(4, 3, multiplier = 100)
    expect_equal(c(total$ci_lower_hap, total$ci_upper_hap),
                 c(ci$lower, ci$upper))
    # Every other row's share is over the 12 infections with an infectious
    # agent in the tree.
    expect_true(all(r$total[-1] == 12L))
    expect_true(all(r$total_bsi[-1] == 7L))
    expect_true(all(is.na(r$n_total_only[-1])))
  }
})

test_that("over the reporting groups, the summary block and the group tree count infections, a parent's included", {
  r <- get_infectious_agent_detection_rate_per_agent_table(
    golden_ds, use_cache = FALSE, include_quartiles = FALSE)

  expect_s3_class(r, "neoipcr_tbl_iadrpa")
  expect_equal(
    names(r)[1:10],
    c("level", "rank", "node_id", "parent_id", "group", "n", "total",
      "pooled", "ci_lower", "ci_upper"))
  expect_equal(
    r$node_id,
    c(NA,
      "gram_reaction|positive", "gram_reaction|negative",
      "oxygen_requirement|aerobic",
      "oxygen_requirement|facultative-anaerobic",
      "bacteria", "gram-positive-cocci", "enterobacterales",
      "gram-negative-bacilli", "non-fermenting-gram-negative-bacilli",
      "fungi", "yeasts", "moulds",
      "viruses", "parasites"))
  expect_equal(
    r$group,
    c("Total", "Gram-positive", "Gram-negative", "Aerobic",
      "Facultatively anaerobic", "Bacteria", "Gram-positive cocci",
      "Enterobacterales", "Gram-negative bacilli, not Enterobacterales",
      "Non-fermenting Gram-negative bacilli", "Fungi", "Yeasts", "Moulds",
      "Viruses", "Parasites"))
  expect_equal(r$level, c(0L, 1L, 1L, 1L, 1L, 1L, 2L, 2L, 2L, 3L, 1L, 2L, 2L,
                          1L, 1L))
  expect_equal(
    r$parent_id,
    c(NA, NA, NA, NA, NA, NA, "bacteria", "bacteria", "bacteria",
      "gram-negative-bacilli", NA, "fungi", "fungi", NA, NA))
  expect_true(all(is.na(r$rank)))
  # Bacteria: forms 1, 2, 3, 5, 6, 7, and 14; form 1's two staphylococci
  # count once in their group; form 9's mould and protozoon in two top-level
  # groups. The summary block counts the bacteria by Gram reaction and oxygen
  # requirement, in the classification's order of their values.
  expect_equal(r$n, c(18L, 4L, 3L, 1L, 6L, 7L, 4L, 2L, 1L, 1L, 3L, 2L, 1L,
                      3L, 1L))
  expect_equal(r$pooled[-1], r$n[-1] / 12 * 100)
  ci <- neoipc_wilson_ci(7, 12)
  expect_equal(c(r$ci_lower[6], r$ci_upper[6]), c(ci$lower, ci$upper) * 100)
  # The type columns of the bacteria: sepsis 1, 2, 3, and 14, pneumonias 5
  # and 6, NEC 7, and no SSI.
  bacteria <- r[r$node_id %in% "bacteria", ]
  expect_equal(
    unlist(bacteria[c("n_bsi", "n_hap", "n_nec", "n_ssi")], use.names = FALSE),
    c(4L, 2L, 1L, 0L))
  expect_equal(
    unlist(bacteria[c("total_bsi", "total_hap", "total_nec", "total_ssi")],
           use.names = FALSE),
    c(7L, 3L, 1L, 1L))
  expect_equal(bacteria$pooled_bsi, 4 / 7 * 100)
  ci <- neoipc_wilson_ci(0, 1)
  expect_equal(c(bacteria$pooled_ssi, bacteria$ci_lower_ssi,
                 bacteria$ci_upper_ssi),
               c(0, ci$lower * 100, ci$upper * 100))
  # The pooled column alone has quartiles.
  r <- get_infectious_agent_detection_rate_per_agent_table(
    golden_ds, use_cache = FALSE)
  expect_s3_class(r, "neoipcr_tbl_iadrpa_ref")
  expect_true(all(c("q1", "q2", "q3", "q1_ci_lower", "q3_ci_upper",
                    "quartile_departments") %in% names(r)))
  expect_false(any(grepl("^q[123].*_(bsi|hap|nec|ssi)$", names(r))))
})

test_that("over the full ontology, every level of a path has a row, with a residual row for the findings recorded above their rows", {
  r <- get_infectious_agent_detection_rate_per_agent_table(
    golden_ds, use_cache = FALSE, include_quartiles = FALSE,
    rows = "ontology")

  expect_s3_class(r, "neoipcr_tbl_iadrpa")
  # Pre-order, siblings by rate, descending, ties by name, and a residual row
  # last among its siblings.
  expect_equal(r$group, golden_ontology_rows$group)
  expect_equal(r$level, golden_ontology_rows$level)
  expect_equal(r$n, golden_ontology_rows$n)
  expect_true(all(r$total[-1] == 12L))
  # Each row's parent is the nearest row above it one level up.
  for (i in seq_len(nrow(r))[-1]) {
    above <- which(r$level[seq_len(i - 1L)] == r$level[i] - 1L)
    expected_parent <- if (r$level[i] == 1L) NA_character_
                       else r$node_id[max(above)]
    expect_identical(r$parent_id[i], expected_parent)
  }

  staphylococcus <- which(r$node_id %in% "LPSN|genus/staphylococcus")
  expect_equal(r$rank[staphylococcus], "Genus")
  # Form 2's genus is recorded above the species rows beneath it.
  residual <- r[r$parent_id %in% "LPSN|genus/staphylococcus", ]
  expect_equal(residual$node_id[3], "LPSN|genus/staphylococcus~n.o.s.")
  expect_equal(residual$group[3], "Staphylococcus n.o.s.")
  expect_true(is.na(residual$rank[3]))
  # A parent's share is not the sum of its children's: form 1 holds two
  # staphylococci. Nor do the top-level rows add up to the 12 infections with
  # an infectious agent in the tree: form 9 holds a fungus and a protozoon,
  # each in a top-level row of its own, Eukaryota having none.
  expect_equal(r$n[staphylococcus], 3L)
  expect_equal(sum(residual$n), 4L)
  top <- r[r$level == 1L, ]
  expect_equal(top$group, c("Bacteria", "Fungi", "Viruses", "Protozoa"))
  expect_true(all(is.na(top$parent_id)))
  expect_equal(sum(top$n), 14L)
  expect_false("NeoIPC|99" %in% c(r$node_id, r$parent_id))
  # Synonyms count as their concept: form 10's two codes give one infection
  # with one species, Simplexvirus humanalpha1, keyed by its IctvId.
  expect_equal(r$n[r$node_id %in% "ICTV|19710176"], 1L)
  # The type columns of the genus: sepsis 1, 2, and 14.
  expect_equal(r$n_bsi[staphylococcus], 3L)
  expect_equal(r$pooled_bsi[staphylococcus], 3 / 7 * 100)
  expect_equal(r$n_hap[staphylococcus], 0L)
  # No summary block over the full ontology.
  expect_false(any(grepl("^(gram_reaction|oxygen_requirement)\\|",
                         r$node_id)))
})

test_that("an infection whose slot the form does not ask for, or which holds a companion value alone, counts in no infectious-agent table", {
  # Forms 8, 16, and 17 removed leave every figure as it is.
  ds <- golden_ds
  ds$infectiousAgentFindings <- dplyr::filter(
    ds$infectiousAgentFindings,
    !.data$event_key %in% ds$events$event_key[
      ds$events$event_type_key %in% c("bsi", "nec", "hap", "ssi")][
        c(8L, 16L, 17L)])
  for (rows in c("groups", "ontology"))
    expect_equal(
      get_infectious_agent_detection_rate_per_agent_table(
        ds, use_cache = FALSE, include_quartiles = FALSE, rows = rows),
      get_infectious_agent_detection_rate_per_agent_table(
        golden_ds, use_cache = FALSE, include_quartiles = FALSE,
        rows = rows))
})

# The tables of `ds` that count its infectious agents, without quartiles: in
# each version, the infectious agents detected, the density of infections
# with resistant infectious agents, and the resistance rates per infectious
# agent; and the completeness of antimicrobial susceptibility testing.
counted_infectious_agent_tables <- function(ds) {
  version <- function(rows)
    list(
      per_agent = get_infectious_agent_detection_rate_per_agent_table(
        ds, use_cache = FALSE, include_quartiles = FALSE, rows = rows),
      abr = get_abr_infection_rate_table(
        ds, use_cache = FALSE, include_quartiles = FALSE, rows = rows),
      resistance = get_infectious_agent_resistance_rate_table(
        ds, use_cache = FALSE, include_quartiles = FALSE, rows = rows))
  list(
    groups = version("groups"),
    ontology = version("ontology"),
    resistance_test = get_resistance_test_rate_table(
      ds, use_cache = FALSE, include_quartiles = FALSE))
}

# The nodes of the version `rows` on the path of the infectious agent `id`
# that are on no path of the infectious agents `others`.
nodes_of_only <- function(rows, id, others) {
  closure <- neoipcr:::internal_infectious_agent_closure
  closure <- closure[closure$version == rows, ]
  setdiff(closure$node_id[closure$input_id == id],
          closure$node_id[closure$input_id %in% others])
}

test_that("an SSI's own slots count where a culture at any depth is positive, whether or not it was followed up for a secondary BSI", {
  # A superficial SSI not tested at its own depth, its deep culture positive,
  # names Staphylococcus aureus (934), recorded as methicillin-resistant
  # S. aureus (MRSA), in its own slot; its follow-up for a secondary BSI is
  # answered No follow-up, No, or Yes.
  tables <- function(sec_bsi)
    counted_infectious_agent_tables(
      make_infection_calc_test_ds(
        forms = tibble::tibble(
          event_type_key   = "ssi",
          infection_type   = "1",
          organisms_superf = "-1",
          organisms_deep   = "1",
          sec_bsi          = sec_bsi),
        findings = tibble::tibble(
          form          = 1L,
          secondary_bsi = FALSE,
          pathogen_key  = 934L,
          mrsa          = "yes"),
        patient_days = 100L))
  not_followed_up <- tables("-1")

  # The slot counts: S. aureus is the Total's infectious agent, and the
  # infection one with MRSA, tested for it.
  for (rows in c("groups", "ontology")) {
    t <- not_followed_up[[rows]]
    expect_equal(t$per_agent$n[t$per_agent$group == "Total"], 1L, info = rows)
    expect_equal(t$abr$n[t$abr$abr == "mrsa" & t$abr$group == "Total"], 1L,
                 info = rows)
    mrsa <- t$resistance[t$resistance$abr == "mrsa", ]
    expect_gt(nrow(mrsa), 0L)
    expect_true(all(mrsa$n == 1L & mrsa$total == 1L), info = rows)
  }
  testing <- not_followed_up$resistance_test
  expect_equal(unlist(testing[testing$abr == "mrsa", c("n", "total")],
                      use.names = FALSE),
               c(1L, 1L))

  expect_equal(tables("0"), not_followed_up)
  expect_equal(tables("1"), not_followed_up)
})

test_that("a secondary-BSI slot counts only where the follow-up is answered Yes, and an own slot only where the form records a positive culture or test", {
  # A pneumonia tested positive and followed up for a secondary BSI, answered
  # No, names Staphylococcus aureus (934) in its own slot and Escherichia coli
  # (1807), recorded with third-generation cephalosporin resistance (3GCR), in
  # a secondary-BSI slot.
  pneumonia <- counted_infectious_agent_tables(
    make_infection_calc_test_ds(
      forms = tibble::tibble(
        event_type_key              = "hap",
        microbiological_test_result = "1",
        sec_bsi                     = "0"),
      findings = tibble::tibble(
        form          = 1L,
        secondary_bsi = c(FALSE, TRUE),
        pathogen_key  = c(934L, 1807L),
        `3gcr`        = c(NA, "yes")),
      patient_days = 100L))
  nodes <- neoipcr:::internal_infectious_agent_nodes
  for (rows in c("groups", "ontology")) {
    e_coli <- nodes_of_only(rows, 1807L, 934L)
    # The nodes of E. coli alone hold Enterobacterales, and over the full
    # ontology E. coli itself.
    names_e_coli <- nodes$name[nodes$version == rows &
                                 nodes$node_id %in% e_coli]
    expect_true("Enterobacterales" %in% names_e_coli, info = rows)
    if (rows == "ontology")
      expect_true("Escherichia coli" %in% names_e_coli)
    t <- pneumonia[[rows]]
    expect_equal(t$per_agent$n[t$per_agent$group == "Total"], 1L, info = rows)
    expect_false(any(t$per_agent$node_id %in% e_coli), info = rows)
    gcr <- t$abr[t$abr$abr == "3gcr", ]
    expect_equal(gcr$n[gcr$group == "Total"], 0L, info = rows)
    expect_false(any(gcr$node_id %in% e_coli), info = rows)
    expect_false(any(t$resistance$node_id[t$resistance$abr == "3gcr"] %in%
                       e_coli),
                 info = rows)
  }
  testing <- pneumonia$resistance_test
  expect_equal(
    unlist(testing[testing$abr == "3gcr" & testing$cond == "routine",
                   c("n", "total")],
           use.names = FALSE),
    c(0L, 0L))

  # The mirror case: an SSI followed up and answered Yes, with no positive
  # culture at any depth, names S. aureus, recorded MRSA, in its own slot and
  # E. coli, recorded 3GCR resistant, in a secondary-BSI slot. Only E. coli
  # counts.
  ssi <- counted_infectious_agent_tables(
    make_infection_calc_test_ds(
      forms = tibble::tibble(
        event_type_key   = "ssi",
        infection_type   = "1",
        organisms_superf = "0",
        organisms_deep   = "-1",
        organisms_organ  = "-1",
        sec_bsi          = "1"),
      findings = tibble::tibble(
        form          = 1L,
        secondary_bsi = c(FALSE, TRUE),
        pathogen_key  = c(934L, 1807L),
        `3gcr`        = c(NA, "yes"),
        mrsa          = c("yes", NA)),
      patient_days = 100L))
  for (rows in c("groups", "ontology")) {
    s_aureus <- nodes_of_only(rows, 934L, 1807L)
    e_coli <- nodes_of_only(rows, 1807L, 934L)
    t <- ssi[[rows]]
    expect_equal(t$per_agent$n[t$per_agent$group == "Total"], 1L, info = rows)
    expect_false(any(t$per_agent$node_id %in% s_aureus), info = rows)
    expect_true(all(e_coli %in% t$per_agent$node_id), info = rows)
    expect_equal(t$abr$n[t$abr$abr == "3gcr" & t$abr$group == "Total"], 1L,
                 info = rows)
    expect_equal(t$abr$n[t$abr$abr == "mrsa" & t$abr$group == "Total"], 0L,
                 info = rows)
    expect_false(any(t$resistance$abr == "mrsa"), info = rows)
  }
  testing <- ssi$resistance_test
  expect_equal(
    unlist(testing[testing$cond == "routine" &
                     testing$abr %in% c("3gcr", "mrsa"), c("n", "total")],
           use.names = FALSE),
    c(1L, 0L, 1L, 0L))
})

test_that("the per-type table counts the golden infections positive within each type's denominators", {
  r <- get_infectious_agent_detection_rate_per_inf_type_table(
    golden_ds, use_cache = FALSE, include_quartiles = FALSE)

  expect_s3_class(r, "neoipcr_tbl_iadrpit")
  expect_equal(names(r), c("inf", "n", "tested", "pooled", "ci_lower",
                           "ci_upper", "total", "tested_pooled",
                           "tested_ci_lower", "tested_ci_upper"))
  expect_equal(as.character(r$inf), c("bsi", "hap", "ssi"))
  # Sepsis 16 and 17 are in the sepsis denominators but not positive; NECs 7
  # and 8 have no row.
  expect_equal(r$n, c(8L, 3L, 2L))
  expect_equal(r$tested, c(10L, 3L, 2L))
  expect_equal(r$total, c(10L, 3L, 2L))
  expect_equal(r$pooled, c(80, 100, 100))
  expect_equal(r$tested_pooled, c(NA, 100, 100))
  ci <- neoipc_wilson_ci(8, 10)
  expect_equal(c(r$ci_lower[1], r$ci_upper[1]), c(ci$lower, ci$upper) * 100)
})

test_that("the per-agent quartiles take the departments with 5 infections in a row's denominator, at 0 without the row's", {
  # Departments 1-5 have 5 confirmed sepsis each, k of department k's naming
  # Staphylococcus aureus (934) and the others Escherichia coli (1807);
  # department 1's first also names Candida albicans (2273). Department 6 has
  # 4, all naming S. aureus, below the minimum; department 7 has 5 sepsis
  # recorded culture-negative, whose slots name S. aureus where the form does
  # not ask for them, so that none is confirmed.
  departments <- c(rep(1:5, each = 5), rep(6L, 4), rep(7L, 5))
  ds <- make_infection_calc_test_ds(
    forms = tibble::tibble(
      event_type_key = "bsi",
      department_key = departments,
      no_pos_culture = departments == 7L),
    findings = tibble::tibble(
      form = c(seq_len(29), 1L, 30:34),
      pathogen_key = c(
        unlist(lapply(1:5, \(k) c(rep(934L, k), rep(1807L, 5L - k)))),
        rep(934L, 4), 2273L, rep(934L, 5))))

  r <- get_infectious_agent_detection_rate_per_agent_table(ds, use_cache = FALSE)
  row <- function(id) r[r$node_id %in% id, ]

  gpc <- row("gram-positive-cocci")
  expect_equal(gpc$pooled, 19 / 29 * 100)
  expect_equal(gpc$quartile_departments, 5L)
  expect_equal(c(gpc$q1, gpc$q2, gpc$q3), c(40, 60, 80))
  expect_equal(
    gpc[c("q1_ci_lower", "q1_ci_upper", "q2_ci_lower", "q2_ci_upper",
          "q3_ci_lower", "q3_ci_upper")],
    bootstrap_quantile_ci(1:5, rep(5L, 5L), type = "binomial",
                          multiplier = 100),
    ignore_attr = TRUE)
  # Department 5 enters the Enterobacterales at 0.
  entero <- row("enterobacterales")
  expect_equal(entero$quartile_departments, 5L)
  expect_equal(c(entero$q1, entero$q2, entero$q3), c(20, 40, 60))
  # The yeasts' pooled share gives 1 infection in 29, above the median of 5
  # infections, so the row shows no quartiles.
  yeasts <- row("yeasts")
  expect_equal(yeasts$quartile_departments, 5L)
  expect_true(all(is.na(c(yeasts$q1, yeasts$q2, yeasts$q3,
                          yeasts$q1_ci_lower, yeasts$q3_ci_upper))))
  # The Total's quartiles are of infectious agents per 100 confirmed
  # infections, with a Poisson bootstrap.
  total <- r[1, ]
  expect_equal(total$quartile_departments, 5L)
  expect_equal(c(total$q1, total$q2, total$q3), c(100, 100, 100))
  expect_equal(
    total$q3_ci_upper,
    bootstrap_quantile_ci(c(6L, 5L, 5L, 5L, 5L), rep(5L, 5L),
                          type = "poisson", multiplier = 100)$q3_ci_upper)
  # Over the full ontology, the same rule.
  r <- get_infectious_agent_detection_rate_per_agent_table(
    ds, use_cache = FALSE, rows = "ontology")
  aureus <- r[r$node_id %in% "LPSN|species/staphylococcus-aureus", ]
  expect_equal(c(aureus$q1, aureus$q2, aureus$q3), c(40, 60, 80))
  expect_equal(aureus$quartile_departments, 5L)
})

test_that("each version of the per-agent table is a table of its own, in the cache and in a calculated dataset", {
  ds <- make_infectious_agent_calc_test_ds()
  groups <- get_infectious_agent_detection_rate_per_agent_table(
    ds, include_quartiles = FALSE)
  ontology <- get_infectious_agent_detection_rate_per_agent_table(
    ds, include_quartiles = FALSE, rows = "ontology")
  expect_false(identical(groups$node_id, ontology$node_id))
  expect_identical(
    get_infectious_agent_detection_rate_per_agent_table(
      ds, include_quartiles = FALSE),
    groups)
  expect_error(
    get_infectious_agent_detection_rate_per_agent_table(ds, rows = "species"),
    class = "rlang_error")

  calculated <- structure(
    list(infectious_agent_detection_rate_per_agent_table = groups,
         infectious_agent_detection_rate_per_agent_ontology_table = ontology),
    class = c("neoipcr_rep_ds", "list"))
  expect_identical(
    get_infectious_agent_detection_rate_per_agent_table(
      calculated, include_quartiles = FALSE, rows = "ontology"),
    ontology)
  expect_identical(
    get_infectious_agent_detection_rate_per_agent_table(
      calculated, include_quartiles = FALSE),
    groups)
})

# --- Resistance tables: golden tests -----------------------------------------
#
# make_resistance_calc_test_ds() describes the 18 infections. Forms 13, 14,
# and 16 name no infectious agent in a slot the form asks for, so they count
# nowhere. Of the others, the list applies 3GCR to Escherichia coli and
# Klebsiella pneumoniae, carbapenem and colistin resistance also to
# Acinetobacter baumannii, MRSA to Staphylococcus aureus and S. argenteus, VRE
# to the enterococci, and every category to "Not listed".

resistance_ds <- make_resistance_calc_test_ds()

test_that("the density of infections with resistant infectious agents counts each infection once per row over all patient-days, its Total of any infectious agent", {
  r <- get_abr_infection_rate_table(resistance_ds, use_cache = FALSE,
                                    include_quartiles = FALSE)

  expect_s3_class(r, "neoipcr_tbl_abr_ir")
  expect_equal(
    names(r),
    c("abr", "level", "rank", "node_id", "parent_id", "group", "n", "total",
      "pooled", "ci_lower", "ci_upper", "n_total_only"))
  expected <- tibble::tribble(
    ~abr,   ~group,                                         ~level, ~n,
    "3gcr", "Total",                                            0L, 7L,
    "3gcr", "Gram-negative",                                    1L, 4L,
    "3gcr", "Aerobic",                                          1L, 1L,
    "3gcr", "Facultatively anaerobic",                          1L, 4L,
    "3gcr", "Bacteria",                                         1L, 5L,
    "3gcr", "Enterobacterales",                                 2L, 3L,
    "3gcr", "Gram-negative bacilli, not Enterobacterales",      2L, 1L,
    "3gcr", "Non-fermenting Gram-negative bacilli",             3L, 1L,
    "car",  "Total",                                            0L, 3L,
    "car",  "Gram-negative",                                    1L, 2L,
    "car",  "Aerobic",                                          1L, 1L,
    "car",  "Facultatively anaerobic",                          1L, 1L,
    "car",  "Bacteria",                                         1L, 2L,
    "car",  "Enterobacterales",                                 2L, 1L,
    "car",  "Gram-negative bacilli, not Enterobacterales",      2L, 1L,
    "car",  "Non-fermenting Gram-negative bacilli",             3L, 1L,
    "cor",  "Total",                                            0L, 2L,
    "cor",  "Gram-negative",                                    1L, 1L,
    "cor",  "Aerobic",                                          1L, 0L,
    "cor",  "Facultatively anaerobic",                          1L, 1L,
    "cor",  "Bacteria",                                         1L, 1L,
    "cor",  "Enterobacterales",                                 2L, 1L,
    "cor",  "Gram-negative bacilli, not Enterobacterales",      2L, 0L,
    "cor",  "Non-fermenting Gram-negative bacilli",             3L, 0L,
    "mrsa", "Total",                                            0L, 2L,
    "mrsa", "Gram-positive",                                    1L, 1L,
    "mrsa", "Facultatively anaerobic",                          1L, 1L,
    "mrsa", "Bacteria",                                         1L, 1L,
    "mrsa", "Gram-positive cocci",                              2L, 1L,
    "vre",  "Total",                                            0L, 1L,
    "vre",  "Gram-positive",                                    1L, 1L,
    "vre",  "Facultatively anaerobic",                          1L, 1L,
    "vre",  "Bacteria",                                         1L, 1L,
    "vre",  "Gram-positive cocci",                              2L, 1L)
  # Pairs of category and row: a category's rows lie on the paths of the
  # infectious agents the list applies it to, so Staphylococcus aureus and
  # Acinetobacter baumannii, recorded 3GCR resistant, a category it applies
  # to neither, give the 3GCR block no row of their own but the rows above
  # them on those paths, and count there, as in the 3GCR Total. A. baumannii
  # alone gives the block the aerobic bacteria and the non-fermenting
  # Gram-negative bacilli with their parent group, since no infectious agent
  # of the dataset to which the list applies 3GCR lies beneath them. "Not
  # listed", "Unidentifiable", and the code the list lacks count in the
  # Totals alone.
  expect_equal(as.character(r$abr), expected$abr)
  expect_equal(r$group, expected$group)
  expect_equal(r$level, expected$level)
  expect_equal(r$n, expected$n)
  expect_true(all(r$total == 200L))
  expect_equal(r$pooled, r$n / 200 * 1000)
  ci <- neoipc_poisson_ci(7, 200, multiplier = 1000)
  expect_equal(c(r$ci_lower[1], r$ci_upper[1]), c(ci$lower, ci$upper))
  ci <- neoipc_poisson_ci(0, 200, multiplier = 1000)
  aerobic <- r[r$abr == "cor" & r$group == "Aerobic", ]
  expect_equal(c(aerobic$ci_lower, aerobic$ci_upper), c(ci$lower, ci$upper))
  totals <- r[r$group == "Total", ]
  expect_true(all(is.na(c(totals$node_id, totals$parent_id, totals$rank))))
  # The infections each Total counts and no row of its block does: forms 10
  # and 12 in the 3GCR block, form 10 in the carbapenem and colistin blocks,
  # and form 11 in the MRSA block.
  expect_equal(totals$n_total_only, c(2L, 1L, 1L, 1L, 0L))
  expect_true(all(is.na(r$n_total_only[r$group != "Total"])))
  expect_equal(
    r$node_id[r$abr == "car"],
    c(NA, "gram_reaction|negative", "oxygen_requirement|aerobic",
      "oxygen_requirement|facultative-anaerobic", "bacteria",
      "enterobacterales", "gram-negative-bacilli",
      "non-fermenting-gram-negative-bacilli"))

  r <- get_abr_infection_rate_table(resistance_ds, use_cache = FALSE,
                                    include_quartiles = FALSE,
                                    rows = "ontology")
  gcr <- r[r$abr == "3gcr", ]
  # A. baumannii's path leaves those of the infectious agents the list
  # applies 3GCR to beneath the Pseudomonadales, its last row there.
  expect_equal(
    gcr$group,
    c("Total", "Bacteria", "Pseudomonadati", "Pseudomonadota",
      "Gammaproteobacteria", "Enterobacterales", "Enterobacteriaceae",
      "Escherichia", "Escherichia coli", "Klebsiella",
      "Klebsiella pneumoniae", "Pseudomonadales"))
  expect_equal(gcr$level, c(0L, 1:8, 7L, 8L, 5L))
  expect_equal(gcr$n, c(7L, 5L, 4L, 4L, 4L, 3L, 3L, 2L, 2L, 1L, 1L, 1L))
  expect_equal(gcr$rank[9], "Species")
  # The genus Enterococcus, recorded above its species, has a residual row in
  # the VRE block, last among its siblings.
  vre <- r[r$abr == "vre", ]
  expect_equal(
    vre$group,
    c("Total", "Bacteria", "Bacillati", "Bacillota", "Bacilli",
      "Lactobacillales", "Enterococcaceae", "Enterococcus",
      "Enterococcus faecalis", "Enterococcus faecium", "Enterococcus n.o.s."))
  expect_equal(vre$node_id[11], "LPSN|genus/enterococcus~n.o.s.")
  expect_equal(vre$n, c(1L, 1L, 1L, 1L, 1L, 1L, 1L, 1L, 1L, 0L, 0L))
  expect_false(any(grepl("^(gram_reaction|oxygen_requirement)\\|",
                         r$node_id)))
})

test_that("a resistance block's Total gives the infections it counts that no row of the block counts, never more than the Total", {
  # By form, each a sepsis:
  #   1. "Not listed" (0) and a code the list lacks (99999999), both 3GCR
  #      resistant: the 3GCR Total counts the infection once, and no row
  #      counts it. "Not listed", to which the list applies MRSA, has a
  #      result for it, so that the department enters the MRSA Total;
  #   2. Escherichia coli (1807) and "Not listed", both 3GCR resistant: the
  #      Total and the rows on E. coli's path count it;
  #   3. Candida albicans (2273), recorded MRSA resistant, a category the
  #      list applies to no fungus: the MRSA Total counts it, and no row of
  #      the MRSA block lies above a fungus.
  ds <- make_sepsis_findings_test_ds(tibble::tribble(
    ~form, ~pathogen_key, ~`3gcr`, ~mrsa,
       1L,            0L,   "yes",  "no",
       1L,     99999999L,   "yes",    NA,
       2L,         1807L,   "yes",    NA,
       2L,            0L,   "yes",    NA,
       3L,         2273L,      NA, "yes"))

  for (rows in c("groups", "ontology")) {
    r <- get_abr_infection_rate_table(ds, use_cache = FALSE,
                                      include_quartiles = FALSE, rows = rows)
    totals <- r[r$group == "Total", ]
    expect_equal(as.character(totals$abr),
                 c("3gcr", "car", "cor", "mrsa", "vre"), info = rows)
    expect_equal(totals$n, c(2L, 0L, 0L, 1L, 0L), info = rows)
    expect_equal(totals$n_total_only, c(1L, 0L, 0L, 1L, 0L), info = rows)
    expect_false(any(r$abr == "mrsa" & r$group != "Total"), info = rows)
    expect_true(all(is.na(r$n_total_only[r$group != "Total"])), info = rows)
  }
})

test_that("a resistance block's Total counts as its own an infection whose department leaves every row that holds it, and nothing of a department that leaves the Total", {
  # Department 1: "Not listed" (0), not 3GCR resistant, which keeps the
  # department in the 3GCR Total; Staphylococcus aureus (934), recorded 3GCR
  # resistant, a category the list does not apply to it, which counts in the
  # rows of the block above it; and Escherichia coli (1807) without a 3GCR
  # result, which takes the department out of every row of the block, each
  # holding E. coli. Department 2: E. coli, not 3GCR resistant. So the Total
  # counts department 1's infection, which no row counts.
  ds <- make_sepsis_findings_test_ds(tibble::tribble(
    ~form, ~pathogen_key, ~`3gcr`,
       1L,            0L,    "no",
       2L,          934L,   "yes",
       3L,         1807L,      NA,
       4L,         1807L,    "no"),
    department_key = c(1L, 1L, 1L, 2L))
  for (rows in c("groups", "ontology")) {
    r <- get_abr_infection_rate_table(ds, use_cache = FALSE, rows = rows)
    gcr <- r[r$abr == "3gcr", ]
    total <- gcr[gcr$group == "Total", ]
    expect_equal(
      c(total$n, total$total, total$quartile_departments, total$n_total_only),
      c(1L, 200L, 2L, 1L), info = rows)
    node_rows <- gcr[gcr$group != "Total", ]
    expect_gt(nrow(node_rows), 0L)
    expect_true(all(node_rows$n == 0L), info = rows)
    expect_true(all(node_rows$total == 100L), info = rows)
    expect_true(all(node_rows$quartile_departments == 1L), info = rows)
  }

  # Department 1: Candida albicans (2273), recorded MRSA resistant, which no
  # row of the MRSA block counts, and S. aureus without an MRSA result, which
  # takes the department out of the MRSA Total. Department 2: S. aureus, not
  # MRSA resistant. The Total leaves department 1's infection out of its count
  # of its own as well.
  ds <- make_sepsis_findings_test_ds(tibble::tribble(
    ~form, ~pathogen_key, ~mrsa,
       1L,         2273L, "yes",
       2L,          934L,    NA,
       3L,          934L,  "no"),
    department_key = c(1L, 1L, 2L))
  for (rows in c("groups", "ontology")) {
    r <- get_abr_infection_rate_table(ds, use_cache = FALSE, rows = rows)
    total <- r[r$abr == "mrsa" & r$group == "Total", ]
    expect_equal(
      c(total$n, total$total, total$quartile_departments, total$n_total_only),
      c(0L, 100L, 1L, 0L), info = rows)
  }
})

test_that("the resistance rates per infectious agent count each infection once per row, with the Tested share over the infectious agents a category applies to", {
  r <- get_infectious_agent_resistance_rate_table(
    resistance_ds, use_cache = FALSE, include_quartiles = FALSE)

  expect_s3_class(r, "neoipcr_tbl_iarr")
  expect_equal(
    names(r),
    c("abr", "level", "rank", "node_id", "parent_id", "group", "n", "total",
      "pooled", "ci_lower", "ci_upper", "tested_n", "tested_total",
      "tested_pooled", "tested_ci_lower", "tested_ci_upper"))
  expected <- tibble::tribble(
    ~abr,   ~group,                                    ~n, ~total, ~tested_n, ~tested_total,
    "3gcr", "Gram-negative",                           4L, 4L,     3L,        4L,
    "3gcr", "Aerobic",                                 1L, 1L,     0L,        0L,
    "3gcr", "Facultatively anaerobic",                 4L, 4L,     3L,        4L,
    "3gcr", "Bacteria",                                5L, 5L,     3L,        4L,
    "3gcr", "Enterobacterales",                        3L, 3L,     3L,        4L,
    "3gcr", "Gram-negative bacilli, not Enterobacterales", 1L, 1L, 0L,       0L,
    "3gcr", "Non-fermenting Gram-negative bacilli",    1L, 1L,     0L,        0L,
    "car",  "Gram-negative",                           2L, 3L,     3L,        5L,
    "car",  "Aerobic",                                 1L, 1L,     1L,        1L,
    "car",  "Facultatively anaerobic",                 1L, 2L,     2L,        4L,
    "car",  "Bacteria",                                2L, 3L,     3L,        5L,
    "car",  "Gram-negative bacilli, not Enterobacterales", 1L, 1L, 1L,       1L,
    "car",  "Non-fermenting Gram-negative bacilli",    1L, 1L,     1L,        1L,
    "car",  "Enterobacterales",                        1L, 2L,     2L,        4L,
    "cor",  "Gram-negative",                           1L, 2L,     2L,        5L,
    "cor",  "Aerobic",                                 0L, 1L,     1L,        1L,
    "cor",  "Facultatively anaerobic",                 1L, 1L,     1L,        4L,
    "cor",  "Bacteria",                                1L, 2L,     2L,        5L,
    "cor",  "Enterobacterales",                        1L, 1L,     1L,        4L,
    "cor",  "Gram-negative bacilli, not Enterobacterales", 0L, 1L, 1L,       1L,
    "cor",  "Non-fermenting Gram-negative bacilli",    0L, 1L,     1L,        1L,
    "mrsa", "Gram-positive",                           1L, 2L,     2L,        2L,
    "mrsa", "Facultatively anaerobic",                 1L, 2L,     2L,        2L,
    "mrsa", "Bacteria",                                1L, 2L,     2L,        2L,
    "mrsa", "Gram-positive cocci",                     1L, 2L,     2L,        2L,
    "vre",  "Gram-positive",                           1L, 2L,     2L,        4L,
    "vre",  "Facultatively anaerobic",                 1L, 2L,     2L,        4L,
    "vre",  "Bacteria",                                1L, 2L,     2L,        4L,
    "vre",  "Gram-positive cocci",                     1L, 2L,     2L,        4L)
  # The rate counts the 3GCR results of Staphylococcus aureus and
  # Acinetobacter baumannii, a category the list does not apply to them, in
  # the rows above them, while the Tested share leaves them out, so that the
  # rows A. baumannii alone gives the 3GCR block have a rate and no Tested
  # share, and Streptococcus agalactiae, to which the list does not apply
  # VRE, out of the Gram-positive cocci's. A parent row counts an infection
  # once however many of its infectious agents it holds (form 15).
  # Carbapenem resistance orders the Bacteria's children by its own rate.
  expect_equal(as.character(r$abr), expected$abr)
  expect_equal(r$group, expected$group)
  expect_equal(r$n, expected$n)
  expect_equal(r$total, expected$total)
  expect_equal(r$tested_n, expected$tested_n)
  expect_equal(r$tested_total, expected$tested_total)
  expect_equal(r$pooled, r$n / r$total * 100)
  expect_equal(r$tested_pooled,
               ifelse(r$tested_total > 0L, r$tested_n / r$tested_total * 100,
                      NA_real_))
  ci <- neoipc_wilson_ci(2, 3)
  car <- r[r$abr == "car" & r$group == "Bacteria", ]
  expect_equal(c(car$ci_lower, car$ci_upper), c(ci$lower, ci$upper) * 100)
  ci <- neoipc_wilson_ci(3, 5)
  expect_equal(c(car$tested_ci_lower, car$tested_ci_upper),
               c(ci$lower, ci$upper) * 100)
  expect_false(any(r$group == "Total"))

  r <- get_infectious_agent_resistance_rate_table(
    resistance_ds, use_cache = FALSE, include_quartiles = FALSE,
    rows = "ontology")
  gcr <- r[r$abr == "3gcr", ]
  expect_equal(
    gcr$group,
    c("Bacteria", "Pseudomonadati", "Pseudomonadota", "Gammaproteobacteria",
      "Enterobacterales", "Enterobacteriaceae", "Escherichia",
      "Escherichia coli", "Klebsiella", "Klebsiella pneumoniae",
      "Pseudomonadales"))
  # A. baumannii's 3GCR result: a rate, and no Tested share.
  pseudomonadales <- gcr[gcr$group == "Pseudomonadales", ]
  expect_equal(
    unlist(pseudomonadales[c("n", "total", "tested_n", "tested_total")],
           use.names = FALSE),
    c(1L, 1L, 0L, 0L))
  expect_true(is.na(pseudomonadales$tested_pooled))
  # Klebsiella pneumoniae, which both slots of form 2 name, counts once:
  # resistant in form 2, not resistant in form 15, untested in form 17.
  pneumoniae <- gcr[gcr$group == "Klebsiella pneumoniae", ]
  expect_equal(
    unlist(pneumoniae[c("n", "total", "tested_n", "tested_total")],
           use.names = FALSE),
    c(1L, 2L, 2L, 3L))
  vre <- r[r$abr == "vre", ]
  expect_equal(
    vre$group[8:10],
    c("Enterococcus faecalis", "Enterococcus faecium", "Enterococcus n.o.s."))
  expect_equal(vre$n[8:10], c(1L, 0L, 0L))
  expect_equal(vre$total[8:10], c(1L, 0L, 1L))
  expect_equal(vre$pooled[8:10], c(100, NA, 0))
  expect_equal(vre$tested_total[8:10], c(2L, 1L, 1L))
})

test_that("the completeness of antimicrobial susceptibility testing counts each detection once, a blank as undocumented, and the conditional rows over the detections recorded resistant", {
  r <- get_resistance_test_rate_table(resistance_ds, use_cache = FALSE,
                                      include_quartiles = FALSE)

  expect_s3_class(r, "neoipcr_tbl_rtr")
  expect_equal(
    paste(r$abr, r$cond),
    c("3gcr routine", "car routine", "car if_3gcr", "cor routine",
      "cor if_3gcr&car", "mrsa routine", "vre routine"))
  # 3GCR: forms 1, 2, and 10, and both of form 15, tested, and form 17 not;
  # the 3GCR results of Staphylococcus aureus and Acinetobacter baumannii, a
  # category the list does not apply to them, and the code the list lacks
  # count on neither side. Carbapenem
  # resistance: blank in forms 1, 15 (K. pneumoniae), and 17. Colistin:
  # "Not tested" in form 1. MRSA: "Not listed" blank, and "Unidentifiable",
  # to which the list applies no category, left out. VRE: "Not tested" in
  # form 5, blank in forms 8 and 10.
  expect_equal(r$n, c(5L, 4L, 3L, 3L, 2L, 2L, 2L))
  expect_equal(r$total, c(6L, 7L, 4L, 7L, 2L, 3L, 5L))
  expect_equal(r$pooled, r$n / r$total * 100)
  ci <- neoipc_wilson_ci(4, 7)
  expect_equal(c(r$ci_lower[2], r$ci_upper[2]), c(ci$lower, ci$upper) * 100)
  # The conditional rows hold only the detections recorded resistant to 3GCR,
  # and for colistin also to carbapenems: Acinetobacter baumannii, to which
  # the list does not apply 3GCR, counts in the plain rows alone.
  r <- get_resistance_test_rate_table(resistance_ds, use_cache = FALSE)
  expect_equal(
    names(r),
    c("abr", "cond", "n", "total", "pooled", "ci_lower", "ci_upper", "q1",
      "q2", "q3", "q1_ci_lower", "q1_ci_upper", "q2_ci_lower", "q2_ci_upper",
      "q3_ci_lower", "q3_ci_upper", "quartile_departments"))
  expect_s3_class(r, "neoipcr_tbl_rtr_ref")
})

test_that("a department leaves a category's density quartiles and pooled figures where none of its detections the category applies to has a result", {
  ds <- make_resistance_quartile_test_ds()
  r <- get_abr_infection_rate_table(ds, use_cache = FALSE)
  row <- function(abr, group) r[r$abr == abr & r$group == group, ]

  # 3GCR: departments 1-5 and 8 enter, 1 and 8 at 0; 6 has fewer than 50
  # patient-days and stays in the pooled density, while 7, which recorded no
  # 3GCR result for its Escherichia coli, leaves it with its 100 patient-days.
  total <- row("3gcr", "Total")
  expect_equal(total$n, 14L)
  expect_equal(total$total, 640L)
  expect_equal(total$quartile_departments, 6L)
  expect_equal(c(total$q1, total$q2, total$q3), c(2.5, 15, 27.5))
  expect_equal(
    total[c("q1_ci_lower", "q1_ci_upper", "q2_ci_lower", "q2_ci_upper",
            "q3_ci_lower", "q3_ci_upper")],
    bootstrap_quantile_ci(c(0L, 1L, 2L, 3L, 4L, 0L), rep(100L, 6L),
                          type = "poisson", multiplier = 1000),
    ignore_attr = TRUE)
  entero <- row("3gcr", "Enterobacterales")
  expect_equal(entero$quartile_departments, 6L)
  expect_equal(entero$total, 640L)
  expect_equal(c(entero$q1, entero$q2, entero$q3), c(2.5, 15, 27.5))
  # Carbapenem resistance applies to every department's E. coli, whose
  # results are blank; department 8, without such detections, alone enters,
  # its 100 patient-days alone counting in the pooled density.
  expect_equal(row("car", "Total")$quartile_departments, 1L)
  expect_equal(row("car", "Total")$total, 100L)
  # MRSA: department 8's S. aureus has no result, and the departments without
  # such detections enter at 0, so that the pooled rate of 0 shows none.
  mrsa <- row("mrsa", "Total")
  expect_equal(mrsa$quartile_departments, 6L)
  expect_true(all(is.na(c(mrsa$q1, mrsa$q2, mrsa$q3, mrsa$q1_ci_lower))))
})

test_that("a department leaves a density row's quartiles and pooled figures by its testing of the row's own infectious agents, and enters at 0 without them", {
  # 3 departments of 100 patient-days, each infection a sepsis:
  #   1. Escherichia coli (1807), 3GCR resistant, and Klebsiella pneumoniae
  #      (390), 3GCR blank;
  #   2. E. coli, 3GCR not resistant;
  #   3. "Not listed" (0), 3GCR blank, its only detection.
  ds <- make_sepsis_findings_test_ds(
    tibble::tribble(
      ~form, ~pathogen_key, ~`3gcr`,
         1L,         1807L,   "yes",
         2L,          390L,      NA,
         3L,         1807L,    "no",
         4L,            0L,      NA),
    department_key = c(1L, 1L, 2L, 3L))
  r <- get_abr_infection_rate_table(ds, use_cache = FALSE, rows = "ontology")
  row <- function(group) r[r$abr == "3gcr" & r$group == group, ]
  figures <- function(row) c(row$n, row$total, row$quartile_departments)

  # Department 1 tested its E. coli, so it enters E. coli's rows and their
  # parents; department 3 has no E. coli and enters at 0.
  expect_equal(figures(row("Escherichia coli")), c(1L, 300L, 3L))
  expect_equal(figures(row("Enterobacterales")), c(1L, 300L, 3L))
  # Department 1 tested none of its K. pneumoniae, so it leaves the rows of
  # Klebsiella, quartiles and pooled density alike, which departments 2 and 3,
  # without K. pneumoniae, enter at 0.
  ci <- neoipc_poisson_ci(0, 200, multiplier = 1000)
  for (group in c("Klebsiella", "Klebsiella pneumoniae")) {
    k <- row(group)
    expect_equal(figures(k), c(0L, 200L, 2L), info = group)
    expect_equal(k$pooled, 0, info = group)
    expect_equal(c(k$ci_lower, k$ci_upper), c(ci$lower, ci$upper),
                 info = group)
  }
  # The Total tests all of a department's detections to which 3GCR applies:
  # department 3's "Not listed" has no result, so it leaves the Total, and
  # only the Total.
  expect_equal(figures(row("Total")), c(1L, 200L, 2L))

  r <- get_abr_infection_rate_table(ds, use_cache = FALSE, rows = "groups")
  gcr <- r[r$abr == "3gcr", ]
  expect_equal(figures(gcr[gcr$group == "Total", ]), c(1L, 200L, 2L))
  expect_equal(figures(gcr[gcr$group == "Enterobacterales", ]),
               c(1L, 300L, 3L))
})

test_that("the resistance rates per infectious agent and the testing's completeness take the departments with 5 infections or detections in a row's denominator", {
  ds <- make_resistance_quartile_test_ds()

  # Departments 1-5 have 5 tested infections each, 0 to 4 resistant; 6 has 4,
  # and 7 none tested.
  r <- get_infectious_agent_resistance_rate_table(ds, use_cache = FALSE)
  entero <- r[r$abr == "3gcr" & r$group == "Enterobacterales", ]
  expect_equal(entero$pooled, 14 / 29 * 100)
  expect_equal(entero$quartile_departments, 5L)
  expect_equal(c(entero$q1, entero$q2, entero$q3), c(20, 40, 60))
  expect_equal(
    entero[c("q1_ci_lower", "q1_ci_upper", "q2_ci_lower", "q2_ci_upper",
             "q3_ci_lower", "q3_ci_upper")],
    bootstrap_quantile_ci(0:4, rep(5L, 5L), type = "binomial",
                          multiplier = 100),
    ignore_attr = TRUE)
  # The Tested share has no quartiles.
  expect_equal(entero$tested_pooled, 29 / 34 * 100)
  expect_false(any(grepl("^tested_q", names(r))))

  # Department 7 enters the 3GCR testing at 0, with 5 detections and no
  # result; department 6, with 4, does not.
  r <- get_resistance_test_rate_table(ds, use_cache = FALSE)
  gcr <- r[r$abr == "3gcr" & r$cond == "routine", ]
  expect_equal(gcr$pooled, 29 / 34 * 100)
  expect_equal(gcr$quartile_departments, 6L)
  expect_equal(c(gcr$q1, gcr$q2, gcr$q3), c(100, 100, 100))
  expect_equal(
    gcr$q1_ci_lower,
    bootstrap_quantile_ci(c(5L, 5L, 5L, 5L, 5L, 0L), rep(5L, 6L),
                          type = "binomial", multiplier = 100)$q1_ci_lower)
  # No department has 5 detections recorded 3GCR resistant.
  conditional <- r[r$abr == "car" & r$cond == "if_3gcr", ]
  expect_equal(conditional$total, 14L)
  expect_equal(conditional$quartile_departments, 0L)
})

# --- The rows a dataset has ---------------------------------------------------

test_that("a resistance block has the rows on the paths of the infectious agents the list applies its category to that lie at or above a detection it applies to or with a result in it", {
  # The department's only 3GCR result: Staphylococcus aureus (934) recorded
  # resistant, a category the list does not apply to it. Of its path, the
  # 3GCR block has the rows that lie on the paths of the infectious agents
  # the list applies 3GCR to: the Bacteria, and over the reporting groups the
  # facultative anaerobes, but not the Gram-positive bacteria, to none of
  # which the list applies it.
  aureus <- tibble::tibble(form = 1L, pathogen_key = 934L, `3gcr` = "yes")
  coli <- tibble::tibble(form = 2L, pathogen_key = 1807L, `3gcr` = "no")
  alone <- make_sepsis_findings_test_ds(aureus)
  beside <- make_sepsis_findings_test_ds(dplyr::bind_rows(aureus, coli))
  expected <- list(
    groups = c("oxygen_requirement|facultative-anaerobic", "bacteria"),
    ontology = "LPSN|domain/bacteria")
  block <- function(t) t[t$abr == "3gcr" & !is.na(t$node_id), ]

  for (rows in names(expected)) {
    tables <- function(ds) list(
      density = block(get_abr_infection_rate_table(
        ds, use_cache = FALSE, include_quartiles = FALSE, rows = rows)),
      rates = block(get_infectious_agent_resistance_rate_table(
        ds, use_cache = FALSE, include_quartiles = FALSE, rows = rows)))
    ids <- expected[[rows]]
    ones <- rep(1L, length(ids))

    t <- tables(alone)
    expect_identical(t$density$node_id, ids, label = rows)
    expect_identical(t$density$n, ones, label = rows)
    expect_true(all(t$density$total == 100L), label = rows)
    expect_identical(t$rates$node_id, ids, label = rows)
    expect_identical(t$rates$n, ones, label = rows)
    expect_identical(t$rates$total, ones, label = rows)
    expect_equal(t$rates$pooled, rep(100, length(ids)), label = rows)
    # The Tested share takes the infectious agents the list applies 3GCR to
    # alone, none here.
    expect_identical(t$rates$tested_n, ones * 0L, label = rows)
    expect_identical(t$rates$tested_total, ones * 0L, label = rows)
    expect_true(all(is.na(t$rates$tested_pooled)), label = rows)

    # A susceptible Escherichia coli (1807) beside it adds its own rows and
    # leaves the infections recorded resistant on these as they are.
    t <- tables(beside)
    density <- t$density[match(ids, t$density$node_id), ]
    expect_identical(density$n, ones, label = rows)
    rates <- t$rates[match(ids, t$rates$node_id), ]
    expect_identical(rates$n, ones, label = rows)
    expect_identical(rates$total, ones * 2L, label = rows)
    expect_identical(rates$tested_n, ones, label = rows)
    expect_identical(rates$tested_total, ones, label = rows)
    expect_true(all(nodes_of_only(rows, 1807L, 934L) %in% t$density$node_id),
                label = rows)
  }
})

test_that("a residual row counts the infectious agents recorded at a node with nodes beneath it in the full ontology, whatever else the dataset holds", {
  # Sepsis with the genus Staphylococcus (481), recorded 3GCR resistant, a
  # category the list applies to no staphylococcus; Escherichia coli (1807),
  # not 3GCR, so that the department enters the 3GCR block's rows above it;
  # and the genus Enterococcus (503), not VRE. No infectious agent of the
  # dataset is recorded beneath either genus, and E. coli, a species, has no
  # node beneath it.
  ds <- make_sepsis_findings_test_ds(tibble::tibble(
    form = 1:3,
    pathogen_key = c(481L, 1807L, 503L),
    `3gcr` = c("yes", "no", NA),
    vre = c(NA, NA, "no")))
  residual <- function(t) t[endsWith(dplyr::coalesce(t$node_id, ""), "~n.o.s."), ]

  detected <- get_infectious_agent_detection_rate_per_agent_table(
    ds, use_cache = FALSE, include_quartiles = FALSE, rows = "ontology")
  r <- residual(detected)
  expect_setequal(r$node_id, c("LPSN|genus/staphylococcus~n.o.s.",
                               "LPSN|genus/enterococcus~n.o.s."))
  r <- r[order(r$node_id), ]
  expect_identical(r$parent_id,
                   c("LPSN|genus/enterococcus", "LPSN|genus/staphylococcus"))
  expect_identical(r$group, c("Enterococcus n.o.s.", "Staphylococcus n.o.s."))
  expect_identical(r$n, c(1L, 1L))
  expect_identical(r$total, c(3L, 3L))
  genus <- detected[detected$node_id %in% r$parent_id, ]
  expect_identical(r$level, genus$level[match(r$parent_id, genus$node_id)] + 1L)
  # The reporting groups have no residual rows.
  expect_equal(nrow(residual(get_infectious_agent_detection_rate_per_agent_table(
    ds, use_cache = FALSE, include_quartiles = FALSE))), 0L)

  # In a resistance block, the genus Enterococcus has a residual row, its
  # species being on the paths of the infectious agents the list applies VRE
  # to; the genus Staphylococcus, on none of the paths of those it applies
  # 3GCR to, has neither a row nor a residual row in the 3GCR block, and its
  # 3GCR result counts in the Bacteria row.
  density <- get_abr_infection_rate_table(
    ds, use_cache = FALSE, include_quartiles = FALSE, rows = "ontology")
  rates <- get_infectious_agent_resistance_rate_table(
    ds, use_cache = FALSE, include_quartiles = FALSE, rows = "ontology")
  vre <- residual(density[density$abr == "vre", ])
  expect_identical(vre$node_id, "LPSN|genus/enterococcus~n.o.s.")
  expect_identical(vre$n, 0L)
  vre <- residual(rates[rates$abr == "vre", ])
  expect_identical(vre$node_id, "LPSN|genus/enterococcus~n.o.s.")
  expect_identical(c(vre$n, vre$total, vre$tested_n, vre$tested_total),
                   c(0L, 1L, 1L, 1L))
  for (t in list(density, rates)) {
    gcr <- t[t$abr == "3gcr", ]
    expect_false(any(grepl("staphylococc", gcr$node_id)))
    expect_equal(nrow(residual(gcr)), 0L)
    expect_identical(gcr$n[gcr$node_id %in% "LPSN|domain/bacteria"], 1L)
  }
})

test_that("each version of the resistance tables is a table of its own, in the cache and in a calculated dataset", {
  ds <- make_resistance_calc_test_ds()
  for (build in list(get_abr_infection_rate_table,
                     get_infectious_agent_resistance_rate_table)) {
    groups <- build(ds, include_quartiles = FALSE)
    ontology <- build(ds, include_quartiles = FALSE, rows = "ontology")
    expect_false(identical(groups$node_id, ontology$node_id))
    expect_identical(build(ds, include_quartiles = FALSE), groups)
    expect_error(build(ds, rows = "species"), class = "rlang_error")
  }

  # The fixture's findings hold a code the list lacks.
  expect_warning(
    calculated <- calculate_department_data(ds, use_cache = FALSE),
    class = "neoipcr_unknown_infectious_agent_code")
  expect_identical(
    get_abr_infection_rate_table(calculated, include_quartiles = FALSE,
                                 rows = "ontology"),
    calculated$abr_infection_rate_ontology_table)
  expect_identical(
    get_infectious_agent_resistance_rate_table(
      calculated, include_quartiles = FALSE, rows = "ontology"),
    calculated$infectious_agent_resistance_rate_ontology_table)
  expect_identical(
    get_infectious_agent_resistance_rate_table(
      calculated, include_quartiles = FALSE),
    calculated$infectious_agent_resistance_rate_table)
})

test_that("the secondary-BSI table shows each type's share of infections followed up, with its counts", {
  ds <- make_infection_calc_test_ds(
    forms = tibble::tibble(
      event_type_key = c("hap", "hap", "hap", "nec"),
      sec_bsi        = c("1", "0", "-1", "-1")),
    findings = tibble::tibble(
      form = 1L, secondary_bsi = TRUE, pathogen_key = 1L))

  r <- get_secondary_bsi_rate_table(
    ds, use_cache = FALSE, include_quartiles = FALSE)

  hap <- r[r$event_type_key == "hap", ]
  expect_equal(hap$n, 1L)
  expect_equal(hap$pooled, 50)
  expect_equal(hap$followup_n, 2L)
  expect_equal(hap$total_n, 3L)
  expect_equal(hap$followup_pooled, 200 / 3)
  nec <- r[r$event_type_key == "nec", ]
  expect_equal(nec$followup_n, 0L)
  expect_equal(nec$total_n, 1L)
  expect_equal(nec$followup_pooled, 0)
  ssi <- r[r$event_type_key == "ssi", ]
  expect_equal(ssi$total_n, 0L)
})

test_that("the reference secondary-BSI table gives the quartiles of the departments' follow-up shares", {
  # Departments 1-5 each have 5 pneumonias, 5 to 1 of them followed up;
  # department 6 has 4, none followed up, too few to enter the quartiles.
  shares <- tibble::tibble(
    department_key = c(rep(1:5, each = 5), rep(6L, 4)),
    sec_bsi        = c(
      unlist(lapply(5:1, \(k) c(rep("0", k), rep("-1", 5 - k)))),
      rep("-1", 4)))
  ds <- make_infection_calc_test_ds(
    forms = dplyr::mutate(shares, event_type_key = "hap"))

  r <- get_secondary_bsi_rate_table(ds, use_cache = TRUE)
  hap <- r[r$event_type_key == "hap", ]
  expect_equal(hap$followup_pooled, 15 / 29 * 100)
  expect_equal(hap$followup_q1, 40)
  expect_equal(hap$followup_q2, 60)
  expect_equal(hap$followup_q3, 80)
  # A table without quartiles leaves those of the follow-up shares out too.
  expect_false(any(c("followup_q1", "followup_q2", "followup_q3") %in% names(
    get_secondary_bsi_rate_table(ds, use_cache = TRUE, include_quartiles = FALSE))))

  # With 4 departments of at least 5 pneumonias there are no quartiles.
  ds <- make_infection_calc_test_ds(
    forms = dplyr::mutate(
      dplyr::filter(shares, .data$department_key != 5L),
      event_type_key = "hap",
      department_key = dplyr::if_else(.data$department_key == 6L, 5L,
                                      .data$department_key)))
  r <- get_secondary_bsi_rate_table(ds, use_cache = FALSE)
  hap <- r[r$event_type_key == "hap", ]
  expect_true(all(is.na(c(hap$followup_q1, hap$followup_q2, hap$followup_q3))))
})

test_that("the secondary-BSI rate's quartiles take only the departments that followed up", {
  # Departments 1-4 each followed up 2 NECs, both with a secondary BSI;
  # department 5 followed up none of its 2, so 4 departments remain, too few
  # for quartiles, although the gate would pass for 5.
  ds <- make_infection_calc_test_ds(
    forms = tibble::tibble(
      event_type_key = "nec",
      department_key = rep(1:5, each = 2),
      sec_bsi        = c(rep("1", 8), "-1", "-1")),
    findings = tibble::tibble(
      form = 1:8, secondary_bsi = TRUE, pathogen_key = 1L))

  r <- get_secondary_bsi_rate_table(ds, use_cache = FALSE)
  nec <- r[r$event_type_key == "nec", ]

  expect_equal(nec$n, 8L)
  expect_equal(nec$pooled, 100)
  expect_true(all(is.na(c(nec$q1, nec$q2, nec$q3))))
})

# --- The quartile rule and its minimum, over every table's denominator ---

test_that("the incidence densities hold a row of every type for every department, at 0 without the type's infections", {
  # Six departments: department 1 has one sepsis, one NEC and one pneumonia
  # in 100 patient-days, department 2 a sepsis in 100, department 3 a sepsis
  # in 200, departments 4-5 nothing in 100 each, department 6 nothing in 40.
  ds <- make_infection_calc_test_ds(
    forms = tibble::tibble(
      event_type_key = c("bsi", "nec", "hap", "bsi", "bsi"),
      department_key = c(1L, 1L, 1L, 2L, 3L)),
    patient_days = c(100L, 100L, 200L, 100L, 100L, 40L),
    n_departments = 6L)

  r <- neoipcr:::get_incidence_density_rates(
    ds, group_cols = "enrollment_department_key", use_cache = FALSE)
  expect_false(any(is.na(r$inf)))
  expect_equal(nrow(r), 6L * 9L)
  row5 <- r[r$enrollment_department_key == 5L, ]
  expect_equal(as.character(row5$inf),
               c("bsi", "bsi_recognized", "bsi_commensal", "bsi_clinical",
                 "hap", "nec", "nec_surgical", "nec_medical", "si"))
  expect_equal(row5$n, rep(0L, 9L))

  t <- get_incidence_density_rate_table(ds, use_cache = FALSE)
  expect_equal(as.character(t$inf),
               c("si", "bsi", "bsi_recognized", "bsi_commensal",
                 "bsi_clinical", "hap", "nec", "nec_surgical",
                 "nec_medical"))
  # Every department with 50 patient-days enters every type's quartiles, the
  # departments without infections at 0. Their counts here leave the gate
  # unmet - the median denominator, 100 patient-days, does not exceed the
  # denominator in which the pooled rate gives one event - so the quartiles
  # stay NA although the five departments enter.
  bsi <- t[t$inf == "bsi", ]
  expect_equal(bsi$quartile_departments, 5L)
  expect_true(all(is.na(c(bsi$q1, bsi$q2, bsi$q3))))
  # Department 6 stays in the pooled rate, below the minimum for the
  # quartiles.
  expect_equal(bsi$pooled, 3 / 640 * 1000)

  # Nine sepses pass the gate: the median of the departments' patient-days,
  # 100, exceeds the 60 patient-days in which the pooled rate gives one
  # event; the sepsis rates 20, 20, 20, 20, 0 give the quartiles 20, 20, 20,
  # and the fixture's sepsis on department 6 enters the pooled rate only,
  # below the minimum of 50 patient-days.
  ds <- make_risk_time_test_ds(
    n_dep = 6L,
    patient_days = c(100L, 100L, 100L, 100L, 100L, 40L),
    extra_forms = rep("bsi", 8),
    extra_departments = rep(1:4, each = 2))
  t <- get_incidence_density_rate_table(ds, use_cache = FALSE)
  bsi <- t[t$inf == "bsi", ]
  expect_equal(bsi$quartile_departments, 5L)
  expect_equal(bsi$q1, 20)
  expect_equal(bsi$q2, 20)
  expect_equal(bsi$q3, 20)
  expect_false(is.na(bsi$q3_ci_lower))
})

test_that("a department without days of a device leaves that device's quartiles, count, and gate", {
  # Six departments with a stay each, one sepsis on a CVC day: departments
  # 1-5 have CVC days (150, 100, 50, 50, 20), department 6 none. The
  # quartiles take departments 1-4 at 6.67, 0, 0, 0; department 5 leaves
  # with 20 CVC days, below the minimum of 50, department 6 without CVC days;
  # both stay in the pooled rate.
  ds <- make_risk_time_test_ds(
    n_dep = 6L,
    patient_days = c(100L, 100L, 100L, 100L, 20L, 100L),
    extra_forms = "bsi")
  # The fixture's sepsis on department 6 names no device; only the extra
  # sepsis on department 1 is on a CVC.
  ds$sepsisData$dev_ass <- factor(
    c("0", "1"), levels = c("0", "1", "2"))
  ds$surveillanceEndData <- ds$surveillanceEndData |>
    dplyr::mutate(
      cvc_days = c(150L, 100L, 50L, 50L, 20L, 0L))

  t <- get_dev_ass_incidence_density_rate_table(ds, use_cache = FALSE)
  cvc <- t[t$dev == "cvc", ]
  expect_equal(cvc$n, 1L)
  # The pooled denominator is every department's CVC days, department 5's 20
  # and department 6's none included.
  expect_equal(cvc$pooled, 1000 / 370)
  # Four departments enter with at least 50 CVC days - department 5 leaves
  # below the minimum, department 6 without CVC days - and the quartiles
  # stay NA although they would be 6.67, 0, 0, 0, since the gate's median
  # denominator, 75, does not exceed the 370 device-days in which the
  # pooled rate gives one event.
  expect_equal(cvc$quartile_departments, 4L)
  expect_true(all(is.na(c(cvc$q1, cvc$q2, cvc$q3))))
  expect_true(is.na(cvc$q1_ci_lower))
  # A device whose days no department reaches the minimum with shows only
  # its pooled rate.
  pvc <- t[t$dev == "pvc", ]
  expect_equal(pvc$quartile_departments, 0L)
  expect_true(all(is.na(c(pvc$q1, pvc$q2, pvc$q3))))
})

test_that("the utilization table's quartiles take the departments that used none of a substance, at 0", {
  # Five departments of 100 patient-days, entries of 2 to 5 substance-days in
  # departments 1-4: department 5 used none and enters at 0.
  ds <- make_risk_time_test_ds(
    n_dep = 5L, patient_days = rep(100L, 5L),
    entry_departments = 1:4, entry_days = 3L)
  ds$substanceDays <- ds$substanceDays |>
    dplyr::mutate(days = c(2L, 3L, 4L, 5L))

  t <- get_antibiotic_utilization_table(ds, use_cache = FALSE)
  row <- t[t$row_type == "substance" & t$row_id == "J01CA04", ]
  expect_equal(row$n, 14L)
  expect_equal(row$pooled, 28)
  expect_equal(row$quartile_departments, 5L)
  expect_equal(row$q1, 20)
  expect_equal(row$q2, 30)
  expect_equal(row$q3, 40)
  # The quartiles' intervals are the order-statistic ones on the entering
  # departments' rates 0, 20, 30, 40 and 50 per 1000: of five departments,
  # Q1's lower rank does not exist, Q2's ranks on neither side exist, and
  # Q3's upper rank would be the highest department alone, so those sides
  # stand open; Q1 closes at the departments' fourth rate, 40, and Q3 at
  # their second, 20.
  expect_true(is.na(row$q1_ci_lower))
  expect_equal(row$q1_ci_upper, 40)
  expect_true(is.na(row$q2_ci_lower))
  expect_true(is.na(row$q2_ci_upper))
  expect_equal(row$q3_ci_lower, 20)
  expect_true(is.na(row$q3_ci_upper))
})

test_that("the utilization table keeps a substance whose entries have no days, at 0 without interval", {
  # J01CA04 entered on the five departments' surveillance ends with no days
  # on any entry: it keeps its row and its group's, both at 0, so the table
  # shows what was entered without days rather than dropping it. Neither
  # row has an interval: a reference's pooled 0 carries its rate and no
  # interval (API design §13.1.4 item 2). The fixture's antibiotic carries
  # no ATC5 group, so its group row is the group of no code.
  ds <- make_risk_time_test_ds(
    n_dep = 5L, patient_days = 100L,
    entry_departments = 1:5, entry_days = NA_integer_)
  t <- get_antibiotic_utilization_table(ds, use_cache = FALSE)
  row <- t[t$row_type == "substance", ]
  expect_equal(row$row_id, "J01CA04")
  expect_equal(row$n, 0L)
  expect_equal(row$pooled, 0)
  expect_true(is.na(row$ci_lower))
  expect_true(is.na(row$ci_upper))
  group <- t[t$row_type == "atc5", ]
  expect_true(is.na(group$row_id))
  expect_equal(group$n, 0L)
  expect_equal(group$pooled, 0)
  expect_true(is.na(group$ci_lower))
  expect_true(is.na(group$ci_upper))
})

test_that("the department edition keeps the interval of a substance whose entries have no days", {
  # The same fixture as the reference test above: five departments of 100
  # patient-days each, entries recording no days. A department's own table
  # keeps its intervals, and its 0 keeps its interval (§13.1.3): the zero
  # days leave no design effect to estimate, the substance's row then takes
  # Clopper-Pearson on Kish's effective number of the dataset's patients -
  # the five patients of 100 patient-days each, 500^2 over 5 * 100^2 = 5 -
  # with its lower bound at 0, and the group row takes the gamma interval
  # on Kish's effective number of the patients, as its substances take
  # theirs.
  ds <- make_risk_time_test_ds(
    n_dep = 5L, patient_days = 100L,
    entry_departments = 1:5, entry_days = NA_integer_)
  t <- get_antibiotic_utilization_table(ds, use_cache = FALSE,
    include_quartiles = FALSE)
  row <- t[t$row_type == "substance", ]
  expect_equal(row$n, 0L)
  expect_equal(row$pooled, 0)
  expect_equal(row$ci_lower, 0)
  expect_equal(row$ci_upper, stats::qbeta(0.975, 1, 5) * 1000)
  group <- t[t$row_type == "atc5", ]
  expect_equal(group$ci_lower, 0)
  expect_equal(group$ci_upper, stats::qgamma(0.975, 1) / 5 * 1000)
})

test_that("the utilization table marks a substance of no AWaRe category, and its group row carries the quartiles", {
  # J01MA17, which the fixture's metadata gives no AWaRe category and no
  # ATC5 group: 3 days on each of five departments of 100 patient-days.
  # Its row names the category it does not have, and the group row of no
  # code stands in the quartiles like any other group's.
  ds <- make_risk_time_test_ds(
    n_dep = 5L, patient_days = 100L,
    entry_departments = 1:5, entry_days = 3L, substance_code = "J01MA17")
  t <- get_antibiotic_utilization_table(ds, use_cache = FALSE)
  expect_equal(as.character(t$aware[t$row_type == "substance"]), "nc")
  group <- t[t$row_type == "atc5", ]
  expect_true(is.na(group$row_id))
  expect_equal(group$n, 15L)
  expect_equal(group$quartile_departments, 5L)
  # The same days make the risk time's unclassified substance-days, which
  # give the usage density table its Not classified row.
  udr <- get_usage_density_rate_table(ds, use_cache = FALSE,
    include_quartiles = FALSE)
  expect_equal(udr$n[udr$factor == "nc"], 15L)
})

test_that("the secondary-BSI quartiles take each row's followed-up infections as denominator and count", {
  # Five departments of 7 followed-up SSIs each, 2 with a secondary BSI;
  # department 3 has 8; department 6 has 2, none followed up, below the
  # minimum either way; department 7 has 6, none followed up, which the
  # followed-up denominator keeps out. Were the infections the minimum and
  # the share's denominator, it would enter, the six shares would be 0, 25
  # and four of 28.57, and q1 would read 25.89 while q2 and q3 stay at 2/7,
  # so the quartile_departments of 6 and the q1 assertions are what catch
  # that regression. As it is, departments 1-5 enter, departments 6 and 7
  # leave, and the quartiles are those of the shares 2/7 and 2/8.
  sec <- c(rep("0", 5), rep("1", 2),
           rep("0", 5), rep("1", 2),
           rep("0", 6), rep("1", 2),
           rep("0", 5), rep("1", 2),
           rep("0", 5), rep("1", 2),
           rep("-1", 2),
           rep("-1", 6))
  dept <- c(rep(1L, 7), rep(2L, 7), rep(3L, 8), rep(4L, 7), rep(5L, 7),
            rep(6L, 2), rep(7L, 6))
  ds <- make_infection_calc_test_ds(
    forms = tibble::tibble(
      event_type_key = rep("ssi", length(dept)),
      department_key = dept,
      sec_bsi = sec),
    findings = tibble::tibble(
      # The findings' rows become the fixture's infections, in the forms'
      # order, after its admission and surveillance-end events.
      form = which(sec == "1"),
      secondary_bsi = TRUE,
      pathogen_key = rep(1L, sum(sec == "1"))))

  r <- get_secondary_bsi_rate_table(ds, use_cache = FALSE)
  ssi <- r[r$event_type_key == "ssi", ]
  # 10 secondary BSIs of the 36 followed-up infections, department 6's and
  # 7's unfollowed-up ones excluded from both sides of the rate.
  expect_equal(ssi$n, 10L)
  expect_equal(ssi$followup_n, 36L)
  expect_equal(ssi$pooled, 10 / 36 * 100)
  expect_equal(ssi$quartile_departments, 5L)
  expect_equal(ssi$q1, 2 / 7 * 100)
  expect_equal(ssi$q2, 2 / 7 * 100)
  expect_equal(ssi$q3, 2 / 7 * 100)
  expect_false(is.na(ssi$q1_ci_lower))
})

test_that("the usage-density table gives the not-classified category its own row", {
  ds <- make_risk_time_test_ds(
    n_dep = 2L, patient_days = c(100L, 100L),
    entry_rows = tibble::tibble(
      event_key = c(3L, 4L),
      substance_code = c("J01MA17", "J01CA04"),
      days = c(2L, 3L)))
  t <- get_usage_density_rate_table(ds, use_cache = FALSE,
                                    include_quartiles = FALSE)
  expect_true("nc" %in% as.character(t$factor))
  nc <- t[t$factor == "nc", ]
  expect_equal(nc$n, 2L)
  expect_equal(nc$pooled, 1)
  # The other entry, of a classified substance, reaches its own row.
  expect_equal(t$n[t$factor == "a"], 3L)
})

test_that("on a stay split across departments, the departments' infection counts sum to the incidence density tables' pooled rows", {
  # make_split_department_calc_ds(): one stay of 100 patient-days enrolled
  # in department 2, its patient record in department 1, its sepsis
  # recorded at department 3's desk; the sepsis form answers the infection
  # as device-associated on a central venous catheter, and the
  # surveillance end holds 3 CVC days. Hand-derived over the stay side:
  # one sepsis, no NEC and no pneumonia, so sepsis and the
  # severe-infection composite count 1 in the stay's 100 patient-days and
  # NEC and pneumonia 0; the CVC counts that one infection in its 3 days.
  ds <- make_split_department_calc_ds()

  grouped <- neoipcr:::get_incidence_density_rates(
    ds, group_cols = "enrollment_department_key", use_cache = FALSE)
  # The drift lands on the stay side exactly once: department 2 holds the
  # only departmental row, neither the patient record's department 1 nor
  # the recording desk's department 3, and the nine type and kind rows of
  # that one department are all the grid holds. The sepsis names code 1,
  # Azorhizobium caulinodans, which the list carries unflagged, so the
  # recognized-pathogen row carries the one infection.
  expect_equal(unique(grouped$enrollment_department_key), 2L)
  expect_equal(nrow(grouped), 9L)
  expect_equal(as.character(grouped$inf),
               c("bsi", "bsi_recognized", "bsi_commensal", "bsi_clinical",
                 "hap", "nec", "nec_surgical", "nec_medical", "si"))
  expect_equal(grouped$n, c(1L, 1L, 0L, 0L, 0L, 0L, 0L, 0L, 1L))
  expect_equal(grouped$patient_days, rep(100L, 9L))

  t <- get_incidence_density_rate_table(ds, use_cache = FALSE)
  # The table's pooled figures are the departments' sums: one sepsis and
  # one severe infection in 100 patient-days, at 10 per 1000
  # patient-days, and the two types without infections at 0 over the same
  # denominator.
  summed <- grouped |>
    dplyr::summarise(
      n = sum(.data$n),
      total = sum(.data$patient_days),
      .by = "inf")
  row <- match(as.character(t$inf), summed$inf)
  expect_equal(summed$n[row], t$n)
  expect_equal(summed$total[row], rep(100L, 9L))
  expect_equal(as.character(t$inf),
               c("si", "bsi", "bsi_recognized", "bsi_commensal",
                 "bsi_clinical", "hap", "nec", "nec_surgical",
                 "nec_medical"))
  expect_equal(t$n, c(1L, 1L, 1L, 0L, 0L, 0L, 0L, 0L, 0L))
  expect_equal(t$pooled, c(10, 10, 10, 0, 0, 0, 0, 0, 0))
  # The one department enters every type's quartiles with its 100
  # patient-days; below five departments the quartiles stay hidden.
  expect_equal(t$quartile_departments, rep(1L, 9L))
  expect_true(all(is.na(t$q1)))

  # The same figures as the ungrouped chain gives them: grouping leaves
  # the pooled count and denominator where they stand.
  ungrouped <- neoipcr:::get_incidence_density_rates(ds, use_cache = FALSE)
  expect_equal(
    summed$n[match(as.character(ungrouped$inf), summed$inf)], ungrouped$n)
  expect_equal(ungrouped$patient_days, rep(100L, 9L))

  # The device-associated table reads the same drift: the sepsis form
  # stands on the recording desk's department, its stay on department 2.
  dev_grouped <- neoipcr:::get_dev_ass_incidence_density_rates(
    ds, group_cols = "enrollment_department_key", use_cache = FALSE)
  expect_equal(unique(dev_grouped$enrollment_department_key), 2L)
  expect_equal(nrow(dev_grouped), 5L)
  cvc_rows <- dev_grouped[dev_grouped$dev == "cvc", ]
  expect_equal(nrow(cvc_rows), 1L)
  expect_equal(cvc_rows$n, 1L)
  expect_equal(cvc_rows$days, 3L)

  dt <- get_dev_ass_incidence_density_rate_table(ds, use_cache = FALSE)
  cvc <- dt[dt$dev == "cvc", ]
  expect_equal(cvc$n, 1L)
  expect_equal(cvc$pooled, 1000 / 3)
  # The 3 CVC days stay below the minimum of 50, out of every device's
  # quartiles. The table publishes its count and rate from the ungrouped
  # chain, which does not key on departments, so this fixture shows nothing
  # of the grouped device-associated grid dropping a department for want of
  # risk time; only the incidence-density grid, keyed on both sides, carries
  # a department whose stays hold no risk time.
  expect_equal(dt$quartile_departments, rep(0L, nrow(dt)))
  expect_equal(dt$n[dt$dev == "cvc"], 1L)
})

test_that("a department holding infections but no risk time feeds the incidence density table's pooled figures and stays out of the quartiles", {
  # make_infection_calc_test_ds(): two departments, one sepsis each, then
  # department 2's surveillance-end form removed. Its stay carries no
  # patient-days, so the department has no risk-time row, but its infection
  # still belongs to it: the incidence-density table's grid keys on the
  # departments of the risk time and the counts together, the missing side
  # standing at 0. Department 2 contributes its infection to the pooled
  # figures and stays out of the quartiles at 0 patient-days; department 1,
  # at 100 patient-days, enters them alone.
  ds <- make_infection_calc_test_ds(
    forms = tibble::tibble(
      event_type_key = c("bsi", "bsi"),
      department_key = c(1L, 2L)),
    findings = tibble::tibble(form = 1:2, pathogen_key = c(934L, 1807L)),
    patient_days = c(100L, 100L))
  end2 <- ds$events$event_key[
    ds$events$event_type_key == "end" &
      ds$events$enrollment_department_key == 2L]
  ds$surveillanceEndData <- ds$surveillanceEndData[
    !ds$surveillanceEndData$event_key %in% end2, ]

  # The grid holds department 2 beside department 1, its type and kind rows
  # over 0 patient-days; both sepses name unflagged codes, so the
  # recognized-pathogen row carries department 2's infection.
  grouped <- neoipcr:::get_incidence_density_rates(
    ds, group_cols = "enrollment_department_key", use_cache = FALSE)
  expect_equal(sort(unique(grouped$enrollment_department_key)), c(1L, 2L))
  dept2 <- grouped[grouped$enrollment_department_key == 2L, ]
  expect_equal(as.character(dept2$inf),
               c("bsi", "bsi_recognized", "bsi_commensal", "bsi_clinical",
                 "hap", "nec", "nec_surgical", "nec_medical", "si"))
  expect_equal(as.numeric(dept2$patient_days), rep(0, 9))
  expect_equal(dept2$n, c(1L, 1L, 0L, 0L, 0L, 0L, 0L, 0L, 1L))
  # Over 0 patient-days the grouped rate is NA, not a division to read; the
  # pooled row stands over the departments' risk time together.
  expect_identical(dept2$rate, rep(NA_real_, 9))

  t <- get_incidence_density_rate_table(ds, use_cache = FALSE)
  bsi <- t[t$inf == "bsi", ]
  # The headline count is the ungrouped count, and the pooled row stands
  # over the same infections and the same denominator.
  ungrouped <- neoipcr:::get_incidence_density_rates(ds, use_cache = FALSE)
  expect_equal(bsi$n, 2L)
  expect_equal(bsi$n, as.integer(ungrouped$n[ungrouped$inf == "bsi"]))
  expect_equal(bsi$pooled, 2 / 100 * 1000)
  # The grouped figures sum to the pooled row.
  summed <- grouped |>
    dplyr::summarise(
      n = sum(.data$n),
      total = sum(.data$patient_days),
      .by = "inf")
  row <- match(as.character(t$inf), summed$inf)
  expect_equal(summed$n[row], t$n)
  expect_equal(summed$total[row], rep(100L, 9L))
  # Only department 1's 100 patient-days reach the minimum; department 2
  # stays out with its 0.
  expect_equal(t$quartile_departments, rep(1L, 9L))
  expect_true(all(is.na(t$q1)))
})

test_that("the incidence density and device-associated tables count the same infections while one stay is un-ended", {
  # The same fixture as the union test: two departments, one sepsis each,
  # department 2's surveillance-end form absent. Both sepsis forms are the
  # fixture's device-associated default, on a central venous catheter, so
  # the two tables count the same two infections.
  ds <- make_infection_calc_test_ds(
    forms = tibble::tibble(
      event_type_key = c("bsi", "bsi"),
      department_key = c(1L, 2L)),
    findings = tibble::tibble(form = 1:2, pathogen_key = c(934L, 1807L)),
    patient_days = c(100L, 100L))
  end2 <- ds$events$event_key[
    ds$events$event_type_key == "end" &
      ds$events$enrollment_department_key == 2L]
  ds$surveillanceEndData <- ds$surveillanceEndData[
    !ds$surveillanceEndData$event_key %in% end2, ]

  idr <- get_incidence_density_rate_table(ds, use_cache = FALSE)
  daidr <- get_dev_ass_incidence_density_rate_table(ds, use_cache = FALSE)
  expect_equal(idr$n[idr$inf == "bsi"], 2L)
  expect_equal(daidr$n[daidr$dev == "cvc"], 2L)
  expect_equal(
    idr$n[idr$inf == "bsi"], daidr$n[daidr$dev == "cvc"])
})

test_that("the incidence density table's pooled rows count the infections of a department whose stay has no surveillance end", {
  # Three departments, department 1 with two pneumonias, department 2 with
  # one, and department 3 with one pneumonia and one NEC, whose stay has
  # no surveillance-end form: the department holds no risk time, and the
  # NEC counts lie entirely in it. The table's pooled rows are the
  # ungrouped chain's counts, and the departments' grouped counts sum to
  # them.
  ds <- make_infection_calc_test_ds(
    forms = tibble::tibble(
      event_type_key = c("hap", "hap", "hap", "hap", "nec"),
      department_key = c(1L, 1L, 2L, 3L, 3L)),
    patient_days = c(100L, 100L, 100L))
  end3 <- ds$events$event_key[
    ds$events$event_type_key == "end" &
      ds$events$enrollment_department_key == 3L]
  ds$surveillanceEndData <- ds$surveillanceEndData[
    !ds$surveillanceEndData$event_key %in% end3, ]

  t <- get_incidence_density_rate_table(ds, use_cache = FALSE)
  ungrouped <- neoipcr:::get_incidence_density_rates(ds, use_cache = FALSE)
  row <- match(as.character(t$inf), ungrouped$inf)
  expect_equal(t$n, as.integer(ungrouped$n[row]))
  expect_equal(t$pooled, ungrouped$rate[row])
  expect_equal(t$n[t$inf == "hap"], 4L)
  expect_equal(t$n[t$inf == "nec"], 1L)
  # The grouped counts of the departments, department 3 over 0 patient-days
  # included, sum to the pooled rows.
  grouped <- neoipcr:::get_incidence_density_rates(
    ds, group_cols = "enrollment_department_key", use_cache = FALSE)
  summed <- grouped |>
    dplyr::summarise(n = sum(.data$n), .by = "inf")
  row <- match(as.character(t$inf), summed$inf)
  expect_equal(summed$n[row], t$n)
})

test_that("on a stay split across departments, the departments' days sum to the utilization and usage-density tables' pooled rows", {
  # make_split_department_calc_ds(): the one stay of 100 patient-days in
  # department 2, its surveillance end recording 3 CVC, 2 PVC, 2
  # ventilation-support, 1 invasive-ventilation and 1
  # non-invasive-ventilation day, 8 human-milk, 6 probiotic and 4
  # kangaroo-care days and 5 antibiotic days, and one entry of 3 days of
  # J01CA04 - an Access substance the fixture's metadata gives no ATC5
  # group. Hand-derived over the stay side: every one of these days in
  # department 2, the entry giving 3 days to the substance and the same 3
  # to the group of no code.
  ds <- make_split_department_calc_ds()
  dept_risk <- neoipcr:::get_risk_time(
    ds, group_cols = "enrollment_department_key", use_cache = FALSE)
  # The stay's department is the only departmental row; the patient
  # record's department 1 holds no stay and opens none.
  expect_equal(unique(dept_risk$enrollment_department_key), 2L)
  # The departmental denominators sum to the pooled denominator, once.
  pooled_risk <- neoipcr:::get_risk_time(ds, use_cache = FALSE)
  expect_equal(sum(dept_risk$patient_days), pooled_risk$patient_days)
  expect_equal(pooled_risk$patient_days, 100L)

  # Usage density: every factor's pooled days are their sum over the one
  # departmental row, and every row shows the same pooled denominator.
  udr <- get_usage_density_rate_table(ds, use_cache = FALSE)
  derived_days <- c(
    cvc = 3L, pvc = 2L, vs = 2L, inv = 1L, niv = 1L, ab = 5L,
    a = 3L, w = 0L, r = 0L, nc = 0L,
    access_share = 3L,
    human_milk = 8L, probiotic = 6L, kangaroo_care = 4L)
  expect_equal(as.character(udr$factor), names(derived_days))
  expect_equal(udr$n, as.integer(derived_days))
  # The Access share counts its 3 Access days over the stay's 3 substance-
  # days: 100 per cent, and no interval at 100 per cent. Its 3 substance-days
  # fall below the 50 the row's quartiles ask for, so the department enters
  # none of them, while it enters every row over patient-days.
  expect_equal(
    udr$pooled[udr$factor != "access_share"],
    as.numeric(derived_days[names(derived_days) != "access_share"]))
  expect_equal(udr$pooled[udr$factor == "access_share"], 100)
  expect_equal(
    udr$quartile_departments[udr$factor != "access_share"], rep(1L, 13L))
  expect_equal(udr$quartile_departments[udr$factor == "access_share"], 0L)
  expect_true(all(is.na(udr$q1)))

  # Antibiotic utilization: the substance row and the group row of no
  # code each hold the entry's 3 days, over the same 100 patient-days.
  aur <- get_antibiotic_utilization_table(ds, use_cache = FALSE)
  substance <- aur[aur$row_type == "substance", ]
  expect_equal(substance$row_id, "J01CA04")
  expect_equal(substance$n, 3L)
  expect_equal(substance$pooled, 30)
  group <- aur[aur$row_type == "atc5", ]
  expect_true(is.na(group$row_id))
  expect_equal(group$n, 3L)
  expect_equal(group$quartile_departments, 1L)

  # The departments' day counts the utilization table's grid carries:
  # department 2 alone, the substance's and the group's 3 days each,
  # equal to the ungrouped totals.
  dept_days <- dplyr::bind_rows(
    neoipcr:::summarise_substance_days(
      ds, level = "substance",
      group_cols = "enrollment_department_key", use_cache = FALSE),
    neoipcr:::summarise_substance_days(
      ds, level = "atc5",
      group_cols = "enrollment_department_key", use_cache = FALSE))
  expect_equal(unique(dept_days$enrollment_department_key), 2L)
  expect_equal(dept_days$days, c(3L, 3L))
  pooled_days <- c(
    neoipcr:::summarise_substance_days(
      ds, level = "substance", use_cache = FALSE)$days,
    neoipcr:::summarise_substance_days(
      ds, level = "atc5", use_cache = FALSE)$days)
  expect_equal(sort(dept_days$days), sort(pooled_days))
})

# The share of the patients receiving a substance or group, over the
# patients given any antibiotic (API design §13.7): the counts, the pooled
# share with the interval the edition gives it (Clopper-Pearson at a
# design effect of 1 for a department's own share, on the CR2 design
# effect of the departments for a reference's), and the departments'
# quartiles of the share with their order-statistic interval.
test_that("the utilization table gives each row's counts of patients and its share of the patients given any antibiotic", {
  # Eight infants of twenty in two departments receive an antibiotic:
  # infants 1-4 J01CF04, infant 5 J01CR02, infants 6-8 J01CA04. Eight
  # infants receive any antibiotic, and every row's share runs over those
  # eight. The two Watch substances share the ATC5 group J01CF, whose row
  # counts the four infants receiving J01CF04 once.
  ds <- make_patient_entry_test_ds(
    n_dep = 2L, patients_per_department = 10L, stay_days = 10L,
    entries = tibble::tibble(
      patient_key = c(1:5, 6:8),
      substance_code = c(rep("J01CF04", 4), "J01CR02", rep("J01CA04", 3)),
      days = 3L))
  t <- get_antibiotic_utilization_table(ds, use_cache = FALSE)

  cf04 <- t[t$row_id %in% "J01CF04", ]
  expect_equal(cf04$n_receiving, 4L)
  expect_equal(cf04$n_any_antibiotic, 8L)
  expect_equal(cf04$pooled_share, 50)
  # The one department with patients given any antibiotic leaves no
  # design effect to estimate, and a reference's share then stands
  # without bounds (§13.1.4 item 2).
  expect_true(is.na(cf04$ci_lower_share))
  expect_true(is.na(cf04$ci_upper_share))

  cr02 <- t[t$row_id %in% "J01CR02", ]
  expect_equal(cr02$n_receiving, 1L)
  expect_equal(cr02$pooled_share, 12.5)

  # The group row counts a patient once however many of its substances an
  # entry records: four infants, not four entries beside the one of
  # J01CR02.
  group <- t[t$row_type == "atc5" & t$row_id %in% "J01CF", ]
  expect_equal(group$n_receiving, 4L)
  expect_equal(group$pooled_share, 50)

  ca04 <- t[t$row_id %in% "J01CA04", ]
  expect_equal(ca04$n_receiving, 3L)
  expect_equal(ca04$pooled_share, 37.5)

  # Every row carries the same denominator, the patients given any
  # antibiotic in the dataset.
  expect_equal(unique(t$n_any_antibiotic), 8L)
})

test_that("the utilization table's share counts an entry's patient where the entry records no days", {
  # Three infants, three entries without days. The day totals stand at 0,
  # but the entries count their patients: two infants received J01CF04,
  # one J01DH02, and three received any antibiotic.
  ds <- make_patient_entry_test_ds(
    n_dep = 1L, patients_per_department = 5L, stay_days = 10L,
    entries = tibble::tibble(
      patient_key = 1:3,
      substance_code = c("J01CF04", "J01CF04", "J01DH02"),
      days = NA_integer_))
  t <- get_antibiotic_utilization_table(ds, use_cache = FALSE)
  cf04 <- t[t$row_id %in% "J01CF04", ]
  expect_equal(cf04$n_receiving, 2L)
  expect_equal(cf04$n_any_antibiotic, 3L)
  expect_equal(cf04$pooled_share, 2 / 3 * 100)
  dh02 <- t[t$row_id %in% "J01DH02", ]
  expect_equal(dh02$n_receiving, 1L)
  expect_equal(dh02$pooled_share, 1 / 3 * 100)
})

test_that("the utilization table gives the departments' quartiles of the share with their interval", {
  # Six departments of five infants each: every infant received five
  # entries' worth in departments 1-5, save that infant 30 of department 6
  # received J01CR02 instead of J01CF04, so department 6's J01CF04 share
  # runs over four of its five infants. Each department holds five infants
  # given any antibiotic, and every department enters every row's
  # quartiles.
  entries <- tibble::tibble(
    patient_key = c(1:5, 6:10, 11:15, 16:20, 21:25, 26:30),
    substance_code = c(rep("J01CF04", 29), "J01CR02"))
  ds <- make_patient_entry_test_ds(
    n_dep = 6L, patients_per_department = 5L, stay_days = 10L,
    entries = entries)
  t <- get_antibiotic_utilization_table(ds, use_cache = FALSE)
  row <- t[t$row_id %in% "J01CF04", ]
  expect_equal(row$n_receiving, 29L)
  expect_equal(row$n_any_antibiotic, 30L)
  expect_equal(row$share_quartile_departments, 6L)
  # The departments' shares of J01CF04 run 100, 100, 100, 100, 100, 80:
  # every quartile stands at 100.
  expect_equal(row$q1_share, 100)
  expect_equal(row$q2_share, 100)
  expect_equal(row$q3_share, 100)
  # The interval is the order-statistic one on the shares (API design
  # §13.1.4 item 1): on six departments, Q1's lower tail admits no rank
  # and its upper rank is the fifth share, 100; both of Q2's sides rest
  # on one department alone and open; Q3's lower rank is the third share,
  # 100, and its upper side has no rank.
  expect_true(is.na(row$q1_share_ci_lower))
  expect_equal(row$q1_share_ci_upper, 100)
  expect_true(is.na(row$q2_share_ci_lower))
  expect_true(is.na(row$q2_share_ci_upper))
  expect_equal(row$q3_share_ci_lower, 100)
  expect_true(is.na(row$q3_share_ci_upper))

  # The group of J01CR02 counts the one department holding it: its shares
  # run 0 in five departments and 20 in the sixth. Its share quartiles stay
  # hidden all the same, as §13.1.1's display test binds every row alike:
  # its pooled share of 1 in the 30 patients given any antibiotic gives its
  # first patient in 30 of them - the share's scale of 100 per cent over
  # it - above the entering departments' median denominator of 5, so the
  # row shows its pooled share and its interval only (API design §13.1.1).
  group <- t[t$row_type == "atc5" & t$row_id %in% "J01CR", ]
  expect_equal(group$share_quartile_departments, 6L)
  expect_true(is.na(group$q1_share))
  expect_true(is.na(group$q2_share))
  expect_true(is.na(group$q3_share))
  expect_equal(group$pooled_share, 100 / 30)
  # The interval divides the counts by the CR2 design effect of the
  # patients clustering in the departments with a patient given any
  # antibiotic (§13.1.4 item 2): the J01CR02 infant stands in the sixth
  # department alone.
  effect <- neoipcr:::.design_effect(c(0, 0, 0, 0, 0, 1), rep(5, 6),
                                     family = "binomial")
  expect_equal(effect$status, "ok")
  expect_equal(group$ci_lower_share,
               stats::qbeta(0.025, 1 / effect$effect,
                            30 / effect$effect - 1 / effect$effect + 1) *
                 100)
  expect_equal(group$ci_upper_share,
               stats::qbeta(0.975, 1 / effect$effect + 1,
                            30 / effect$effect - 1 / effect$effect) * 100)
})

test_that("the utilization table hides the share quartiles below five departments entering and counts them without showing", {
  # Three departments of five infants each, given entries in 2, 4 and 5
  # infants: only the third holds the 5 infants given any antibiotic its
  # share needs, one enters, and the quartiles stay NA.
  entries <- dplyr::bind_rows(lapply(seq_len(3), \(k) {
    tibble::tibble(
      patient_key = ((k - 1L) * 5L + 1):(k * 5L),
      substance_code = "J01CF04",
      days = 3L)[seq_len(c(2L, 4L, 5L)[k]), ]
  }))
  ds <- make_patient_entry_test_ds(
    n_dep = 3L, patients_per_department = 5L, stay_days = 10L,
    entries = entries)
  t <- get_antibiotic_utilization_table(ds, use_cache = FALSE)
  row <- t[t$row_id %in% "J01CF04", ]
  expect_equal(row$n_receiving, 11L)
  expect_equal(row$n_any_antibiotic, 11L)
  expect_equal(row$pooled_share, 100)
  expect_equal(row$share_quartile_departments, 1L)
  expect_true(is.na(row$q1_share))
  expect_true(is.na(row$q2_share))
  expect_true(is.na(row$q3_share))
})

test_that("the reference share divides the departments' clustering by the CR2 design effect and stands without an interval where none is estimable", {
  # Six departments of ten infants each: every infant of the first three
  # departments receives the Access substance J01CA04 and every infant of
  # the last three J01XA02, so each substance's 30 patients stand at 50
  # per cent of the 60 given any antibiotic. Clopper-Pearson on the raw
  # counts read 36.8 to 63.2; the CR2 design effect of the patients
  # clustering in the departments with a patient given any antibiotic,
  # 20.6 here, widens the bounds to 3.6 to 96.4 (API design §13.1.4
  # item 2).
  ds <- make_patient_entry_test_ds(
    n_dep = 6L, patients_per_department = 10L, stay_days = 10L,
    entries = tibble::tibble(
      patient_key = 1:60,
      substance_code = c(rep("J01CA04", 30), rep("J01XA02", 30)),
      days = 3L))
  t <- get_antibiotic_utilization_table(ds, use_cache = FALSE)
  ca04 <- t[t$row_id %in% "J01CA04", ]
  expect_equal(ca04$n_receiving, 30L)
  expect_equal(ca04$n_any_antibiotic, 60L)
  expect_equal(ca04$pooled_share, 50)
  effect <- neoipcr:::.design_effect(c(10, 10, 10, 0, 0, 0), rep(10, 6),
                                     family = "binomial")
  expect_equal(effect$status, "ok")
  expect_equal(effect$effect, 20.6, tolerance = 0.1)
  expect_equal(ca04$ci_lower_share,
               stats::qbeta(0.025, 30 / effect$effect,
                            60 / effect$effect - 30 / effect$effect + 1) *
                 100)
  expect_equal(ca04$ci_upper_share,
               stats::qbeta(0.975, 30 / effect$effect + 1,
                            60 / effect$effect - 30 / effect$effect) * 100)
  expect_equal(ca04$ci_lower_share, 3.6, tolerance = 0.1)
  expect_equal(ca04$ci_upper_share, 96.4, tolerance = 0.1)
  # A reference of one department leaves no design effect to estimate:
  # its rows stand at their shares without the bounds of the raw counts,
  # which no design effect divides here (§13.1.4 item 2).
  one <- get_antibiotic_utilization_table(
    make_patient_entry_test_ds(
      n_dep = 1L, patients_per_department = 10L, stay_days = 10L,
      entries = tibble::tibble(patient_key = 1:10,
                               substance_code = "J01CF04", days = 3L)),
    use_cache = FALSE)
  group <- one[one$row_type == "atc5", ]
  expect_equal(group$pooled_share, 100)
  expect_true(is.na(group$ci_lower_share))
  expect_true(is.na(group$ci_upper_share))
})

test_that("the department edition's share interval reads the raw counts at a design effect of 1", {
  # Six departments of ten infants each: every infant of the first three
  # departments receives the Access substance J01CA04 and every infant of
  # the last three J01XA02, so each substance's 30 patients stand at 50
  # per cent of the 60 given any antibiotic. The department edition (the
  # include_quartiles = FALSE path) counts every patient as its own
  # cluster, so the bounds stay Clopper-Pearson on the raw counts, the
  # design effect standing at 1, while the same dataset's CR2 design effect of
  # the patients clustering in the departments, 20.6 here, divides the
  # reference edition's bounds (API design §13.1.4 items 2 and 4).
  ds <- make_patient_entry_test_ds(
    n_dep = 6L, patients_per_department = 10L, stay_days = 10L,
    entries = tibble::tibble(
      patient_key = 1:60,
      substance_code = c(rep("J01CA04", 30), rep("J01XA02", 30)),
      days = 3L))
  t <- get_antibiotic_utilization_table(ds, use_cache = FALSE,
                                        include_quartiles = FALSE)
  ca04 <- t[t$row_id %in% "J01CA04", ]
  expect_equal(ca04$n_receiving, 30L)
  expect_equal(ca04$n_any_antibiotic, 60L)
  expect_equal(ca04$pooled_share, 50)
  cp <- neoipcr:::.clopper_pearson_ci(ca04$n_receiving,
                                      ca04$n_any_antibiotic, scale = 100)
  expect_equal(ca04$ci_lower_share, cp$lower)
  expect_equal(ca04$ci_upper_share, cp$upper)
  # The departments' clustering is estimable here and wide, so these
  # bounds read the raw counts: at that effect they would sit far apart.
  effect <- neoipcr:::.design_effect(c(10, 10, 10, 0, 0, 0), rep(10, 6),
                                     family = "binomial")
  expect_equal(effect$status, "ok")
  expect_equal(effect$effect, 20.6, tolerance = 0.1)
  expect_false(isTRUE(all.equal(cp$upper, stats::qbeta(
    0.975, 30 / effect$effect + 1,
    60 / effect$effect - 30 / effect$effect) * 100, tolerance = 0.05)))
  # Every row of the edition reads its bounds the same way, the group
  # rows included.
  for (row in seq_len(nrow(t))) {
    cp_row <- neoipcr:::.clopper_pearson_ci(
      t$n_receiving[row], t$n_any_antibiotic[row], scale = 100)
    expect_equal(t$ci_lower_share[row], cp_row$lower)
    expect_equal(t$ci_upper_share[row], cp_row$upper)
  }
})

test_that("the utilization table gives the group of no ATC5 code its counts and stands without an interval from the one department", {
  # Three infants receive an antibiotic, one of them J01CA04, which
  # carries no ATC5 code; the group row of no code counts that one infant.
  # The one department leaves no design effect to estimate, and a
  # reference's share then stands without bounds (§13.1.4 item 2).
  ds <- make_patient_entry_test_ds(
    n_dep = 1L, patients_per_department = 5L, stay_days = 10L,
    entries = tibble::tibble(
      patient_key = 1:3,
      substance_code = c("J01CF04", "J01CR02", "J01CA04"),
      days = 3L))
  t <- get_antibiotic_utilization_table(ds, use_cache = FALSE)
  nc <- t[t$row_type %in% "atc5" & is.na(t$row_id), ]
  expect_equal(nc$n_receiving, 1L)
  expect_equal(nc$n_any_antibiotic, 3L)
  expect_equal(nc$pooled_share, 100 / 3)
  expect_true(is.na(nc$ci_lower_share))
  expect_true(is.na(nc$ci_upper_share))
})

test_that("the utilization table leaves the share empty where no patient received any antibiotic", {
  # No entry at all: no infant received any antibiotic, so the table
  # stands empty and carries no share to misread as 0 over none.
  ds <- make_patient_entry_test_ds(
    n_dep = 1L, patients_per_department = 5L, stay_days = 10L)
  t <- get_antibiotic_utilization_table(ds, use_cache = FALSE)
  expect_equal(nrow(t), 0L)
})

test_that("the utilization table's pooled share counts a transferred patient once, and the department-level counts hold it in each department", {
  # One patient with a stay in each of two departments - a transfer - and
  # an entry of the Watch substance J01CF04 on each stay's surveillance
  # end: the patient is the dataset's only patient given any antibiotic,
  # so every pooled row must count it once, at a share of at most 100,
  # while the department-level receiving table, which behind the share
  # quartiles counts a department's own patients, holds it in each of the
  # two departments.
  ds <- make_patient_entry_test_ds(
    n_dep = 2L, patients_per_department = 1L, stay_days = 10L,
    entries = tibble::tibble(
      patient_key = 1:2,
      substance_code = "J01CF04",
      days = 3L))
  # The two stays belong to one patient: the patient record of stay 2 is
  # dropped, and its enrolment and its events carry patient 1's key.
  ds$patients <- ds$patients[1L, ]
  ds$enrollments$patient_key <- 1L
  ds$events$patient_key <- 1L

  t <- get_antibiotic_utilization_table(ds, use_cache = FALSE)
  cf04 <- t[t$row_id %in% "J01CF04", ]
  expect_equal(cf04$n_receiving, 1L)
  expect_equal(cf04$n_any_antibiotic, 1L)
  expect_equal(cf04$pooled_share, 100)
  # The group of J01CF04 counts the patient once too.
  group <- t[t$row_type == "atc5" & t$row_id %in% "J01CF", ]
  expect_equal(group$n_receiving, 1L)
  expect_equal(group$pooled_share, 100)
  # No pooled row can pass its whole: the receiving counts never exceed
  # the dataset's patients given any antibiotic.
  expect_true(all(t$n_receiving <= t$n_any_antibiotic))

  # The department-level derivation keeps its semantics: the patient
  # receiving in two departments counts in both of them.
  receiving <- neoipcr:::get_substance_receiving_patients(
    ds, level = "substance", group_cols = "enrollment_department_key",
    use_cache = FALSE)
  cf04_rows <- receiving[receiving$code %in% "J01CF04", ]
  expect_equal(nrow(cf04_rows), 2L)
  expect_equal(sort(cf04_rows$enrollment_department_key), c(1L, 2L))
})

test_that("the utilization table hides the share quartiles where the pooled share gives its first event beyond the entering departments' median denominator", {
  # Five departments of five infants each, every infant given an
  # antibiotic: one infant the substance J01CR02, the other twenty-four
  # J01CF04. Five departments enter the J01CR02 row's quartiles with
  # their five infants each, and its pooled share of 4 per cent passes
  # the first part of the display test; but the share gives its first
  # patient on 100 of them - 100 per cent over the pooled share, the
  # share's scale - above the entering departments' median of five, so
  # §13.1.1 leaves the quartiles hidden, as the rate family beside it
  # already does, whose own one day falls in 2,500 patient-days above
  # the median of 50.
  entries <- tibble::tibble(
    patient_key = 1:25,
    substance_code = c("J01CR02", rep("J01CF04", 24)))
  ds <- make_patient_entry_test_ds(
    n_dep = 5L, patients_per_department = 5L, stay_days = 10L,
    entries = entries)
  t <- get_antibiotic_utilization_table(ds, use_cache = FALSE)
  row <- t[t$row_type == "substance" & t$row_id %in% "J01CR02", ]
  expect_equal(row$n_receiving, 1L)
  expect_equal(row$n_any_antibiotic, 25L)
  expect_equal(row$pooled_share, 4)
  expect_equal(row$share_quartile_departments, 5L)
  expect_true(is.na(row$q1_share))
  expect_true(is.na(row$q2_share))
  expect_true(is.na(row$q3_share))
  expect_true(is.na(row$q1_share_ci_lower))
  expect_true(is.na(row$q3_share_ci_upper))
  # The rate quartiles beside them stand hidden on the same test.
  expect_true(is.na(row$q1))
  expect_true(is.na(row$quartile_departments) || row$quartile_departments == 5L)
})

test_that("the utilization table gives no substance interval where the substance's days exceed the patient-days, the guard preceding the design effect's own state", {
  # Two departments, one patient each: department 1's stay of 10
  # patient-days with its entry of 8 days of J01CA04, department 2's
  # stay of no patient-days with its entry of 5 days. The department
  # without patient-days leaves the design effect's grid, which holds
  # department 1 alone; the guard of §13.1.2, that a share whose days
  # exceed their denominator has no interval, precedes that grid, and
  # the pooled 13 days stand above the 10 patient-days, so the
  # substance row's interval stands empty. The single cluster would
  # also leave the design effect not estimable, which on a reference's
  # row gives no interval either.
  # The group's row stands empty too: department 2's patient-days are 0, so
  # fewer than two departments contribute a positive denominator, and a
  # reference's pooled figure then has no interval whatever its family - a
  # ratio no less than a share (API design §13.1.4 item 2).
  ds <- make_risk_time_test_ds(
    n_dep = 2L, patient_days = c(10L, 0L),
    entry_departments = 1:2, entry_days = c(8L, 5L))
  # The probe takes .design_effect() directly on a two-cluster grid, not the
  # table's own, which holds department 1 alone: it shows that an estimable
  # effect and pooled days above their denominator can stand together.
  effects <- neoipcr:::.design_effect(c(8, 3), c(10, 10), family = "binomial")
  expect_equal(effects$status, "ok")
  t <- get_antibiotic_utilization_table(ds, use_cache = FALSE)
  substance <- t[t$row_type == "substance", ]
  expect_equal(substance$row_id, "J01CA04")
  expect_equal(substance$n, 13L)
  expect_true(is.na(substance$ci_lower))
  expect_true(is.na(substance$ci_upper))
  group <- t[t$row_type == "atc5", ]
  expect_true(is.na(group$ci_lower))
  expect_true(is.na(group$ci_upper))
})

test_that(".utilization_pooled_ci() gives a share row whose days exceed the patient-days no interval over an estimable design effect", {
  # The guard of §13.1.2, that a share whose days exceed their denominator
  # has no interval, directly on the helper: the counts grid is constructed
  # estimable - three clusters holding patient-days and varying shares, so
  # the design effect stands ok - while the pooled row's count given to the
  # helper passes the dataset's patient-days. The guard must return the
  # empty bounds before the design effect's branches are reached.
  ds <- make_patient_entry_test_ds(
    n_dep = 3L, patients_per_department = 1L, stay_days = 10L)
  counts <- tibble::tibble(
    row_id = "J01CA04",
    department_key = c(1L, 2L, 3L),
    n = c(2L, 4L, 6L),
    total = c(10L, 12L, 14L))
  rows <- tibble::tibble(
    row_id = "J01CA04", row_type = "substance", n = 50L)
  effect <- neoipcr:::.design_effect(counts$n, counts$total,
                                     family = "binomial")
  expect_equal(effect$status, "ok")
  bounds <- neoipcr:::.utilization_pooled_ci(
    ds, counts, patient_days = 20L, rows, use_cache = FALSE)
  expect_equal(nrow(bounds), 1L)
  expect_true(is.na(bounds$ci_lower))
  expect_true(is.na(bounds$ci_upper))
})

test_that("the utilization table without quartiles leaves out the share quartiles and their entering count", {
  # The department edition asks for no quartiles: none of the share's
  # quartile columns or their entering count may stand in its table, as
  # no rate quartile does; only the counts, the pooled share, and its
  # interval remain beside them.
  t <- get_antibiotic_utilization_table(calc_ds, use_cache = FALSE,
    include_quartiles = FALSE)
  share_quartile_cols <- c(
    "q1_share", "q2_share", "q3_share", "q1_share_ci_lower",
    "q1_share_ci_upper", "q2_share_ci_lower", "q2_share_ci_upper",
    "q3_share_ci_lower", "q3_share_ci_upper", "share_quartile_departments")
  expect_false(any(share_quartile_cols %in% names(t)))
  expect_true(all(c("n_receiving", "n_any_antibiotic", "pooled_share",
                    "ci_lower_share", "ci_upper_share") %in% names(t)))
  with_q <- get_antibiotic_utilization_table(calc_ds, use_cache = FALSE,
    include_quartiles = TRUE)
  expect_true(all(share_quartile_cols %in% names(with_q)))
})

# --- The Access share of substance-days (API design §13.6.1) ---------------
#
# The Access substance-days over all substance-days, Not classified included,
# as a per cent, with Clopper-Pearson on the effective days and the
# departments' quartiles over each department's own substance-days.

test_that("the usage-density table gives the reference Access share no interval where the one department leaves no design effect", {
  # One department of five infants, every stay 40 patient-days: two infants
  # given 10 days of the Access substance J01CA04 (20 Access days), two given
  # 20 days of J01CF04, for which the fixture's AWaRe metadata names no
  # category (40 not-classified days), and one given 40 days of the Watch
  # substance J01XA02 - 20 of 100 substance-days, 20 per cent. The one
  # department leaves no design effect to estimate, and a reference's
  # pooled figure from fewer than two departments stands without an
  # interval there (API design §13.1.4 item 2); Kish's fallback (item 3)
  # belongs to the department's own row.
  ds <- make_patient_entry_test_ds(
    n_dep = 1L, patients_per_department = 5L, stay_days = 40L,
    entries = tibble::tibble(
      patient_key = 1:5,
      substance_code = c("J01CA04", "J01CA04", "J01CF04", "J01CF04",
                         "J01XA02"),
      days = c(10L, 10L, 20L, 20L, 40L)))
  t <- get_usage_density_rate_table(ds, use_cache = FALSE)
  row <- t[t$factor == "access_share", ]
  expect_equal(nrow(row), 1L)
  # The row stands after Not classified, beside the categories whose days it
  # divides.
  expect_equal(as.character(t$factor)[t$factor %in% c("nc", "access_share")],
               c("nc", "access_share"))
  expect_equal(row$n, 20L)
  expect_equal(row$pooled, 20)
  expect_true(is.na(row$ci_lower))
  expect_true(is.na(row$ci_upper))
  # The one department enters the row's quartiles with its 100 substance-days,
  # and the quartiles stay hidden below five departments.
  expect_equal(row$quartile_departments, 1L)
  expect_true(is.na(row$q1))
  # No target stands beside the row: the table carries no target column at all,
  # so the row holds nothing beyond what every other row holds.
  expect_false(any(grepl("target", names(t), fixed = TRUE)))
})

test_that("the Access share counts a substance without an AWaRe category in its denominator, not its numerator", {
  # One department, one infant given 20 days of the Access J01CA04 and 80 days
  # of J01CF04, which the metadata gives no category: 20 of 100 substance-days,
  # 20 per cent. The same 20 Access days without the unclassified days would
  # read as the whole of the substance-days.
  ds <- make_patient_entry_test_ds(
    n_dep = 1L, patients_per_department = 1L, stay_days = 100L,
    entries = tibble::tibble(
      patient_key = c(1L, 1L),
      substance_code = c("J01CA04", "J01CF04"),
      days = c(20L, 80L)))
  t <- get_usage_density_rate_table(ds, use_cache = FALSE)
  expect_equal(t$n[t$factor == "a"], 20L)
  expect_equal(t$n[t$factor == "nc"], 80L)
  expect_equal(t$pooled[t$factor == "access_share"], 20)

  alone <- get_usage_density_rate_table(
    make_patient_entry_test_ds(
      n_dep = 1L, patients_per_department = 1L, stay_days = 100L,
      entries = tibble::tibble(
        patient_key = 1L, substance_code = "J01CA04", days = 20L)),
    use_cache = FALSE)
  expect_equal(alone$pooled[alone$factor == "access_share"], 100)
})

test_that("the Access share shows a pooled 0 and a pooled 100 per cent without their interval", {
  # Six departments of one infant each, every stay 100 patient-days and 60
  # substance-days: the first dataset's substance carries no AWaRe category, so
  # the Access share stands at 0 of 360 substance-days, the second's is Access
  # throughout, so at 100 of 360. Both rates are shown, and neither has an
  # interval: a pooled 0 and a pooled share of 100 per cent leave no variance
  # to estimate a design effect from (API design §13.1.4 item 2).
  mk <- function(code) {
    get_usage_density_rate_table(
      make_patient_entry_test_ds(
        n_dep = 6L, patients_per_department = 1L, stay_days = 100L,
        entries = tibble::tibble(patient_key = 1:6,
                                 substance_code = code, days = 60L)),
      use_cache = FALSE)
  }
  none <- mk("J01CF04")
  row <- none[none$factor == "access_share", ]
  expect_equal(row$n, 0L)
  expect_equal(row$pooled, 0)
  expect_true(is.na(row$ci_lower))
  expect_true(is.na(row$ci_upper))
  # Every department enters the quartiles with its 60 substance-days, at a
  # share of 0, and the row whose pooled share is 0 shows none of them.
  expect_equal(row$quartile_departments, 6L)
  expect_true(is.na(row$q1))

  whole <- mk("J01CA04")
  row <- whole[whole$factor == "access_share", ]
  expect_equal(row$n, 360L)
  expect_equal(row$pooled, 100)
  expect_true(is.na(row$ci_lower))
  expect_true(is.na(row$ci_upper))
})

test_that("the Access share row is empty where the dataset holds no substance-days", {
  # No antibiotic entry: no substance-day at all, so the row holds no count to
  # read as a share of none, and no department enters its quartiles.
  ds <- make_patient_entry_test_ds(
    n_dep = 2L, patients_per_department = 2L, stay_days = 20L)
  t <- get_usage_density_rate_table(ds, use_cache = FALSE)
  row <- t[t$factor == "access_share", ]
  expect_equal(row$n, 0L)
  expect_true(is.na(row$pooled))
  expect_true(is.na(row$ci_lower))
  expect_true(is.na(row$ci_upper))
  expect_equal(row$quartile_departments, 0L)
})

test_that("the Access share's quartiles take each department's own substance-days for their minimum and the departments for their design effect", {
  # Seven departments of one infant each, every stay 100 patient-days: the
  # first five hold 20 days of the Access J01CA04 beside 80 days of J01CF04,
  # the sixth 40 Access days of its 100 substance-days, and the seventh 10
  # Access days of only 40 substance-days. The seventh holds the patient-days
  # every other row's quartiles ask for but not the 50 substance-days this
  # row's denominator counts, so it stands out and quartile_departments says
  # 6, not 7 - while the Access row, whose denominator is the patient-days,
  # counts all seven. The six entering departments share at 20, 20, 20, 20, 20
  # and 40 per cent, so every quartile stands at 20.
  entries <- tibble::tibble(
    patient_key = rep(1:7, each = 2L),
    substance_code = rep(c("J01CA04", "J01CF04"), 7L),
    days = c(20L, 80L, 20L, 80L, 20L, 80L, 20L, 80L, 20L, 80L,
             40L, 60L, 10L, 30L))
  ds <- make_patient_entry_test_ds(
    n_dep = 7L, patients_per_department = 1L, stay_days = 100L,
    entries = entries)
  t <- get_usage_density_rate_table(ds, use_cache = FALSE)
  row <- t[t$factor == "access_share", ]
  expect_equal(row$n, 150L)
  expect_equal(row$pooled, 150 / 640 * 100)
  expect_equal(row$quartile_departments, 6L)
  expect_equal(t$quartile_departments[t$factor == "a"], 7L)
  expect_equal(row$q1, 20)
  expect_equal(row$q2, 20)
  expect_equal(row$q3, 20)
  # The quartiles' interval is the order-statistic one on the shares of the
  # six entering departments (§13.1.4 item 1): Q1's lower tail admits no rank
  # and its upper rank is the fifth share, both of Q2's sides rest on one
  # department alone, and Q3's lower rank is the second share while its upper
  # side has no rank.
  expect_true(is.na(row$q1_ci_lower))
  expect_equal(row$q1_ci_upper, 20)
  expect_true(is.na(row$q2_ci_lower))
  expect_true(is.na(row$q2_ci_upper))
  expect_equal(row$q3_ci_lower, 20)
  expect_true(is.na(row$q3_ci_upper))
  # Seven departments carry substance-days, so the row's interval runs on the
  # effective days: both sides over the CR2 design effect of the substance-days
  # clustering in those departments (§13.1.4 item 2).
  effect <- neoipcr:::.design_effect(
    c(20, 20, 20, 20, 20, 40, 10), c(100, 100, 100, 100, 100, 100, 40),
    family = "binomial")
  expect_equal(effect$status, "ok")
  effective <- 150 / effect$effect
  whole <- 640 / effect$effect
  expect_equal(row$ci_lower,
               stats::qbeta(0.025, effective, whole - effective + 1) * 100)
  expect_equal(row$ci_upper,
               stats::qbeta(0.975, effective + 1, whole - effective) * 100)
})
