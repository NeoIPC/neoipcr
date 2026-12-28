# Tests for R/calc-tables.R — per-table unit tests.
# Uses make_calc_test_ds() from helper-fixtures.R.

# The columns the wired engine adds to each figure of a department's own table,
# and those it adds to a reference's, which stores no effective value and no
# degrees of freedom (§13.1.4 item 2).
own_engine_cols <- c("effective_value", "ci_df", "no_interval",
                     "few_departments", "sparse_data", "df_low",
                     "few_patients", "n_contributing_patients")
reference_engine_cols <- setdiff(own_engine_cols, c("effective_value", "ci_df"))
# Of the tables by infection type, which hold the minimum of an SSI figure's
# interval (§13.1.4 item 2).
own_type_engine_cols <- append(own_engine_cols, "below_interval_minimum",
                               match("few_departments", own_engine_cols))
reference_type_engine_cols <- setdiff(own_type_engine_cols,
                                      c("effective_value", "ci_df"))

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
      enrolledAt = rep(as.Date("2024-01-01"), n)),
    events = make_test_events(n, enrollment_keys = seq_len(n),
      patient_keys = seq_len(n), department_key = stay),
    admissionData = make_test_admission_data(seq_len(n)))
}

# The two case-mix figures' builders and the widths of their bins, by the
# figure's variable.
fig_builders <- list(birth_weight    = neoipcr:::get_birthweight_figure_data,
                     gestational_age = neoipcr:::get_gestational_age_figure_data)
fig_widths <- c(birth_weight = 50, gestational_age = 7)

# The reference figure of `variable` over a network that keeps its records in
# numbered bins: the 1st is the 400 g bin and the 22nd week. Between the trim
# points stand the records of `inside`; those of `low` and `high` form the ends,
# each record of an end in a department of its own. An end passes the department
# test from its third record on, so the trim points stay beside the 3rd and the
# 23rd bin wherever the bins before the 3rd and after the 23rd hold 2 records.
span_figure <- function(variable, low = 1:3, inside = 5:21, high = 23:25) {
  bin <- c(low, inside, high)
  dept <- c(seq_along(low), rep_len(1:9, length(inside)), seq_along(high))
  fig_builders[[variable]](
    make_fig_trim_ds(350L + 50L * bin, dept, ga = 7L * (21L + bin) + 3L),
    reference = TRUE)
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

test_that("a department's figure and a reference's hold the same four pieces", {
  for (build in fig_builders)
    for (reference in c(FALSE, TRUE))
      expect_named(build(calc_ds, reference = reference),
                   c("density", "frequency", "location_parameters", "scale"))
})

# --- A reference figure's bars and curve (§13.11.1) ---

test_that("a reference stores its bars between its trim points alone, a department all of its own", {
  # The records of "a reference curve is stored only between its trim points"
  # below: the trim points are 875 and 1225 g, so the bars run from 900 to
  # 1200 g and leave out the 500, 800, 850, 1250, 1300, and 1500 g bins.
  trim_ds <- make_fig_trim_ds(
    c(500L, 500L, 800L, 850L, 900L, 950L, 1000L, 1050L,
      1100L, 1150L, 1200L, 1250L, 1300L, 1500L, 1500L),
    dept = c(1L, 1L, 2L, 3L, 4L, 5L, 6L, 7L, 8L, 9L, 10L, 11L, 12L, 10L, 10L))
  expect_identical(
    neoipcr:::get_birthweight_figure_data(trim_ds, reference = TRUE)$frequency,
    tibble::tibble(birth_weight_cat = seq(900, 1200, 50), n = rep(1L, 7L)))
  own <- neoipcr:::get_birthweight_figure_data(trim_ds)$frequency
  expect_identical(sum(own$n), 15L)
  expect_identical(range(own$birth_weight_cat), c(500, 1500))

  # The gestational ages of the curve's own test below: the trim points are the
  # first days of the weeks 34 and 37, so the bars are those of the weeks 34 to
  # 36, at their middles.
  ga <- c(210L, 210L, 224L, 231L, 238L, 245L, 252L, 259L, 266L, 273L, 273L)
  expect_identical(
    neoipcr:::get_gestational_age_figure_data(
      make_fig_trim_ds(ga, c(1L, 1L, 2L, 3L, 4L, 5L, 6L, 7L, 2L, 1L, 1L), ga = ga),
      reference = TRUE)$frequency,
    tibble::tibble(gestational_age_cat = c(241.5, 248.5, 255.5), n = rep(1L, 3L)))
})

test_that("a reference's bars and curve are the same however the records beyond them lie", {
  for (variable in names(fig_builders)) {
    base <- span_figure(variable, low = c(1L, 2L, 3L, 3L), high = c(23L, 23L, 24L, 25L))
    expect_gt(nrow(base$density), 0L)
    expect_identical(sum(base$frequency$n), 17L)
    others <- list(
      "within the lower end" =
        span_figure(variable, low = c(1L, 1L, 3L, 3L), high = c(23L, 23L, 24L, 25L)),
      "within the upper end" =
        span_figure(variable, low = c(1L, 2L, 3L, 3L), high = c(23L, 23L, 25L, 25L)),
      "from the lower end to the upper" =
        span_figure(variable, low = c(1L, 2L, 3L), high = c(23L, 23L, 23L, 24L, 25L)))
    for (moved in names(others)) {
      label <- paste(variable, moved)
      expect_identical(others[[moved]][c("density", "frequency", "scale")],
                       base[c("density", "frequency", "scale")], label = label)
      expect_identical(others[[moved]]$location_parameters$n,
                       base$location_parameters$n, label = label)
    }
  }
})

test_that("a reference's bars and curve do not depend on the order of its records", {
  # The bars stand in the order of their bins.
  for (variable in names(fig_builders)) {
    base <- span_figure(variable)
    expect_false(is.unsorted(base$frequency[[1L]], strictly = TRUE))
    expect_identical(span_figure(variable, inside = c(13:21, 12:5)), base,
                     label = variable)
  }
})

test_that("a reference's curve is the one its bars, its axis, and its number of records give", {
  # The curve at a point is the sum of the bars' Gaussian kernels there, over
  # all records and times the grid step. The kernels are as wide as the fallback
  # rule says of the bars' records, and at least one bin: the rule sets the
  # width over 17 bins and the floor over 3 neighbouring ones.
  cases <- list(rule = 5:21, floor = c(12L, 12L, 13L, 13L, 13L, 14L))
  for (variable in names(fig_builders)) for (case in names(cases)) {
    label <- paste(variable, case)
    width <- fig_widths[[variable]]
    figure <- span_figure(variable, inside = cases[[case]])
    drawn <- rep(figure$frequency[[1L]], figure$frequency$n)
    expect_length(drawn, length(cases[[case]]))
    by_rule <- stats::bw.nrd0(drawn)
    expect_identical(by_rule > width, case == "rule", label = label)
    x <- figure$density[[1L]]
    expect_gt(length(x), 1L)
    step <- (figure$scale$max - figure$scale$min) / 511
    expect_equal(x[2L] - x[1L], step, label = label)
    expected <- vapply(x, \(at) sum(stats::dnorm(at, drawn, max(by_rule, width))),
                       numeric(1)) * step / figure$location_parameters$n
    expect_lt(max(abs(figure$density$density - expected)), 1e-3 * max(expected),
              label = label)
    # The height is over all records, so the values sum below the bars' share.
    expect_lt(sum(figure$density$density),
              length(drawn) / figure$location_parameters$n)
  }
})

test_that("a reference's bars leave out two ends that hold records and pass the department test", {
  # Each end passes by itself, and so do the two together. An end without a
  # record passes nowhere, so both hold records.
  records <- withr::with_seed(20261226L, lapply(1:12, \(i) {
    n <- sample(c(40L, 80L, 160L), 1L)
    list(bw = as.integer(pmax(round(stats::rnorm(n, 1050, 260)), 380)),
         dept = sample.int(9L, n, replace = TRUE))
  }))
  drawn <- 0L
  for (network in records) {
    ds <- make_fig_trim_ds(network$bw, network$dept)
    figure <- neoipcr:::get_birthweight_figure_data(ds, reference = TRUE)
    if (nrow(figure$frequency) == 0L)
      next
    drawn <- drawn + 1L
    joined <- neoipcr:::.figure_record_departments(ds, ds$patients$birth_weight)
    centre <- neoipcr:::bw50(joined$value, as_factor = FALSE)
    curve <- range(figure$density$birth_weight)
    ends <- list(lower = joined[centre < curve[1L], ],
                 upper = joined[centre > curve[2L], ])
    expect_identical(
      figure$location_parameters$n - sum(figure$frequency$n),
      nrow(ends$lower) + nrow(ends$upper))
    for (end in c(ends, list(both = dplyr::bind_rows(ends))))
      expect_true(neoipcr:::.tail_department_test(end))
  }
  expect_gt(drawn, 5L)
  expect_false(neoipcr:::.tail_department_test(
    tibble::tibble(patient_key = integer(), value = double(),
                   enrollment_department_key = integer())))
})

test_that("a reference without a record between its trim points stores neither bars nor a curve", {
  for (variable in names(fig_builders)) {
    figure <- span_figure(variable, inside = integer())
    expect_identical(figure$location_parameters$n, 6L)
    for (piece in c("density", "frequency"))
      expect_identical(nrow(figure[[piece]]), 0L, label = paste(variable, piece))
    expect_named(figure$frequency, c(paste0(variable, "_cat"), "n"))
    expect_named(figure$density, c(variable, "density"))
  }
})

test_that("a reference of fewer than 10 records stores the bars of its span like any other", {
  # The figure's drawing from 10 records on is the reports' rule (§13.11.1). One
  # record between the trim points draws one bar and the kernel over it, at a
  # seventh of its height.
  for (variable in names(fig_builders)) {
    figure <- span_figure(variable, inside = 12L)
    expect_identical(figure$frequency$n, 1L)
    expect_identical(figure$location_parameters$n, 7L)
    step <- (figure$scale$max - figure$scale$min) / 511
    # As a ratio, since expect_equal() compares values this small by their
    # difference and not in proportion.
    peak <- stats::dnorm(0) / fig_widths[[variable]] * step / 7
    expect_equal(max(figure$density$density) / peak, 1, tolerance = 1e-2,
                 label = variable)
  }
})

test_that("a class shows its own infants in the bins its bounds cut where they pass the department test, and its other bars are the overall reference's", {
  # The classes cut the bins of 500, 1000, and 1500 g, whose records stand on
  # either side of the bound. Such a bin is the outermost one of its class,
  # whose bar holds the class's infants alone; every other bin lies whole
  # within the class.
  bw <- c(400L, 410L, 420L, 480L, 490L, 500L, 510L, 520L, rep(seq(550L, 950L, 50L), 3L),
          980L, 990L, 995L, 1000L, 1005L, 1010L, 1020L, rep(seq(1050L, 1450L, 50L), 3L),
          1480L, 1490L, 1495L, 1500L, 1510L, 1600L, 1700L, 1800L)
  dept <- rep_len(1:7, length(bw))
  figure_of <- function(ds, bounds) neoipcr:::get_birthweight_figure_data(
    neoipcr:::.narrow_edition_import(ds, bounds), reference = TRUE)
  ds <- make_fig_trim_ds(bw, dept = dept)
  overall <- neoipcr:::get_birthweight_figure_data(ds, reference = TRUE)$frequency
  bars <- stats::setNames(overall$n, overall$birth_weight_cat)
  expect_true(all(c("500", "1000", "1500") %in% names(bars)))
  cut <- list("500–999 g" = c(`500` = 3L, `1000` = 3L),
              "1000–1499 g" = c(`1000` = 4L, `1500` = 3L))
  for (class in names(cut)) {
    figure <- figure_of(ds, neoipcr:::.reference_editions[[class]])
    shown <- stats::setNames(figure$frequency$n, figure$frequency$birth_weight_cat)
    ends <- names(cut[[class]])
    expect_identical(names(shown), as.character(seq(
      as.numeric(ends[1]), as.numeric(ends[2]), 50)), label = class)
    expect_identical(shown[ends], cut[[class]], label = class)
    within <- setdiff(names(shown), ends)
    expect_identical(shown[within], bars[within], label = class)
    expect_equal(range(figure$density$birth_weight),
                 c(figure$scale$min, figure$scale$max), label = class)
  }

  # The class's 3 infants of 975 to 999 g lie in one department: that end takes
  # in the bin beside it, as an end of the overall report does, and the other
  # keeps its bar.
  dept[bw %in% c(980L, 990L, 995L)] <- 1L
  figure <- figure_of(make_fig_trim_ds(bw, dept = dept),
                      neoipcr:::.reference_editions[["500–999 g"]])
  expect_equal(range(figure$frequency$birth_weight_cat), c(500, 900))
  expect_lt(max(figure$density$birth_weight), figure$scale$max - 50)

  # An end that the range leaves open leaves out its extremes, and so does the
  # figure of the gestational ages in a class.
  open <- figure_of(ds, list(birth_weight_to = 999L))
  expect_equal(max(open$frequency$birth_weight_cat), 1000)
  expect_gt(min(open$density$birth_weight), open$scale$min)
  weeks <- neoipcr:::get_gestational_age_figure_data(
    neoipcr:::.narrow_edition_import(
      make_fig_trim_ds(rep(seq(550L, 950L, 50L), each = 7L), dept = rep(1:7, 9L),
                       ga = rep(168L + 7L * (0:8), each = 7L)),
      neoipcr:::.reference_editions[["500–999 g"]]), reference = TRUE,
    overall_weeks = 171.5 + 7 * (0:8))
  expect_equal(range(weeks$frequency$gestational_age_cat), c(178.5, 220.5))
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

test_that("a reference whose trim points cross stores neither a curve nor bars", {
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
  figure <- neoipcr:::get_birthweight_figure_data(crossed, reference = TRUE)
  expect_equal(nrow(figure$density), 0L)
  expect_equal(nrow(figure$frequency), 0L)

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

  # The curve is drawn from the records between the trim points, those of the weeks 29
  # and 30. Days 206 and 203 both fall in the 29th completed week (203..209, middle
  # 206.5), so moving a record within its own week leaves the curve unchanged. A curve
  # drawn from the exact days would move with this change.
  same_week <- ga
  same_week[4] <- 203L
  expect_equal(
    neoipcr:::get_gestational_age_figure_data(
      make_fig_trim_ds(same_week, dep, ga = same_week), reference = TRUE)$density,
    base)

  # A record moved into another week of the span changes the curve: day 210 is in week 30
  # (middle 213.5). The curve is thus governed by the week, not the day.
  other_week <- ga
  other_week[4] <- 210L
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

# A dataset of `counts` infants per completed week, from the week 22 on, each
# week's in the departments `dept` names, or one in each of the first ones; the
# birth weights rise with the weeks.
make_weeks_ds <- function(counts, dept = list()) {
  weeks <- 21L + seq_along(counts)
  of <- lapply(seq_along(counts), \(i)
    dept[[as.character(weeks[i])]] %||% rep_len(1:7, counts[i]))
  week <- rep(weeks, lengths(of))
  make_fig_trim_ds(500L + 50L * (week - 22L), dept = unlist(of), ga = week * 7L)
}
# The completed weeks whose bars a reference's figure of the gestational ages
# holds: the overall one's, or a range's within an edition of the import.
weeks_shown <- function(figure) (figure$frequency$gestational_age_cat - 3.5) / 7
overall_weeks_figure <- function(ds)
  neoipcr:::get_gestational_age_figure_data(ds, reference = TRUE)
range_figure <- function(ds, bounds)
  neoipcr:::get_gestational_age_figure_data(
    neoipcr:::.narrow_edition_import(ds, bounds), reference = TRUE,
    overall_weeks = overall_weeks_figure(ds)$frequency$gestational_age_cat)
weeks_24_to_27 <- list(gestational_age_from = 24L, gestational_age_to = 27L)

test_that("a range's figure of the gestational ages shows its outermost weeks where the overall report does", {
  # Of the weeks 22 to 33, the overall report leaves out 22 and 23 together, and
  # 33. Each other holds an infant in each of 7 departments.
  ds <- make_weeks_ds(c(1L, 3L, rep(7L, 9L), 3L), dept = list(`33` = 4:6))
  overall <- overall_weeks_figure(ds)
  expect_equal(weeks_shown(overall), 24:32)
  for (bounds in list(24:27, 28:31)) {
    figure <- range_figure(ds, list(
      gestational_age_from = min(bounds), gestational_age_to = max(bounds)))
    expect_equal(weeks_shown(figure), bounds)
    expect_identical(
      figure$frequency$n,
      overall$frequency$n[weeks_shown(overall) %in% bounds])
    # The curve then runs over the whole axis.
    expect_equal(range(figure$density$gestational_age),
                 c(figure$scale$min, figure$scale$max))
  }

  # The other variable's figure of the range keeps leaving out its ends, as the
  # overall report's does, and so does the end that a range leaves open.
  weights <- neoipcr:::get_birthweight_figure_data(
    neoipcr:::.narrow_edition_import(ds, weeks_24_to_27), reference = TRUE)
  expect_equal(weights$frequency$birth_weight_cat, c(650, 700))
  open <- range_figure(ds, list(gestational_age_to = 27L))
  expect_equal(weeks_shown(open), 24:27)
  expect_gt(min(open$density$gestational_age), open$scale$min + 7)
})

test_that("a range's figure leaves out an outermost week that does not pass the department test, or that the overall report leaves out", {
  # 5 of the 7 infants of the week 27 lie in one department, so that the end
  # takes in the week 26, as an end of the overall report does.
  uneven <- make_weeks_ds(c(1L, 3L, rep(7L, 9L), 3L),
                          dept = list(`27` = c(1, 1, 1, 1, 1, 2, 3), `33` = 4:6))
  expect_true(27 %in% weeks_shown(overall_weeks_figure(uneven)))
  figure <- range_figure(uneven, weeks_24_to_27)
  expect_equal(weeks_shown(figure), 24:25)
  expect_equal(min(figure$density$gestational_age), figure$scale$min)
  expect_lt(max(figure$density$gestational_age), figure$scale$max - 7)

  # The week 24 passes by itself, but the overall report leaves it out together
  # with the two before it.
  small <- make_weeks_ds(
    c(1L, 1L, 3L, rep(7L, 9L)),
    dept = list(`22` = 1, `23` = 1, `24` = 2:4, `27` = c(1, 1, 1, 1, 1, 2, 3)))
  expect_equal(min(weeks_shown(overall_weeks_figure(small))), 25)
  expect_equal(weeks_shown(range_figure(small, weeks_24_to_27)), 25)

  # An import with the bounds of its own has no overall report beside it: the
  # test alone decides.
  bound <- neoipcr:::get_gestational_age_figure_data(
    neoipcr:::.narrow_edition_import(small, weeks_24_to_27), reference = TRUE)
  expect_equal(weeks_shown(bound), 24:25)
})

test_that("the reference of a gestational-age range takes the weeks that the overall reference shows", {
  # The infants of the week 24, in 3 departments, pass the department test as
  # those of the week 27 do, but the overall reference leaves that week out
  # together with the two infants before it, who lie in 1 other department.
  week <- c(22L, 23L, rep(24L, 3L), rep(25:33, each = 7L))
  ds <- make_row_test_ds(
    c(1L, 1L, 2:4, rep(1:7, 9L)), 500L + 60L * (week - 22L),
    gest_texts = paste0(week, "+3"))
  ds$patients$total_gestation_days <- week * 7L + 3L
  overall <- calculate_reference_data(ds, use_cache = FALSE)$gestational_age_figure
  range <- calculate_reference_data(
    ds, edition = "24–27 weeks", use_cache = FALSE)$gestational_age_figure
  expect_equal(weeks_shown(overall), 25:32)
  expect_equal(weeks_shown(range), 25:27)
  expect_identical(range$frequency$n, rep(7L, 3L))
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
  # grid points cover.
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
  # enough days for a department to enter the quartiles, but the blank key is
  # none.
  expect_gte(ref$n_patient_days$total, 50L)
  expect_identical(ref$n_patient_days$quartile_departments, 0L)
})

test_that("a stay without a department stands in none of the build's department counts", {
  # The min-cell pool fixture once as built and once with patient 33's stay
  # added without a department: the record counts in the totals, as it counts
  # in `n`, and stands in none of the build's counts of departments
  # (§13.10.4, §13.11.1).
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
  expect_identical(ref$n_departments, 3L)
  expect_identical(ref$n_departments, ref_without$n_departments)
  expect_identical(ref$n_surgical_departments, ref_without$n_surgical_departments)
  expect_identical(ref$n_patient_days, ref_without$n_patient_days)
  expect_identical(ref$n_surgical_patients, ref_without$n_surgical_patients)
  expect_identical(ref$n_surgical_procedures, ref_without$n_surgical_procedures)
  expect_identical(ref$n_infections, ref_without$n_infections)
  # The stay stands in the totals that hold it: one patient and one
  # enrolment more than the same dataset without the stay.
  expect_identical(ref$n_patients$total, ref_without$n_patients$total + 1L)
  expect_identical(ref$n_enrollments$total, ref_without$n_enrollments$total + 1L)
  # A dataset of departments of its own counts them alike.
  own <- calculate_department_data(with, use_cache = FALSE)
  expect_identical(own$n_departments, 3L)
  expect_equal(own$n_enrollments$total, ref$n_enrollments$total)
})

test_that("a procedure on a form not yet completed on a stay without a department stands in none of the build's surgical department counts", {
  # The min-cell pool fixture once as built and once with patient 33's stay
  # added without a department, its procedure on a form not yet completed — a
  # stay a dataset can hold outright, on a form its status has not completed.
  # The procedure counts in the totals: `get_surgery_counts()` reads every
  # event, with no form status and no enrolment status, and §13.9 takes the
  # totals from that denominator's overall row. It stands in no department
  # count: §13.10.1's denominator behind the SSI rate
  # table reads only completed forms, so this open one reaches it as neither a
  # department's procedure nor the blank-department procedure its check names.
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
                          status = factor("COMPLETED",
                            levels = c("ACTIVE", "COMPLETED", "CANCELLED"))))
  stay_event <- make_test_events(
    1L, enrollment_keys = 33L, patient_keys = 33L,
    event_type_keys = "pro", occurredAt = as.Date("2024-01-06"),
    department_key = NA_integer_,
    status = factor("ACTIVE",
      levels = c("ACTIVE", "COMPLETED", "VISITED", "SCHEDULE", "OVERDUE", "SKIPPED")))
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
  expect_identical(ref$n_surgical_departments,
                   ref_without$n_surgical_departments)
  # The procedure keeps its place in the totals: one operated patient and one
  # operation more.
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
       fn = get_patients_exposed_table,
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

# The exported getters below reach get_risk_time() without passing either
# calculate_* entry point, so each guards the patient eligibility columns at its
# own entry: the classed refusal must then name the getter the caller wrote, not
# the internal get_risk_time() it reaches, because that getter is the function
# whose help the reader opens. Removing a getter's entry guard sends the refusal
# back to get_risk_time() and turns that getter's test red.

guard_entry_fns <- list(
  list(name = "get_usage_density_rate_table", fn = get_usage_density_rate_table),
  list(name = "get_antibiotic_utilization_table", fn = get_antibiotic_utilization_table),
  list(name = "get_abr_infection_rate_table", fn = get_abr_infection_rate_table),
  list(name = "get_incidence_density_rate_table", fn = get_incidence_density_rate_table),
  list(name = "get_dev_ass_incidence_density_rate_table",
       fn = get_dev_ass_incidence_density_rate_table)
)

for (entry in guard_entry_fns) {
  local({
    nm <- entry$name
    fn <- entry$fn
    test_that(paste0(
      nm,
      " refuses a dataset lacking the eligibility columns, naming itself"), {
      ds <- calc_ds
      ds$patients <- dplyr::select(
        ds$patients, -"birth_weight", -"total_gestation_days")
      cnd <- expect_error(
        fn(ds, use_cache = FALSE, include_quartiles = FALSE),
        class = "neoipcr_unmet_import_options")
      msg <- conditionMessage(cnd)
      expect_match(msg, nm, fixed = TRUE)
      expect_match(msg, "birth_weight", fixed = TRUE)
      expect_match(msg, "total_gestation_days", fixed = TRUE)
    })
  })
}

test_that("every table builder takes a pseudonymized event tier", {
  # Under the "pseudo" tier the findings carry `pathogen_key` and
  # `secondary_bsi` and the events carry the dates, types, and links, and a rare
  # infectious agent's small cells are the published figures' own disclosure
  # controls' concern, not the import tier's — so every wired table computes from
  # a pseudonymized import. The fixture's tibbles are full and only the recorded
  # option is set to "pseudo", so this pins the precondition alone.
  ds <- calc_ds
  ds$metadata$dataset_options$include_event <- "pseudo"
  for (entry in table_fns) {
    build <- if (entry$has_q)
      \() entry$fn(ds, use_cache = FALSE, include_quartiles = FALSE)
    else
      \() entry$fn(ds, use_cache = FALSE)
    expect_no_error(build())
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

test_that("usage_density_rate_table has 16 factor rows", {
  result <- get_usage_density_rate_table(calc_ds, use_cache = FALSE,
    include_quartiles = FALSE)
  expect_equal(nrow(result), 16L)
})

test_that("the usage density table holds the not-classified factor at 0 with its interval", {
  # The fixture's substances all carry an AWaRe category: the factor holds
  # 0 days over the fixture's 47 patient-days. Its figure is 0, so its own
  # design effect is out of the question (API design §13.1.4 item 4) and
  # the row takes the fallback: Kish's effective number of the fixture's
  # patients divides the denominator, leaving the zero to rest on that
  # number of effective days (§13.1.4 item 3). The exact Poisson of the raw
  # 47 patient-days would stand far narrower; a zero's interval rests on
  # the corrected days, not the raw ones.
  result <- get_usage_density_rate_table(calc_ds, use_cache = FALSE,
    include_quartiles = FALSE)
  row <- result[result$factor == "nc", ]
  expect_equal(nrow(row), 1L)
  expect_equal(row$n, 0L)
  expect_equal(row$effective_value, 0)
  kish <- neoipcr:::.kish_effective_number(c(15, 16, 16))
  gamma <- neoipcr:::.gamma_rate_ci(0, kish, multiplier = 100)
  expect_equal(row$ci_lower, gamma$lower)
  expect_equal(row$ci_upper, gamma$upper)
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
  # Six departments of 100 patient-days, one patient each of 100 days, and
  # entries of 2 to 6 days of J01CR02 - the fixture's metadata gives it the
  # ATC5 group J01CR - in departments 1 to 5, department 6 without an entry.
  # Each row takes its department's own rung of the ladder of §13.1.4 item 4:
  # its CR2 design effect over the six departments rests on 5 degrees of
  # freedom, below 8, and its own effect is smaller than the fallback, so
  # the figure falls to Kish's effective number of the dataset's patients,
  # (6 * 100)^2 / (6 * 100^2) = 6, over the row's own days - which is 6
  # effective days and a count of 20 / (600 / 6) = 0.2. The group takes the
  # gamma interval over that, the substance the Clopper-Pearson one; neither
  # is the exact Poisson of the raw 20 days, which stands far narrower.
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
  # The fallback rung: the CR2 effect over the departments is left aside
  # (below 8 degrees of freedom and under the fallback), the figure rests on
  # Kish's effective number of the patients' days.
  expect_equal(group$df_low, TRUE)
  kish <- neoipcr:::.kish_effective_number(rep(100, 6))
  expect_equal(kish, 6)
  effect <- 600 / kish
  gamma <- neoipcr:::.gamma_rate_ci(20 / effect, 600 / effect,
                                    multiplier = 1000)
  cp <- neoipcr:::.clopper_pearson_ci(20 / effect, 600 / effect,
                                      scale = 1000)
  expect_equal(group$ci_lower, gamma$lower)
  expect_equal(group$ci_upper, gamma$upper)
  expect_equal(substance$ci_lower, cp$lower)
  expect_equal(substance$ci_upper, cp$upper)
  # The fallback counts, not the raw ones: the exact Poisson of the raw 20
  # days stands far narrower, and it is what these two methods replace.
  exact <- neoipcr:::neoipc_poisson_ci(20, 600, multiplier = 1000)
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
  own <- calculate_department_data(ds, use_cache = FALSE)
  expect_equal(as.integer(own$n_surgical_departments), 1L)
  expect_equal(own$n_surgical_procedures$total, 1L)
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
  # Every key ends in the layout of the cached values (R/cache.R).
  v <- paste0("[.]v", as.character(neoipcr:::.surgical_definitions_version()),
              neoipcr:::.cache_key(ds, ""), "$")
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
  # pneumonia in the first, each three times over: all 15 departments enter
  # every row's quartiles.
  q <- get_incidence_density_rate_table(
    repeat_departments(make_infection_kinds_quartiles_test_ds()),
    use_cache = FALSE)
  row <- function(inf) q[q$inf == inf, ]
  expect_equal(q$quartile_departments, rep(15L, 9L))
  # The sepsis (three, two, one, one, one infections in the five departments),
  # the recognized-pathogen sepses (two, two, none, one, one), and the
  # composite (four, two, one, one, one) pass the gate; over 100 patient-days
  # each, their rates per 1000 patient-days quartile at 10, 10, 20.
  interval_cols <- c("q1_ci_lower", "q1_ci_upper", "q2_ci_lower",
                    "q2_ci_upper", "q3_ci_lower", "q3_ci_upper")
  open_flags <- paste0("q", rep(1:3, each = 2L), "_ci_",
                       rep(c("lower", "upper"), 3L), "_open")
  for (inf in c("bsi", "bsi_recognized", "si")) {
    expect_equal(row(inf)$q1, 10, tolerance = 1e-8)
    expect_equal(row(inf)$q2, 10, tolerance = 1e-8)
    expect_equal(row(inf)$q3, 20, tolerance = 1e-8)
    # The order-statistic interval (§13.1.4) stands with its open ends stored
    # as NA under their flag: of 15 departments, the first quartile's upper
    # limit and the third's lower one are the 8th lowest rate, 10, and the
    # median's limits the 4th and the 12th, 10 and 20, while the first
    # quartile's lower end and the third's upper one are open. Every bound is
    # NA exactly where its flag reads open, so an interval stands rather than
    # a bare quartile.
    for (i in seq_along(interval_cols))
      expect_identical(is.na(row(inf)[[interval_cols[i]]]),
                       isTRUE(row(inf)[[open_flags[i]]]),
                       info = paste(inf, interval_cols[i]))
    expect_equal(row(inf)$q1_ci_upper, 10, tolerance = 1e-8)
    expect_equal(row(inf)$q2_ci_lower, 10, tolerance = 1e-8)
    expect_equal(row(inf)$q2_ci_upper, 20, tolerance = 1e-8)
    expect_equal(row(inf)$q3_ci_lower, 10, tolerance = 1e-8)
    expect_true(row(inf)$q1_ci_lower_open)
    expect_false(row(inf)$q2_ci_lower_open)
    expect_false(row(inf)$q2_ci_upper_open)
    expect_true(row(inf)$q3_ci_upper_open)
  }
  # The commensal, the recorded culture-negative, and the pneumonia, each in
  # one of the five departments, and the NEC rows without infections fall
  # below the gate, quartiles and intervals `NA` though their departments
  # enter.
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
  # The 16 patients stand in 3 departments, too few for a pooled interval
  # (§13.1.4 item 2): the row says so, and names the departments as the reason.
  expect_true(is.na(cvc$ci_lower))
  expect_true(is.na(cvc$ci_upper))
  expect_true(cvc$no_interval)
  expect_true(cvc$few_departments)
  expect_true(cvc$sparse_data)
  # Without an interval, no flag speaks of its degrees of freedom.
  expect_false(cvc$df_low)
  expect_false(cvc$few_patients)
  expect_true(is.na(cvc$n_contributing_patients))

  cvc_days <- result[result$factor == "cvc" & result$measure == "mean_days", ]
  expect_equal(cvc_days$n, 31L)
  expect_equal(cvc_days$pooled, 31 / 7, tolerance = 0.01)
  # From 3 departments the mean has no interval either.
  expect_true(is.na(cvc_days$ci_lower))
  expect_true(is.na(cvc_days$ci_upper))
  expect_true(cvc_days$few_departments)

  hm <- result[result$factor == "human_milk" & result$measure == "patients_exposed", ]
  hm_days <- result[result$factor == "human_milk" & result$measure == "mean_days", ]
  expect_equal(hm$n, 8L)
  expect_equal(hm$pooled, 8 / 16 * 100)
  expect_true(hm$few_departments)
  expect_equal(hm_days$n, 55L)
  expect_equal(hm_days$pooled, 55 / 8, tolerance = 0.01)
})

# The CVC's row of mean days, over patients whose CVC-days `days` holds, a vector
# for each department.
mean_cvc_days <- function(days, reference) {
  table <- get_patients_exposed_table(
    make_clustered_calc_test_ds(tibble::tibble(
      patient_key = seq_along(unlist(days)),
      department_key = rep(seq_along(days), lengths(days)),
      patient_days = 40L, cvc_days = as.integer(unlist(days)))),
    use_cache = FALSE, include_quartiles = reference)
  table[table$factor == "cvc" & table$measure == "mean_days", ]
}

test_that("a department's mean days have the gamma interval on effective counts, its exposed patients the clusters", {
  # The limits are worked out in matrices by the 7 steps of §13.1.4, apart from
  # the package. A patient without a CVC-day is no exposed one.
  days <- c(1, 2, 2, 3, 4, 5, 6, 8, 10, 13, 20, 34)
  row <- mean_cvc_days(list(c(days, 0, 0)), reference = FALSE)
  # The upper limit rests on the design effect that it has there: 24.08 in place
  # of the 12.89 of the figure, whose limit of 17.47 is 1.94 times the mean.
  expect_equal(c(row$pooled, row$ci_lower, row$ci_upper),
               c(9, 3.976326, 21.952082), tolerance = 1e-6)
  # The flag rests on the number of exposed patients, 12, as without an interval.
  expect_equal(row$effective_value, 12)
  expect_identical(
    unlist(row[c("no_interval", "sparse_data", "df_low", "few_patients")], use.names = FALSE),
    c(FALSE, TRUE, FALSE, FALSE))

  # 4 patients leave 3 degrees of freedom: the larger of their own effect and of
  # that of an effective count equal to their number. The own one is larger
  # here, and its lower limit, 0.62, stands at the least mean there can be, 1.
  # Its part above 1 doubles at the upper limit, no more.
  row <- mean_cvc_days(list(c(2, 3, 5, 14)), reference = FALSE)
  expect_equal(c(row$ci_lower, row$ci_upper), c(1, 34.737217), tolerance = 1e-6)
  expect_true(row$df_low)
  expect_true(row$few_patients)
  # 4 alike patients: the effective count of 4.
  row <- mean_cvc_days(list(c(6, 6, 6, 6)), reference = FALSE)
  expect_equal(c(row$ci_lower, row$ci_upper), c(1.634798, 20.657088), tolerance = 1e-6)
  # 1 patient, an effective count of 1.
  row <- mean_cvc_days(list(7), reference = FALSE)
  expect_equal(c(row$ci_lower, row$ci_upper), c(1, 61.694322), tolerance = 1e-6)
})

test_that("the pooled mean days have the gamma interval on effective counts, the departments the clusters", {
  days <- list(c(1, 4, 7), c(2, 2, 9, 11), c(3, 5), c(1, 1, 2, 6, 20), c(8, 12), c(5, 5, 6))
  row <- mean_cvc_days(days, reference = TRUE)
  expect_equal(row$pooled, 110 / 19)
  # 4.23 and 7.94, rounded outwards as a reference stores them.
  expect_equal(c(row$ci_lower, row$ci_upper), c(4.2, 8))
  expect_false(row$no_interval)
  # 3.9 degrees of freedom.
  expect_true(row$df_low)
  # Fewer than 5 departments leave no interval, and say so.
  row <- mean_cvc_days(days[1:4], reference = TRUE)
  expect_true(all(is.na(c(row$ci_lower, row$ci_upper))))
  expect_identical(unlist(row[c("no_interval", "few_departments", "sparse_data", "df_low")],
                          use.names = FALSE), c(TRUE, TRUE, TRUE, FALSE))
  # The sparse-data flag rests on the effective number of exposed patients and
  # not on that of their days: 8 patients in 8 departments have far more than 16
  # days, and 64 of them alike in their days are enough.
  row <- mean_cvc_days(as.list(rep(c(10, 12), 4L)), reference = TRUE)
  expect_false(row$no_interval)
  expect_true(row$sparse_data)
  row <- mean_cvc_days(rep(list(rep(c(10, 12), 4L)), 8L), reference = TRUE)
  expect_false(row$sparse_data)
})

test_that("the exposed patients' share rests on the departments' clustering, and counts a patient of two departments once", {
  # Five departments of six patients expose 1, 2, 3, 4, and 5 of them to a CVC.
  # Patient 7's stay in department 2 is made patient 1's, who stays in
  # department 1 as well and is exposed in both: 14 of 29 patients in the row,
  # while each department still counts its own six.
  ds <- make_exposure_quartiles_test_ds()
  ds$enrollments$patient_key[ds$enrollments$patient_key == 7L] <- 1L
  ds$events$patient_key[ds$events$patient_key == 7L] <- 1L
  ds$patients <- ds$patients[ds$patients$patient_key != 7L, ]
  result <- get_patients_exposed_table(ds, use_cache = FALSE)
  cvc <- result[result$factor == "cvc" &
                  result$measure == "patients_exposed", ]
  expect_equal(cvc$n, 14L)
  expect_equal(cvc$pooled, 14 / 29 * 100)
  de <- neoipcr:::.design_effect(1:5, rep(6, 5), family = "binomial")
  ci <- neoipcr:::.clopper_pearson_ci(14 / de$effect, 29 / de$effect,
                                      scale = 100)
  # A sparse share's limits stand in whole percents.
  expect_true(cvc$sparse_data)
  expect_equal(c(cvc$ci_lower, cvc$ci_upper),
               c(floor(ci$lower), ceiling(ci$upper)))
  expect_false(cvc$no_interval)
  expect_false(cvc$few_departments)
  # Five departments leave 4 degrees of freedom.
  expect_true(cvc$df_low)
})

test_that("patients_exposed_table keeps a factor without exposed patients, at zero and without a mean", {
  result <- get_patients_exposed_table(exposure_ds, use_cache = FALSE)
  share <- result[result$factor == "probiotic" &
                    result$measure == "patients_exposed", ]
  expect_equal(share$n, 0L)
  expect_equal(share$pooled, 0)
  # A pooled share of none prints no interval: it rests on no events to
  # estimate from, so §13.1.3 gives it no bounds and §13.1.2 flags it.
  expect_true(is.na(share$ci_lower))
  expect_true(is.na(share$ci_upper))
  expect_true(share$no_interval)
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
  # The department's own table over no patients: the exposed patients' share
  # counts each patient once, so it is never `few_patients`, even over no
  # patient at all - its precision rests on the flag on its effective
  # denominator (§13.1.2). Its mean days are not a patients-once share, so
  # they stay `few_patients`, and the reference table's share is never so by
  # role.
  own <- get_patients_exposed_table(
    make_empty_calc_test_ds(), use_cache = FALSE, include_quartiles = FALSE)
  expect_false(any(own$few_patients[own$measure == "patients_exposed"]))
  expect_true(all(own$few_patients[own$measure == "mean_days"]))
  expect_false(any(result$few_patients[result$measure == "patients_exposed"]))
})

test_that("patients_exposed_table gives the departments' quartiles where 15 enter", {
  quart_ds <- repeat_departments(make_exposure_quartiles_test_ds())
  result <- get_patients_exposed_table(quart_ds, use_cache = FALSE)
  # The CVC share: departments of six patients exposing one, two, three,
  # four and five of them enter, three of each, and their shares, a third, a
  # half and two thirds of a hundred percent, are the quartiles.
  cvc_share <- result[result$factor == "cvc" &
                        result$measure == "patients_exposed", ]
  expect_equal(cvc_share$quartile_departments, 15L)
  expect_equal(c(cvc_share$q1, cvc_share$q2, cvc_share$q3),
               100 * c(2, 3, 4) / 6, tolerance = 0.01)
  # The share's order-statistic interval (§13.1.4): its lower limit is open
  # at the smallest share, its upper limit the 8th lowest of the 15, three of
  # six patients.
  expect_true(cvc_share$q1_ci_lower_open)
  expect_equal(cvc_share$q1_ci_upper, 100 * 3 / 6, tolerance = 0.01)
  # The CVC mean days enter only in the three departments of five exposed
  # patients, so too few departments show it.
  cvc_mean <- result[result$factor == "cvc" &
                      result$measure == "mean_days", ]
  expect_equal(cvc_mean$quartile_departments, 3L)
  expect_true(all(is.na(cvc_mean[c("q1", "q2", "q3")])))
  # Human milk: the mean days one to five by department, over five exposed
  # patients or more in every department, give the quartiles 2, 3 and 4;
  # its shares, 83 1/3, 83 1/3 and 100 percent.
  hm_share <- result[result$factor == "human_milk" &
                       result$measure == "patients_exposed", ]
  expect_equal(hm_share$quartile_departments, 15L)
  expect_equal(c(hm_share$q1, hm_share$q2, hm_share$q3),
               c(100 * 5 / 6, 100 * 5 / 6, 100), tolerance = 0.01)
  hm_mean <- result[result$factor == "human_milk" &
                      result$measure == "mean_days", ]
  expect_equal(hm_mean$quartile_departments, 15L)
  expect_equal(c(hm_mean$q1, hm_mean$q2, hm_mean$q3), c(2, 3, 4))
  # The pooled mean's gamma interval, 2.268 to 4.004, stands beside the quartiles'
  # order-statistic intervals of §13.1.4, which count each department's mean
  # once. Of 15 means, the first quartile's upper limit and the third's lower
  # one are the 8th lowest, 3, and the median's limits the 4th and the 12th, 2
  # and 4; the first quartile's lower end and the third's upper one are open.
  expect_equal(c(hm_mean$ci_lower, hm_mean$ci_upper), c(2.2, 4.1))
  expect_identical(is.na(hm_mean$q1_ci_lower), hm_mean$q1_ci_lower_open)
  expect_equal(hm_mean$q1_ci_upper, 3)
  expect_false(hm_mean$q2_ci_lower_open)
  expect_false(hm_mean$q2_ci_upper_open)
  expect_equal(hm_mean$q2_ci_lower, 2)
  expect_equal(hm_mean$q2_ci_upper, 4)
  expect_equal(hm_mean$q3_ci_lower, 3)
  expect_true(hm_mean$q1_ci_lower_open)
  expect_true(hm_mean$q3_ci_upper_open)
  # A share's quartiles keep their intervals: the first's lower limit is open
  # at the smallest share, its upper one the 8th lowest, 83 1/3 percent, and
  # the median's upper one the 12th, the whole.
  expect_true(hm_share$q1_ci_lower_open)
  expect_equal(hm_share$q1_ci_upper, 100 * 5 / 6, tolerance = 0.01)
  expect_equal(hm_share$q2_ci_upper, 100, tolerance = 0.01)
  # The pooled figures the quartiles sit beside.
  expect_equal(cvc_share$pooled, 15 / 30 * 100)
  expect_equal(cvc_mean$pooled, 56 / 15, tolerance = 0.01)
  expect_equal(hm_share$pooled, 27 / 30 * 100)
  expect_equal(hm_mean$pooled, 3)
  # Without the 15th department's six patients, 14 enter and show no quartile.
  fewer_ds <- quart_ds
  for (slot in c("patients", "enrollments", "events"))
    fewer_ds[[slot]] <- fewer_ds[[slot]][
      !fewer_ds[[slot]]$patient_key %in% 85:90, ]
  fewer_ds$surveillanceEndData <- fewer_ds$surveillanceEndData[
    fewer_ds$surveillanceEndData$event_key %in% fewer_ds$events$event_key, ]
  fewer <- get_patients_exposed_table(fewer_ds, use_cache = FALSE)
  fewer <- fewer[(fewer$factor == "cvc" & fewer$measure == "patients_exposed") |
                   fewer$factor == "human_milk", ]
  expect_equal(fewer$quartile_departments, rep(14L, 3L))
  expect_true(all(is.na(fewer[c("q1", "q2", "q3")])))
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
  # would empty department 1, in each of the three copies of the five
  # departments, and show 12 entering departments instead of 15, with the CVC
  # share's quartiles gone NA.
  moved_ds <- make_exposure_quartiles_test_ds()
  moved_ds$patients$department_key[
    moved_ds$patients$department_key == 1L] <- 2L
  result <- get_patients_exposed_table(repeat_departments(moved_ds),
                                       use_cache = FALSE)
  cvc_share <- result[result$factor == "cvc" &
                        result$measure == "patients_exposed", ]
  expect_equal(cvc_share$quartile_departments, 15L)
  expect_equal(c(cvc_share$q1, cvc_share$q2, cvc_share$q3),
               100 * c(2, 3, 4) / 6, tolerance = 0.01)
})

test_that("exposed mean days over equal exposure stand at the design effect's count", {
  result <- get_patients_exposed_table(
    make_exposure_mean_equal_test_ds(), use_cache = FALSE)
  mean_days <- result[result$factor == "cvc" &
                        result$measure == "mean_days", ]
  # Every exposed patient shares four days, so the design effect of the patients
  # is 1: the effective number is the twenty exposed patients, and the figure is
  # not sparse. Its interval, 2.86 to 5.60, takes the design effect of the days,
  # 1 widened for the 4 degrees of freedom of the 5 departments, and at the upper
  # limit the one that it has there.
  expect_equal(mean_days$pooled, 4)
  expect_equal(c(mean_days$ci_lower, mean_days$ci_upper), c(2.8, 5.6))
  expect_false(mean_days$no_interval)
  expect_true(mean_days$df_low)
  expect_false(mean_days$sparse_data)
  # A threshold above the twenty flags it: the flag tests that number.
  ds <- make_exposure_mean_equal_test_ds()
  ds$metadata$sparse_threshold <- 20.5
  raised <- get_patients_exposed_table(ds, use_cache = FALSE)
  expect_true(raised$sparse_data[raised$factor == "cvc" &
                                   raised$measure == "mean_days"])
})

test_that("the flags of a reference's mean days say nothing but the number of its departments below five", {
  # Below five departments, a flag that turned on whether every exposed patient
  # has the same days would give each patient's days away (§13.1.2).
  mean_days <- function(ds) {
    r <- get_patients_exposed_table(ds, use_cache = FALSE)
    r[r$factor == "cvc" & r$measure == "mean_days",
      c("no_interval", "few_departments", "sparse_data", "df_low",
        "few_patients")]
  }
  equal <- make_exposure_mean_equal_test_ds(4L)
  equal$metadata$sparse_threshold <- 1
  moved <- equal
  moved$surveillanceEndData$cvc_days[1:2] <- c(3L, 5L)
  expect_equal(unlist(mean_days(equal)),
               c(no_interval = TRUE, few_departments = TRUE,
                 sparse_data = TRUE, df_low = FALSE, few_patients = FALSE))
  expect_equal(mean_days(moved), mean_days(equal))
})

test_that("exposed mean days across differing department means flag on the effective number", {
  result <- get_patients_exposed_table(
    make_exposure_mean_differ_test_ds(), use_cache = FALSE)
  share <- result[result$factor == "cvc" &
                    result$measure == "patients_exposed", ]
  mean_days <- result[result$factor == "cvc" &
                        result$measure == "mean_days", ]
  design <- neoipcr:::.design_effect_mean(
    list(rep(1, 4), rep(1, 4), rep(1, 4), rep(15, 4), rep(15, 4)))
  # The twenty exposed patients reach the threshold of sixteen, but the
  # departments' far-apart means divide them below it: the flag rides the
  # effective number, not the raw count.
  expect_equal(share$n, 20L)
  # The interval is wide: 0.70, below the least mean there can be, to 38.69.
  expect_false(mean_days$no_interval)
  expect_equal(c(mean_days$ci_lower, mean_days$ci_upper), c(1, 39))
  expect_gt(design$effect, 2)
  expect_true(mean_days$sparse_data)
  expect_true(mean_days$df_low)
  # The flag turns at the effective number itself.
  sparse_at <- function(threshold) {
    ds <- make_exposure_mean_differ_test_ds()
    ds$metadata$sparse_threshold <- threshold
    r <- get_patients_exposed_table(ds, use_cache = FALSE)
    r$sparse_data[r$factor == "cvc" & r$measure == "mean_days"]
  }
  expect_true(sparse_at(20 / design$effect * 1.01))
  expect_false(sparse_at(20 / design$effect * 0.99))
})

test_that("exposed mean days pooled from a single department stand flagged whatever their number", {
  # Fewer than 5 departments contribute, so the flag stands at a threshold that
  # the seven exposed patients pass.
  ds <- make_exposure_mean_single_test_ds()
  ds$metadata$sparse_threshold <- 1
  result <- get_patients_exposed_table(ds, use_cache = FALSE)
  mean_days <- result[result$factor == "cvc" &
                        result$measure == "mean_days", ]
  expect_true(mean_days$no_interval)
  expect_equal(mean_days$ci_lower, NA_real_)
  expect_true(mean_days$few_departments)
  expect_true(mean_days$sparse_data)
})

test_that("a department's own exposed mean days flag on its count of exposed patients", {
  result <- get_patients_exposed_table(
    make_exposure_mean_single_test_ds(), use_cache = FALSE,
    include_quartiles = FALSE)
  mean_days <- result[result$factor == "cvc" &
                        result$measure == "mean_days", ]
  # The flag of the department's own mean tests its seven exposed patients with
  # no design effect, below the threshold and below nine, though its interval
  # rests on its days over one.
  expect_false(mean_days$no_interval)
  expect_equal(mean_days$effective_value, 7)
  expect_true(mean_days$sparse_data)
  expect_true(mean_days$few_patients)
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
    c("abr", "cond", "n", "total", "pooled", "ci_lower", "ci_upper",
      own_engine_cols))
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
  # nec, hap, ssi — no secondary BSI data in fixture; no cluster carries a
  # followed-up infection, so the engine's figure-less row stands for each
  # type and says so with its flags.
  expect_equal(nrow(result), 3L)
  expect_true(all(result$n == 0L))
  expect_identical(result$pooled, rep(NA_real_, 3L))
  expect_true(all(result$no_interval))
  expect_true(all(result$sparse_data))
})

# --- Reference surgery rate table ---

test_that("get_ref_surgery_rate_table returns tibble with quartile columns", {
  result <- get_ref_surgery_rate_table(
    make_ssi_min_ds(rep("PAM.MK.AA", 3L), 1:3), use_cache = FALSE)
  expect_s3_class(result, "tbl_df")
  expect_true(all(c("pro_cat", "n_patients", "n_patients_operated",
    "n_operations", "pooled_share", "pooled_operations",
    "q1_share", "q2_share", "q3_share",
    "q1_operations", "q2_operations", "q3_operations") %in%
    names(result)))
  # Same base data as surgery_rate_table: the nine standing rows.
  expect_equal(nrow(result), 9L)
  overall <- result[result$pro_cat == "overall", ]
  expect_equal(overall$n_operations, 3L)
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
  # With no records a reference stores no curve and no bars; its scale keeps a one-row NA scale
  # rather than the 0×0 a NULL min/max would give, so it serialises to nulls in the
  # JSON rather than an empty list.
  bw <- neoipcr:::get_birthweight_figure_data(empty_ds, reference = TRUE)
  ga <- neoipcr:::get_gestational_age_figure_data(empty_ds, reference = TRUE)
  expect_named(bw, c("density", "frequency", "location_parameters", "scale"))
  expect_named(ga, c("density", "frequency", "location_parameters", "scale"))
  expect_identical(c(nrow(bw$frequency), nrow(ga$frequency)), c(0L, 0L))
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
  # NEOIPC-PERMANENT(dataset-format): see `.abort_reference_table_not_stored()`. A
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
  # The calculation refuses a dataset holding a patient without a stay.
  ds$patients <- ds$patients[
    ds$patients$patient_key %in% ds$enrollments$patient_key, ]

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
  # The calculation refuses a dataset holding a patient without a stay.
  ds$patients <- ds$patients[
    ds$patients$patient_key %in% ds$enrollments$patient_key, ]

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

  # Enrolment at the pseudonymized tier is accepted (the columns the table reads
  # reach there); only below it is the dataset refused.
  narrowed <- calc_ds
  narrowed$metadata$dataset_options <- dhis2_dataset_options(
    include_department = "full",
    include_country    = "full",
    include_patient    = "full",
    include_enrollment = "pseudo",
    include_event      = "full")
  expect_no_error(get_cumulative_incidence_table(narrowed, windows))
  narrowed$metadata$dataset_options$include_enrollment <- "no"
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
  # The five pneumonias stand on the one patient of the fixture's one
  # department, so each figure corrects over the fallback of one cluster.
  ci <- neoipcr:::.wired_rate_figure(2, 5, multiplier = 100, role = "own",
                           family = "binomial", basis = "denominator")
  expect_equal(c(hap$tested_ci_lower, hap$tested_ci_upper),
               c(ci$ci_lower, ci$ci_upper))
  expect_equal(hap$n, 1L)
  expect_equal(hap$pooled, 50)
  ci <- neoipcr:::.wired_rate_figure(1, 2, multiplier = 100, role = "own",
                           family = "binomial", basis = "denominator")
  expect_equal(c(hap$ci_lower, hap$ci_upper), c(ci$ci_lower, ci$ci_upper))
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
order_statistic_intervals <- function(events, denominators)
  unlist(
    neoipcr:::.order_statistic_quartile_ci(events, denominators, multiplier = 100)[
      , c("q1_ci_lower", "q1_ci_upper", "q2_ci_lower",
          "q2_ci_upper", "q3_ci_lower", "q3_ci_upper")],
    use.names = FALSE)

test_that("the reference per-type table gives each share the departments' quartiles over its own denominator", {
  # Each of these six departments stands three times. Departments 1-5 have 20
  # pneumonias each and test 25, 50, 75, 100, and 100% of them, and find an
  # infectious agent in 40, 0, 60, 25, and 100% of the tested, department 2
  # entering the positive share's quartiles at 0. Department 6 has 4
  # pneumonias, all tested positive, below the minimum of 5 of either share's
  # denominator: it enters neither share's quartiles, while its pneumonias
  # count in the pooled shares, 74 of 104 tested and 40 of these positive in
  # each of the three rounds. Each pooled share passes the display test,
  # against a median of 20 pneumonias and of 15 tested ones.
  tested   <- c(5L, 10L, 15L, 20L, 20L, 4L)
  positive <- c(2L, 0L, 9L, 5L, 20L, 4L)
  ds <- repeat_departments(
    hap_departments(tested, positive, size = c(rep(20L, 5), 4L)))
  r <- get_infectious_agent_detection_rate_per_inf_type_table(
    ds, use_cache = TRUE)
  expect_equal(
    names(r),
    c("inf", "n", "tested", "pooled", "ci_lower", "ci_upper",
      reference_type_engine_cols,
      neoipcr:::department_quartile_cols,
      "total", "tested_pooled", "tested_ci_lower", "tested_ci_upper",
      paste0("tested_", reference_type_engine_cols),
      paste0("tested_", neoipcr:::department_quartile_cols)))
  hap <- r[r$inf == "hap", ]
  expect_equal(c(hap$n, hap$tested, hap$total), c(120L, 222L, 312L))
  expect_equal(hap$tested_pooled, 7400 / 104)
  expect_equal(hap$pooled, 4000 / 74)
  expect_equal(quartiles(hap, "tested_"), c(50, 75, 100))
  expect_equal(intervals(hap, "tested_"),
               order_statistic_intervals(rep(tested[1:5], 3), rep(20L, 15)))
  expect_equal(hap$tested_quartile_departments, 15L)
  expect_equal(quartiles(hap), c(25, 40, 60))
  expect_equal(intervals(hap),
               order_statistic_intervals(rep(positive[1:5], 3),
                                         rep(tested[1:5], 3)))
  expect_equal(hap$quartile_departments, 15L)
  # An open side is exactly a side without a limit: with fifteen departments
  # the outer sides open on their lone rank while the inner bounds stand.
  open_sides <- \(prefix) paste0(
    prefix, unlist(lapply(paste0("q", 1:3), \(q)
      paste0(q, "_ci_", c("lower", "upper"), "_open"))))
  limit_sides <- \(prefix) paste0(
    prefix, unlist(lapply(paste0("q", 1:3), \(q)
      paste0(q, "_ci_", c("lower", "upper")))))
  expect_identical(unname(unlist(hap[open_sides("")])),
                   unname(is.na(unlist(hap[limit_sides("")]))))
  expect_identical(unname(unlist(hap[open_sides("tested_")])),
                   unname(is.na(unlist(hap[limit_sides("tested_")]))))
  # Both shares' pooled intervals correct for the clustering in the departments:
  # the positive share runs over eighteen departments, the four pneumonias of
  # department 6 and its copies counting in the pool though they leave the
  # quartiles. Neither is sparse, so the limits keep 1 decimal.
  limits <- function(y, w) {
    de <- neoipcr:::.design_effect(y, w, family = "binomial")
    expect_gt(sum(w) / de$effect, 16)
    ci <- neoipcr:::.pooled_limits(sum(y), sum(w), de$effect, "binomial",
                                   multiplier = 100)
    c(floor(ci$lower * 10), ceiling(ci$upper * 10)) / 10
  }
  expect_equal(c(hap$ci_lower, hap$ci_upper),
               limits(rep(positive, 3), rep(tested, 3)))
  expect_equal(c(hap$tested_ci_lower, hap$tested_ci_upper),
               limits(rep(tested, 3), rep(c(rep(20L, 5), 4L), 3)))
  # Sepsis/BSI has no tested share, and no row gives all types together.
  expect_equal(as.character(r$inf), c("bsi", "hap", "ssi"))
  expect_true(all(is.na(unlist(r[r$inf == "bsi", tested_quartile_cols]))))
  # A table without quartiles leaves out both shares' quartiles and the
  # departments that enter them.
  without <- get_infectious_agent_detection_rate_per_inf_type_table(
    ds, use_cache = TRUE, include_quartiles = FALSE)
  expect_false(any(c("q1", "quartile_departments", tested_quartile_cols) %in%
                     names(without)))

  # Fourteen departments test 25, 50, 75, or 100% of their 20 pneumonias, 25
  # and 50% four times each and 75 and 100% three times, and department 15
  # tests none: it enters the tested share's quartiles at 0, which stand at
  # the mean of the 4th and 5th share, the 8th, and the mean of the 11th and
  # 12th, and the positive share's 14 departments are too few, their number
  # given all the same.
  fourteen <- rep_len(1:4, 14L)
  hap <- (\(r) r[r$inf == "hap", ])(
    get_infectious_agent_detection_rate_per_inf_type_table(
      hap_departments(c(tested[fourteen], 0L), c(positive[fourteen], 0L)),
      use_cache = FALSE))
  expect_equal(quartiles(hap, "tested_"), c(25, 50, 75))
  expect_equal(hap$tested_quartile_departments, 15L)
  expect_true(all(is.na(c(quartiles(hap), intervals(hap)))))
  expect_equal(hap$quartile_departments, 14L)

  # Every department tests all its 8 pneumonias and finds an infectious
  # agent in 1: at the pooled share of 12.5%, 8 tested pneumonias give 1
  # positive one, and the departments' median of 8 tested pneumonias does not
  # exceed them, though all 15 enter.
  hap <- (\(r) r[r$inf == "hap", ])(
    get_infectious_agent_detection_rate_per_inf_type_table(
      hap_departments(rep(8L, 15), rep(1L, 15), size = 8L), use_cache = FALSE))
  expect_equal(quartiles(hap, "tested_"), c(100, 100, 100))
  expect_true(all(is.na(c(quartiles(hap), intervals(hap)))))
  expect_equal(hap$quartile_departments, 15L)

  # 14 departments are too few for either share's quartiles.
  hap <- (\(r) r[r$inf == "hap", ])(
    get_infectious_agent_detection_rate_per_inf_type_table(
      hap_departments(tested[fourteen], positive[fourteen]),
      use_cache = FALSE))
  expect_true(all(is.na(c(quartiles(hap), intervals(hap)))))
  expect_true(all(is.na(unlist(hap[tested_quartile_cols[1:9]]))))
  expect_equal(c(hap$quartile_departments, hap$tested_quartile_departments),
               c(14L, 14L))

  # Sepsis/BSI's positive share takes every episode. Each of the 15
  # departments has 5 episodes, of which 1, 2, 2, 3, and 5 name an infectious
  # agent in three departments each, the pooled 52% passing the display test
  # against a median of 5 episodes.
  episodes <- c(1L, 2L, 2L, 3L, 5L)
  bsi <- (\(r) r[r$inf == "bsi", ])(
    get_infectious_agent_detection_rate_per_inf_type_table(
      repeat_departments(make_infection_calc_test_ds(
        forms    = tibble::tibble(
          event_type_key = "bsi",
          department_key = rep(1:5, each = 5),
          no_pos_culture = NA),
        findings = tibble::tibble(
          form          = which(sequence(rep(5L, 5)) <=
                                  rep(episodes, each = 5)),
          secondary_bsi = FALSE,
          pathogen_key  = 1L))),
      use_cache = FALSE))
  expect_equal(quartiles(bsi), c(40, 40, 60))
  expect_equal(intervals(bsi),
               order_statistic_intervals(rep(episodes, 3), rep(5L, 15)))
  expect_equal(bsi$quartile_departments, 15L)
  expect_equal(bsi$total, 75L)
  expect_true(all(is.na(unlist(bsi[c("tested_pooled", "tested_ci_lower",
                                     "tested_ci_upper",
                                     tested_quartile_cols)]))))
})

test_that("the per-type table's share quartiles and their intervals do not depend on the order the departments arrive in", {
  # Eighteen departments with 20 pneumonias each, all tested, finding an
  # infectious agent in 0 to 17 of them, each number once — shares of 0 to
  # 85% in steps of 5 — under three labellings, so that the builder's
  # feed over `department_key` hands the quartiles three different orders:
  # 1 the keys 7, 14, 21, 5, and so on, matching no order of the events or
  # the shares; 2 the keys 1 to 18 in the enumeration's order; and 3 keys
  # that feed the departments in descending events. The intervals are
  # order statistics over the sorted shares, so the labelling can move
  # neither a quartile, nor a limit, nor an open side, nor a department
  # count; the recomputation from the enumeration's order stands for all
  # three labellings.
  tested   <- rep(20L, 18L)
  positive <- c(9L, 0L, 17L, 1L, 4L, 14L, 6L, 11L, 3L,
                16L, 8L, 13L, 2L, 10L, 5L, 15L, 7L, 12L)
  hap <- lapply(
    list((7L * seq_len(18L)) %% 23L, seq_len(18L),
         as.integer(rank(-positive))),
    function(keys) {
      r <- get_infectious_agent_detection_rate_per_inf_type_table(
        hap_departments(tested, positive, keys = keys), use_cache = FALSE)
      r[r$inf == "hap", ]
    })
  expect_identical(hap[[1]]$quartile_departments, 18L)
  # The quartiles are 21.25, 42.5, and 63.75, stored at 1 decimal, a half
  # rounded to the even digit.
  expect_equal(quartiles(hap[[1]]), c(21.2, 42.5, 63.8))
  expect_equal(intervals(hap[[1]]),
               order_statistic_intervals(positive, tested))
  quartile_cols <- c(neoipcr:::department_quartile_cols,
                     paste0("tested_", neoipcr:::department_quartile_cols))
  expect_identical(unname(unlist(hap[[2]][quartile_cols])),
                   unname(unlist(hap[[1]][quartile_cols])))
  expect_identical(unname(unlist(hap[[3]][quartile_cols])),
                   unname(unlist(hap[[1]][quartile_cols])))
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
    # The fixture's fourteen confirmed infections stand on one patient, so
    # the department's own figure corrects over the fallback of one cluster.
    ci <- neoipcr:::.wired_rate_figure(18, 14, multiplier = 100, role = "own",
                             family = "poisson", basis = "count")
    # The upper stays the gamma limit of the wired figure; the lower no longer
    # prints below the measure's minimum of 100 per 100 infections (§13.1.4), so
    # it is exactly that minimum, not the wired figure's lower.
    expect_equal(total$ci_upper, ci$ci_upper)
    expect_equal(total$ci_lower, 100)
    # The one cluster's own figure is the plain gamma interval, so the wired
    # columns say what the interval alone cannot: one contributing patient.
    expect_equal(total$n_contributing_patients, 1L)
    expect_true(total$few_patients)
    # "Not listed", "Unidentifiable", and the code the list lacks, which no
    # row counts.
    expect_equal(total$n_total_only, 3L)
    # Every other row's share is over the 12 infections with an infectious
    # agent in the tree.
    expect_true(all(r$total[-1] == 12L))
    expect_true(all(is.na(r$n_total_only[-1])))
    if (rows == "ontology") {
      # The table over the full ontology has no columns by infection type.
      expect_false(any(grepl("_(bsi|hap|nec|ssi)$", names(r))))
      next
    }
    expect_true(all(r$total_bsi[-1] == 7L))
    # Per type, infectious agents per 100 confirmed infections of the type.
    expect_equal(
      unlist(total[c("n_bsi", "n_hap", "n_nec", "n_ssi")], use.names = FALSE),
      c(10L, 4L, 1L, 3L))
    expect_equal(
      unlist(total[c("total_bsi", "total_hap", "total_nec", "total_ssi")],
             use.names = FALSE),
      c(8L, 3L, 1L, 2L))
    expect_equal(total$pooled_hap, 4 / 3 * 100)
    ci <- neoipcr:::.wired_rate_figure(4, 3, multiplier = 100, role = "own",
                             family = "poisson", basis = "count")
    expect_equal(total$ci_upper_hap, ci$ci_upper)
    expect_equal(total$ci_lower_hap, 100)
    expect_equal(total$n_contributing_patients_hap, 1L)
  }
})

test_that("a department's Total ends at the most infectious agents that a form can name", {
  # Two patients with one infection of each type each, one infectious agent in
  # every infection: nothing varies between them, so the 1 degree of freedom
  # alone widens each interval.
  ds <- make_clustered_calc_test_ds(
    tibble::tibble(patient_key = 1:2, department_key = 1L, patient_days = 30L),
    forms = tibble::tibble(
      stay = rep(1:2, each = 4L),
      event_type_key = rep(c("bsi", "hap", "nec", "ssi"), 2L),
      microbiological_test_result = rep(c(NA, "1", NA, NA), 2L),
      sec_bsi = rep(c(NA, "0", "1", "0"), 2L),
      infection_type = rep(c(NA, NA, NA, "1"), 2L),
      organisms_superf = rep(c(NA, NA, NA, "1"), 2L)),
    findings = tibble::tibble(
      form = 1:8, pathogen_key = 1807L,
      secondary_bsi = rep(c(FALSE, FALSE, TRUE, FALSE), 2L)))
  most <- c(ci_upper = 600, ci_upper_bsi = 300, ci_upper_hap = 600,
            ci_upper_nec = 300, ci_upper_ssi = 600)
  for (rows in c("groups", "ontology")) {
    of <- function(x) get_infectious_agent_detection_rate_per_agent_table(
      x, use_cache = FALSE, include_quartiles = FALSE, rows = rows)
    uncut <- of(ds)
    cut <- of(with_agent_slots(ds))
    if (rows == "ontology") {
      # Without columns by infection type, the limit over all types alone.
      expect_equal(cut$ci_upper[[1L]], 600)
      expect_equal(cut[-1L, ], uncut[-1L, ])
      next
    }
    expect_equal(unlist(cut[1L, names(most)]), most)
    # Without the forms' data elements, no most is known and none is taken.
    expect_equal(uncut$total_ssi[[1L]], 2L)
    expect_equal(uncut$ci_upper_ssi[[1L]], neoipcr:::.wired_rate_figure(
      c(1, 1), c(1, 1), multiplier = 100, role = "own", family = "poisson",
      basis = "count")$ci_upper)
    expect_gt(uncut$ci_upper_ssi[[1L]], 7900)
    # Where they hold one type's alone, the others and all types keep theirs.
    one_type <- with_agent_slots(ds)
    one_type$metadata$dataElements <- dplyr::filter(
      one_type$metadata$dataElements,
      stringr::str_detect(.data$code, "_BSI_PATHOGEN_") &
        !stringr::str_detect(.data$code, "_SEC_"))
    kept <- of(one_type)
    expect_equal(kept$ci_upper_bsi[[1L]], 300)
    others <- setdiff(names(most), "ci_upper_bsi")
    expect_equal(kept[1L, others], uncut[1L, others])
    # The cut moves nothing else, of the Total or of any other row.
    cut[1L, names(most)] <- uncut[1L, names(most)]
    expect_equal(cut, uncut)
  }
})

test_that("a reference's Total ends there too in the column of every type, and keeps a limit below", {
  total_row <- function(ds) get_infectious_agent_detection_rate_per_agent_table(
    ds, use_cache = FALSE)[1L, ]
  # In each of 5 departments, `each` infections of every one of `types`, naming
  # `agents` infectious agents each, a NEC in the slots of its secondary BSI.
  records <- function(types, agents = 3L, each = 1L) {
    forms <- tidyr::expand_grid(department_key = 1:5, event_type_key = types,
                                nr = seq_len(each)) |>
      dplyr::mutate(
        microbiological_test_result =
          dplyr::if_else(.data$event_type_key == "hap", "1", NA),
        sec_bsi = dplyr::if_else(.data$event_type_key == "nec", "1", "0"),
        infection_type = dplyr::if_else(.data$event_type_key == "ssi", "1", NA),
        organisms_superf = .data$infection_type,
        nr = NULL)
    make_infection_calc_test_ds(
      forms,
      tidyr::expand_grid(form = seq_len(nrow(forms)), index = seq_len(agents)) |>
        dplyr::mutate(
          pathogen_key = c(1807L, 934L, 6L)[.data$index],
          secondary_bsi = forms$event_type_key[.data$form] == "nec"))
  }

  every_type <- records(c("bsi", "hap", "nec", "ssi"))
  uncut <- total_row(every_type)
  cut <- total_row(with_agent_slots(every_type))
  # The SSIs, of which an interval needs more, have a test of their own
  # (test-calc-tables-ssi-figures.R).
  most <- c(ci_upper_bsi = 300, ci_upper_hap = 600, ci_upper_nec = 300)
  expect_true(uncut$below_interval_minimum_ssi)
  expect_true(all(unlist(uncut[names(most)]) > most))
  expect_equal(unlist(cut[names(most)]), most)
  # With every slot of a sepsis filled, the figure reaches its limit.
  expect_equal(cut$pooled_bsi, 300)
  # Over all types, the most of any type, which these do not reach.
  expect_equal(cut$ci_upper, uncut$ci_upper)
  one_type <- records("hap")
  expect_gt(total_row(one_type)$ci_upper, 600)
  expect_equal(total_row(with_agent_slots(one_type))$ci_upper, 600)

  # Metadata that name fewer slots than the infections fill put no limit below
  # the figure.
  fewer <- with_agent_slots(every_type)
  fewer$metadata$dataElements <- dplyr::filter(
    fewer$metadata$dataElements, stringr::str_detect(.data$code, "PATHOGEN_1$"))
  expect_equal(total_row(fewer)$ci_upper_bsi, 300)

  below <- records("bsi", agents = 1L, each = 4L)
  expect_lt(total_row(below)$ci_upper_bsi, 300)
  expect_equal(total_row(with_agent_slots(below)), total_row(below))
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
  ci <- neoipcr:::.wired_rate_figure(7, 12, multiplier = 100, role = "own",
                            family = "binomial", basis = "denominator")
  expect_equal(c(r$ci_lower[6], r$ci_upper[6]),
               c(ci$ci_lower, ci$ci_upper))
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
  ci <- neoipcr:::.wired_rate_figure(0, 1, multiplier = 100, role = "own",
                            family = "binomial", basis = "denominator")
  expect_equal(c(bacteria$pooled_ssi, bacteria$ci_lower_ssi,
                 bacteria$ci_upper_ssi),
               c(0, ci$ci_lower, ci$ci_upper))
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
  expect_equal(
    names(r),
    c("inf", "n", "tested", "pooled", "ci_lower", "ci_upper",
      own_type_engine_cols,
      "total", "tested_pooled", "tested_ci_lower", "tested_ci_upper",
      paste0("tested_", own_type_engine_cols)))
  expect_equal(as.character(r$inf), c("bsi", "hap", "ssi"))
  # Sepsis 16 and 17 are in the sepsis denominators but not positive; NECs 7
  # and 8 have no row.
  expect_equal(r$n, c(8L, 3L, 2L))
  expect_equal(r$tested, c(10L, 3L, 2L))
  expect_equal(r$total, c(10L, 3L, 2L))
  expect_equal(r$pooled, c(80, 100, 100))
  expect_equal(r$tested_pooled, c(NA, 100, 100))
  # The golden infections stand on one patient, so the sepsis figure corrects
  # over the fallback of one cluster.
  ci <- neoipcr:::.wired_rate_figure(8, 10, multiplier = 100, role = "own",
                            family = "binomial", basis = "denominator")
  expect_equal(c(r$ci_lower[1], r$ci_upper[1]), c(ci$ci_lower, ci$ci_upper))
})

test_that("the per-agent quartiles take the departments with 5 infections in a row's denominator, at 0 without the row's", {
  # Departments 1-5 have 5 confirmed sepsis each, k of department k's naming
  # Staphylococcus aureus (934) and the others Escherichia coli (1807);
  # department 1's first also names Candida albicans (2273). Department 6 has
  # 4, all naming S. aureus, below the minimum; department 7 has 5 sepsis
  # recorded culture-negative, whose slots name S. aureus where the form does
  # not ask for them, so that none is confirmed. Each of the seven stands three
  # times over, so that 15 reach the minimum.
  departments <- c(rep(1:5, each = 5), rep(6L, 4), rep(7L, 5))
  ds <- repeat_departments(make_infection_calc_test_ds(
    forms = tibble::tibble(
      event_type_key = "bsi",
      department_key = departments,
      no_pos_culture = departments == 7L),
    findings = tibble::tibble(
      form = c(seq_len(29), 1L, 30:34),
      pathogen_key = c(
        unlist(lapply(1:5, \(k) c(rep(934L, k), rep(1807L, 5L - k)))),
        rep(934L, 4), 2273L, rep(934L, 5)))))

  r <- get_infectious_agent_detection_rate_per_agent_table(ds, use_cache = FALSE)
  row <- function(id) r[r$node_id %in% id, ]

  gpc <- row("gram-positive-cocci")
  expect_equal(gpc$pooled, 19 / 29 * 100)
  expect_equal(gpc$quartile_departments, 15L)
  expect_equal(c(gpc$q1, gpc$q2, gpc$q3), c(40, 60, 80))
  expect_equal(
    gpc[c("q1_ci_lower", "q1_ci_upper", "q2_ci_lower", "q2_ci_upper",
          "q3_ci_lower", "q3_ci_upper")],
    neoipcr:::.order_statistic_quartile_ci(rep(1:5, 3), rep(5L, 15L),
                                           multiplier = 100)[
      , c("q1_ci_lower", "q1_ci_upper", "q2_ci_lower",
          "q2_ci_upper", "q3_ci_lower", "q3_ci_upper")],
    ignore_attr = TRUE)
  # Department 5 enters the Enterobacterales at 0.
  entero <- row("enterobacterales")
  expect_equal(entero$quartile_departments, 15L)
  expect_equal(c(entero$q1, entero$q2, entero$q3), c(20, 40, 60))
  # The yeasts' pooled share gives 1 infection in 29, above the median of 5
  # infections, so the row shows no quartiles.
  yeasts <- row("yeasts")
  expect_equal(yeasts$quartile_departments, 15L)
  expect_true(all(is.na(c(yeasts$q1, yeasts$q2, yeasts$q3,
                          yeasts$q1_ci_lower, yeasts$q3_ci_upper))))
  # The Total's quartiles are of infectious agents per 100 confirmed
  # infections, from the departments' order statistics.
  total <- r[1, ]
  expect_equal(total$quartile_departments, 15L)
  expect_equal(c(total$q1, total$q2, total$q3), c(100, 100, 100))
  # The third quartile's upper rank is the 15th of 15: it would rest on the
  # highest department alone, so the side is open.
  expect_true(is.na(total$q3_ci_upper))
  expect_true(total$q3_ci_upper_open)
  # Over the full ontology, the same rule.
  r <- get_infectious_agent_detection_rate_per_agent_table(
    ds, use_cache = FALSE, rows = "ontology")
  aureus <- r[r$node_id %in% "LPSN|species/staphylococcus-aureus", ]
  expect_equal(c(aureus$q1, aureus$q2, aureus$q3), c(40, 60, 80))
  expect_equal(aureus$quartile_departments, 15L)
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
      "pooled", "ci_lower", "ci_upper", own_engine_cols, "n_total_only"))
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
  # The fixture's infections stand on the one patient of its one department,
  # who carries all 200 patient-days; every numerator of this table counts
  # events, so a figure rests on a design effect of 1 (§13.1.4 item 4) and
  # each interval covers the 200 patient-days as they stand.
  dens <- function(n)
    neoipcr:::.wired_rate_figure(n, 200, multiplier = 1000, role = "own",
                                 family = "poisson", basis = "count")
  ci <- dens(7)
  expect_equal(c(r$ci_lower[1], r$ci_upper[1]),
               c(ci$ci_lower, ci$ci_upper))
  ci <- dens(0)
  aerobic <- r[r$abr == "cor" & r$group == "Aerobic", ]
  expect_equal(c(aerobic$ci_lower, aerobic$ci_upper),
               c(ci$ci_lower, ci$ci_upper))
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
  # counts department 1's infection, which no row counts. Both departments stand
  # 3 times, since a reference shows a row from 3 departments on.
  ds <- repeat_departments(make_sepsis_findings_test_ds(tibble::tribble(
    ~form, ~pathogen_key, ~`3gcr`,
       1L,            0L,    "no",
       2L,          934L,   "yes",
       3L,         1807L,      NA,
       4L,         1807L,    "no"),
    department_key = c(1L, 1L, 1L, 2L)))
  for (rows in c("groups", "ontology")) {
    r <- get_abr_infection_rate_table(ds, use_cache = FALSE, rows = rows)
    gcr <- r[r$abr == "3gcr", ]
    total <- gcr[gcr$group == "Total", ]
    expect_equal(
      c(total$n, total$total, total$quartile_departments, total$n_total_only),
      c(3L, 600L, 6L, 3L), info = rows)
    node_rows <- gcr[gcr$group != "Total", ]
    expect_gt(nrow(node_rows), 0L)
    expect_true(all(node_rows$n == 0L), info = rows)
    expect_true(all(node_rows$total == 300L), info = rows)
    expect_true(all(node_rows$quartile_departments == 3L), info = rows)
  }

  # Department 1: Candida albicans (2273), recorded MRSA resistant, which no
  # row of the MRSA block counts, and S. aureus without an MRSA result, which
  # takes the department out of the MRSA Total. Department 2: S. aureus, not
  # MRSA resistant. The Total leaves department 1's infection out of its count
  # of its own as well.
  ds <- repeat_departments(make_sepsis_findings_test_ds(tibble::tribble(
    ~form, ~pathogen_key, ~mrsa,
       1L,         2273L, "yes",
       2L,          934L,    NA,
       3L,          934L,  "no"),
    department_key = c(1L, 1L, 2L)))
  for (rows in c("groups", "ontology")) {
    r <- get_abr_infection_rate_table(ds, use_cache = FALSE, rows = rows)
    total <- r[r$abr == "mrsa" & r$group == "Total", ]
    expect_equal(
      c(total$n, total$total, total$quartile_departments, total$n_total_only),
      c(0L, 300L, 3L, 0L), info = rows)
  }
})

test_that("the resistance rates per infectious agent count each infection once per row, with the Tested share over the infectious agents a category applies to", {
  r <- get_infectious_agent_resistance_rate_table(
    resistance_ds, use_cache = FALSE, include_quartiles = FALSE)

  expect_s3_class(r, "neoipcr_tbl_iarr")
  expect_equal(
    names(r),
    c("abr", "level", "rank", "node_id", "parent_id", "group", "n", "total",
      "pooled", "ci_lower", "ci_upper", own_engine_cols,
      "tested_n", "tested_total", "tested_pooled", "tested_ci_lower",
      "tested_ci_upper", paste0("tested_", own_engine_cols)))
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
  # The fixture's infections stand on the one patient of its one department,
  # so the own figures correct over the fallback of one cluster.
  ci <- neoipcr:::.wired_rate_figure(2, 3, multiplier = 100, role = "own",
                            family = "binomial", basis = "denominator")
  car <- r[r$abr == "car" & r$group == "Bacteria", ]
  expect_equal(c(car$ci_lower, car$ci_upper), c(ci$ci_lower, ci$ci_upper))
  ci <- neoipcr:::.wired_rate_figure(3, 5, multiplier = 100, role = "own",
                            family = "binomial", basis = "denominator")
  expect_equal(c(car$tested_ci_lower, car$tested_ci_upper),
               c(ci$ci_lower, ci$ci_upper))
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
  ci <- neoipcr:::.wired_rate_figure(4, 7, multiplier = 100, role = "own",
                            family = "binomial", basis = "denominator")
  expect_equal(c(r$ci_lower[2], r$ci_upper[2]), c(ci$ci_lower, ci$ci_upper))
  # The conditional rows hold only the detections recorded resistant to 3GCR,
  # and for colistin also to carbapenems: Acinetobacter baumannii, to which
  # the list does not apply 3GCR, counts in the plain rows alone.
  r <- get_resistance_test_rate_table(resistance_ds, use_cache = FALSE)
  expect_equal(
    names(r),
    c("abr", "cond", "n", "total", "pooled", "ci_lower", "ci_upper",
      reference_engine_cols, neoipcr:::department_quartile_cols,
      "resistant_in_few_departments"))
  expect_s3_class(r, "neoipcr_tbl_rtr_ref")
})

test_that("a department leaves a category's density quartiles and pooled figures where none of its detections the category applies to has a result", {
  # Each of the fixture's 8 departments stands three times over.
  ds <- repeat_departments(make_resistance_quartile_test_ds())
  r <- get_abr_infection_rate_table(ds, use_cache = FALSE)
  row <- function(abr, group) r[r$abr == abr & r$group == group, ]

  # 3GCR: departments 1-5 and 8 enter, 1 and 8 at 0; 6 has fewer than 50
  # patient-days and stays in the pooled density, while 7, which recorded no
  # 3GCR result for its Escherichia coli, leaves it with its 100 patient-days.
  # The 14 resistant infections over 640 patient-days count three times. Of
  # the 18 rates, six are 0 and three each 10, 20, 30, and 40 per 1000: the
  # quartiles lie between the 5th and 6th lowest, both 0, between the 9th and
  # 10th, 10 and 20, and between the 13th and 14th, both 30.
  total <- row("3gcr", "Total")
  expect_equal(total$n, 42L)
  expect_equal(total$total, 1920L)
  expect_equal(total$quartile_departments, 18L)
  expect_equal(c(total$q1, total$q2, total$q3), c(0, 15, 30))
  expect_equal(
    total[c("q1_ci_lower", "q1_ci_upper", "q2_ci_lower", "q2_ci_upper",
            "q3_ci_lower", "q3_ci_upper")],
    neoipcr:::.order_statistic_quartile_ci(rep(c(0L, 1L, 2L, 3L, 4L, 0L), 3),
                                 rep(100L, 18L), multiplier = 1000)[
      , c("q1_ci_lower", "q1_ci_upper", "q2_ci_lower",
          "q2_ci_upper", "q3_ci_lower", "q3_ci_upper")],
    ignore_attr = TRUE)
  entero <- row("3gcr", "Enterobacterales")
  expect_equal(entero$quartile_departments, 18L)
  expect_equal(entero$total, 1920L)
  expect_equal(c(entero$q1, entero$q2, entero$q3), c(0, 15, 30))
  # Carbapenem resistance applies to every department's E. coli, whose
  # results are blank; department 8, without such detections, alone enters,
  # the 100 patient-days of each copy alone counting in the pooled density.
  expect_equal(row("car", "Total")$quartile_departments, 3L)
  expect_equal(row("car", "Total")$total, 300L)
  # MRSA: department 8's S. aureus has no result, and the departments without
  # such detections enter at 0, so that the pooled rate of 0 shows none.
  mrsa <- row("mrsa", "Total")
  expect_equal(mrsa$quartile_departments, 18L)
  expect_true(all(is.na(c(mrsa$q1, mrsa$q2, mrsa$q3, mrsa$q1_ci_lower))))
})

test_that("a department leaves a density row's quartiles and pooled figures by its testing of the row's own infectious agents, and enters at 0 without them", {
  # 3 departments of 100 patient-days, each infection a sepsis:
  #   1. Escherichia coli (1807), 3GCR resistant, and Klebsiella pneumoniae
  #      (390), 3GCR blank;
  #   2. E. coli, 3GCR not resistant;
  #   3. "Not listed" (0), 3GCR blank, its only detection.
  # Each stands 3 times, since a reference shows a row from 3 departments on.
  ds <- repeat_departments(make_sepsis_findings_test_ds(
    tibble::tribble(
      ~form, ~pathogen_key, ~`3gcr`,
         1L,         1807L,   "yes",
         2L,          390L,      NA,
         3L,         1807L,    "no",
         4L,            0L,      NA),
    department_key = c(1L, 1L, 2L, 3L)))
  r <- get_abr_infection_rate_table(ds, use_cache = FALSE, rows = "ontology")
  row <- function(group) r[r$abr == "3gcr" & r$group == group, ]
  figures <- function(row) c(row$n, row$total, row$quartile_departments)

  # Department 1 tested its E. coli, so it enters E. coli's rows and their
  # parents; department 3 has no E. coli and enters at 0.
  expect_equal(figures(row("Escherichia coli")), c(3L, 900L, 9L))
  expect_equal(figures(row("Enterobacterales")), c(3L, 900L, 9L))
  # Department 1 tested none of its K. pneumoniae, so it leaves the rows of
  # Klebsiella, quartiles and pooled density alike, which departments 2 and 3,
  # without K. pneumoniae, enter at 0.
  ci <- neoipcr:::.wired_rate_figure(rep(0, 6), rep(100, 6), multiplier = 1000,
                            role = "reference", family = "poisson",
                            basis = "count")
  for (group in c("Klebsiella", "Klebsiella pneumoniae")) {
    k <- row(group)
    expect_equal(figures(k), c(0L, 600L, 6L), info = group)
    expect_equal(k$pooled, 0, info = group)
    expect_equal(c(k$ci_lower, k$ci_upper),
                 c(ci$ci_lower, ci$ci_upper), info = group)
  }
  # The Total tests all of a department's detections to which 3GCR applies:
  # department 3's "Not listed" has no result, so it leaves the Total, and
  # only the Total.
  expect_equal(figures(row("Total")), c(3L, 600L, 6L))

  r <- get_abr_infection_rate_table(ds, use_cache = FALSE, rows = "groups")
  gcr <- r[r$abr == "3gcr", ]
  expect_equal(figures(gcr[gcr$group == "Total", ]), c(3L, 600L, 6L))
  expect_equal(figures(gcr[gcr$group == "Enterobacterales", ]),
               c(3L, 900L, 9L))
})

test_that("the resistance rates per infectious agent and the testing's completeness take the departments with 5 infections or detections in a row's denominator", {
  ds <- repeat_departments(make_resistance_quartile_test_ds())

  # Each department stands three times. Departments 1-5 have 5 tested
  # infections each, 0 to 4 resistant; 6 has 4, and 7 none tested.
  r <- get_infectious_agent_resistance_rate_table(ds, use_cache = FALSE)
  entero <- r[r$abr == "3gcr" & r$group == "Enterobacterales", ]
  expect_equal(entero$pooled, 14 / 29 * 100)
  expect_equal(entero$quartile_departments, 15L)
  expect_equal(c(entero$q1, entero$q2, entero$q3), c(20, 40, 60))
  expect_equal(
    entero[c("q1_ci_lower", "q1_ci_upper", "q2_ci_lower", "q2_ci_upper",
             "q3_ci_lower", "q3_ci_upper")],
    neoipcr:::.order_statistic_quartile_ci(rep(0:4, 3L), rep(5L, 15L),
                                           multiplier = 100)[
      , c("q1_ci_lower", "q1_ci_upper", "q2_ci_lower",
          "q2_ci_upper", "q3_ci_lower", "q3_ci_upper")],
    ignore_attr = TRUE)
  # The Tested share has no quartiles.
  expect_equal(entero$tested_pooled, 29 / 34 * 100)
  expect_false(any(grepl("^tested_q", names(r))))

  # Department 7 enters the 3GCR testing at 0, with 5 detections and no
  # result; department 6, with 4, does not.
  r <- get_resistance_test_rate_table(ds, use_cache = FALSE)
  gcr <- r[r$abr == "3gcr" & r$cond == "routine", ]
  expect_equal(gcr$pooled, 29 / 34 * 100)
  expect_equal(gcr$quartile_departments, 18L)
  expect_equal(c(gcr$q1, gcr$q2, gcr$q3), c(100, 100, 100))
  expect_equal(
    gcr$q1_ci_lower,
    neoipcr:::.order_statistic_quartile_ci(
      rep(c(5L, 5L, 5L, 5L, 5L, 0L), 3L), rep(5L, 18L),
      multiplier = 100)$q1_ci_lower)
  # No department has 5 detections recorded 3GCR resistant.
  conditional <- r[r$abr == "car" & r$cond == "if_3gcr", ]
  expect_equal(conditional$total, 42L)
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
  # Departments 1-15 each have 5 pneumonias, 5 to 1 of them followed up, each
  # number in three departments; department 16 has 4, none followed up, too
  # few to enter the quartiles.
  shares <- tibble::tibble(
    department_key = c(rep(1:15, each = 5), rep(16L, 4)),
    sec_bsi        = c(
      unlist(lapply(rep(5:1, 3), \(k) c(rep("0", k), rep("-1", 5 - k)))),
      rep("-1", 4)))
  ds <- make_infection_calc_test_ds(
    forms = dplyr::mutate(shares, event_type_key = "hap"))

  r <- get_secondary_bsi_rate_table(ds, use_cache = TRUE)
  hap <- r[r$event_type_key == "hap", ]
  expect_equal(hap$followup_pooled, 45 / 79 * 100)
  expect_equal(hap$followup_q1, 40)
  expect_equal(hap$followup_q2, 60)
  expect_equal(hap$followup_q3, 80)
  # A table without quartiles leaves those of the follow-up shares out too.
  expect_false(any(c("followup_q1", "followup_q2", "followup_q3") %in% names(
    get_secondary_bsi_rate_table(ds, use_cache = TRUE, include_quartiles = FALSE))))

  # With 14 departments of at least 5 pneumonias there are no quartiles.
  fourteen <- dplyr::mutate(
    dplyr::filter(shares, .data$department_key != 15L),
    department_key = dplyr::if_else(.data$department_key == 16L, 15L,
                                    .data$department_key))
  ds <- make_infection_calc_test_ds(
    forms = dplyr::mutate(fourteen, event_type_key = "hap"))
  r <- get_secondary_bsi_rate_table(ds, use_cache = FALSE)
  hap <- r[r$event_type_key == "hap", ]
  expect_true(all(is.na(c(hap$followup_q1, hap$followup_q2, hap$followup_q3))))

  # A department that followed none of its 5 pneumonias up enters at a share of 0.
  ds <- make_infection_calc_test_ds(
    forms = dplyr::mutate(
      dplyr::bind_rows(shares, tibble::tibble(department_key = rep(17L, 5L),
                                              sec_bsi = "-1")),
      event_type_key = "hap"))
  r <- get_secondary_bsi_rate_table(ds, use_cache = FALSE)
  hap <- r[r$event_type_key == "hap", ]
  expect_equal(c(hap$followup_q1, hap$followup_q2, hap$followup_q3),
               c(35, 60, 80))

  # Stays recorded under no department, with 5 pneumonias, none followed up,
  # count in the pooled share and enter the quartiles as no department: as a
  # sixteenth one, at a share of 0, they would lower the first quartile to 35,
  # and as a fifteenth one they would bring quartiles to the 14 departments.
  with_no_department <- function(shares) {
    key <- max(shares$department_key) + 1L
    ds <- make_infection_calc_test_ds(
      forms = dplyr::bind_rows(
        dplyr::mutate(shares, event_type_key = "hap"),
        tibble::tibble(event_type_key = "hap", department_key = rep(key, 5L),
                       sec_bsi = "-1")))
    for (slot in c("patients", "enrollments", "events"))
      for (col in grep("department_key$", names(ds[[slot]]), value = TRUE))
        ds[[slot]][[col]][ds[[slot]][[col]] %in% key] <- NA_integer_
    r <- get_secondary_bsi_rate_table(ds, use_cache = FALSE)
    r[r$event_type_key == "hap", ]
  }
  hap <- with_no_department(shares)
  expect_equal(hap$followup_pooled, 45 / 84 * 100)
  expect_equal(c(hap$followup_q1, hap$followup_q2, hap$followup_q3),
               c(40, 60, 80))
  hap <- with_no_department(fourteen)
  expect_equal(hap$total_n, 79L)
  expect_true(all(is.na(c(hap$followup_q1, hap$followup_q2, hap$followup_q3))))
})

test_that("the secondary-BSI rate's quartiles take only the departments that followed up", {
  # Departments 1-14 each followed up 5 NECs, all with a secondary BSI;
  # department 15 followed up none of its 5, so 14 departments remain, 1 too few
  # for quartiles, although the display test would pass.
  given <- function(followed_up) {
    ds <- make_infection_calc_test_ds(
      forms = tibble::tibble(
        event_type_key = "nec",
        department_key = rep(1:15, each = 5),
        sec_bsi        = rep(c("1", "-1"), 5L * c(followed_up, 15L - followed_up))),
      findings = tibble::tibble(
        form = seq_len(5L * followed_up), secondary_bsi = TRUE,
        pathogen_key = 1L))
    r <- get_secondary_bsi_rate_table(ds, use_cache = FALSE)
    r[r$event_type_key == "nec", ]
  }
  nec <- given(14L)
  expect_equal(nec$n, 70L)
  expect_equal(nec$pooled, 100)
  expect_equal(nec$quartile_departments, 14L)
  expect_true(all(is.na(c(nec$q1, nec$q2, nec$q3))))
  nec <- given(15L)
  expect_equal(nec$quartile_departments, 15L)
  expect_equal(c(nec$q1, nec$q2, nec$q3), c(100, 100, 100))
})

# ---------------------------------------------------------------------------
# Interval wiring of the report tables. The engine of R/ci.R carries what an
# interval may say (test-ci.R); these tests pin what the builders must print
# with it: the effective value, interval degrees of freedom, flags and
# open-sided quartile bounds each figure stores beside its limits.

test_that("a pooled 0 and a pooled full share print no interval, always flagged", {
  # Two departments of two patients each, 100 days per stay with every day
  # an antibiotic day and none with a central line: `pvc` pools to 0 over
  # positive days and `ab` to 100% of the days.
  ds <- make_clustered_calc_test_ds(tibble::tribble(
    ~patient_key, ~department_key, ~patient_days, ~ab_days,
    1L, 1L, 100L, 100L,
    2L, 1L, 100L, 100L,
    3L, 2L, 100L, 100L,
    4L, 2L, 100L, 100L))
  r <- get_usage_density_rate_table(ds, use_cache = FALSE,
                                    include_quartiles = TRUE)

  pvc <- r[r$factor == "pvc", ]
  expect_equal(pvc$pooled, 0)
  expect_true(pvc$no_interval)
  expect_true(pvc$sparse_data)
  expect_true(all(is.na(c(pvc$ci_lower, pvc$ci_upper))))

  ab <- r[r$factor == "ab", ]
  expect_equal(ab$pooled, 100)
  expect_true(ab$no_interval)
  expect_true(ab$sparse_data)
  expect_true(all(is.na(c(ab$ci_lower, ab$ci_upper))))
})

test_that("a department's full share prints an upper limit that does not pass its whole", {
  # Department 5 of the golden scenario: one patient of 200 days, all on
  # antibiotics - a department figure of 100%, which keeps its interval. The
  # patient counts as one effective day of one, whose Clopper-Pearson interval
  # runs from 2.5% to the whole.
  ds <- make_cluster_interval_test_ds(departments = 5)
  r <- get_usage_density_rate_table(ds, use_cache = FALSE,
                                    include_quartiles = FALSE)
  ab <- r[r$factor == "ab", ]

  expect_equal(ab$pooled, 100)
  expect_false(ab$no_interval)
  expect_equal(ab$ci_lower, 2.5)
  expect_equal(ab$ci_upper, 100)
})

test_that("a department's figure stores its effective value and degrees of freedom, a reference's only the flags they raise", {
  ds <- make_cluster_interval_test_ds()
  own <- get_usage_density_rate_table(ds, use_cache = FALSE,
                                      include_quartiles = FALSE)
  ref <- get_usage_density_rate_table(ds, use_cache = FALSE,
                                      include_quartiles = TRUE)

  expect_true(all(own_engine_cols %in% names(own)))
  expect_true(all(reference_engine_cols %in% names(ref)))
  expect_false(any(c("effective_value", "ci_df") %in% names(ref)))

  # The 465 antibiotic days of 1490 stand on 18 patients in the one table and
  # on five departments in the other, whose clustering leaves fewer than 8
  # degrees of freedom in both.
  own_ab <- own[own$factor == "ab", ]
  ab_days <- c(rep(20, 4), rep(10, 9), 40, 15, 25, 5, 10, 200)
  patient_days <- c(100, 120, 80, 100, rep(40, 9), 100, 50, 70, 300, 10, 200)
  de <- neoipcr:::.design_effect(ab_days, patient_days, family = "binomial")
  expect_equal(own_ab$effective_value, 465 / de$effect)
  expect_equal(own_ab$ci_df, de$df)
  expect_true(own_ab$df_low)
  ref_ab <- ref[ref$factor == "ab", ]
  expect_false(ref_ab$no_interval)
  expect_true(ref_ab$sparse_data)
  expect_true(ref_ab$df_low)
})

test_that("a department's figure counts the patients contributing to its row", {
  # Department 4 of the golden scenario: two patients of 300 and 10 days.
  ds <- make_cluster_interval_test_ds(departments = 4)
  r <- get_usage_density_rate_table(ds, use_cache = FALSE,
                                    include_quartiles = FALSE)
  ab <- r[r$factor == "ab", ]

  expect_equal(ab$n_contributing_patients, 2L)
})

test_that("a figure on fewer than nine patients is flagged, one on nine is not", {
  four <- get_usage_density_rate_table(
    make_cluster_interval_test_ds(departments = 4),
    use_cache = FALSE, include_quartiles = FALSE)
  nine <- get_usage_density_rate_table(
    make_cluster_interval_test_ds(departments = 2),
    use_cache = FALSE, include_quartiles = FALSE)

  expect_true(four[four$factor == "ab", ]$few_patients)
  expect_false(nine[nine$factor == "ab", ]$few_patients)
})

test_that("a department's 0 on days without a reference rests on Kish's effective number of its patients", {
  # Department 4: days of 300 and 10 over two patients, no central line
  # anywhere. A 0 is never its own design effect, so the row falls back to
  # the effect that makes Kish's effective number its effective denominator -
  # §13.1.4 item 3. Its interval is that of the row's own family, a share of
  # days, on the days divided by this effect; the flag stands on the
  # effective count of days, the 0 itself (§13.1.2).
  ds <- make_cluster_interval_test_ds(departments = 4)
  r <- get_usage_density_rate_table(ds, use_cache = FALSE,
                                    include_quartiles = FALSE)
  cvc <- r[r$factor == "cvc", ]
  kish <- neoipcr:::.kish_effective_number(c(300, 10))

  expect_equal(cvc$effective_value, 0)
  expect_true(cvc$sparse_data)
  expect_equal(cvc$ci_lower, 0)
  expect_equal(cvc$ci_upper,
               neoipcr:::.clopper_pearson_ci(0, kish, scale = 100)$upper)
})

test_that("a 0 on days keeps an upper limit the raw days could not give, inside the measure's whole", {
  # Department 4's cvc row again: over Kish's effective number, barely one
  # patient's worth, the share's Clopper-Pearson upper reaches 96.9 per 100 -
  # inside the whole without a cap, which §13.1.4 item 3 is built to keep -
  # while the raw 310 days would put the upper at 1.19, understating what
  # the clustering of its days in two patients hides.
  ds <- make_cluster_interval_test_ds(departments = 4)
  r <- get_usage_density_rate_table(ds, use_cache = FALSE,
                                    include_quartiles = FALSE)
  cvc <- r[r$factor == "cvc", ]

  expect_equal(cvc$pooled, 0)
  expect_lt(cvc$ci_upper, 100)
  expect_gt(cvc$ci_upper,
            neoipcr:::.gamma_rate_ci(0, 310, multiplier = 100)$upper)
  expect_true(cvc$sparse_data)
})

test_that("a department's Reserve row at 0 keeps its upper limit on the Kish fallback", {
  # The usage table holds the AWaRe categories among its fixed levels, so
  # department 4's Reserve row exists at 0 over its two patients' days on the
  # same fallback its other zero-day rows print - the aggregates themselves
  # arrive with the days columns that feed `a`, `w` and `r`; the padding of
  # the level at 0 stands without them. An AWaRe row counts a substance-day
  # per substance used on a day, so it is no share bounded by the patient-
  # days' whole: its upper is the interval over the Kish-fallen denominator,
  # free to pass 100 per 100 patient-days.
  ds <- make_cluster_interval_test_ds(departments = 4)
  r <- get_usage_density_rate_table(ds, use_cache = FALSE,
                                    include_quartiles = FALSE)
  reserve <- r[r$factor == "r", ]
  kish <- neoipcr:::.kish_effective_number(c(300, 10))

  expect_equal(reserve$pooled, 0)
  expect_gt(reserve$ci_upper, 100)
  # The flag tests the effective count of days, the 0 itself (§13.1.2); the
  # gamma upper stands on the denominator's days divided by the Kish-fallen
  # effect, which is Kish's effective number.
  expect_equal(reserve$effective_value, 0)
  expect_equal(reserve$ci_upper,
               neoipcr:::.gamma_rate_ci(0, kish, multiplier = 100)$upper)
  expect_true(reserve$sparse_data)
})

test_that("an AWaRe row counting each substance on a shared day keeps its interval past 100 per 100 patient-days", {
  # Five departments, each one patient of two days on two Watch substances
  # over both days: the Watch row holds four substance-days over two
  # patient-days per department, 200 per 100 over the reference - past the
  # patient-days' whole, which for this row is no ceiling. The reference
  # figure therefore keeps its interval, bounded above at or over its own
  # figure rather than dropped or clipped.
  ds <- make_clustered_calc_test_ds(
    tibble::tibble(patient_key = 1:5, department_key = 1:5,
                   patient_days = 2L, ab_days = 2L),
    substances = tibble::tibble(
      stay = rep(1:5, each = 2L),
      substance_code = rep(c("J01MA09", "J01XA02"), 5L), days = 2L))
  r <- get_usage_density_rate_table(ds, use_cache = FALSE)
  watch <- r[r$factor == "w", ]

  expect_equal(watch$pooled, 200)
  expect_false(watch$no_interval)
  expect_gte(watch$ci_upper, 200)
  expect_false(is.na(watch$ci_lower))
})

test_that("a department's own AWaRe row over 100 keeps an interval above its figure", {
  # The same co-administration in one department's own table: the row is no
  # full share of the patient-days, so its upper stays at or above the
  # figure rather than clipping to 100 below it.
  ds <- make_clustered_calc_test_ds(tibble::tribble(
    ~patient_key, ~department_key, ~patient_days, ~ab_days,
    1L, 1L, 2L, 2L),
    substances = tibble::tribble(
      ~stay, ~substance_code, ~days,
      1L, "J01MA09", 2L,
      1L, "J01XA02", 2L))
  r <- get_usage_density_rate_table(ds, use_cache = FALSE,
                                    include_quartiles = FALSE)
  watch <- r[r$factor == "w", ]

  expect_equal(watch$pooled, 200)
  expect_gte(watch$ci_upper, watch$pooled)
  expect_gt(watch$ci_upper, 100)
})

test_that("an ATC5 header of co-administered substances keeps its interval past 1000 per 1000 patient-days, its substance rows inside the whole", {
  # Two substances of one ATC5 group over both days of each department's
  # patient: the header's group days double-count the shared days and pass
  # the whole, while each substance stands at 1000 per 1000 patient-days -
  # a full share whose reference figure prints no interval.
  ds <- make_clustered_calc_test_ds(
    tibble::tibble(patient_key = 1:5, department_key = 1:5,
                   patient_days = 2L, ab_days = 2L),
    substances = tibble::tibble(
      stay = rep(1:5, each = 2L),
      substance_code = rep(c("J01DH56", "J01DH02"), 5L), days = 2L))
  r <- get_antibiotic_utilization_table(ds, use_cache = FALSE)
  header <- r[r$row_type == "atc5" & r$row_id == "J01DH", ]
  substance <- r[r$row_type == "substance" & r$row_id == "J01DH56", ]

  expect_equal(header$pooled, 2000)
  expect_false(header$no_interval)
  expect_gte(header$ci_upper, 2000)
  expect_equal(substance$pooled, 1000)
  expect_true(substance$no_interval)
})

test_that("the pooled interval widens when episodes cluster in patients", {
  # Both variants hold six infections over 1490 patient-days; the clustered
  # one piles all six onto one patient, so the spread of infection counts
  # across patients - and the interval's debt to it - is larger.
  spread <- get_incidence_density_rate_table(
    make_cluster_interval_test_ds(variant = "spread"),
    use_cache = FALSE, include_quartiles = FALSE)
  clustered <- get_incidence_density_rate_table(
    make_cluster_interval_test_ds(variant = "clustered"),
    use_cache = FALSE, include_quartiles = FALSE)
  s <- spread[spread$inf == "bsi", ]
  c6 <- clustered[clustered$inf == "bsi", ]

  expect_equal(c6$pooled, s$pooled)
  expect_lt(c6$ci_lower, s$ci_lower)
  expect_gt(c6$ci_upper, s$ci_upper)
})

test_that("a quartile bound its rank needs more departments than entered is stored open, with the zero-department count", {
  # The golden scenario's five departments, three times over, enter its rows:
  # 15 are too few to bound Q1 from below or Q3 from above, so those limits
  # print open (`NA`) with their open flags true, not as numbers a resample
  # invented, while Q2's stand at the 4th and the 12th lowest rate.
  ds <- repeat_departments(make_cluster_interval_test_ds())
  r <- get_usage_density_rate_table(ds, use_cache = FALSE,
                                    include_quartiles = TRUE)
  cvc <- r[r$factor == "cvc", ]
  ab <- r[r$factor == "ab", ]

  expect_true(all(c("q1_ci_lower_open", "q1_ci_upper_open",
                    "q2_ci_lower_open", "q2_ci_upper_open",
                    "q3_ci_lower_open", "q3_ci_upper_open",
                    "q1_zero_note", "zero_departments") %in% names(r)))
  expect_true(cvc$q1_ci_lower_open)
  expect_true(is.na(cvc$q1_ci_lower))
  expect_true(cvc$q3_ci_upper_open)
  expect_true(is.na(cvc$q3_ci_upper))
  expect_equal(cvc$zero_departments, 9L)
  expect_true(ab$q1_ci_lower_open)
  expect_true(is.na(ab$q1_ci_lower))
  expect_true(ab$q3_ci_upper_open)
  expect_true(is.na(ab$q3_ci_upper))
  # The CVC rates are 0 in three of the five departments and 10 in two, the
  # antibiotic rates 15 / 310, 80 / 400, 90 / 360, 80 / 220, and 200 / 200.
  expect_false(cvc$q2_ci_lower_open)
  expect_false(cvc$q2_ci_upper_open)
  expect_equal(c(cvc$q2_ci_lower, cvc$q2_ci_upper), c(0, 10))
  expect_false(ab$q2_ci_lower_open)
  expect_false(ab$q2_ci_upper_open)
  expect_equal(c(ab$q2_ci_lower, ab$q2_ci_upper), c(20, 36.4))
})

# The substance table on the same engine: a substance's days are a share of
# the network's patient-days, so its interval takes the departments (for a
# reference) or the patients (for a department's own table) as clusters, and
# a share's limits stay inside the measure's whole.

test_that("a substance's full share of days keeps its upper limit at the measure's whole", {
  ds <- make_cluster_interval_abx_test_ds(departments = 5)
  r <- get_antibiotic_utilization_table(ds, use_cache = FALSE,
                                        include_quartiles = FALSE)
  tdz <- r[r$row_id == "J01DI03" & r$row_type == "substance", ]

  expect_equal(tdz$pooled, 1000)
  expect_equal(tdz$ci_upper, 1000)
  expect_gt(tdz$ci_lower, 0)
})

test_that("concentrating a substance's days in fewer patients widens its pooled interval", {
  stays <- tibble::tribble(
    ~patient_key, ~department_key, ~patient_days,
    1L, 1L, 100L, 2L, 1L, 120L, 3L, 1L, 80L, 4L, 1L, 100L)
  spread <- make_clustered_calc_test_ds(stays, substances = tibble::tibble(
    stay = 1:4, substance_code = "J01MA09", days = c(20, 20, 20, 20)))
  clustered <- make_clustered_calc_test_ds(stays, substances = tibble::tibble(
    stay = 1:4, substance_code = "J01MA09", days = c(80, 0, 0, 0)))
  s <- get_antibiotic_utilization_table(spread, use_cache = FALSE,
                                        include_quartiles = FALSE)
  c_ <- get_antibiotic_utilization_table(clustered, use_cache = FALSE,
                                         include_quartiles = FALSE)
  rs <- s[s$row_id == "J01MA09" & s$row_type == "substance", ]
  rc <- c_[c_$row_id == "J01MA09" & c_$row_type == "substance", ]

  expect_equal(rs$pooled, rc$pooled)
  expect_gt(rc$ci_upper - rc$ci_lower, rs$ci_upper - rs$ci_lower)
})

test_that("the substance table's reference figures come from the wired engine, department clusters and all", {
  ds <- make_cluster_interval_abx_test_ds()
  r <- get_antibiotic_utilization_table(ds, use_cache = FALSE,
                                        include_quartiles = TRUE)
  amx <- r[r$row_id == "J01CA04" & r$row_type == "substance", ]
  expect_true(all(reference_engine_cols %in% names(r)))

  # The row's reference figure is a pooled share: the CR2 design effect of
  # the departments as clusters corrects its counts and days, and the exact
  # Clopper-Pearson on those effective days prints its bounds - inside the
  # measure's whole without a cap, since the effective share stands below
  # it (§13.1.4 item 3).
  de <- neoipcr:::.design_effect(c(80, 90, 80, 15, 200),
                                 c(400, 360, 220, 310, 200),
                                 family = "binomial")
  expect_equal(de$status, "ok")
  cp <- neoipcr:::.clopper_pearson_ci(465 / de$effect, 1490 / de$effect,
                                      scale = 1000)
  expect_equal(amx$pooled, 465 / 1490 * 1000)
  # The 465 days are worth fewer than two effective ones: a gamma interval on
  # them would pass 1000 per 1000 patient-days, this one stays inside.
  expect_equal(c(amx$ci_lower, amx$ci_upper), c(34.3, 767.5))
  expect_equal(c(amx$ci_lower, amx$ci_upper),
               c(floor(cp$lower * 10), ceiling(cp$upper * 10)) / 10)
})

test_that("a substance that one department in five used keeps its zero-department count and open bounds", {
  ds <- repeat_departments(make_cluster_interval_abx_test_ds())
  r <- get_antibiotic_utilization_table(ds, use_cache = FALSE,
                                        include_quartiles = TRUE)
  spar <- r[r$row_id == "J01MA09" & r$row_type == "substance", ]

  expect_equal(spar$zero_departments, 12L)
  expect_equal(spar$q1, 0)
  expect_true(spar$q1_ci_lower_open)
  expect_true(is.na(spar$q1_ci_lower))
})

test_that("a department without a single patient-day enters no quartile and breaks no table", {
  # Department 6 of this scenario holds a stay of no risk time at all. Its
  # rate over its denominator is 0/0, which `stats::quantile()` refuses
  # outright; it enters no quartile of any table and no department count. The
  # six departments stand three times over, so that the other 15 show their
  # quartiles.
  stays <- tibble::tribble(
    ~patient_key, ~department_key, ~patient_days, ~cvc_days, ~ab_days,
    1L, 1L, 100L, 10L,  20L,
    2L, 1L, 120L, 10L,  20L,
    3L, 1L,  80L, 10L,  20L,
    4L, 1L, 100L, 10L,  20L,
    5L, 2L,  40L,  4L,  10L,
    6L, 2L,  40L,  4L,  10L,
    7L, 2L,  40L,  4L,  10L,
    8L, 2L,  40L,  4L,  10L,
    9L, 2L,  40L,  4L,  10L,
   10L, 2L,  40L,  4L,  10L,
   11L, 2L,  40L,  4L,  10L,
   12L, 2L,  40L,  4L,  10L,
   13L, 2L,  40L,  4L,  10L,
   14L, 3L,  60L,  0L,  20L,
   14L, 3L,  40L,  0L,  20L,
   15L, 3L,  50L,  0L,  15L,
   16L, 3L,  70L,  0L,  25L,
   17L, 4L, 300L,  0L,   5L,
   18L, 4L,  10L,  0L,  10L,
   19L, 5L, 200L,  0L, 200L,
   20L, 6L,   0L,  0L,   0L)
  forms <- tibble::tribble(~event_type_key, ~stay,
                           "bsi",  1L, "bsi",  5L, "bsi",  8L,
                           "bsi", 11L, "bsi", 14L, "bsi", 21L)
  ds <- repeat_departments(make_clustered_calc_test_ds(stays, forms = forms))
  udr <- get_usage_density_rate_table(ds, use_cache = FALSE,
                                      include_quartiles = TRUE)
  idr <- get_incidence_density_rate_table(ds, use_cache = FALSE,
                                          include_quartiles = TRUE)
  substances <- dplyr::bind_rows(
    tibble::tibble(stay = seq_len(nrow(stays)),
                   substance_code = "J01CA04", days = stays$ab_days),
    tibble::tibble(stay = which(stays$department_key == 1L),
                   substance_code = "J01MA09", days = 20L))
  abx <- get_antibiotic_utilization_table(
    repeat_departments(
      make_clustered_calc_test_ds(stays, substances = substances)),
    use_cache = FALSE, include_quartiles = TRUE)

  cvc <- udr[udr$factor == "cvc", ]
  expect_equal(cvc$entering_departments, 15L)
  expect_equal(cvc$zero_departments, 9L)
  bsi <- idr[idr$inf == "bsi", ]
  expect_equal(bsi$entering_departments, 15L)
  # Departments 4 and 5 hold no infection: both stand in the bsi row's
  # quartiles at 0, in each copy. Department 6's detection divides nothing and
  # enters neither the quartiles nor this count.
  expect_equal(bsi$zero_departments, 6L)
  # The infection on the stay of no risk time counts in the row and in its
  # rate, over the other stays' 1490 days, three times over (§13.1.4 item 2).
  expect_equal(bsi$n, 18L)
  expect_equal(bsi$pooled, 18 / 4470 * 1000)
  spar <- abx[abx$row_id == "J01MA09" & abx$row_type == "substance", ]
  expect_equal(spar$entering_departments, 15L)
  expect_equal(spar$zero_departments, 12L)
})

test_that("an unmeasured stay leaves the day-dividing ABR row whole and counts its detection in the per-agent share", {
  # §13.1.4 item 5 drops a stay whose patient-days are unknown only from the
  # tables that divide by days. The ABR infection rate over patient-days loses
  # its days and its detection; the per-agent detection rate, which divides by
  # the tested episodes, keeps the stay's episode. A stay of 0 patient-days,
  # whose count is known, keeps its detection in the row's count and rate alike
  # (§13.1.4 item 2). Department 3 stands on such a stay alone; department 1
  # holds a third stay whose patient-days are missing.
  stays <- tibble::tribble(
    ~patient_key, ~department_key, ~patient_days,
    1L, 1L, 100,
    2L, 1L, 100,
    3L, 1L, NA,
    4L, 2L, 100,
    5L, 3L, 0)
  forms <- tibble::tribble(
    ~event_type_key, ~stay,
    "bsi", 1L, "bsi", 3L, "bsi", 4L, "bsi", 5L)
  ds <- make_clustered_calc_test_ds(
    stays,
    forms = forms,
    findings = tibble::tibble(
      form = c(1L, 2L, 3L, 4L), pathogen_key = c(934L, 934L, 934L, 934L),
      mrsa = c("yes", "yes", "yes", "yes")))

  abr <- get_abr_infection_rate_table(ds, use_cache = FALSE,
                                      include_quartiles = TRUE)
  m <- abr[abr$abr == "mrsa" & is.na(abr$node_id), ]
  # Three detections, of departments 1, 2, and 3, over the three measured
  # patient-day sums of departments 1 and 2: 100 + 100 + 100.
  expect_equal(m$n, 3L)
  expect_equal(m$total, 300L)
  expect_equal(m$pooled, 3 / 300 * 1000)

  agent <- get_infectious_agent_detection_rate_per_agent_table(
    ds, use_cache = FALSE, include_quartiles = TRUE)
  tot <- agent[agent$group == "Total", ]
  # The detection rate divides by the tested episodes, not by days, so the
  # unmeasured stay's episode stands in count and denominator alike; the stay
  # of no risk time's episode likewise stands - an episode's tested status does
  # not rest on risk time - and its department adds 0 of 0 to the figure.
  expect_equal(tot$n, 4L)
  expect_equal(tot$total, 4L)
  expect_equal(tot$pooled, 100)
})

test_that("an unmeasured stay leaves the device density whole and counts its infections in the remaining share rows", {
  # §13.1.4 item 5 drops a stay whose patient-days are unknown only from the
  # tables that divide by days. The device-associated density loses its catheter
  # days and its device-associated infection; the four tables that divide by
  # infections, detections or follow-ups keep the stay's episodes, findings, NEC
  # and follow-up answer in count and denominator alike, the secondary-BSI table
  # over its followed-up infections among them.
  stays <- tibble::tribble(
    ~patient_key, ~department_key, ~patient_days, ~cvc_days,
    1L, 1L, 100, 10,
    2L, 1L, 100, 10,
    3L, 1L, NA,  10,
    4L, 2L, 100, 20,
    5L, 3L, 0,   0)
  forms <- tibble::tribble(
    ~event_type_key, ~stay, ~dev_ass, ~sec_bsi,
    "bsi", 1L, "1",  NA,
    "bsi", 3L, "1",  NA,
    "bsi", 4L, "0",  NA,
    "bsi", 5L, "0",  NA,
    "nec", 1L, NA,   "1",
    "nec", 3L, NA,   "1",
    "nec", 4L, NA,   "0")
  findings <- tibble::tribble(
    ~form, ~pathogen_key, ~mrsa, ~secondary_bsi,
    1L, 934L,  "yes", FALSE,
    2L, 934L,  "yes", FALSE,
    3L, 934L,  "yes", FALSE,
    4L, 934L,  "yes", FALSE,
    5L, 1807L, "no",  TRUE,
    6L, 1807L, "no",  TRUE)
  ds <- make_clustered_calc_test_ds(stays, forms = forms, findings = findings)

  dev <- get_dev_ass_incidence_density_rate_table(
    ds, use_cache = FALSE, include_quartiles = TRUE)
  cvc <- dev[dev$dev == "cvc", ]
  # One device-associated infection stands on measurable stays, over the
  # forty measurable catheter-days - the stay's ten and its second
  # infection's are gone.
  expect_equal(cvc$n, 1L)
  expect_equal(cvc$pooled, 1 / 40 * 1000)

  inf <- get_infectious_agent_detection_rate_per_inf_type_table(
    ds, use_cache = FALSE, include_quartiles = TRUE)
  bsi <- inf[inf$inf == "bsi", ]
  # The detection share divides by the infections, so the unmeasured stay's
  # episode counts in numerator and denominator alike.
  expect_equal(bsi$n, 4L)
  expect_equal(bsi$total, 4L)

  res <- get_infectious_agent_resistance_rate_table(
    ds, use_cache = FALSE, include_quartiles = TRUE)
  bac <- res[res$abr == "mrsa" & res$group == "Bacteria", ]
  # The resistance share divides by the tested detections, so the unmeasured
  # stay counts twice into the Bacteria denominator: its Staphylococcus aureus
  # and its NEC infectious agent alike. Four Staphylococcus aureus detections
  # and two of the NEC's infectious agent, six tested in all, the numerator's
  # methicillin-resistant Staphylococcus aureus standing at four.
  expect_equal(bac$n, 4L)
  expect_equal(bac$total, 6L)

  tests <- get_resistance_test_rate_table(
    ds, use_cache = FALSE, include_quartiles = TRUE)
  mrsa <- tests[tests$abr == "mrsa", ]
  # The tested-share divides by the detections, so the unmeasured stay's
  # methicillin-resistant Staphylococcus aureus counts in numerator and
  # denominator alike.
  expect_equal(mrsa$n, 4L)
  expect_equal(mrsa$total, 4L)

  sec <- get_secondary_bsi_rate_table(
    ds, use_cache = FALSE, include_quartiles = TRUE)
  nec <- sec[sec$event_type_key == "nec", ]
  # The secondary-BSI share divides by the followed-up infections, so the
  # unmeasured stay counts: three NECs stand, all answered, two of them naming
  # a secondary infectious agent, the unmeasured stay's among them.
  expect_equal(nec$n, 2L)
  expect_equal(nec$followup_n, 3L)
  expect_equal(nec$total_n, 3L)
  expect_equal(nec$pooled, 2 / 3 * 100)
})

test_that("the secondary-BSI reference table states a degenerate row open, not bare", {
  # Infections never followed up leave the secondary-BSI reference without a
  # denominator to figure the share over: no figure at all, the same
  # open-sided quartiles.
  ds <- make_infection_calc_test_ds(
    tibble::tibble(event_type_key = "bsi"))
  open_flags <- paste0("q", rep(1:3, each = 2L), "_ci_",
                       rep(c("lower", "upper"), 3L), "_open")

  sec <- get_secondary_bsi_rate_table(ds, use_cache = FALSE,
                                      include_quartiles = TRUE)
  expect_equal(nrow(sec), 3L)
  expect_true(all(sec$n == 0L))
  expect_true(all(is.na(sec$pooled)))
  expect_true(all(sec$no_interval))
  expect_true(all(is.na(c(sec$q1, sec$q3))))
  for (flag in open_flags)
    expect_true(all(sec[[flag]]), label = flag)
  expect_true(all(!sec$q1_zero_note))
  expect_true(all(is.na(sec$zero_departments)))
  expect_true(all(is.na(sec$entering_departments)))
})


test_that("the cache serves each clustering role its own figures and never the other's", {
  # include_quartiles now selects the clustering role: a department's own
  # table clusters by patient, a reference's by department, and the two
  # roles' figures differ. One cache entry may answer only the role it was
  # built for; a request for the other role recomputes.
  ds <- make_cluster_interval_test_ds()
  ref <- get_usage_density_rate_table(ds, use_cache = TRUE,
                                      include_quartiles = TRUE)
  own <- get_usage_density_rate_table(ds, use_cache = TRUE,
                                      include_quartiles = FALSE)
  fresh <- get_usage_density_rate_table(ds, use_cache = FALSE,
                                        include_quartiles = FALSE)

  expect_identical(own$ci_upper, fresh$ci_upper)
  expect_identical(own$effective_value, fresh$effective_value)
  expect_identical(own$few_patients, fresh$few_patients)
  # Two roles over five departments do not cluster alike: the cached
  # reference figures differ from the own ones.
  expect_false(isTRUE(all.equal(own$ci_upper, ref$ci_upper)))
  # And the reference request after an own-role build is served the
  # reference figures, not the department-clustered ones.
  ref2 <- get_usage_density_rate_table(ds, use_cache = TRUE,
                                       include_quartiles = TRUE)
  expect_identical(ref2$ci_upper, ref$ci_upper)

  # The second builder over one dataset, so the entry the roles contend for
  # is the same cache entry.
  abx_ds <- make_cluster_interval_abx_test_ds()
  abx_ref <- get_antibiotic_utilization_table(
    abx_ds, use_cache = TRUE, include_quartiles = TRUE)
  abx_own <- get_antibiotic_utilization_table(
    abx_ds, use_cache = TRUE, include_quartiles = FALSE)
  abx_fresh <- get_antibiotic_utilization_table(
    abx_ds, use_cache = FALSE, include_quartiles = FALSE)
  abx_ref2 <- get_antibiotic_utilization_table(
    abx_ds, use_cache = TRUE, include_quartiles = TRUE)
  expect_identical(abx_own$ci_upper, abx_fresh$ci_upper)
  expect_false(isTRUE(all.equal(abx_own$ci_upper, abx_ref$ci_upper)))
  expect_identical(abx_ref2$ci_upper, abx_ref$ci_upper)

})

test_that("the infectious-agent rate computers key their cached sums by the cluster", {
  # A builder passes its cluster column down to the rate computers, and each
  # keeps its cache entry under a key naming that cluster: sums taken over
  # the departments may never answer a patient-clustered request. The
  # builders themselves reset the copy's cache, so only the rate computers
  # expose whether one entry serves two clusters. Twenty-five patients of
  # five departments enter in unequal numbers, so the patient sums differ
  # from the department sums and a served entry shows in the values.
  rate_ds <- function()
    make_clustered_calc_test_ds(
      tibble::tibble(patient_key = 1:25L,
                     department_key = rep(1:5L, each = 5L),
                     patient_days = 100L),
      forms = tibble::tibble(event_type_key = "bsi", stay = 1:25L),
      findings = tibble::tibble(
        form = 1:25L,
        pathogen_key = rep(c(1807L, 2345L), c(20L, 5L)),
        `3gcr` = NA_character_, car = NA_character_, cor = NA_character_,
        mrsa = NA_character_, vre = NA_character_))
  rates_ds <- rate_ds()
  fresh_patient_rates <- neoipcr:::get_infectious_agent_detection_rates(
    rates_ds, use_cache = FALSE, cluster_col = "patient_key")
  invisible(neoipcr:::get_infectious_agent_detection_rates(
    rates_ds, use_cache = TRUE, cluster_col = "enrollment_department_key"))
  patient_rates <- neoipcr:::get_infectious_agent_detection_rates(
    rates_ds, use_cache = TRUE, cluster_col = "patient_key")
  expect_equal(
    sort(ls(rates_ds$.cache)),
    sort(neoipcr:::.cache_key(rates_ds, c(
      "infectious_agent_detection_rates_groups",
      "infectious_agent_detection_rates_groups.patient_key"))))
  # And the patient call was served the patient sums: had the cluster been
  # left out of the key, the department sums cached first would have
  # answered it.
  expect_equal(patient_rates, fresh_patient_rates)

  # The same for the four computers that serve the other infectious-agent
  # tables: two clusters must never share one cache entry, and each entry
  # must carry its own cluster's sums, not merely stand under its own name.
  # The resistance computers build on the detections' sums and cache those
  # beside their own, so the expectation names every key the call laid down;
  # what each pair proves is that both clusters stand under their own entry.
  both <- function(ds, computer, fun, keys) {
    invisible(fun(ds, use_cache = TRUE,
                  cluster_col = "enrollment_department_key"))
    patient <- fun(ds, use_cache = TRUE, cluster_col = "patient_key")
    expect_equal(sort(ls(ds$.cache)), sort(neoipcr:::.cache_key(ds, keys)),
                 label = computer)
    expect_equal(
      patient,
      fun(ds, use_cache = FALSE, cluster_col = "patient_key"),
      label = paste(computer, "patient entry serves the patient sums"))
    expect_equal(
      fun(ds, use_cache = TRUE, cluster_col = "enrollment_department_key"),
      fun(ds, use_cache = FALSE,
          cluster_col = "enrollment_department_key"),
      label = paste(computer,
                    "department entry serves the department sums"))
  }
  both(rate_ds(), "per infection type",
       neoipcr:::get_infectious_agent_detection_rates_per_inf_type,
       c("infectious_agent_testing_counts",
         "infectious_agent_testing_counts.patient_key"))
  both(rate_ds(), "detections", neoipcr:::get_infectious_agent_detections,
       c("infectious_agent_detections",
         "infectious_agent_detections.patient_key"))
  both(rate_ds(), "resistance rates",
       neoipcr:::get_infectious_agent_resistance_rates,
       c("infectious_agent_detections",
         "infectious_agent_detections.patient_key",
         "infectious_agent_resistance_rates_groups",
         "infectious_agent_resistance_rates_groups.patient_key"))
  both(rate_ds(), "test counts", neoipcr:::get_resistance_test_counts,
       c("infectious_agent_detections",
         "infectious_agent_detections.patient_key",
         "resistance_test_counts",
         "resistance_test_counts.patient_key"))
})

test_that("the table's exclusion of unmeasurable stays never reaches the caller's cache", {
  # The stay exclusion copies the dataset; the copy shares the caller's
  # cache environment until the copy's own is reset, so without that reset
  # the sums taken without the unmeasurable stay would stand in the caller's
  # dataset, and a later cached risk-time read would divide by them.
  stays <- tibble::tribble(
    ~patient_key, ~department_key, ~patient_days, ~cvc_days, ~ab_days,
    1L, 1L, 100L, 10L, 20L,
    2L, 1L, NA,   10L, 20L,
    3L, 1L, 120L, 10L, 20L,
    4L, 2L, 100L, 20L, 20L,
    5L, 2L, 140L, 20L, 20L)
  ds <- make_clustered_calc_test_ds(stays)
  get_usage_density_rate_table(ds, use_cache = TRUE, include_quartiles = TRUE)
  cached <- get_risk_time(ds, group_cols = "enrollment_department_key",
                          use_cache = TRUE)
  fresh <- get_risk_time(make_clustered_calc_test_ds(stays),
                         group_cols = "enrollment_department_key",
                         use_cache = FALSE)

  expect_equal(cached$patient_days, fresh$patient_days)
  # §13.2: a department holding one unmeasurable stay totals the days that
  # stand recorded — the blank contributes nothing and the total stays
  # known — so the stay's presence in the caller's sums no longer reads off
  # `patient_days`, 220 with the stay and without it alike, but off the
  # central-line days: the stay brings 10 to the caller's total of 30 and
  # would be gone from the excluded copy's 20.
  expect_equal(cached$patient_days[[1]], 220L)
  expect_equal(cached$cvc_days[[1]], 30L)

  # The secondary-BSI table divides by followed-up infections, not days, so it
  # keeps the exempted stay (§13.1.4 item 5, §13.1.5): stay 2 and its pneumonia
  # now stand in the followed-up denominator, so three follow-ups count beside
  # the one secondary BSI — a table that counts the exempted stay's infection.
  # The cache-isolation proof above rests on the usage table, which keeps the
  # drop; the caller's own cached sums still hold the stay here too.
  sec_ds <- make_clustered_calc_test_ds(
    stays,
    forms = tibble::tibble(
      event_type_key = "hap", stay = c(1L, 2L, 4L), sec_bsi = c("1", "-1", "-1")),
    findings = tibble::tibble(
      form = 1L, secondary_bsi = TRUE, pathogen_key = 1L,
      `3gcr` = NA_character_, car = NA_character_, cor = NA_character_,
      mrsa = NA_character_, vre = NA_character_))
  sec <- get_secondary_bsi_rate_table(
    sec_ds, use_cache = TRUE, include_quartiles = FALSE)
  sec_hap <- sec[sec$event_type_key == "hap", ]
  # Stay 2's unknown days no longer remove it from a table that reads none: its
  # followed-up pneumonia joins the denominator, so the rate divides by three
  # follow-ups, one a secondary BSI, where the stay's days are irrelevant here.
  expect_equal(sec_hap$total_n, 3L)
  expect_equal(sec_hap$followup_n, 1L)
  expect_false(is.na(sec_hap$pooled))
  sec_cached <- get_risk_time(sec_ds,
                              group_cols = "enrollment_department_key",
                              use_cache = TRUE)
  expect_equal(sec_cached$patient_days[[1]], 220L)
  expect_equal(sec_cached$cvc_days[[1]], 30L)
})

test_that("a blank day count leaves the usage row on the stays that answered", {
  # A stay whose patient-days are missing leaves the table's sums: the table
  # must neither stop on it nor divide by an unknown (rule 18 reports such a
  # stay as an error and the import removes the flagged patient; an exempted
  # stay or an import that ran no removal pass brings one here); a stay whose
  # central line count is blank leaves the central line's row with its
  # patient-days (§13.1.6). One stay is of each kind here.
  stays <- tibble::tribble(
    ~patient_key, ~department_key, ~patient_days, ~cvc_days, ~ab_days,
    1L, 1L, 100L, 10L,  20L,
    2L, 1L, 120L, NA,   20L,
    3L, 1L, NA,   10L,  20L,
    4L, 1L, 100L, 10L,  20L)
  r <- get_usage_density_rate_table(
    make_clustered_calc_test_ds(stays), use_cache = FALSE,
    include_quartiles = FALSE)

  # The blank stay's 120 patient-days and its unknown days leave the row: it
  # reads the two answering stays' 20 central-line days over their 200
  # patient-days, and it stands with the same figures and flags as the table
  # of the same data with that stay never recorded — leaving means leaving.
  cvc <- r[r$factor == "cvc", ]
  without <- get_usage_density_rate_table(
    make_clustered_calc_test_ds(stays[stays$patient_key != 2L, ]),
    use_cache = FALSE, include_quartiles = FALSE)
  cvc_without <- without[without$factor == "cvc", ]
  expect_equal(cvc$n, 20L)
  expect_equal(cvc$pooled, 20 / 200 * 100)
  expect_equal(
    cvc[, c("n", "pooled", "no_interval", "sparse_data",
            "ci_lower", "ci_upper")],
    cvc_without[, c("n", "pooled", "no_interval", "sparse_data",
                    "ci_lower", "ci_upper")])

  # The stay of no knowable risk time enters no denominator: the antibiotic
  # row divides its 60 days by the three known stays' 320 patient-days.
  ab <- r[r$factor == "ab", ]
  expect_equal(ab$pooled, 60 / 320 * 100)
  # Its count leaves with the stay too: n and the figure rest on the same
  # stays.
  expect_equal(ab$n, 60L)
  expect_false(ab$no_interval)
})

test_that("a department enters the reference figures over its measurable stays", {
  # A stay whose patient-days are missing leaves every sum with its days of
  # exposure, so the department enters the pooled figures over its other
  # stays - the figure its own role makes of them - and neither n nor the
  # figure carries the unmeasured stay's days. Rule 18 reports such a stay
  # as an error and the import removes the flagged patient; an exempted stay
  # or an import that ran no removal pass is what reaches this reading.
  stays <- tibble::tribble(
    ~patient_key, ~department_key, ~patient_days, ~cvc_days, ~ab_days,
    1L, 1L, 100L, 10L, 20L,
    2L, 1L, NA,   10L, 20L,
    3L, 1L, 120L, 10L, 20L,
    4L, 2L, 100L, 20L, 20L,
    5L, 2L, 140L, 20L, 20L)
  r <- get_usage_density_rate_table(
    make_clustered_calc_test_ds(stays), use_cache = FALSE,
    include_quartiles = TRUE)

  ab <- r[r$factor == "ab", ]
  expect_equal(ab$pooled, 80 / 460 * 100)
  expect_equal(ab$n, 80L)
  cvc <- r[r$factor == "cvc", ]
  expect_equal(cvc$pooled, 60 / 460 * 100)
  expect_equal(cvc$n, 60L)
})

test_that("a device row above its whole stores no limits, own and pooled", {
  # 134 recorded central line days over 120 patient-days, split over two
  # departments so the pooled half of the test can only be reached through
  # the exceeded share: with a single department the too-few-departments
  # rule would hide what the exceeded one decided. An exception to rule 51
  # lets such days through, and no printed interval may exclude its own
  # figure (§13.1.4 item 3, §13.1.2).
  stays <- tibble::tribble(
    ~patient_key, ~department_key, ~patient_days, ~cvc_days,
     1L, 1L, 12L, 14L,  2L, 1L, 12L, 14L,  3L, 1L, 12L, 14L,
     4L, 1L, 12L, 14L,  5L, 1L, 12L, 13L,  6L, 2L, 12L, 13L,
     7L, 2L, 12L, 13L,  8L, 2L, 12L, 13L,  9L, 2L, 12L, 13L,
    10L, 2L, 12L, 13L)
  for (quartiles in c(TRUE, FALSE)) {
    r <- get_usage_density_rate_table(
      make_clustered_calc_test_ds(stays), use_cache = FALSE,
      include_quartiles = quartiles)
    cvc <- r[r$factor == "cvc", ]
    expect_equal(cvc$pooled, 134 / 120 * 100)
    expect_true(cvc$no_interval)
    expect_true(cvc$sparse_data)
    expect_true(all(is.na(c(cvc$ci_lower, cvc$ci_upper))))
  }
})

test_that("a device's reference quartiles and their interval take the departments with days of it", {
  # Five departments keep 100 CVC-days each and one, two, three, four,
  # and five CVC-associated infections; the sixth used no CVC at all. A
  # department without a day of the device has no rate of it to rank, so
  # it neither enters the order statistics nor stands as a zero
  # department: the quartiles are those of the five rates 10, 20, 30, 40
  # and 50 per 1000 CVC-days, each in three departments, as all six stand
  # three times over; the interval ranks among those same 15; the gate
  # reads its median over the 15.
  stays <- tibble::tribble(
    ~patient_key, ~department_key, ~patient_days, ~cvc_days,
    1L, 1L, 100L, 100L,  2L, 2L, 100L, 100L,  3L, 3L, 100L, 100L,
    4L, 4L, 100L, 100L,  5L, 5L, 100L, 100L,  6L, 6L, 100L,   0L)
  forms <- tibble::tibble(
    event_type_key = "bsi",
    department_key = rep(1:5, 1:5),
    dev_ass = rep("1", 15L))
  ds <- repeat_departments(make_clustered_calc_test_ds(stays, forms = forms))
  r <- get_dev_ass_incidence_density_rate_table(ds, use_cache = FALSE)
  cvc <- r[r$dev == "cvc", ]
  expect_equal(c(cvc$q1, cvc$q2, cvc$q3), c(20, 30, 40))
  ci <- neoipcr:::.order_statistic_quartile_ci(rep(as.numeric(1:5), 3),
                                               rep(100, 15L),
                                               multiplier = 1000)
  expect_equal(cvc$q1_ci_lower, ci$q1_ci_lower)
  expect_equal(cvc$q3_ci_upper, ci$q3_ci_upper)
  expect_equal(cvc$entering_departments, 15L)
  expect_equal(cvc$zero_departments, 0L)
})

test_that("the device-associated table's own figures come from the wired engine", {
  # The fixture's one CVC-associated sepsis stands on patient 1 over its
  # three CVC-days, the other patients' three days each at 0; a peripheral
  # catheter row at 0 keeps an interval (§13.1.3).
  own <- get_dev_ass_incidence_density_rate_table(
    calc_ds, use_cache = FALSE, include_quartiles = FALSE)
  expect_true(all(own_engine_cols %in% names(own)))
  cvc <-neoipcr:::.wired_rate_figure(c(1, 0, 0), c(3, 3, 3), multiplier = 1000,
                            role = "own", family = "poisson", basis = "count")
  row <- own[own$dev == "cvc", ]
  expect_equal(row$pooled, cvc$pooled)
  expect_equal(c(row$ci_lower, row$ci_upper),
               c(cvc$ci_lower, cvc$ci_upper))
  expect_equal(row$effective_value, cvc$effective_value)
  expect_equal(row$ci_df, cvc$ci_df)
  expect_equal(row$no_interval, cvc$no_interval)
  pvc <- own[own$dev == "pvc", ]
  expect_equal(pvc$n, 0L)
  expect_false(pvc$no_interval)
  expect_equal(pvc$ci_lower, 0)
})

test_that("an infection of a patient without a device-day counts in the row, in either edition", {
  # Three CVC-associated sepses over 110 CVC-days, one of them of a patient
  # without a CVC-day, recorded on another patient's days or wrongly. The count
  # and the rate stand on all three (§13.1.4 item 2); only the design effect
  # leaves the patient out, who has no denominator to cluster over.
  stays <- tibble::tribble(
    ~patient_key, ~department_key, ~patient_days, ~cvc_days,
    1L, 1L, 60L, 30L,
    2L, 1L, 60L, 50L,
    3L, 1L, 60L, 30L,
    4L, 1L, 60L,  0L)
  ds <- make_clustered_calc_test_ds(
    stays,
    forms = tibble::tibble(event_type_key = "bsi", stay = c(1L, 2L, 4L),
                           dev_ass = "1"))
  own <- get_dev_ass_incidence_density_rate_table(
    ds, use_cache = FALSE, include_quartiles = FALSE)
  own_row <- own[own$dev == "cvc", ]
  expect_equal(own_row$n, 3L)
  expect_equal(own_row$pooled, 3 / 110 * 1000)
  expect_equal(own_row$n_contributing_patients, 3L)
  # The design effect of the other two infections over the three patients' 30,
  # 50, and 30 days divides the 3 and the 110.
  de <- neoipcr:::.design_effect(c(1, 1, 0), c(30, 50, 30), family = "poisson")
  ci <- neoipcr:::.gamma_rate_ci(3 / de$effect, 110 / de$effect,
                                 multiplier = 1000)
  expect_equal(own_row$effective_value, 3 / de$effect)
  expect_equal(c(own_row$ci_lower, own_row$ci_upper), c(ci$lower, ci$upper))

  ref <- get_dev_ass_incidence_density_rate_table(ds, use_cache = FALSE)
  ref_row <- ref[ref$dev == "cvc", ]
  expect_equal(ref_row$n, 3L)
  expect_equal(ref_row$pooled, own_row$pooled)
})

test_that("no count a department's table prints beside a figure exceeds what the figure counts", {
  # The second patient stays 0 patient-days, though the form records 5 CVC-days
  # and 5 antibiotic days of it, and has two sepses: one of an agent the list
  # lacks, one of an Escherichia coli resistant to 3GCR without a result for a
  # third agent. Its infections and days count in the rows and in their rates
  # alike (§13.1.4 item 2).
  ds <- make_clustered_calc_test_ds(
    tibble::tibble(patient_key = 1:2, department_key = 1L,
                   patient_days = c(100L, 0L), cvc_days = c(10L, 5L),
                   ab_days = c(10L, 5L)),
    forms = tibble::tibble(event_type_key = "bsi", stay = c(2L, 2L)),
    findings = tibble::tibble(form = 1:2, pathogen_key = c(99999999L, 1807L),
                              `3gcr` = c("yes", "yes")),
    substances = tibble::tibble(stay = 1:2, substance_code = "J01CA04",
                                days = c(10L, 5L)))
  build <- function(table)
    suppressWarnings(table(ds, use_cache = FALSE, include_quartiles = FALSE),
                     classes = "neoipcr_unknown_infectious_agent_code")
  density <- build(get_incidence_density_rate_table)
  bsi <- density[density$inf == "bsi", ]
  expect_equal(bsi$n, 2L)
  expect_equal(bsi$n_agent_unclassified, 1L)
  expect_equal(bsi$pooled, 20)

  abr <- build(get_abr_infection_rate_table)
  total <- abr[abr$abr == "3gcr" & abr$group == "Total", ]
  expect_equal(total$n, 2L)
  expect_equal(total$n_total_only, 1L)
  expect_equal(total$pooled, 20)

  usage <- build(get_usage_density_rate_table)
  expect_equal(usage$n[usage$factor %in% c("cvc", "ab", "a")], rep(15L, 3L))
  expect_equal(usage$pooled[usage$factor %in% c("cvc", "ab", "a")], rep(15, 3L))

  use <- build(get_antibiotic_utilization_table)
  substance <- use[use$row_id %in% "J01CA04", ]
  expect_equal(substance$n, 15L)
  expect_equal(substance$pooled, 150)
})

test_that("a row over no day of its denominator stands flagged, without a figure", {
  # No stay of the dataset has a patient-day, so neither the usage rows nor the
  # device-associated ones have a denominator (§13.1.2).
  ds <- make_clustered_calc_test_ds(tibble::tibble(
    patient_key = 1:2, department_key = 1L, patient_days = 0L))
  for (table in list(get_usage_density_rate_table,
                     get_dev_ass_incidence_density_rate_table)) {
    for (reference in c(TRUE, FALSE)) {
      r <- table(ds, use_cache = FALSE, include_quartiles = reference)
      expect_true(all(is.na(r$pooled)))
      expect_true(all(r$no_interval))
      expect_true(all(r$sparse_data))
      expect_false(any(r$few_departments))
      expect_false(any(r$df_low))
      # No patient contributes: fewer than 9 (a reference counts none).
      expect_identical(r$few_patients, rep(!reference, nrow(r)))
    }
  }
})

test_that("a device-associated zero row of a department's own table rests its interval on the raw device-days", {
  # Two patients of 5 and 7 CVC-days and no associated infection: Kish's
  # effective number of the two is 144 / 74, but a numerator of events falls
  # back to a design effect of 1 (§13.1.4 item 4), so the 0 prints the exact
  # Poisson interval over the 12 raw days.
  ds <- make_clustered_calc_test_ds(tibble::tribble(
    ~patient_key, ~department_key, ~patient_days, ~cvc_days,
    1L, 1L, 10L, 5L,
    2L, 1L, 10L, 7L))
  own <- get_dev_ass_incidence_density_rate_table(
    ds, use_cache = FALSE, include_quartiles = FALSE)
  row <- own[own$dev == "cvc", ]
  expect_equal(row$n, 0L)
  expect_equal(row$n_contributing_patients, 2L)
  expect_equal(row$ci_lower, 0)
  expect_equal(row$ci_upper, -log(0.025) / 12 * 1000)
})

test_that("a dataset of no risk time leaves every incidence-density row in the engine's figure-less state", {
  # No department has a patient-day, so no row has a figure: a type with an
  # infection prints its count, and every row takes the engine's figure-less
  # state, with the quartiles storing the unknown the way the quartile
  # functions state it: every side open, no zero-department note, no department
  # counts. No department contributes, so none is too few.
  stays_zero <- tibble::tribble(
    ~patient_key, ~department_key, ~patient_days,
    1L, 1L, 0L,
    2L, 1L, 0L)
  ds <- make_clustered_calc_test_ds(
    stays_zero,
    forms = tibble::tibble(event_type_key = "bsi", stay = 1L))
  ref <- get_incidence_density_rate_table(ds, use_cache = FALSE,
                                          include_quartiles = TRUE)
  open_sides <- paste0("q", rep(1:3, each = 2L), "_ci_",
                       rep(c("lower", "upper"), 3L), "_open")
  for (inf in c("si", "bsi", "hap", "nec")) {
    row <- ref[ref$inf == inf, ]
    expect_equal(row$n, if (inf %in% c("si", "bsi")) 1L else 0L, label = inf)
    expect_true(isTRUE(row[["no_interval"]]), label = inf)
    expect_identical(row[["few_departments"]], FALSE, label = inf)
    expect_true(isTRUE(row[["sparse_data"]]), label = inf)
    expect_identical(row[["few_patients"]], FALSE, label = inf)
    expect_identical(row[["df_low"]], FALSE, label = inf)
    expect_true(all(is.na(unlist(row[c("pooled", "ci_lower", "ci_upper",
                                       "n_contributing_patients")]))),
                label = inf)
    expect_true(all(vapply(open_sides, \(side) isTRUE(row[[side]]),
                           logical(1))),
                label = inf)
    expect_identical(row[["q1_zero_note"]], FALSE, label = inf)
    expect_true(all(is.na(unlist(row[c("q1_ci_lower", "q3_ci_upper",
                                       "zero_departments",
                                       "entering_departments")]))),
                label = inf)
  }
})

test_that("the device-associated reference figures come from the wired engine, department clusters and its zero without an interval", {
  # Five departments keep 100 CVC-days in two patients each and 1, 2, 3, 4, and
  # 5 CVC-associated sepses; the pooled 0 of the peripheral row prints no
  # interval (§13.1.4 item 2).
  ds <- make_clustered_calc_test_ds(
    tibble::tibble(patient_key = 1:10, department_key = rep(1:5, each = 2L),
                   patient_days = 60L, cvc_days = 50L, pvc_days = 10L),
    forms = tibble::tibble(event_type_key = "bsi",
                           department_key = rep(1:5, 1:5), dev_ass = "1"))
  ref <- get_dev_ass_incidence_density_rate_table(
    ds, use_cache = FALSE, include_quartiles = TRUE)
  row <- ref[ref$dev == "cvc", ]
  expect_equal(row$pooled, 30)
  de <- neoipcr:::.design_effect(1:5, rep(100, 5), family = "poisson")
  ci <- neoipcr:::.pooled_limits(15, 500, de$effect, "poisson",
                                 multiplier = 1000)
  # The upper limit has 2 digits from 5 departments.
  expect_equal(c(row$ci_lower, row$ci_upper),
               c(floor(ci$lower * 10) / 10, ceiling(ci$upper)))
  expect_false(row$no_interval)
  pvc <- ref[ref$dev == "pvc", ]
  expect_true(pvc$no_interval)
  expect_true(pvc$sparse_data)
  expect_true(all(is.na(c(pvc$ci_lower, pvc$ci_upper))))
})

test_that("devices no cluster used print rows in the engine's figure-less state", {
  # The fixture's patients used no ventilator of any kind: no cluster has
  # a day of those devices to divide by, so each row takes the engine's
  # figure-less state with the quartiles stating the unknown - the same
  # state the incidence-density table's rows take for a dataset of no risk
  # time, and the same the department rows of the present devices take.
  ds <- make_calc_test_ds()
  ds$surveillanceEndData$inv_days <- 0L
  ds$surveillanceEndData$niv_days <- 0L
  ds$surveillanceEndData$vs_days <- 0L
  ref <- get_dev_ass_incidence_density_rate_table(ds, use_cache = FALSE)
  open_sides <- paste0("q", rep(1:3, each = 2L), "_ci_",
                       rep(c("lower", "upper"), 3L), "_open")
  for (dev in c("vs", "inv", "niv")) {
    row <- ref[ref$dev == dev, ]
    expect_equal(row$n, 0L, label = dev)
    expect_true(isTRUE(row$no_interval), label = dev)
    expect_true(isTRUE(row$sparse_data), label = dev)
    expect_identical(row$few_patients, FALSE, label = dev)
    expect_identical(row$df_low, FALSE, label = dev)
    expect_true(all(is.na(unlist(row[c("pooled", "ci_lower", "ci_upper",
                                       "n_contributing_patients")]))),
                label = dev)
    expect_true(all(vapply(open_sides, \(side) isTRUE(row[[side]]),
                           logical(1))),
                label = dev)
    expect_true(all(is.na(unlist(row[c("q1", "q1_ci_lower", "q3_ci_upper",
                                       "zero_departments",
                                       "entering_departments")]))),
                label = dev)
  }
})

test_that("a department's own infectious-agent figures cluster by patient, not by department", {
  # Four detections of one infectious agent stand on four patients of two
  # departments, two sharing one, beside a fifth infection of another agent
  # so the pinned share falls short of its whole and prints an interval.
  # Patient clustering counts four contributing patients where a
  # department clustering would count two, and the two partitions' design
  # effects differ - the patients' unequal counts correct more strongly
  # than the department sums - so the effective count and interval below
  # are the patient clusters'.
  stays <- tibble::tribble(
    ~patient_key, ~department_key, ~patient_days,
    1L, 1L, 100L,  2L, 1L, 100L,  3L, 2L, 100L,
    4L, 2L, 100L,  5L, 3L, 100L,  6L, 3L, 100L)
  forms <- tibble::tibble(event_type_key = "bsi", stay = c(1L, 1L, 2L, 5L, 6L))
  findings <- tibble::tibble(
    form = 1:5L, pathogen_key = c(1807L, 1807L, 1807L, 1807L, 2345L))
  ds <- make_clustered_calc_test_ds(stays, forms = forms, findings = findings)
  own <- get_infectious_agent_detection_rate_per_agent_table(
    ds, use_cache = FALSE, include_quartiles = FALSE)
  expect_equal(max(own$n_contributing_patients), 4L)
  row <- own[own$group == "Enterobacterales", ]
  expect_equal(row$n, 4L)
  expect_equal(row$total, 5L)
  expected <- neoipcr:::.wired_rate_figure(c(2, 1, 1, 0), c(2, 1, 1, 1),
                                  multiplier = 100, role = "own",
                                  family = "binomial", basis = "denominator")
  expect_equal(row$effective_value, expected$effective_value)
  expect_equal(c(row$ci_lower, row$ci_upper),
               c(expected$ci_lower, expected$ci_upper))
})

test_that("the secondary-BSI shares come from the wired engine, and a type without follow-up stores no figure with its flags", {
  # The golden fixture's NECs stand followed up on one patient, one with a
  # secondary BSI over the two followed up; the single pneumonia followed up
  # reaches its whole and keeps its interval on that side, as §13.1.3 gives a
  # department's own share; the SSI was not followed up, so its row has no
  # denominator to figure over (§13.5).
  r <- get_secondary_bsi_rate_table(golden_ds, use_cache = FALSE,
                                    include_quartiles = FALSE)
  expect_true(all(own_engine_cols %in% names(r)))
  expect_equal(r$pooled[r$event_type_key == "nec"], 50)
  expect_equal(r$n[r$event_type_key == "nec"], 1L)
  expect_equal(r$followup_n[r$event_type_key == "nec"], 2L)
  nec <- neoipcr:::.wired_rate_figure(c(1), c(2), multiplier = 100, role = "own",
                             family = "binomial", basis = "denominator")
  nec_row <- r[r$event_type_key == "nec", ]
  expect_equal(c(nec_row$ci_lower, nec_row$ci_upper),
               c(nec$ci_lower, nec$ci_upper))
  expect_equal(nec_row$no_interval, nec$no_interval)
  expect_equal(nec_row$n_contributing_patients, 1L)
  expect_true(nec_row$few_patients)
  hap_row <- r[r$event_type_key == "hap", ]
  expect_equal(hap_row$pooled, 100)
  expect_false(hap_row$no_interval)
  expect_equal(hap_row$ci_upper, 100)
  ssi <- r[r$event_type_key == "ssi", ]
  expect_true(is.na(ssi$pooled))
  expect_true(ssi$no_interval)
  expect_true(ssi$sparse_data)
  expect_true(all(is.na(c(ssi$ci_lower, ssi$ci_upper))))
})

test_that("the per-infection-type table's shares come from the wired engine, both shares and the tested prefix", {
  # The golden fixture's ten sepsis episodes stand on one patient, eight with
  # an infectious agent named: a single cluster, whose design effect the
  # engine leaves at its fallback. The tested shares carry the wired columns
  # under their `tested_` prefix.
  r <- get_infectious_agent_detection_rate_per_inf_type_table(
    golden_ds, use_cache = FALSE, include_quartiles = FALSE)
  expect_true(all(paste0("tested_", own_engine_cols) %in% names(r)))
  bsi <- r[r$inf == "bsi", ]
  expect_equal(bsi$pooled, 80)
  # The single patient leaves no design effect to estimate, so the fallback
  # of 1 stands, and the share flags on its effective denominator - the ten
  # tested episodes divided by that effect of 1 (§13.1.2).
  expect_equal(bsi$effective_value, 10)
  expect_true(bsi$few_patients)
  expect_equal(bsi$ci_lower, neoipcr:::.clopper_pearson_ci(8, 10, scale = 100)$lower)
  hap <- r[r$inf == "hap", ]
  expect_equal(hap$tested_pooled, 100)
  expect_equal(hap$tested_ci_lower, neoipcr:::.clopper_pearson_ci(3, 3,
                                                        scale = 100)$lower)
  expect_false(hap$tested_no_interval)
})

test_that("the per-agent table's pooled figures and quartiles come from the engine, type columns included", {
  # Five departments with 5 confirmed sepsis each, k of department k's naming
  # Staphylococcus aureus, and a sixth with 4, all of them aureus: the
  # gram-positive cocci row pools 19 over 29 - the sixth department counts in
  # the pool though it enters no quartile - and, with every department three
  # times over, its quartile interval runs on the 15 entering departments'
  # order statistics. Its type-suffixed figures carry the wired columns.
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

  r <- get_infectious_agent_detection_rate_per_agent_table(
    ds, use_cache = FALSE)
  gpc <- r[r$node_id %in% "gram-positive-cocci", ]
  expect_equal(gpc$pooled, 19 / 29 * 100)
  # The pooled share's interval corrects for the clustering of the 29 in the
  # six departments, and stands in whole percents, being sparse (§13.1.4 item 2).
  de <- neoipcr:::.design_effect(c(1, 2, 3, 4, 5, 4), c(5, 5, 5, 5, 5, 4),
                                 family = "binomial")
  ci <- neoipcr:::.clopper_pearson_ci(19 / de$effect, 29 / de$effect,
                                      scale = 100)
  expect_equal(c(gpc$ci_lower, gpc$ci_upper),
               c(floor(ci$lower), ceiling(ci$upper)))
  expect_true(gpc$sparse_data)
  expect_true(gpc$df_low)
  repeated <- get_infectious_agent_detection_rate_per_agent_table(
    repeat_departments(ds), use_cache = FALSE)
  repeated <- repeated[repeated$node_id %in% "gram-positive-cocci", ]
  expect_equal(repeated$pooled, 19 / 29 * 100)
  expect_equal(c(repeated$q1, repeated$q2, repeated$q3), c(40, 60, 80))
  q <- neoipcr:::.order_statistic_quartile_ci(rep(1:5, 3), rep(5L, 15L),
                                              multiplier = 100)
  expect_equal(
    unlist(repeated[paste0("q", rep(1:3, each = 2L), "_ci_",
                      rep(c("lower", "upper"), 3L))], use.names = FALSE),
    unlist(q[c("q1_ci_lower", "q1_ci_upper", "q2_ci_lower",
               "q2_ci_upper", "q3_ci_lower", "q3_ci_upper")],
           use.names = FALSE))
  # The blood stream infections' own type columns carry the same wiring; the
  # types without infections of the row leave no denominator and flag that.
  expect_true(all(paste0(reference_engine_cols, "_bsi") %in% names(r)))
  expect_true(all(paste0(reference_engine_cols, "_hap") %in% names(r)))
  expect_false(any(grepl("^(effective_value|ci_df)", names(r))))
  expect_equal(gpc$ci_lower_bsi, floor(ci$lower))
  expect_true(gpc$no_interval_hap)
  expect_true(gpc$sparse_data_hap)
  expect_true(is.na(gpc$pooled_hap))
})

test_that("a backfilled level carries the open bounds and note of a row without quartiles", {
  # A dataset written before a level's column existed leaves the level to the
  # padding; like every row the quartile gate drops, its bounds stand open
  # with no zero-department note and no department counts - not NA flags.
  ds <- make_cluster_interval_test_ds()
  ds$surveillanceEndData$pvc_days <- NULL
  r <- get_usage_density_rate_table(ds, use_cache = FALSE,
                                    include_quartiles = TRUE)
  pvc <- r[r$factor == "pvc", ]

  expect_equal(pvc$pooled, 0)
  open_sides <- paste0("q", rep(1:3, each = 2L), "_ci_",
                       rep(c("lower", "upper"), 3L), "_open")
  expect_true(all(unlist(pvc[open_sides], use.names = FALSE)))
  expect_false(pvc$q1_zero_note)
  expect_true(is.na(pvc$zero_departments))
  expect_true(is.na(pvc$entering_departments))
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

  # The table takes the six departments three times over.
  t <- get_incidence_density_rate_table(repeat_departments(ds),
                                        use_cache = FALSE)
  expect_equal(as.character(t$inf),
               c("si", "bsi", "bsi_recognized", "bsi_commensal",
                 "bsi_clinical", "hap", "nec", "nec_surgical",
                 "nec_medical"))
  # Every department with 50 patient-days enters every type's quartiles, the
  # departments without infections at 0. Their counts here leave the gate
  # unmet - the median denominator, 100 patient-days, does not exceed the
  # denominator in which the pooled rate gives one event - so the quartiles
  # stay NA although the 15 departments that they need enter.
  bsi <- t[t$inf == "bsi", ]
  expect_equal(bsi$quartile_departments, 15L)
  expect_true(all(is.na(c(bsi$q1, bsi$q2, bsi$q3))))
  # Department 6 stays in the pooled rate, below the minimum for the
  # quartiles.
  expect_equal(bsi$pooled, 3 / 640 * 1000)

  # Nine sepses pass the gate: the median of the departments' patient-days,
  # 100, exceeds the 60 patient-days in which the pooled rate gives one
  # event; the sepsis rates 20, 20, 20, 20, 0 give the quartiles 20, 20, 20,
  # and the fixture's sepsis on department 6 enters the pooled rate only,
  # below the minimum of 50 patient-days.
  ds <- repeat_departments(make_risk_time_test_ds(
    n_dep = 6L,
    patient_days = c(100L, 100L, 100L, 100L, 100L, 40L),
    extra_forms = rep("bsi", 8),
    extra_departments = rep(1:4, each = 2)))
  t <- get_incidence_density_rate_table(ds, use_cache = FALSE)
  bsi <- t[t$inf == "bsi", ]
  expect_equal(bsi$quartile_departments, 15L)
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
  # Each of these five departments stands three times: 100 patient-days each,
  # entries of 2 to 5 substance-days in departments 1-4, while department 5
  # used none and enters at 0.
  ds <- make_risk_time_test_ds(
    n_dep = 5L, patient_days = rep(100L, 5L),
    entry_departments = 1:4, entry_days = 3L)
  ds$substanceDays <- ds$substanceDays |>
    dplyr::mutate(days = c(2L, 3L, 4L, 5L))
  ds <- repeat_departments(ds)

  t <- get_antibiotic_utilization_table(ds, use_cache = FALSE)
  row <- t[t$row_type == "substance" & t$row_id == "J01CA04", ]
  expect_equal(row$n, 42L)
  expect_equal(row$pooled, 28)
  expect_equal(row$quartile_departments, 15L)
  expect_equal(row$q1, 20)
  expect_equal(row$q2, 30)
  expect_equal(row$q3, 40)
  # The quartiles' intervals are the order-statistic ones on the entering
  # departments' rates 0, 20, 30, 40 and 50 per 1000, three departments at
  # each: of fifteen departments, Q1's lower rank would be the lowest
  # department alone and Q3's upper rank the highest alone, so those sides
  # stand open; Q1 closes at the departments' eighth rate, 30, Q2 at their
  # fourth, 20, and twelfth, 40, and Q3 at their eighth, 30.
  expect_true(is.na(row$q1_ci_lower))
  expect_equal(row$q1_ci_upper, 30)
  expect_equal(row$q2_ci_lower, 20)
  expect_equal(row$q2_ci_upper, 40)
  expect_equal(row$q3_ci_lower, 30)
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
  # ATC5 group: 3 days on each of 15 departments of 100 patient-days.
  # Its row names the category it does not have, and the group row of no
  # code shows its quartiles like any other group's.
  ds <- make_risk_time_test_ds(
    n_dep = 15L, patient_days = 100L,
    entry_departments = 1:15, entry_days = 3L, substance_code = "J01MA17")
  t <- get_antibiotic_utilization_table(ds, use_cache = FALSE)
  expect_equal(as.character(t$aware[t$row_type == "substance"]), "nc")
  group <- t[t$row_type == "atc5", ]
  expect_true(is.na(group$row_id))
  expect_equal(group$n, 45L)
  expect_equal(group$quartile_departments, 15L)
  expect_equal(c(group$q1, group$q2, group$q3), c(30, 30, 30))
  # The same days make the risk time's unclassified substance-days, which
  # give the usage density table its Not classified row.
  udr <- get_usage_density_rate_table(ds, use_cache = FALSE,
    include_quartiles = FALSE)
  expect_equal(udr$n[udr$factor == "nc"], 45L)
})

test_that("the secondary-BSI quartiles take each row's followed-up infections as denominator and count", {
  # Each of these seven departments stands three times: five of 7 followed-up
  # NECs each, 2 with a secondary BSI, save that department 3 has 8;
  # department 6 has 2, none followed up, below the minimum either way;
  # department 7 has 6, none followed up, which the followed-up denominator
  # keeps out. Were the infections the minimum and the share's denominator,
  # it would enter, the eighteen shares would be three each of 0 and 25 and
  # twelve of 28.57, and q1 would read 25 while q2 and q3 stay at 2/7, so
  # the quartile_departments and the q1 assertions are what catch that
  # regression. As it is, departments 1-5 enter, departments 6 and 7 leave,
  # and the quartiles are those of the shares 2/7 and 2/8.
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
      event_type_key = rep("nec", length(dept)),
      department_key = dept,
      sec_bsi = sec),
    findings = tibble::tibble(
      # The findings' rows become the fixture's infections, in the forms'
      # order, after its admission and surveillance-end events.
      form = which(sec == "1"),
      secondary_bsi = TRUE,
      pathogen_key = rep(1L, sum(sec == "1"))))
  ds <- repeat_departments(ds)

  r <- get_secondary_bsi_rate_table(ds, use_cache = FALSE)
  nec <- r[r$event_type_key == "nec", ]
  # 30 secondary BSIs of the 108 followed-up infections, department 6's and
  # 7's unfollowed-up ones excluded from both sides of the rate.
  expect_equal(nec$n, 30L)
  expect_equal(nec$followup_n, 108L)
  expect_equal(nec$pooled, 10 / 36 * 100)
  expect_equal(nec$quartile_departments, 15L)
  expect_equal(nec$q1, round(2 / 7 * 100, 1))
  expect_equal(nec$q2, round(2 / 7 * 100, 1))
  expect_equal(nec$q3, round(2 / 7 * 100, 1))
  # Fifteen departments are too few to bound the lower quartile from below:
  # its lower limit prints open with its flag, as the order statistic would
  # rest on the lowest share alone there.
  expect_true(is.na(nec$q1_ci_lower))
  expect_true(nec$q1_ci_lower_open)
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
  # patient-days; below 15 departments the quartiles stay hidden.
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

test_that("a department holding infections but no measured risk time stays out of the incidence density table's figures, counts, and quartiles alike", {
  # make_infection_calc_test_ds(): two departments, one sepsis each, then
  # department 2's surveillance-end form removed. The end form is where a
  # stay's patient-days are recorded, so department 2's stay carries no
  # measured patient-days; the incidence density table divides by days, and
  # it leaves such a stay out of its figures and counts alike - neither its
  # infections nor an unmeasured denominator reach them. The rate
  # computer's grid still keys on the departments of the risk time and the
  # counts together, the missing side standing at 0; the exclusion to
  # measured stays is the table's.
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
  # Each department's form gives one blood-stream infection and one of the
  # agent's own type; the table keeps department 1's pair over its measured
  # 100 patient-days and leaves department 2's pair out. The computer's
  # ungrouped sum still holds all four.
  bsi <- t[t$inf == "bsi", ]
  si <- t[t$inf == "si", ]
  expect_equal(bsi$n, 1L)
  expect_equal(bsi$pooled, 1 / 100 * 1000)
  expect_equal(si$n, 1L)
  ungrouped <- neoipcr:::get_incidence_density_rates(ds, use_cache = FALSE)
  expect_equal(ungrouped$n[ungrouped$inf == "bsi"], 2L)
  expect_equal(ungrouped$n[ungrouped$inf == "si"], 2L)
  # Only department 1's 100 patient-days reach the minimum; department 2
  # is gone with its unmeasured stay. The rows are the types and their kinds.
  expect_equal(t$quartile_departments, rep(1L, 9L))
  expect_true(all(is.na(t$q1)))
})

test_that("the incidence density and device-associated tables count the same infections while one stay is un-ended", {
  # The same fixture as the union test: two departments, one sepsis each,
  # department 2's surveillance-end form absent. Both sepsis forms are the
  # fixture's device-associated default, on a central venous catheter, so
  # the two tables count the same infection. Department 2's stay carries no
  # measured patient-days, and both tables divide by days: each counts
  # department 1's sepsis over its 100 patient-days only.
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
  expect_equal(idr$n[idr$inf == "bsi"], 1L)
  expect_equal(daidr$n[daidr$dev == "cvc"], 1L)
  expect_equal(
    idr$n[idr$inf == "bsi"], daidr$n[daidr$dev == "cvc"])
})

test_that("a department whose stay has no surveillance end stays out of the incidence density table's pooled rows", {
  # Three departments, department 1 with two pneumonias, department 2 with
  # one, and department 3 with one pneumonia and one NEC, whose stay has no
  # surveillance-end form. That form is where a stay's patient-days are
  # recorded, so department 3's stay carries no measured patient-days, and
  # the incidence density table divides by days: it leaves that stay out of
  # its figures and counts alike, standing its rows over departments 1 and
  # 2's 200 measured patient-days alone. The NEC counts lie entirely in
  # department 3, so they vanish with it. The computer's own grid still keys
  # department 3 in over 0 patient-days; the exclusion to measured stays is
  # the table's.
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
  # Departments 1 and 2 contribute their pneumonias over 200 measured
  # patient-days; department 3's pneumonia, its NEC, and its NEC's agent
  # stay out, so the NEC row reads zero and its denominator is 200 not 300.
  hap <- t[t$inf == "hap", ]
  nec <- t[t$inf == "nec", ]
  expect_equal(hap$n, 3L)
  expect_equal(hap$pooled, 3 / 200 * 1000)
  expect_equal(nec$n, 0L)
  expect_equal(nec$pooled, 0)
  # Two departments reach the minimum; the table's rows are the kinds.
  expect_equal(t$quartile_departments, rep(2L, 9L))
  # The unmeasured stay is the table's exclusion, not the computer's: the
  # computer's own ungrouped sum still counts all five forms' infections.
  ungrouped <- neoipcr:::get_incidence_density_rates(ds, use_cache = FALSE)
  expect_equal(ungrouped$n[ungrouped$inf == "hap"], 4L)
  expect_equal(ungrouped$n[ungrouped$inf == "nec"], 1L)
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
    access_share = 3L, watch_share = 0L, reserve_share = 0L,
    human_milk = 8L, probiotic = 6L, kangaroo_care = 4L)
  expect_equal(as.character(udr$factor), names(derived_days))
  expect_equal(udr$n, as.integer(derived_days))
  # The Access share counts its 3 Access days over the stay's 3 substance-
  # days: 100 per cent, and no interval at 100 per cent. The 3 substance-days
  # fall below the 50 the quartiles of the shares ask for, so the department
  # enters none of them, while it enters every row over patient-days.
  shares <- c("access_share", "watch_share", "reserve_share")
  over_days <- !udr$factor %in% shares
  expect_equal(
    udr$pooled[over_days],
    as.numeric(derived_days[!names(derived_days) %in% shares]))
  expect_equal(udr$pooled[!over_days], c(100, 0, 0))
  expect_equal(udr$quartile_departments[over_days], rep(1L, 13L))
  expect_equal(udr$quartile_departments[!over_days], rep(0L, 3L))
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
  # Each of these six departments of five infants stands three times: every
  # infant received J01CF04, save that infant 30 of department 6 received
  # J01CR02 instead, so department 6's J01CF04 share runs over four of its
  # five infants. Each department holds five infants given any antibiotic,
  # and every department enters every row's quartiles.
  entries <- tibble::tibble(
    patient_key = c(1:5, 6:10, 11:15, 16:20, 21:25, 26:30),
    substance_code = c(rep("J01CF04", 29), "J01CR02"))
  ds <- repeat_departments(make_patient_entry_test_ds(
    n_dep = 6L, patients_per_department = 5L, stay_days = 10L,
    entries = entries))
  t <- get_antibiotic_utilization_table(ds, use_cache = FALSE)
  row <- t[t$row_id %in% "J01CF04", ]
  expect_equal(row$n_receiving, 87L)
  expect_equal(row$n_any_antibiotic, 90L)
  expect_equal(row$quartile_departments_share, 18L)
  # Fifteen of the departments' shares of J01CF04 are 100 and three 80:
  # every quartile stands at 100.
  expect_equal(row$q1_share, 100)
  expect_equal(row$q2_share, 100)
  expect_equal(row$q3_share, 100)
  # The interval is the order-statistic one on the shares (API design
  # §13.1.4 item 1): on eighteen departments, Q1's lower rank is the lowest
  # share alone and opens, and its upper rank is the ninth share, 100; Q2's
  # ranks are the fifth and the fourteenth share, 100 both; Q3's lower rank
  # is the tenth share, 100, and its upper rank the highest share alone,
  # which opens.
  expect_true(is.na(row$q1_ci_lower_share))
  expect_equal(row$q1_ci_upper_share, 100)
  expect_equal(row$q2_ci_lower_share, 100)
  expect_equal(row$q2_ci_upper_share, 100)
  expect_equal(row$q3_ci_lower_share, 100)
  expect_true(is.na(row$q3_ci_upper_share))
  # Each bound above reads `NA` exactly where the side is open, and the open
  # sides are stored beside the share interval too (§13.1.4 item 1), like the
  # rate quartiles: Q1's lower and Q3's upper side rest on the extreme
  # department alone, and both of Q2's sides are closed.
  expect_true(row$q1_ci_lower_open_share)
  expect_false(row$q1_ci_upper_open_share)
  expect_false(row$q2_ci_lower_open_share)
  expect_false(row$q2_ci_upper_open_share)
  expect_false(row$q3_ci_lower_open_share)
  expect_true(row$q3_ci_upper_open_share)
  # The zero note and the department counts ride the order-statistic interval
  # (§13.1.4 item 1). No department gives a 0 share here, so the note is unset
  # and every department enters: the note and the counts stand beside the share
  # interval exactly as they do beside the rate's.
  expect_false(row$q1_zero_note_share)
  expect_equal(row$zero_departments_share, 0L)
  expect_equal(row$entering_departments_share, 18L)

  # The group of J01CR02 counts the three departments holding it: its shares
  # run 0 in fifteen departments and 20 in these three. Its share quartiles
  # stay hidden all the same, as §13.1.1's display test binds every row alike:
  # its pooled share of 3 in the 90 patients given any antibiotic gives its
  # first patient in 30 of them - the share's scale of 100 per cent over
  # it - above the entering departments' median denominator of 5, so the
  # row shows its pooled share and its interval only (API design §13.1.1).
  group <- t[t$row_type == "atc5" & t$row_id %in% "J01CR", ]
  expect_equal(group$quartile_departments_share, 18L)
  expect_true(is.na(group$q1_share))
  expect_true(is.na(group$q2_share))
  expect_true(is.na(group$q3_share))
  # A row that shows no quartiles carries the open flag on every side: with
  # no rank anywhere, every side is open and every bound empty, as the rate
  # quartiles' hidden rows stand (§13.1.4 item 1).
  hidden_open <- paste0("q", rep(1:3, each = 2L), "_ci_",
                        rep(c("lower", "upper"), 3L), "_open_share")
  expect_true(all(hidden_open %in% names(t)))
  for (col in hidden_open)
    expect_true(isTRUE(group[[col]]), label = col)
  # A row that shows no quartiles carries no note and no department counts:
  # `FALSE` and `NA`, as its open sides stand, whatever the departments behind
  # the gate.
  expect_false(group$q1_zero_note_share)
  expect_identical(group$zero_departments_share, NA_integer_)
  expect_identical(group$entering_departments_share, NA_integer_)
  expect_equal(group$pooled_share, 100 / 30)
  # The interval divides the counts by the CR2 design effect of the
  # patients clustering in the departments with a patient given any
  # antibiotic (§13.1.4 item 2): the J01CR02 infants stand in the sixth
  # department and its two copies alone.
  effect <- neoipcr:::.design_effect(rep(c(0, 0, 0, 0, 0, 1), 3), rep(5, 18),
                                     family = "binomial")
  expect_equal(effect$status, "ok")
  expect_false(group$sparse_data_share)
  expect_equal(group$ci_lower_share, floor(
    stats::qbeta(0.025, 3 / effect$effect,
                 90 / effect$effect - 3 / effect$effect + 1) * 1000) / 10)
  limits <- neoipcr:::.pooled_limits(3, 90, effect$effect, "binomial",
                                     multiplier = 100)
  expect_equal(group$ci_upper_share, ceiling(limits$upper * 10) / 10)
})

test_that("the share's zero note rides the order-statistic interval on a row whose first quartile stands at 0", {
  # Each of these six departments of five infants stands three times: J01CF04
  # reaches only departments 5 and 6, all of their infants receiving it, while
  # departments 1 to 4 give their infants J01DH02 instead. J01CF04's
  # department shares are therefore twelve times 0 and six times 100, so its
  # first quartile stands at 0 and the row is still shown (its pooled share of
  # a third of the patients given any antibiotic gives one patient in 3 of
  # them, fewer than the five each department holds). The note and the
  # department counts come straight from the order-statistic interval over the
  # same department shares.
  entries <- tibble::tibble(
    patient_key = 1:30,
    substance_code = c(rep("J01DH02", 20), rep("J01CF04", 10)))
  ds <- repeat_departments(make_patient_entry_test_ds(
    n_dep = 6L, patients_per_department = 5L, stay_days = 10L,
    entries = entries))
  t <- get_antibiotic_utilization_table(ds, use_cache = FALSE)
  row <- t[t$row_id %in% "J01CF04", ]
  expect_equal(row$q1_share, 0)
  expect_equal(row$quartile_departments_share, 18L)
  ci <- neoipcr:::.order_statistic_quartile_ci(
    rep(c(0, 0, 0, 0, 5, 5), 3), rep(5, 18), multiplier = 100)
  expect_equal(row$q1_zero_note_share, ci$q1_zero_note)
  expect_equal(row$zero_departments_share, ci$zero_departments)
  expect_equal(row$entering_departments_share, ci$entering_departments)
  # Twelve departments hold a 0 share and all eighteen enter. The upper limit
  # of the first quartile is the ninth share, 0 as well, so the note marks the
  # quartile's 0 exactly as the interval does, not as a value the store set by
  # hand: the count of zero departments is the store's, on the same grid.
  expect_true(row$q1_zero_note_share)
  expect_equal(row$zero_departments_share, 12L)
  expect_equal(row$entering_departments_share, 18L)

  # J01DH02's shares are six times 0 and twelve times 100: its first quartile,
  # between the fifth and the sixth share, stands at 0 too, but its upper
  # limit, the ninth share, is 100, so the row carries no note.
  row <- t[t$row_id %in% "J01DH02", ]
  expect_equal(row$q1_share, 0)
  expect_equal(row$q1_ci_upper_share, 100)
  expect_false(row$q1_zero_note_share)
  expect_equal(row$zero_departments_share, 6L)
  expect_equal(row$entering_departments_share, 18L)
})

test_that("the utilization table hides the share quartiles below 15 departments entering and counts them without showing", {
  # Departments of five infants each. The first two give an antibiotic to 2 and
  # 4 of them, below the 5 that a share's quartiles need, and `whole` more
  # departments to all 5. The row would pass the display test with either number.
  given <- function(whole) {
    treated <- c(2L, 4L, rep(5L, whole))
    ds <- make_patient_entry_test_ds(
      n_dep = length(treated), patients_per_department = 5L, stay_days = 10L,
      entries = tibble::tibble(
        patient_key = 5L * (rep(seq_along(treated), treated) - 1L) +
          sequence(treated),
        substance_code = "J01CF04", days = 3L))
    t <- get_antibiotic_utilization_table(ds, use_cache = FALSE)
    t[t$row_id %in% "J01CF04", ]
  }
  row <- given(14L)
  expect_equal(row$n_receiving, 76L)
  expect_equal(row$n_any_antibiotic, 76L)
  expect_equal(row$pooled_share, 100)
  expect_equal(row$quartile_departments_share, 14L)
  expect_true(is.na(row$q1_share))
  expect_true(is.na(row$q2_share))
  expect_true(is.na(row$q3_share))
  row <- given(15L)
  expect_equal(row$quartile_departments_share, 15L)
  expect_equal(c(row$q1_share, row$q2_share, row$q3_share), c(100, 100, 100))
})

test_that("the reference share divides the departments' clustering by the CR2 design effect and stands without an interval where none is estimable", {
  # Six departments of ten infants each: every infant of the first three
  # departments receives the Access substance J01CA04 and every infant of
  # the last three J01XA02, so each substance's 30 patients stand at 50
  # per cent of the 60 given any antibiotic. Clopper-Pearson on the raw
  # counts read 36.8 to 63.2; the CR2 design effect of the patients
  # clustering in the departments with a patient given any antibiotic,
  # 20.6 here, widens the bounds to 3.6 to 96.4, which stand as 3 and 97,
  # the share resting on 3 effective patients (API design §13.1.4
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
  expect_equal(
    round(stats::qbeta(0.025, 30 / effect$effect,
                       60 / effect$effect - 30 / effect$effect + 1) * 100, 1),
    3.6)
  expect_equal(ca04$ci_lower_share, 3)
  expect_equal(ca04$ci_upper_share, 97)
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

test_that("the share figure carries the engine's effective value, degrees of freedom, and flags under the share suffix", {
  # Every figure the table returns carries its flags beside it, and a
  # department's its effective number and the degrees of freedom of its design
  # effect (API design §13.1.2); the share figure is no exception, so it
  # carries the same engine measures under the `_share` suffix, read the way
  # the engine reads a share: the reference's on the CR2 design effect of the
  # departments, its own on the patients counted once, a design effect of 1.
  # Six departments of five infants, every infant given J01CF04 but infant 30
  # (given J01CR02), so the J01CF04 share is 29 of the 30 patients given any
  # antibiotic.
  entries <- tibble::tibble(
    patient_key = c(1:5, 6:10, 11:15, 16:20, 21:25, 26:30),
    substance_code = c(rep("J01CF04", 29), "J01CR02"))
  ds <- make_patient_entry_test_ds(
    n_dep = 6L, patients_per_department = 5L, stay_days = 10L,
    entries = entries)
  ref <- get_antibiotic_utilization_table(ds, use_cache = FALSE)
  own <- get_antibiotic_utilization_table(ds, use_cache = FALSE,
                                          include_quartiles = FALSE)
  # The columns stand beside the share's interval in both editions.
  expect_true(all(paste0(reference_engine_cols, "_share") %in% names(ref)))
  expect_true(all(paste0(own_engine_cols, "_share") %in% names(own)))
  # The reference's row at a threshold of the sparse-data flag, which tells the
  # effective number the row does not store.
  sparse_at <- function(threshold, row_type, row_id) {
    ds$metadata$sparse_threshold <- threshold
    r <- get_antibiotic_utilization_table(ds, use_cache = FALSE)
    r$sparse_data_share[r$row_type == row_type & r$row_id %in% row_id]
  }

  # The reference J01CF04 row: the CR2 design effect of the departments'
  # shares (c(5, 5, 5, 5, 5, 4) over 5 each) is the figure's, so its sparse flag
  # tests the effective denominator - the 30 patients given any antibiotic over
  # that effect; it stands just above the sparse threshold of 16, so the
  # figure is not flagged sparse, but low on degrees of freedom, and not on few
  # patients (a reference carries no patient count, API design §13.1.2).
  row <- ref[ref$row_id %in% "J01CF04", ]
  effect <- neoipcr:::.design_effect(c(5, 5, 5, 5, 5, 4), rep(5, 6),
                                     family = "binomial")
  expect_equal(effect$status, "ok")
  expect_false(row$no_interval_share)
  expect_gt(30 / effect$effect, 16)
  expect_false(row$sparse_data_share)
  expect_true(sparse_at(30 / effect$effect * 1.01, "substance", "J01CF04"))
  expect_false(sparse_at(30 / effect$effect * 0.99, "substance", "J01CF04"))
  expect_lt(effect$df, 8)
  expect_true(row$df_low_share)
  expect_false(row$few_patients_share)
  expect_true(is.na(row$n_contributing_patients_share))

  # The department edition reads the raw counts at a design effect of 1: the
  # effective value is the patients given any antibiotic themselves, there are
  # no degrees of freedom to carry, and the few-patients flag stands aside for
  # that effective denominator (§13.1.2, §13.1.4 item 4).
  orow <- own[own$row_id %in% "J01CF04", ]
  expect_equal(orow$effective_value_share, 30)
  expect_true(is.na(orow$ci_df_share))
  expect_false(orow$no_interval_share)
  expect_false(orow$sparse_data_share)
  expect_false(orow$df_low_share)
  expect_false(orow$few_patients_share)
  expect_equal(orow$n_contributing_patients_share, 30L)

  # The flag rides the effective denominator, not the receiving count: the
  # J01CR group's one receiving patient of the 30 is not sparse on a
  # department's side, where the 30 patients given any antibiotic stand at an
  # effect of 1; the reference divides those 30 by its design effect and reads
  # the same flag on it.
  seffect <- neoipcr:::.design_effect(c(0, 0, 0, 0, 0, 1), rep(5, 6),
                                       family = "binomial")
  expect_equal(seffect$status, "ok")
  expect_true(sparse_at(30 / seffect$effect * 1.01, "atc5", "J01CR"))
  expect_false(sparse_at(30 / seffect$effect * 0.99, "atc5", "J01CR"))
  sown <- own[own$row_type == "atc5" & own$row_id %in% "J01CR", ]
  expect_equal(sown$effective_value_share, 30)
  expect_false(sown$sparse_data_share)
  expect_equal(sown$n_contributing_patients_share, 30L)

  # A reference's share with no design effect to estimate stands flagged
  # without an interval: one department.
  one <- get_antibiotic_utilization_table(
    make_patient_entry_test_ds(
      n_dep = 1L, patients_per_department = 10L, stay_days = 10L,
      entries = tibble::tibble(patient_key = 1:10,
                               substance_code = "J01CF04", days = 3L)),
    use_cache = FALSE)
  norow <- one[one$row_id %in% "J01CF04", ]
  expect_true(norow$no_interval_share)
  expect_true(norow$few_departments_share)
  expect_true(norow$sparse_data_share)
  expect_false(norow$df_low_share)
  expect_true(is.na(norow$ci_lower_share))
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
  # J01CF04, all of it three times over. The 15 departments that quartiles
  # need enter the J01CR02 row's with
  # their five infants each, and its pooled share of 4 per cent passes
  # the first part of the display test; but the share gives its first
  # patient on 25 of them - 100 per cent over the pooled share, the
  # share's scale - above the entering departments' median of five, so
  # §13.1.1 leaves the quartiles hidden, as it does those of the rate
  # beside it, whose 3 days in 250 patient-days give 1 day in 83, above
  # the median of 50.
  entries <- tibble::tibble(
    patient_key = 1:25,
    substance_code = c("J01CR02", rep("J01CF04", 24)))
  ds <- repeat_departments(make_patient_entry_test_ds(
    n_dep = 5L, patients_per_department = 5L, stay_days = 10L,
    entries = entries))
  t <- get_antibiotic_utilization_table(ds, use_cache = FALSE)
  row <- t[t$row_type == "substance" & t$row_id %in% "J01CR02", ]
  expect_equal(row$n_receiving, 3L)
  expect_equal(row$n_any_antibiotic, 75L)
  expect_equal(row$pooled_share, 4)
  expect_equal(row$quartile_departments_share, 15L)
  expect_true(is.na(row$q1_share))
  expect_true(is.na(row$q2_share))
  expect_true(is.na(row$q3_share))
  expect_true(is.na(row$q1_ci_lower_share))
  expect_true(is.na(row$q3_ci_upper_share))
  # The rate quartiles beside them stand hidden on the same test.
  expect_true(is.na(row$q1))
  expect_equal(row$quartile_departments, 15L)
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

test_that("the utilization table without quartiles leaves out the share quartiles and their entering count", {
  # The department edition asks for no quartiles: none of the share's
  # quartile columns or their entering count may stand in its table, as
  # no rate quartile does; only the counts, the pooled share, and its
  # interval remain beside them.
  t <- get_antibiotic_utilization_table(calc_ds, use_cache = FALSE,
    include_quartiles = FALSE)
  share_quartile_cols <- c(
    "q1_share", "q2_share", "q3_share", "q1_ci_lower_share",
    "q1_ci_upper_share", "q2_ci_lower_share", "q2_ci_upper_share",
    "q3_ci_lower_share", "q3_ci_upper_share",
    "q1_ci_lower_open_share", "q1_ci_upper_open_share",
    "q2_ci_lower_open_share", "q2_ci_upper_open_share",
    "q3_ci_lower_open_share", "q3_ci_upper_open_share",
    "quartile_departments_share")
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
  # The shares stand after Not classified, beside the categories whose days they
  # divide.
  expect_equal(
    as.character(t$factor)[match("nc", t$factor) + 0:3],
    c("nc", "access_share", "watch_share", "reserve_share"))
  expect_equal(row$n, 20L)
  expect_equal(row$pooled, 20)
  expect_true(is.na(row$ci_lower))
  expect_true(is.na(row$ci_upper))
  # The one department enters the row's quartiles with its 100 substance-days,
  # and the quartiles stay hidden below 15 departments.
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
  # Fifteen departments of one infant each, every stay 100 patient-days and 60
  # substance-days: the first dataset's substance carries no AWaRe category, so
  # the Access share stands at 0 of 900 substance-days, the second's is Access
  # throughout, so at 100 per cent of 900. Both rates are shown, and neither has an
  # interval: a pooled 0 and a pooled share of 100 per cent leave no variance
  # to estimate a design effect from (API design §13.1.4 item 2).
  mk <- function(code) {
    get_usage_density_rate_table(
      make_patient_entry_test_ds(
        n_dep = 15L, patients_per_department = 1L, stay_days = 100L,
        entries = tibble::tibble(patient_key = 1:15,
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
  expect_equal(row$quartile_departments, 15L)
  expect_true(is.na(row$q1))

  whole <- mk("J01CA04")
  row <- whole[whole$factor == "access_share", ]
  expect_equal(row$n, 900L)
  expect_equal(row$pooled, 100)
  expect_equal(row$q1, 100)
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
  # Each of these seven departments of one infant stands three times, every
  # stay 100 patient-days: the first five hold 20 days of the Access J01CA04
  # beside 80 days of J01CF04, the sixth 40 Access days of its 100
  # substance-days, and the seventh 10 Access days of only 40 substance-days.
  # The seventh holds the patient-days every other row's quartiles ask for but
  # not the 50 substance-days this row's denominator counts, so it stands out
  # and quartile_departments says 18, not 21 - while the Access row, whose
  # denominator is the patient-days, counts all 21. Of the eighteen entering
  # departments, fifteen share at 20 and three at 40 per cent, so every
  # quartile stands at 20.
  entries <- tibble::tibble(
    patient_key = rep(1:7, each = 2L),
    substance_code = rep(c("J01CA04", "J01CF04"), 7L),
    days = c(20L, 80L, 20L, 80L, 20L, 80L, 20L, 80L, 20L, 80L,
             40L, 60L, 10L, 30L))
  ds <- repeat_departments(make_patient_entry_test_ds(
    n_dep = 7L, patients_per_department = 1L, stay_days = 100L,
    entries = entries))
  t <- get_usage_density_rate_table(ds, use_cache = FALSE)
  row <- t[t$factor == "access_share", ]
  expect_equal(row$n, 450L)
  expect_equal(row$pooled, 150 / 640 * 100)
  expect_equal(row$quartile_departments, 18L)
  expect_equal(t$quartile_departments[t$factor == "a"], 21L)
  expect_equal(row$q1, 20)
  expect_equal(row$q2, 20)
  expect_equal(row$q3, 20)
  # The quartiles' interval is the order-statistic one on the shares of the
  # eighteen entering departments (§13.1.4 item 1): Q1's lower rank is the
  # lowest share alone, which opens, and its upper rank the ninth share, Q2's
  # ranks are the fifth and the fourteenth share, and Q3's lower rank is the
  # tenth share while its upper rank is the highest share alone, which opens.
  expect_true(is.na(row$q1_ci_lower))
  expect_equal(row$q1_ci_upper, 20)
  expect_equal(row$q2_ci_lower, 20)
  expect_equal(row$q2_ci_upper, 20)
  expect_equal(row$q3_ci_lower, 20)
  expect_true(is.na(row$q3_ci_upper))
  # All 21 departments carry substance-days, so the row's interval runs on the
  # effective days: both sides over the CR2 design effect of the substance-days
  # clustering in those departments (§13.1.4 item 2).
  effect <- neoipcr:::.design_effect(
    rep(c(20, 20, 20, 20, 20, 40, 10), 3),
    rep(c(100, 100, 100, 100, 100, 100, 40), 3),
    family = "binomial")
  expect_equal(effect$status, "ok")
  effective <- 450 / effect$effect
  whole <- 1920 / effect$effect
  expect_false(row$sparse_data)
  expect_equal(row$ci_lower, floor(
    stats::qbeta(0.025, effective, whole - effective + 1) * 1000) / 10)
  limits <- neoipcr:::.pooled_limits(450, 1920, effect$effect, "binomial",
                                     multiplier = 100)
  expect_equal(row$ci_upper, ceiling(limits$upper * 10) / 10)
})

test_that("the Watch and the Reserve share follow the Access share's rules, each over the days of its own category", {
  # The 21 departments of the test above: 18 with 100 substance-days, 15 of them
  # with 20 days of the category and 3 with 40, and 3 with only 40, 10 of them
  # the category's. Whichever category that is, its share is the same row, and
  # the other 2 shares stand at 0 over the same substance-days.
  usage_of <- function(code)
    get_usage_density_rate_table(
      repeat_departments(make_patient_entry_test_ds(
        n_dep = 7L, patients_per_department = 1L, stay_days = 100L,
        entries = tibble::tibble(
          patient_key = rep(1:7, each = 2L),
          substance_code = rep(c(code, "J01CF04"), 7L),
          days = c(rep(c(20L, 80L), 5L), 40L, 60L, 10L, 30L)))),
      use_cache = FALSE)
  codes <- c(access_share = "J01CA04", watch_share = "J01XA02",
             reserve_share = "J01XA03")
  rows <- lapply(codes, \(code) {
    t <- usage_of(code)
    lapply(rlang::set_names(names(codes)),
           \(share) dplyr::select(t[t$factor == share, ], !"factor"))
  })
  access <- rows$access_share$access_share
  expect_equal(access$pooled, 150 / 640 * 100)
  expect_false(is.na(access$ci_lower))
  expect_identical(access$quartile_departments, 18L)
  for (share in names(codes)) {
    expect_identical(rows[[share]][[share]], access, label = share)
    for (other in setdiff(names(codes), share)) {
      none <- rows[[share]][[other]]
      expect_identical(none$n, 0L, label = paste(other, "beside", share))
      expect_equal(none$pooled, 0)
      expect_true(none$no_interval)
      expect_identical(none$quartile_departments, 18L)
      expect_true(is.na(none$q1))
    }
  }

  # With days of every category, the shares divide the same 100 substance-days.
  mixed <- get_usage_density_rate_table(
    make_patient_entry_test_ds(
      n_dep = 1L, patients_per_department = 1L, stay_days = 100L,
      entries = tibble::tibble(
        patient_key = 1L, substance_code = c(codes, "J01CF04"),
        days = c(20L, 35L, 5L, 40L))),
    use_cache = FALSE)
  shares <- mixed[mixed$factor %in% names(codes), ]
  expect_equal(as.character(shares$factor), names(codes))
  expect_identical(shares$n, c(20L, 35L, 5L))
  expect_equal(shares$pooled, c(20, 35, 5))
})

test_that("a sparse Access share stores its limits in whole percents", {
  # Six departments of one infant with 4 substance-days each, of which 0, 1, 1,
  # 2, 2, and 3 are the Access J01CA04's: 9 of 24. The 7 steps of §13.1.4 give
  # the design effect 2.0183 on 5 degrees of freedom and so the limits 12.37 and
  # 68.95, both quantiles of the beta distribution.
  ds <- make_patient_entry_test_ds(n_dep = 6L, entries = tibble::tibble(
    patient_key = c(1L, 2L, 2L, 3L, 3L, 4L, 4L, 5L, 5L, 6L, 6L),
    substance_code = c("J01CF04", rep(c("J01CA04", "J01CF04"), 5L)),
    days = c(4L, 1L, 3L, 1L, 3L, 2L, 2L, 2L, 2L, 3L, 1L)))
  t <- get_usage_density_rate_table(ds, use_cache = FALSE)
  row <- t[t$factor == "access_share", ]
  expect_equal(row$pooled, 37.5)
  expect_true(row$sparse_data)
  expect_equal(c(row$ci_lower, row$ci_upper), c(12, 69))
})

test_that("a department with patients but no completed surveillance-end form enters the share's design effect", {
  # Five departments of six patients expose 1, 2, 3, 4, and 5 of them to a CVC.
  # The first loses its six surveillance-end forms, its exposed patient with
  # them, and keeps its patients, who hold the denominator: it enters the design
  # effect at no exposed patient over six. The 14 of 30 therefore keep an
  # interval, where a clustering that dropped the formless department would
  # leave four, too few for one.
  ds <- make_exposure_quartiles_test_ds()
  formless <- ds$events$event_key[ds$events$event_type_key == "end" &
                                    ds$events$patient_key %in% 1:6]
  ds$events <- ds$events[!ds$events$event_key %in% formless, ]
  ds$surveillanceEndData <- ds$surveillanceEndData[
    !ds$surveillanceEndData$event_key %in% formless, ]
  result <- get_patients_exposed_table(ds, use_cache = FALSE)
  cvc <- result[result$factor == "cvc" &
                  result$measure == "patients_exposed", ]
  expect_equal(cvc$pooled, 14 / 30 * 100)
  de <- neoipcr:::.design_effect(c(0, 2:5), rep(6, 5), family = "binomial")
  ci <- neoipcr:::.clopper_pearson_ci(14 / de$effect, 30 / de$effect,
                                      scale = 100)
  # A sparse share's limits stand in whole percents.
  expect_true(cvc$sparse_data)
  expect_equal(c(cvc$ci_lower, cvc$ci_upper),
               c(floor(ci$lower), ceiling(ci$upper)))
  expect_false(cvc$no_interval)
  expect_identical(cvc$n_contributing_patients, NA_integer_)

  # The department's own edition stands at the raw counts over its patients,
  # three of the seven without a form, each patient its own cluster at a design
  # effect of 1.
  own <- get_patients_exposed_table(make_exposure_incomplete_form_test_ds(),
                                    use_cache = FALSE,
                                    include_quartiles = FALSE)
  own_cvc <- own[own$factor == "cvc" & own$measure == "patients_exposed", ]
  own_ci <- neoipcr:::.clopper_pearson_ci(2L, 7L, scale = 100)
  expect_equal(own_cvc$ci_lower, own_ci$lower, tolerance = 1e-9)
  expect_equal(own_cvc$ci_upper, own_ci$upper, tolerance = 1e-9)
  expect_equal(own_cvc$effective_value, 7)
  expect_identical(own_cvc$n_contributing_patients, 7L)
  # A share whose denominator counts the patients once carries scarcity on its
  # sparse flag, not on few_patients (§13.1.2): the effective denominator of 7
  # falls below 16, so sparse_data marks it while few_patients stands aside.
  expect_true(own_cvc$sparse_data)
  expect_false(own_cvc$few_patients)
})
