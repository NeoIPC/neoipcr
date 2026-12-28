# The minimum cell of the reference SSI rate table (§13.10.4): the cells below
# the minimum are suppressed with their counts and the overall row's quartiles
# with it, the groups below it are pooled into the one row of §13.10.2 item 3
# where that pool forms, a pool holding every group with procedures forms no
# row of its own, and the suppressed cells stand in the dataset's withheld
# index by their own coordinates. These tests drive the reference edition
# through its public accessors, except the last, which reads the decision's
# frame building directly.

# make_pool_ds (the reference whose two groups pool into one row) stands in
# helper-fixtures.R, shared with the benchmark's pooled-row order test.

# Only abdominal (9) and inguinal (13) procedures, both rows below the minimum;
# their union meets it but holds every group with procedures, so no pool row
# forms and both rows stay suppressed (§13.10.4).
make_all_groups_pool_ds <- function() {
  make_ssi_min_ds(
    code = c(rep("PAK.FC.AA", 9L), rep("PAM.MK.AA", 13L)),
    department = c(rep(1L, 6L), rep(2L, 3L), rep(1L, 3L), rep(2L, 6L),
                   rep(3L, 4L)),
    ssi_cases = c(1L, 2L, 13L))
}

# Neurosurgery (16 procedures) stands open over three departments. The 50
# abdominal and the 50 inguinal procedures of 8 departments each lie mostly in
# one, department 1 and 2, and pool into a row to which the 8 departments
# contribute 32, 32, and 6 each. The 12 SSIs lie 4, 2, and 1 each in them.
make_eight_department_pool_ds <- function(
    ssi_cases = c(17L, 18L, 19L, 67L, 71L, 72L, 49L, 52L, 55L, 58L, 111L, 114L)) {
  make_ssi_min_ds(
    code = c(rep("MAA.FA.AA", 16L), rep("PAK.FC.AA", 50L), rep("PAM.MK.AA", 50L)),
    department = c(rep(1L, 6L), rep(2L, 5L), rep(3L, 5L),
                   rep(1:8, c(28L, 4L, rep(3L, 6L))),
                   rep(1:8, c(4L, 28L, rep(3L, 6L)))),
    ssi_cases = ssi_cases)
}

# Leaves the chosen cases' stays without a department, on the enrolment and
# on both hierarchy legs of the stay's events: the rate cells read the
# events' leg, so a blank that left it standing would map the stay after all.
blank_stay_departments <- function(ds, cases) {
  hit <- ds$enrollments$enrollment_key %in% cases
  ds$enrollments$department_key[hit] <- NA_integer_
  ehit <- ds$events$enrollment_key %in% cases
  ds$events$event_department_key[ehit] <- NA_integer_
  ds$events$enrollment_department_key[ehit] <- NA_integer_
  ds
}

test_that("the groups below the minimum are pooled into one row naming them", {
  tbl <- get_ref_ssi_rate_table(make_pool_ds())

  # The pool row stands directly ahead of the earliest pooled member; all
  # eight group rows of §13.9.2 stand as in the dataset edition, the pooled
  # members blanked but present.
  expect_identical(
    tbl$row_kind,
    c("overall", "depth", "depth", "depth",
      "group", "remainder",
      "group", "group",
      "pooled",
      "group", "remainder",
      "group",
      "group", "remainder",
      "group", "group"))
  # The pooled row names its members in the order of §13.9.2 and no other row
  # carries the column.
  pooled <- tbl[tbl$row_kind == "pooled", ]
  expect_identical(pooled$pooled_groups,
                   "abdominal_surgery,inguinal_umbilical_hernia_repair")
  expect_true(all(is.na(tbl$pooled_groups[tbl$row_kind != "pooled"])))
  # Every group of §13.9.2 stands, as in the dataset edition; the pool row
  # stands directly ahead of the abdominal row, its earliest member.
  expect_identical(
    as.character(tbl$level[tbl$row_kind == "group"]),
    c("neurosurgery", "cardiac_great_vessel_surgery",
      "non_cardiac_thoracic_surgery", "abdominal_surgery",
      "abdominal_wall_surgery", "inguinal_umbilical_hernia_repair",
      "head_neck_upper_airway_surgery", "skin_soft_tissue_urogenital_surgery"))
  expect_identical(which(tbl$row_kind == "pooled"),
                   min(which(tbl$row_kind == "group" &
                               as.character(tbl$level) == "abdominal_surgery")) - 1L)
  # The pool row holds the union of the pooled groups' counts: 16 procedures
  # and the five SSIs of the pooled rows (§13.10.2 item 3).
  expect_identical(pooled$n_procedures, 16L)
  expect_identical(pooled$n_ssi, 5L)
  expect_equal(pooled$pooled, 5 / 16 * 100)
  # The pooled groups and their remainders are suppressed cells: they keep
  # their rows and coordinates — those carry the withheld marks — but hold no
  # figures.
  members <- (tbl$row_kind == "group" &
                as.character(tbl$level) %in%
                  c("abdominal_surgery", "inguinal_umbilical_hernia_repair")) |
    (tbl$row_kind == "remainder" &
       as.character(tbl$parent_group) %in%
         c("abdominal_surgery", "inguinal_umbilical_hernia_repair"))
  expect_identical(sum(members), 4L)
  expect_true(all(is.na(tbl$n_procedures[members])))
  expect_true(all(is.na(tbl$n_ssi[members])))
  expect_true(all(is.na(tbl$pooled[members])))
  # The rows that print keep their figures: the overall row over 32
  # procedures and 5 SSIs, its depths riding it, and the open neurosurgery row
  # and its remainder.
  overall <- tbl[tbl$row_kind == "overall", ]
  expect_identical(overall$n_procedures, 32L)
  expect_identical(overall$n_ssi, 5L)
  neuro <- tbl$level == "neurosurgery" & tbl$row_kind == "group"
  expect_identical(unname(tbl$n_procedures[neuro]), 16L)
  expect_false(any(is.na(tbl$pooled[neuro])))
})

test_that("a suppressed cell's row holds none of the engine's measure columns either", {
  # §13.10.4 blanks every measure of a suppressed cell, and the build enforces
  # it through `withhold_cells()`, which takes the row's measures by rule; the
  # accessor's own blanking must therefore cover the engine's columns as it
  # covers the counts, or the accessor hands out the design effect and the
  # flags of a cell the report may not show.
  tbl <- get_ref_ssi_rate_table(make_pool_ds())
  members <- (tbl$row_kind == "group" &
                as.character(tbl$level) %in%
                  c("abdominal_surgery", "inguinal_umbilical_hernia_repair")) |
    (tbl$row_kind == "remainder" &
       as.character(tbl$parent_group) %in%
         c("abdominal_surgery", "inguinal_umbilical_hernia_repair"))
  expect_identical(sum(members), 4L)
  measures <- setdiff(names(tbl),
                      c("row_kind", "level", "parent_group", "row_id"))
  # The flags stand on a printed row, so their absence below is the blanking's.
  expect_true(all(c("no_interval", "few_departments", "sparse_data", "df_low",
                    "few_patients") %in% measures))
  expect_false(anyNA(tbl[tbl$row_kind == "overall",
                         c("no_interval", "few_departments", "sparse_data",
                           "df_low", "few_patients")]))
  for (measure in measures)
    expect_true(all(is.na(tbl[[measure]][members])), info = measure)

  # Fifteen procedures are one too few, while the 15 SSIs of one patient in each
  # of 5 departments would give the row a design effect.
  one_short <- get_ref_ssi_rate_table(make_ssi_min_ds(
    rep("PAK.FC.AA", 15L), rep(1:5, each = 3L),
    ssi_cases = rep(3L * (1:5), each = 3L)))
  one_short <- one_short[one_short$row_kind == "overall", ]
  for (measure in measures)
    expect_true(is.na(one_short[[measure]]), info = measure)
})

test_that("the pooled row's interval rests on the departments contributing to its counts", {
  # §13.1.4 item 2 over the pool's own grid entries: the pooled row's interval
  # rests on the departments contributing to the pooled counts, enough of them
  # and of their procedures for an interval, which neither pooled group has a
  # row for.
  tbl <- get_ref_ssi_rate_table(make_eight_department_pool_ds())
  pooled <- tbl[tbl$row_kind == "pooled", ]
  expect_equal(c(pooled$n_ssi, pooled$n_procedures), c(12L, 100L))
  dept_effect <- neoipcr:::.design_effect(c(4, 2, rep(1, 6)), c(32, 32, rep(6, 6)),
                                          family = "poisson")
  expect_identical(dept_effect$status, "ok")
  g <- neoipcr:::.pooled_limits(12, 100, dept_effect$effect, "poisson",
                                multiplier = 100)
  expect_lt(g$lower, 10)
  expect_gt(g$upper, 10)
  expect_equal(unname(pooled$ci_lower), floor(g$lower * 10) / 10)
  expect_equal(unname(pooled$ci_upper), ceiling(g$upper))

  # Of 5 departments with 16 procedures, the pooled row has a rate and no
  # interval. The design effect the row stores is the patients' estimate over
  # the pooled stays, up to the next 1 decimal, whatever the interval needs.
  tbl <- get_ref_ssi_rate_table(make_five_department_pool_ds())
  pooled <- tbl[tbl$row_kind == "pooled", ]
  expect_true(is.finite(pooled$pooled))
  expect_true(pooled$below_interval_minimum)
  # The 16 pooled procedures are one per patient, six of them with two SSIs
  # each, whose effect by the 7 steps of §13.1.4 is 1.577.
  expect_equal(unname(pooled$design_effect), 1.6)
  expect_true(unname(pooled$sparse_data))

  # The same pool over three departments has a rate and neither an interval nor
  # a stored effect.
  few <- get_ref_ssi_rate_table(make_pool_ds())
  few <- few[few$row_kind == "pooled", ]
  expect_equal(unname(few$pooled), 5 / 16 * 100)
  expect_true(few$few_departments)
  expect_true(all(is.na(c(few$ci_lower, few$ci_upper, few$design_effect))))
})

test_that("the pooled row's flag tests the effective count, not its raw SSIs", {
  # §13.10.4 tests its minimum on the effective count: this pool holds 16
  # SSIs, so a flag on the raw count would stand at the minimum of 16 and
  # read FALSE; only the interval's department design effect carries the
  # effective count below the minimum, and it flags the row. The row has its
  # interval, so that no missing one raises the flag.
  tbl <- get_ref_ssi_rate_table(make_eight_department_pool_ds(ssi_cases = c(
    17:20, 67L, 71:74, 49L, 52L, 102L, 55L, 58L, 111L, 114L)))
  pooled <- tbl[tbl$row_kind == "pooled", ]
  expect_identical(nrow(pooled), 1L)
  expect_identical(pooled$n_ssi, 16L)
  expect_false(unname(pooled$no_interval))
  expect_true(unname(pooled$sparse_data))
})

test_that("the pooled groups stand in the withheld index by their own coordinates", {
  ds <- make_pool_ds()
  ref <- calculate_reference_data(ds, use_cache = FALSE)
  idx <- ref$withheld[ref$withheld$table == "ssi_rate_table", ]
  # The index holds one cell per coordinate: the two pooled groups and their
  # two remainders, each keyed by the three registered columns.
  cells <- split(idx, idx$cell)
  expect_length(cells, 4L)
  coords <- lapply(cells, function(rows)
    stats::setNames(rows$key_value, rows$key_column))
  expect_true(all(vapply(coords, function(k)
    all(c("row_kind", "level", "parent_group") %in% names(k)), logical(1))))
  has <- function(kind, level, parent) any(vapply(coords, function(k)
    identical(k[["row_kind"]], kind) &&
      identical(k[["level"]], level) &&
      identical(k[["parent_group"]], parent), logical(1)))
  expect_true(has("group", "abdominal_surgery", NA_character_))
  expect_true(has("remainder", NA_character_, "abdominal_surgery"))
  expect_true(has("group", "inguinal_umbilical_hernia_repair", NA_character_))
  expect_true(has("remainder", NA_character_, "inguinal_umbilical_hernia_repair"))
  expect_false(has("overall", NA_character_, NA_character_))
  # The stored slot is the table the builder makes from the raw dataset, the
  # pool row included, and the suppressed coordinates ride no table a consumer
  # receives: the index is their only place. The marks stand the check every
  # calculated dataset is checked under.
  stored <- get_ref_ssi_rate_table(ref)
  expect_identical(ref$ssi_rate_table, get_ref_ssi_rate_table(ds, use_cache = FALSE))
  expect_null(attr(stored, "ssi_withheld"))
  expect_identical(sum(stored$row_kind == "pooled"), 1L)
})

test_that("a pool holding every group with procedures prints no row of its own", {
  tbl <- get_ref_ssi_rate_table(make_all_groups_pool_ds())
  # No pooled row: it would repeat the overall row's procedures and, beside
  # it, give back the shared SSIs (§13.10.4).
  expect_false("pooled" %in% tbl$row_kind)
  expect_true(all(is.na(tbl$pooled_groups)))
  # The overall row meets the minimum (22 procedures over three departments)
  # and prints with its depths; the two group rows and their remainders are
  # suppressed cells and hold no figures.
  overall <- tbl[tbl$row_kind == "overall", ]
  expect_identical(overall$n_procedures, 22L)
  expect_identical(overall$n_ssi, 3L)
  expect_false(is.na(overall$pooled))
  suppressed <- (tbl$row_kind == "group" &
                   as.character(tbl$level) %in%
                     c("abdominal_surgery", "inguinal_umbilical_hernia_repair")) |
    (tbl$row_kind == "remainder" &
       as.character(tbl$parent_group) %in%
         c("abdominal_surgery", "inguinal_umbilical_hernia_repair"))
  expect_identical(sum(suppressed), 4L)
  expect_true(all(is.na(tbl$n_procedures[suppressed])))
  expect_true(all(is.na(tbl$n_ssi[suppressed])))
  expect_true(all(is.na(tbl$pooled[suppressed])))
  # The depths ride the printed overall row and keep their figures.
  depths <- tbl$row_kind == "depth"
  expect_identical(sum(depths), 3L)
  expect_true(all(!is.na(tbl$n_procedures[depths])))
  # A cell with no procedure stays empty and shows 0 procedures and no rate;
  # it is not a suppressed cell (§13.10.4).
  empties <- tbl$row_kind == "group" & !(as.character(tbl$level) %in%
    c("abdominal_surgery", "inguinal_umbilical_hernia_repair"))
  expect_identical(sum(empties), 6L)
  expect_true(all(tbl$n_procedures[empties] == 0L))
  expect_true(all(is.na(tbl$pooled[empties])))
})

test_that("a suppressed overall row withholds every row beneath it", {
  # Three departments' five procedures: the overall cell is below the minimum,
  # so the depths and the one group with procedures and its remainder are
  # suppressed with it (§13.10.4).
  tbl <- get_ref_ssi_rate_table(make_ssi_min_ds(
    code = rep("PAK.FC.AA", 5L), department = c(1L, 1L, 2L, 2L, 3L),
    ssi_cases = c(1L, 2L)))
  printed <- tbl$row_kind == "overall" | tbl$row_kind == "depth" |
    (tbl$row_kind == "group" & as.character(tbl$level) == "abdominal_surgery") |
    (tbl$row_kind == "remainder" &
       as.character(tbl$parent_group) == "abdominal_surgery")
  expect_identical(sum(printed), 6L)
  expect_true(all(is.na(tbl$n_procedures[printed])))
  expect_true(all(is.na(tbl$n_ssi[printed])))
  expect_true(all(is.na(tbl$pooled[printed])))
  # The empty groups are no part of the suppression: they keep 0 procedures
  # and no rate. The fixture's five abdominal procedures fill one of the eight
  # groups, the table's groups being the eight of §13.9.2, so six of the
  # thirteen rows are suppressed and the other seven stand empty.
  empties <- !printed
  expect_identical(sum(empties), 7L)
  expect_true(all(tbl$n_procedures[empties] == 0L))
})

test_that("a suppressed overall row holds no quartiles", {
  # Department 15's 71 of the 141 procedures cross the half: the overall cell
  # is below the minimum, and the quartiles of §13.10.3 stand over the 15
  # entering departments — they hold quartile_departments whether or not the
  # row shows the quartiles, and this fixture's display test stands, its 33
  # SSIs giving one in 4.3 procedures against the median denominator of 5 —
  # outside the dataset edition's blanked column block; the suppression must
  # reach them with the rest. The control's department 15 holds 30 procedures
  # instead of 71, which opens the overall cell over the same departments, at
  # the 100 procedures that the quartiles need; its standing quartiles pin the
  # blanking to suppressed cells alone.
  # Departments 1 to 14 hold five procedures each, the first two of them with
  # an SSI, and department 15 has an SSI after its first five.
  ssi_cases <- c(which(rep(1L:5L, 14L) <= 2L), 71L:75L)
  suppressed <- get_ref_ssi_rate_table(make_ssi_min_ds(
    code = rep("PAK.FC.AA", 141L),
    department = c(rep(1L:14L, each = 5L), rep(15L, 71L)),
    ssi_cases = ssi_cases))
  open <- get_ref_ssi_rate_table(make_ssi_min_ds(
    code = rep("PAK.FC.AA", 100L),
    department = c(rep(1L:14L, each = 5L), rep(15L, 30L)),
    ssi_cases = ssi_cases))
  overall_suppressed <- suppressed[suppressed$row_kind == "overall", ]
  expect_true(is.na(overall_suppressed$pooled))
  q_cols <- c("q1", "q2", "q3", "q1_ci_lower", "q1_ci_upper",
              "q2_ci_lower", "q2_ci_upper", "q3_ci_lower", "q3_ci_upper",
              "quartile_departments")
  expect_true(all(vapply(q_cols, function(col)
    is.na(overall_suppressed[[col]]), logical(1))))
  overall_open <- open[open$row_kind == "overall", ]
  expect_false(is.na(overall_open$pooled))
  expect_identical(overall_open$quartile_departments, 15L)
  expect_false(is.na(overall_open$q2))
})

test_that("the suppressed overall row marks every non-empty row and no empty one", {
  # The stored dataset's index holds one coordinate per row that would have
  # printed: the overall row under its own coordinate, its three depths, the
  # one group with procedures and its remainder. The seven empty groups print
  # their zeros and stand marked nowhere (§13.10.4).
  ref <- calculate_reference_data(make_ssi_min_ds(
    code = rep("PAK.FC.AA", 5L), department = c(1L, 1L, 2L, 2L, 3L),
    ssi_cases = c(1L, 2L)), use_cache = FALSE)
  idx <- ref$withheld[ref$withheld$table == "ssi_rate_table", ]
  cells <- split(idx, idx$cell)
  expect_length(cells, 6L)
  coords <- lapply(cells, function(rows)
    stats::setNames(rows$key_value, rows$key_column))
  has <- function(kind, level, parent) any(vapply(coords, function(k)
    identical(k[["row_kind"]], kind) &&
      identical(k[["level"]], level) &&
      identical(k[["parent_group"]], parent), logical(1)))
  expect_true(has("overall", NA_character_, NA_character_))
  expect_true(all(vapply(c("superficial_incisional", "deep_incisional",
                           "organ_space"),
                         function(depth) has("depth", depth, NA_character_),
                         logical(1))))
  expect_true(has("group", "abdominal_surgery", NA_character_))
  expect_true(has("remainder", NA_character_, "abdominal_surgery"))
  empty_groups <- setdiff(neoipcr:::.procedure_group_levels,
                          "abdominal_surgery")
  expect_identical(length(empty_groups), 7L)
  expect_false(any(vapply(empty_groups, function(group)
    has("group", group, NA_character_), logical(1))))
  # The benchmark carries the coordinates and joins the table nowhere: the
  # slot travels with the dataset through its own accessors, never into the
  # joined comparison, and the carried index tells a withheld cell from one
  # the dataset lacks by its standing in the index alone (§13.10.4) — the
  # dataset that lacks the table stands unmarked and is refused by the
  # accessor, pinned in the reference-edition test file.
  bm <- get_benchmark_data(clinic = ref)
  expect_null(bm$ssi_rate_table)
  bm_idx <- bm$withheld[["clinic"]]
  expect_identical(bm_idx, ref$withheld)
  expect_identical(
    length(unique(bm_idx$cell[bm_idx$table == "ssi_rate_table"])), 6L)
})

test_that("the build refuses a dataset with stays that carry no department", {
  # §13.10.4 decides every cell by department, so a counted procedure on a
  # stay with no department leaves its cell undecided; the build refuses
  # such a dataset up front, at both entry points.
  ds <- blank_stay_departments(make_pool_ds(), 1L:6L)
  expect_error(get_ref_ssi_rate_table(ds, use_cache = FALSE),
               class = "neoipcr_unmapped_departments")
  expect_error(calculate_reference_data(ds, use_cache = FALSE),
               class = "neoipcr_unmapped_departments")
})

test_that("the frame refuses a cell with more procedures after the exclusions than before", {
  # The two grids must cover one scope: the exclusions never add procedures,
  # so an after count above the before count means the caller built them over
  # different scopes.
  cells <- data.frame(key = "o", kind = "overall", parent = NA_character_,
                      order = 1, stringsAsFactors = FALSE)
  after <- data.frame(key = "o", department = "1", n_procedures = 10L)
  before <- data.frame(key = "o", department = "1", n_procedures = 5L)
  expect_error(neoipcr:::.ssi_disclosure_frame(cells, after, before),
               class = "neoipcr_ssi_min_rows")
})
