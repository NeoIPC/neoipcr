# The §13.11.2 rule of one device, the ventilatory support, or an exposure
# factor: a report withholds every figure of it where its departments with
# days of it, or those with patients exposed to it, fall short of the pooled
# rule of §13.10.4 — the days read as the usage-density and device-associated
# tables read them, over the stays whose form states them, and the exposed
# patients as the exposed-patients table reads them, over known days — and
# the parts that print it not, the rest always among them, must meet that
# rule together; the counts of a report carry into its exposed-patients rows
# and seed the choice, which runs once for the block — by the known days the
# exposed-patients table reads of a factor and by its days otherwise. The
# engine answers per part, the whole unit and the exposed-patients rows apart.
# Departments 1–5 stand in 500–999 g, 6–10 in 1000–1499 g, and 11–13 in the
# rest.
test_that("the exposed-patients denominator counts known days over a blank, as that table reads them", {
  # Department 1's second stay leaves cvc_days blank; get_patient_exposure_days
  # adds none of that stay, so the department holds its first stay's 8 known
  # days and one exposed patient, as the day sums the device tables read hold
  # those 8 days.
  x <- make_row_test_ds(1:3,
                        birth_weights = c(700L, 700L, 1200L, 300L),
                        patients_per_department = c(2L, 1L, 1L),
                        end_data_overrides = list(
                          cvc_days = c(8L, NA_integer_, 0L, 0L)))
  den <- neoipcr:::.exposure_by_department(x, "birth_weight")
  part1 <- den[den$part == "500–999 g" &
                 den$enrollment_department_key == 1L, ]
  expect_identical(part1$known_days_cvc, 8L)
  expect_identical(part1$exposed_cvc, 1L)
  # The rest is the whole less the parts: department 3's 300 g stay is its
  # own, and department 1's 8 known days fall wholly to the 500–999 g part,
  # so the rest reads none — every rest department holds no day here.
  rest <- den[den$part == "rest", ]
  expect_identical(rest$known_days_cvc[rest$enrollment_department_key == 3L], 0L)
  expect_identical(rest$known_days_cvc[rest$enrollment_department_key == 1L], 0L)
})

test_that("a part whose departments with days of the unit fall short withholds the unit, its side meeting the rule again", {
  # The 500–999 g days stand in only 2 departments, so the part withholds the
  # unit; its side over the rest's 3 departments meets the rule again, and the
  # 1000–1499 g report, whose 3 departments pass, prints on.
  x <- make_row_test_ds(1:13,
                        birth_weights = c(rep(700L, 5), rep(1200L, 5), rep(300L, 3)),
                        end_data_overrides = list(
                          cvc_days = c(30L, 20L, 0L, 0L, 0L,
                                       30L, 20L, 15L, 0L, 0L,
                                       10L, 10L, 10L)))
  counts <- neoipcr:::.counts_withheld_decisions(x, "birth_weight")
  decisions <- neoipcr:::.unit_withheld_decisions(
    x, "birth_weight", "cvc", counts)
  expect_equal(unname(as.logical(decisions$whole)), c(TRUE, FALSE))
  expect_equal(unname(as.logical(decisions$exposure)), c(TRUE, FALSE))
})

test_that("a blank day leaves its stay alone out of the unit's days, and its department where no other stay states them", {
  # The 500–999 g days stand in departments 1 to 3, the third with two stays of
  # which the first leaves its count blank. Over the 15 days of the other, the
  # part prints on 3 departments, as the device tables do. Where that one is
  # blank as well, no known day of department 3 stands, and the part fails on 2.
  decisions <- function(other) {
    x <- make_row_test_ds(1:13,
                          birth_weights = c(rep(700L, 5), rep(1200L, 5), rep(300L, 3)),
                          patients_per_department = c(1L, 1L, 2L, 1L, 1L,
                                                      rep(1L, 8)),
                          end_data_overrides = list(
                            cvc_days = c(30L, 20L, NA_integer_, other, 0L, 0L,
                                         30L, 20L, 15L, 0L, 0L,
                                         10L, 10L, 10L)))
    counts <- neoipcr:::.counts_withheld_decisions(x, "birth_weight")
    neoipcr:::.unit_withheld_decisions(x, "birth_weight", "cvc", counts)
  }
  stated <- decisions(15L)
  expect_equal(unname(as.logical(stated$whole)), c(FALSE, FALSE))
  expect_equal(unname(as.logical(stated$exposure)), c(FALSE, FALSE))
  blank <- decisions(NA_integer_)
  expect_equal(unname(as.logical(blank$whole)), c(TRUE, FALSE))
  expect_equal(unname(as.logical(blank$exposure)), c(TRUE, FALSE))
})

test_that("the days of a stay of unknown patient-days stand in no unit's days", {
  # The device table leaves such a stay out whole (§13.1.4 item 5), so the CVC
  # figure of 500–999 g would rest on departments 1 and 2 alone, though
  # department 3's stay states 25 CVC-days: the part withholds the unit.
  x <- make_row_test_ds(1:13,
                        birth_weights = c(rep(700L, 5), rep(1200L, 5), rep(300L, 3)),
                        days = c(60L, 60L, NA_integer_, rep(60L, 10)),
                        end_data_overrides = list(
                          cvc_days = c(30L, 25L, 25L, 0L, 0L,
                                       30L, 20L, 15L, 0L, 0L,
                                       10L, 10L, 10L)))
  counts <- neoipcr:::.counts_withheld_decisions(x, "birth_weight")
  decisions <- neoipcr:::.unit_withheld_decisions(
    x, "birth_weight", "cvc", counts)
  expect_equal(unname(as.logical(decisions$whole)), c(TRUE, FALSE))
})

test_that("the departments with patients exposed alone falling short withholds the unit", {
  # The 1000–1499 g days stand at 20 in each of 3 departments and pass; the
  # same days belong to 5, 1, and 1 exposed patients, so the exposed
  # departments fail the half rule and the report withholds the unit.
  x <- make_row_test_ds(1:13,
                        birth_weights = c(rep(700L, 5), rep(1200L, 5),
                                          rep(1200L, 4), rep(300L, 3)),
                        patients_per_department = c(rep(1L, 5), 5L,
                                                    rep(1L, 4), rep(1L, 3)),
                        end_data_overrides = list(
                          cvc_days = c(30L, 20L, 15L, 0L, 0L,
                                       4L, 4L, 4L, 4L, 4L, 20L, 20L, 0L, 0L,
                                       10L, 10L, 10L)))
  counts <- neoipcr:::.counts_withheld_decisions(x, "birth_weight")
  decisions <- neoipcr:::.unit_withheld_decisions(
    x, "birth_weight", "cvc", counts)
  expect_equal(unname(as.logical(decisions$whole)), c(FALSE, TRUE))
  expect_equal(unname(as.logical(decisions$exposure)), c(FALSE, TRUE))
})

test_that("the report that alone has a denominator of the unit withholds alone", {
  # Only the 500–999 g days stand, in 2 departments: the part fails and
  # withholds, and the 1000–1499 g report, which holds no day and no exposed
  # patient, shows no figure of the unit — no withheld row, and no candidate
  # to force.
  x <- make_row_test_ds(1:13,
                        birth_weights = c(rep(700L, 5), rep(1200L, 5), rep(300L, 3)),
                        end_data_overrides = list(
                          cvc_days = c(30L, 20L, 0L, 0L, 0L,
                                       rep(0L, 5), rep(0L, 3))))
  counts <- neoipcr:::.counts_withheld_decisions(x, "birth_weight")
  decisions <- neoipcr:::.unit_withheld_decisions(
    x, "birth_weight", "cvc", counts)
  expect_equal(unname(as.logical(decisions$whole)), c(TRUE, FALSE))
  expect_equal(unname(as.logical(decisions$exposure)), c(TRUE, FALSE))
})

test_that("the choice takes the further report even where no choice completes the side", {
  # One 500–999 g department holds 300 days and fails; the 1000–1499 g part
  # passes on its own 40-day departments, but the side over the withheld
  # report and it never meets the rule, so the choice takes it by its days
  # anyway and both withhold.
  x <- make_row_test_ds(1:13,
                        birth_weights = c(rep(700L, 5), rep(1200L, 5), rep(300L, 3)),
                        end_data_overrides = list(
                          cvc_days = c(300L, 0L, 0L, 0L, 0L,
                                       40L, 40L, 40L, 0L, 0L,
                                       0L, 0L, 0L)))
  counts <- neoipcr:::.counts_withheld_decisions(x, "birth_weight")
  decisions <- neoipcr:::.unit_withheld_decisions(
    x, "birth_weight", "cvc", counts)
  expect_equal(unname(as.logical(decisions$whole)), c(TRUE, TRUE))
  expect_equal(unname(as.logical(decisions$exposure)), c(TRUE, TRUE))
})

test_that("a withheld counts report carries into the exposed-patients rows, chosen once by the known days", {
  # Both parts meet the unit's own tests, so neither withholds the unit; the
  # 1000–1499 g counts stand withheld, which carries into its exposed-patients
  # rows of the unit — and there that part is the only report not printing
  # them while the 500–999 g report has a denominator, so the choice takes the
  # 500–999 g report by its 65 days and both reports withhold those rows,
  # while both print the unit's other figures.
  x <- make_row_test_ds(1:13,
                        birth_weights = c(rep(700L, 5), rep(1200L, 5), rep(300L, 3)),
                        end_data_overrides = list(
                          cvc_days = c(30L, 20L, 15L, 0L, 0L,
                                       20L, 20L, 20L, 0L, 0L,
                                       0L, 0L, 0L)))
  decisions <- neoipcr:::.unit_withheld_decisions(
    x, "birth_weight", "cvc",
    c("500–999 g" = FALSE, "1000–1499 g" = TRUE))
  expect_equal(unname(as.logical(decisions$whole)), c(FALSE, FALSE))
  expect_equal(unname(as.logical(decisions$exposure)), c(TRUE, TRUE))
})

test_that("the ventilatory support's days failing withhold its answers and the family's rows", {
  # The stored days hold the import's derivation, the support's days the
  # invasive plus the non-invasive days in every department, so the import
  # can carry this state. Every member fails its own day test in the
  # 1000–1499 g part on its two contributing departments and stands in the
  # 500–999 g one; the unit's own joint rule withholds the 500–999 g report
  # too, so all three members stand withheld in both reports. The family
  # cascade changes no decision here, and the draw that withholds a printed
  # member for a withheld sibling is the family test below; §13.6.2 holds no
  # support rows, so the support's §13.6 block is the §13.6.1 rates over the
  # unit's own days.
  x <- make_row_test_ds(1:13,
                        birth_weights = c(rep(700L, 5), rep(1200L, 5), rep(300L, 3)),
                        end_data_overrides = list(
                          inv_days = c(15L, 10L, 5L, 0L, 0L,
                                       30L, 25L, 0L, 0L, 0L,
                                       0L, 0L, 0L),
                          niv_days = c(15L, 10L, 5L, 0L, 0L,
                                       20L, 15L, 0L, 0L, 0L,
                                       0L, 0L, 0L),
                          vs_days = c(30L, 20L, 10L, 0L, 0L,
                                      50L, 40L, 0L, 0L, 0L,
                                      0L, 0L, 0L)))
  counts <- neoipcr:::.counts_withheld_decisions(x, "birth_weight")
  vs <- neoipcr:::.unit_withheld_decisions(x, "birth_weight", "vs", counts)
  expect_equal(unname(as.logical(vs$whole)), c(TRUE, TRUE))
  expect_equal(unname(as.logical(vs$exposure)), c(TRUE, TRUE))
  inv <- neoipcr:::.unit_withheld_decisions(x, "birth_weight", "inv", counts)
  niv <- neoipcr:::.unit_withheld_decisions(x, "birth_weight", "niv", counts)
  expect_equal(unname(as.logical(inv$whole)), c(TRUE, TRUE))
  expect_equal(unname(as.logical(inv$exposure)), c(TRUE, TRUE))
  expect_equal(unname(as.logical(niv$whole)), c(TRUE, TRUE))
  expect_equal(unname(as.logical(niv$exposure)), c(TRUE, TRUE))
})

test_that("an unknown unit is refused by name", {
  x <- make_row_test_ds(1:13,
                        birth_weights = c(rep(700L, 5), rep(1200L, 5), rep(300L, 3)))
  counts <- neoipcr:::.counts_withheld_decisions(x, "birth_weight")
  expect_error(
    neoipcr:::.unit_withheld_decisions(x, "birth_weight", "iv", counts),
    "no unit denominator")
  expect_error(
    neoipcr:::.unit_withheld_decisions(x, "birth_weight", "patient_days", counts),
    "no unit denominator")
  # The stay days are the row rule's denominator, not a unit's: `patient`
  # would name the `patient_days` column itself, which the unit guard holds
  # outside the units it decides.
  expect_error(
    neoipcr:::.unit_withheld_decisions(x, "birth_weight", "patient", counts),
    "no unit denominator")
})

test_that("a withheld family member draws in the printed member that gives it back", {
  # The support's days are the invasive plus the non-invasive days, so two
  # printed rows of the family give the withheld one back as their sum or
  # difference. In the 1000–1499 g part the non-invasive days stand in only
  # 2 departments and fall, while the days of the support and of the invasive
  # ventilation pass: §13.11.2 withholds, of the further rows that would give
  # it back, the one with the fewest days — the 64 invasive days before the
  # 114 support days, leaving only the support printed.
  x <- make_row_test_ds(1:13,
                        birth_weights = c(rep(700L, 5), rep(1200L, 5), rep(300L, 3)),
                        end_data_overrides = list(
                          inv_days = c(10L, 10L, 5L, 5L, 5L,
                                       8L, 8L, 8L, 20L, 20L, 5L, 5L, 5L),
                          niv_days = c(10L, 8L, 7L, 6L, 5L,
                                       30L, 20L, 0L, 0L, 0L, 5L, 5L, 5L),
                          vs_days = c(20L, 18L, 12L, 11L, 10L,
                                      38L, 28L, 8L, 20L, 20L, 10L, 10L, 10L)))
  counts <- neoipcr:::.counts_withheld_decisions(x, "birth_weight")
  vs <- neoipcr:::.unit_withheld_decisions(x, "birth_weight", "vs", counts)
  inv <- neoipcr:::.unit_withheld_decisions(x, "birth_weight", "inv", counts)
  niv <- neoipcr:::.unit_withheld_decisions(x, "birth_weight", "niv", counts)
  expect_equal(unname(as.logical(vs$whole)), c(FALSE, FALSE))
  expect_equal(unname(as.logical(inv$whole)), c(FALSE, TRUE))
  expect_equal(unname(as.logical(niv$whole)), c(FALSE, TRUE))
  # The exposure block runs the same family rule: the two rows of the
  # exposed-patients table give the support's block figures back alike.
  expect_equal(unname(as.logical(inv$exposure)), c(FALSE, TRUE))
})

test_that("the category withheld as a whole takes the same further row in every report", {
  # The Watch days meet the rule nowhere, even over every report, so the
  # joint rule withholds the category in both. The Access share prints, so
  # each report's further row comes back from the total it gives: §13.11.2
  # gives the reports of a category withheld in all of them the same further
  # rows — here the Reserve and the not-classified days stand equal over the
  # whole the parts and the rest partition, so the order of the table picks
  # the Reserve, and both reports withhold the Reserve rows. Were each report
  # to take its own fewest days, the 500–999 g report would instead withhold
  # the 9 not-classified days, and the two reports would print different rows.
  x <- make_row_test_ds(1:13,
                        birth_weights = c(rep(700L, 5), rep(1200L, 5), rep(300L, 3)))
  x$substanceDays <- make_test_substance_days(
    rep(14L + 0:12L, times = 4L),
    substance_code = rep(c("J01CA04", "J01XA02", "J01DI03", "J01CF04"),
                         each = 13L),
    days = c(c(6L, 5L, 5L, 2L, 2L, 24L, 12L, 12L, 6L, 6L, 5L, 3L, 3L),
             c(11L, 1L, 1L, 1L, 1L, 11L, 1L, 1L, 1L, 1L, 5L, 1L, 1L),
             c(8L, 7L, 7L, 2L, 2L, 8L, 7L, 7L, 2L, 2L, 5L, 3L, 3L),
             c(4L, 2L, 1L, 1L, 1L, 18L, 10L, 10L, 5L, 5L, 2L, 2L, 2L)))
  counts <- c("500–999 g" = FALSE, "1000–1499 g" = FALSE)
  watch <- neoipcr:::.unit_withheld_decisions(x, "birth_weight", "w", counts)
  reserve <- neoipcr:::.unit_withheld_decisions(x, "birth_weight", "r", counts)
  access <- neoipcr:::.unit_withheld_decisions(x, "birth_weight", "a", counts)
  not_classified <- neoipcr:::.unit_withheld_decisions(
    x, "birth_weight", "nc", counts)
  expect_equal(unname(as.logical(watch$whole)), c(TRUE, TRUE))
  expect_equal(unname(as.logical(reserve$whole)), c(TRUE, TRUE))
  expect_equal(unname(as.logical(reserve$exposure)), c(TRUE, TRUE))
  expect_equal(unname(as.logical(not_classified$whole)), c(FALSE, FALSE))
  expect_equal(unname(as.logical(access$whole)), c(FALSE, FALSE))
  expect_equal(unname(as.logical(access$access_share)), c(FALSE, FALSE))
})

test_that("the Watch and the Reserve share leave a class report with their category's row and with the Access share", {
  # The network of the test above, and the same with the days of the Access and
  # the Watch category exchanged, so that the category that no report shows is
  # once the Watch and once the Access.
  usage_of <- function(access, watch) {
    x <- make_row_test_ds(1:13, birth_weights = c(rep(700L, 5), rep(1200L, 5),
                                                  rep(300L, 3)))
    x$substanceDays <- make_test_substance_days(
      rep(14L + 0:12L, times = 4L),
      substance_code = rep(c(access, watch, "J01DI03", "J01CF04"), each = 13L),
      days = c(c(6L, 5L, 5L, 2L, 2L, 24L, 12L, 12L, 6L, 6L, 5L, 3L, 3L),
               c(11L, 1L, 1L, 1L, 1L, 11L, 1L, 1L, 1L, 1L, 5L, 1L, 1L),
               c(8L, 7L, 7L, 2L, 2L, 8L, 7L, 7L, 2L, 2L, 5L, 3L, 3L),
               c(4L, 2L, 1L, 1L, 1L, 18L, 10L, 10L, 5L, 5L, 2L, 2L, 2L)))
    calculate_reference_data(x, edition = "500–999 g",
                             use_cache = FALSE)$usage_density_rate_table
  }
  rows <- c("a", "w", "r", "nc", "access_share", "watch_share", "reserve_share")
  printed <- function(usage) {
    usage <- usage[usage$factor %in% rows, ]
    expect_identical(as.character(usage$factor), rows)
    expect_identical(is.na(usage$n), is.na(usage$pooled))
    as.character(usage$factor[!is.na(usage$n)])
  }
  # The Reserve row is the further one beside the Watch row. The Access share
  # prints, and neither of the shares that count the 2 rows' days.
  expect_identical(printed(usage_of("J01CA04", "J01XA02")),
                   c("a", "nc", "access_share"))
  # Without the Access row no share prints, which would give all substance-days,
  # and so no further row leaves.
  expect_identical(printed(usage_of("J01XA02", "J01CA04")), c("w", "r", "nc"))

  # 2 departments in the rest, so that the 500–999 g report withholds its counts
  # and its rows over patient-days. The rest has no Watch days, so the 1000–1499 g
  # report withholds the Watch row with it, by no days of its own that fail the
  # rule, and the Reserve row as the further one. Its counts and the Access share
  # print.
  x <- make_row_test_ds(1:12, birth_weights = c(rep(700L, 5), rep(1200L, 5),
                                                rep(300L, 2)))
  x$substanceDays <- make_test_substance_days(
    rep(13L + 0:11L, times = 4L),
    substance_code = rep(c("J01CA04", "J01XA02", "J01DI03", "J01CF04"),
                         each = 12L),
    days = c(rep(c(2L, 9L, 2L), c(5L, 5L, 2L)), rep(c(3L, 3L, 0L), c(5L, 5L, 2L)),
             rep(c(1L, 1L, 1L), c(5L, 5L, 2L)), rep(c(1L, 4L, 1L), c(5L, 5L, 2L))))
  ref <- calculate_reference_data(x, edition = "1000–1499 g", use_cache = FALSE)
  expect_false(anyNA(ref$n_patients$total))
  expect_identical(printed(ref$usage_density_rate_table),
                   c("a", "nc", "access_share"))
})

test_that("a withheld counts report carries into the support's rows, chosen once by its days", {
  # The support's days pass in both parts and the rest holds none, so the
  # whole figures print everywhere on their own test; the 1000–1499 g counts
  # stand withheld, which carries into the support's rows over patient-days
  # — and there the rest holds no day, so that part is the only report not
  # printing while the 500–999 g part has a denominator: the choice draws in
  # the 500–999 g report by the support's days, and both withhold those rows,
  # since the overall row less one part gives the other's back.
  x <- make_row_test_ds(1:13,
                        birth_weights = c(rep(700L, 5), rep(1200L, 5), rep(300L, 3)),
                        end_data_overrides = list(
                          vs_days = c(20L, 10L, 10L, 10L, 10L,
                                      20L, 10L, 10L, 10L, 10L, 0L, 0L, 0L)))
  decisions <- neoipcr:::.unit_withheld_decisions(
    x, "birth_weight", "vs",
    c("500–999 g" = FALSE, "1000–1499 g" = TRUE))
  expect_equal(unname(as.logical(decisions$whole)), c(FALSE, FALSE))
  expect_equal(unname(as.logical(decisions$exposure)), c(TRUE, TRUE))
})

test_that("a counts-withheld report withholds every category and the Access share", {
  # The division denominators carry the AWaRe days, which the risk time sums
  # from the substance entries, and the categories answer as units. Their
  # §13.6.1 rows are rates over patient-days and fall with the report's
  # withheld counts: the 1000–1499 g counts stand withheld, which carries
  # into every category row there, and the report withholds the Access row —
  # so it withholds the Access share too, whose count is that row's
  # substance-days, although it prints its patient-days.
  x <- make_row_test_ds(1:13,
                        birth_weights = c(rep(700L, 5), rep(1200L, 5), rep(300L, 3)))
  x$substanceDays <- make_test_substance_days(
    rep(14L + 0:12L, times = 4L),
    substance_code = rep(c("J01CA04", "J01XA02", "J01DI03", "J01CF04"),
                         each = 13L),
    days = c(c(20L, 10L, 10L, 10L, 10L, 20L, 10L, 10L, 10L, 10L, 10L, 10L, 10L),
             c(15L, 10L, 10L, 10L, 5L, 15L, 10L, 10L, 10L, 5L, 10L, 10L, 10L),
             c(12L, 8L, 8L, 8L, 6L, 12L, 8L, 8L, 8L, 6L, 10L, 10L, 10L),
             c(14L, 9L, 9L, 9L, 4L, 14L, 9L, 9L, 9L, 4L, 10L, 10L, 10L)))
  den <- neoipcr:::.division_denominators(x, "birth_weight")
  expect_true(all(paste0(neoipcr:::aware_levels, "_days") %in% names(den)))
  expect_identical(sum(den$a_days[den$part == "500–999 g"]), 60L)
  decisions <- neoipcr:::.unit_withheld_decisions(
    x, "birth_weight", "a",
    c("500–999 g" = FALSE, "1000–1499 g" = TRUE))
  expect_equal(unname(as.logical(decisions$whole)), c(FALSE, FALSE))
  expect_equal(unname(as.logical(decisions$exposure)), c(FALSE, TRUE))
  expect_equal(unname(as.logical(decisions$access_share)), c(FALSE, TRUE))
  watch <- neoipcr:::.unit_withheld_decisions(
    x, "birth_weight", "w",
    c("500–999 g" = FALSE, "1000–1499 g" = TRUE))
  expect_equal(unname(as.logical(watch$exposure)), c(FALSE, TRUE))
  expect_equal(unname(as.logical(watch$access_share)), c(FALSE, TRUE))
})

test_that("the withheld categories meeting the rule together stops the further rows", {
  # In the 1000–1499 g part the Watch days stand in only 2 departments and
  # fall; the Access share prints, so the withheld Watch must not come back
  # from the total the share gives: its days alone meet the rule nowhere,
  # and the printed category with the fewest days — the 40 not-classified
  # ones — falls with it. Their days, combined per department, now meet the
  # rule exactly at half, so the Access and the Reserve rows print on without
  # a further row.
  x <- make_row_test_ds(1:13,
                        birth_weights = c(rep(700L, 5), rep(1200L, 5), rep(300L, 3)))
  x$substanceDays <- make_test_substance_days(
    rep(14L + 0:12L, times = 4L),
    substance_code = rep(c("J01CA04", "J01XA02", "J01DI03", "J01CF04"),
                         each = 13L),
    days = c(c(20L, 10L, 10L, 10L, 10L, 20L, 10L, 10L, 10L, 10L, 10L, 10L, 10L),
             c(15L, 10L, 10L, 10L, 5L, 26L, 10L, 0L, 0L, 0L, 10L, 10L, 10L),
             c(15L, 10L, 10L, 10L, 5L, 15L, 10L, 10L, 10L, 5L, 10L, 10L, 10L),
             c(8L, 5L, 5L, 5L, 3L, 12L, 10L, 8L, 5L, 5L, 5L, 5L, 5L)))
  counts <- c("500–999 g" = FALSE, "1000–1499 g" = FALSE)
  watch <- neoipcr:::.unit_withheld_decisions(x, "birth_weight", "w", counts)
  nc <- neoipcr:::.unit_withheld_decisions(x, "birth_weight", "nc", counts)
  access <- neoipcr:::.unit_withheld_decisions(x, "birth_weight", "a", counts)
  reserve <- neoipcr:::.unit_withheld_decisions(x, "birth_weight", "r", counts)
  expect_equal(unname(as.logical(watch$whole)), c(FALSE, TRUE))
  expect_equal(unname(as.logical(nc$whole)), c(FALSE, TRUE))
  expect_equal(unname(as.logical(access$whole)), c(FALSE, FALSE))
  expect_equal(unname(as.logical(reserve$whole)), c(FALSE, FALSE))
  expect_equal(unname(as.logical(access$access_share)), c(FALSE, FALSE))
})

test_that("a category withheld by the joint rule alone gets its further row too", {
  # The Watch days pass the department test in the 500–999 g report on their
  # own (10 in each of 5 departments), so only the joint rule withholds them
  # there: the rest's Watch days (30, 1, 1) meet the test nowhere, and adding
  # the 500–999 g report — the smaller of the two that would meet it — does.
  # §13.11.2 gives a withheld category its further row unconditionally:
  # withheld as it stands at the head, the Watch row comes back as the Access
  # share's total less the three printed rows, and that less the overall
  # report's row leaves the rest's days the rule withheld it for. So the
  # not-classified row — the printed category with the fewest days there —
  # falls with it, and the cascade stops: the Watch and not-classified days,
  # combined per department, meet the rule. Access, Reserve, and the share
  # print, and the 1000–1499 g report holds its rows.
  x <- make_row_test_ds(1:13,
                        birth_weights = c(rep(700L, 5), rep(1200L, 5), rep(300L, 3)))
  x$substanceDays <- make_test_substance_days(
    rep(14L + 0:12L, times = 4L),
    substance_code = rep(c("J01XA02", "J01CA04", "J01DI03", "J01CF04"),
                         each = 13L),
    days = c(c(10L, 10L, 10L, 10L, 10L, 20L, 20L, 20L, 20L, 20L, 30L, 1L, 1L),
             c(20L, 10L, 10L, 10L, 10L, 20L, 10L, 10L, 10L, 10L, 8L, 12L, 10L),
             c(15L, 10L, 10L, 10L, 5L, 15L, 10L, 10L, 10L, 5L, 8L, 10L, 12L),
             c(8L, 5L, 5L, 5L, 3L, 15L, 10L, 10L, 5L, 5L, 6L, 8L, 6L)))
  counts <- c("500–999 g" = FALSE, "1000–1499 g" = FALSE)
  watch <- neoipcr:::.unit_withheld_decisions(x, "birth_weight", "w", counts)
  nc <- neoipcr:::.unit_withheld_decisions(x, "birth_weight", "nc", counts)
  access <- neoipcr:::.unit_withheld_decisions(x, "birth_weight", "a", counts)
  reserve <- neoipcr:::.unit_withheld_decisions(x, "birth_weight", "r", counts)
  expect_equal(unname(as.logical(watch$whole)), c(TRUE, FALSE))
  expect_equal(unname(as.logical(watch$exposure)), c(TRUE, FALSE))
  expect_equal(unname(as.logical(nc$whole)), c(TRUE, FALSE))
  expect_equal(unname(as.logical(nc$exposure)), c(TRUE, FALSE))
  expect_equal(unname(as.logical(access$whole)), c(FALSE, FALSE))
  expect_equal(unname(as.logical(access$exposure)), c(FALSE, FALSE))
  expect_equal(unname(as.logical(reserve$whole)), c(FALSE, FALSE))
  expect_equal(unname(as.logical(reserve$exposure)), c(FALSE, FALSE))
  expect_equal(unname(as.logical(access$access_share)), c(FALSE, FALSE))
})

test_that("the report the joint rule draws in takes its further row in the next round", {
  # The Reserve days stand in both per-class reports (6 in each of five
  # departments) and in none of the rest. In the 500–999 g report the Watch
  # days (20, 20) stand in two departments and fall; the cascade takes the
  # further row and with it the Reserve row. The joint rule then holds the
  # Reserve across the reports: the side of its withheld reports never
  # completes — one
  # withheld report stands the only one not printing it and the rest holds
  # none of its days — so the 1000–1499 g report comes in. Its withheld
  # category meets the department test on its own days there, so the next
  # round takes that report's further row: in the exposure report the
  # Access row falls and the Access share falls with it. The whole report
  # takes no further row there: a whole report's cascade runs only while
  # its Access share prints, and that share is now withheld. A loop cut to
  # one round leaves the Reserve withheld in the 1000–1499 g report beside
  # a printing Access share and exposure row, from whose total the withheld
  # days come back by subtraction. The Watch days in the rest (20, 15, 15)
  # give no further row: the Watch stands withheld in the 500–999 g report
  # alone. The not-classified category holds no day
  # anywhere and prints its whole rows throughout.
  x <- make_row_test_ds(1:13,
                        birth_weights = c(rep(700L, 5), rep(1200L, 5), rep(300L, 3)))
  x$substanceDays <- make_test_substance_days(
    rep(14L + 0:12L, times = 4L),
    substance_code = rep(c("J01CA04", "J01XA02", "J01DI03", "J01CF04"),
                         each = 13L),
    days = c(c(20L, 10L, 10L, 10L, 10L, 20L, 10L, 10L, 10L, 10L, 10L, 10L, 10L),
             c(20L, 20L, 0L, 0L, 0L, 0L, 0L, 0L, 0L, 0L, 20L, 15L, 15L),
             c(6L, 6L, 6L, 6L, 6L, 6L, 6L, 6L, 6L, 6L, 0L, 0L, 0L),
             rep(0L, 13L)))
  counts <- c("500–999 g" = FALSE, "1000–1499 g" = FALSE)
  watch <- neoipcr:::.unit_withheld_decisions(x, "birth_weight", "w", counts)
  reserve <- neoipcr:::.unit_withheld_decisions(x, "birth_weight", "r", counts)
  access <- neoipcr:::.unit_withheld_decisions(x, "birth_weight", "a", counts)
  not_classified <- neoipcr:::.unit_withheld_decisions(
    x, "birth_weight", "nc", counts)
  expect_equal(unname(as.logical(watch$whole)), c(TRUE, FALSE))
  expect_equal(unname(as.logical(watch$exposure)), c(TRUE, FALSE))
  expect_equal(unname(as.logical(reserve$whole)), c(TRUE, TRUE))
  expect_equal(unname(as.logical(reserve$exposure)), c(TRUE, TRUE))
  expect_equal(unname(as.logical(access$whole)), c(FALSE, FALSE))
  expect_equal(unname(as.logical(access$exposure)), c(FALSE, TRUE))
  expect_equal(unname(as.logical(access$access_share)), c(FALSE, TRUE))
  expect_equal(unname(as.logical(not_classified$whole)), c(FALSE, FALSE))
})

test_that("a category cascade that withholds the Access row withholds the share and stops", {
  # The Watch days again fall in the 1000–1499 g part, and their combined
  # side still meets the rule nowhere. Of the printed categories the Access
  # and Reserve days stand equal at the fewest, so the order of the table
  # takes the Access rows over the patient-days — and with the share gone no
  # total of substance-days gives a withheld category back: the cascade
  # stops there, the other categories keep their rows and their whole
  # figures, and the report withholds the Access share too, whose count is
  # the withheld row's substance-days.
  x <- make_row_test_ds(1:13,
                        birth_weights = c(rep(700L, 5), rep(1200L, 5), rep(300L, 3)))
  x$substanceDays <- make_test_substance_days(
    rep(14L + 0:12L, times = 4L),
    substance_code = rep(c("J01CA04", "J01XA02", "J01DI03", "J01CF04"),
                         each = 13L),
    days = c(c(20L, 10L, 10L, 10L, 10L, 6L, 6L, 4L, 2L, 2L, 10L, 10L, 10L),
             c(15L, 10L, 10L, 10L, 5L, 30L, 10L, 0L, 0L, 0L, 10L, 10L, 10L),
             c(15L, 10L, 10L, 10L, 5L, 6L, 6L, 4L, 2L, 2L, 10L, 10L, 10L),
             c(8L, 5L, 5L, 5L, 3L, 15L, 10L, 5L, 5L, 5L, 5L, 5L, 5L)))
  counts <- c("500–999 g" = FALSE, "1000–1499 g" = FALSE)
  access <- neoipcr:::.unit_withheld_decisions(x, "birth_weight", "a", counts)
  reserve <- neoipcr:::.unit_withheld_decisions(x, "birth_weight", "r", counts)
  nc <- neoipcr:::.unit_withheld_decisions(x, "birth_weight", "nc", counts)
  expect_equal(unname(as.logical(access$exposure)), c(FALSE, TRUE))
  expect_equal(unname(as.logical(access$whole)), c(FALSE, FALSE))
  expect_equal(unname(as.logical(reserve$exposure)), c(FALSE, FALSE))
  expect_equal(unname(as.logical(reserve$whole)), c(FALSE, FALSE))
  expect_equal(unname(as.logical(nc$whole)), c(FALSE, FALSE))
  expect_equal(unname(as.logical(access$access_share)), c(FALSE, TRUE))
})

test_that("a department the dataset's own options drop stands in no exposed side", {
  # Department 13's stay ends on the 27th of January, past the bound the
  # dataset's own options serve, and its patient holds 5 known CVC days:
  # the exposed-patients denominators are cut from the same whole the rate
  # denominators are, so the department stands in the rest of neither.
  x <- make_row_test_ds(1:13,
                        birth_weights = c(rep(700L, 5), rep(1200L, 5),
                                          rep(300L, 3)),
                        end_data_overrides = list(
                          cvc_days = c(rep(0L, 12), 5L)))
  x$metadata$dataset_options$surveillance_end_to <- as.Date("2024-01-26")
  exposed <- neoipcr:::.exposure_by_department(x, "birth_weight")
  rest <- exposed[exposed$part == "rest", ]
  expect_false(13L %in% rest$enrollment_department_key)
  expect_identical(sort(unique(as.integer(rest$enrollment_department_key))),
                   1:12)
})

test_that("the exposure answer keeps the further rows the whole answer chose", {
  # The whole and the exposure answers describe one division, and
  # API-DESIGN.md §13.11.2 seeds the exposure answer from the whole one's
  # decisions, so a member whose rows a report withholds prints no exposure
  # figure there either. The 500–999 g counts stand withheld over the
  # two-department rest, whose invasive days stand nowhere else;
  # 500–999 g withholds the non-invasive days over their two departments
  # and the invasive rows as their further row, and 1000–1499 g withholds
  # the non-invasive days as the printed member with fewest days beside the
  # withheld support, the invasive rows following by the joint rule, which
  # draws in the report their days stand in while the rest holds none.
  # Seeded from its own decision alone, the exposure pass would leave the
  # 1000–1499 g non-invasive rows printing while their whole rows stand
  # withheld, and the §13.6 block figures would show for a report whose
  # whole figures do not.
  x <- make_row_test_ds(1:12,
                        birth_weights = c(rep(700L, 5), rep(1200L, 5), rep(300L, 2)),
                        end_data_overrides = list(
                          inv_days = c(20L, 20L, 20L, 20L, 20L,
                                       5L, 5L, 5L, 5L, 5L, 0L, 0L),
                          niv_days = c(2L, 2L, 2L, 2L, 2L,
                                       3L, 3L, 3L, 3L, 3L, 2L, 2L),
                          vs_days = c(22L, 22L, 22L, 22L, 22L,
                                      8L, 8L, 8L, 8L, 8L, 2L, 2L)))
  counts <- c("500–999 g" = TRUE, "1000–1499 g" = FALSE)
  vs <- neoipcr:::.unit_withheld_decisions(x, "birth_weight", "vs", counts)
  inv <- neoipcr:::.unit_withheld_decisions(x, "birth_weight", "inv", counts)
  niv <- neoipcr:::.unit_withheld_decisions(x, "birth_weight", "niv", counts)
  expect_equal(unname(as.logical(vs$whole)), c(FALSE, TRUE))
  expect_equal(unname(as.logical(vs$exposure)), c(TRUE, TRUE))
  expect_equal(unname(as.logical(inv$whole)), c(TRUE, TRUE))
  expect_equal(unname(as.logical(inv$exposure)), c(TRUE, TRUE))
  expect_equal(unname(as.logical(niv$whole)), c(TRUE, TRUE))
  expect_equal(unname(as.logical(niv$exposure)), c(TRUE, TRUE))
})

test_that("the family rule takes the exposure answer by the exposed patients' side where the days' side meets", {
  # The exposure answer of the joint rule stands on both populations it
  # prints (API-DESIGN.md §13.11.2). Here 500–999 g concentrates eight
  # patients with one invasive-ventilation day each in one department and
  # four with ten days in four more: the side of the days over the rest's
  # 30 days in three departments meets the pooled rule, while the side of
  # the exposed patients — the eight of that one department, four beside,
  # and three of the rest, 15 together, more than half of them one
  # department's — falls short of it, so the exposure answer draws in
  # 1000–1499 g as well. The whole answer, which stands on the days alone,
  # prints on.
  x <- make_row_test_ds(
    departments = 1:13,
    patients_per_department = c(8L, rep(1L, 4L), rep(1L, 5L), rep(1L, 3L)),
    birth_weights = c(rep(700L, 8), rep(700L, 4), rep(1200L, 5), rep(300L, 3)),
    days = rep(60L, 20L),
    end_data_overrides = list(
      inv_days = c(rep(1L, 8), rep(10L, 4), rep(10L, 5), rep(30L, 3))))
  den <- neoipcr:::.division_denominators(x, "birth_weight")
  exposed <- neoipcr:::.exposure_by_department(x, "birth_weight")
  parts <- c("500–999 g", "1000–1499 g")
  withheld <- c("500–999 g" = TRUE, "1000–1499 g" = FALSE)
  expect_equal(unname(as.logical(neoipcr:::.family_joint_rule(
    den, exposed, parts, withheld, "inv", "exposure"))), c(TRUE, TRUE))
  expect_equal(unname(as.logical(neoipcr:::.family_joint_rule(
    den, exposed, parts, withheld, "inv", "whole"))), c(TRUE, FALSE))
})

test_that("the family rule ranks both choices by the days the stays state, a blank leaving its own stay alone", {
  # Department 2's stay with the blank invasive-ventilation field leaves the
  # days of that department's other stay, 40, standing: 500–999 g stands on 90
  # days over four departments, 1000–1499 g on 60 over three. The rest's 10 days
  # over two departments meet the rule nowhere, and either class report would
  # complete the side; both answers withhold the smaller, 1000–1499 g
  # (API-DESIGN.md §13.11.2). Without department 2's 40 days, 500–999 g would
  # be the smaller, with 50.
  x <- make_row_test_ds(
    departments = 1:12,
    patients_per_department = c(1L, 2L, 1L, 1L, 1L, 1L, 1L, 0L, 0L, 0L, 1L, 1L),
    birth_weights = c(rep(700L, 5), rep(1200L, 3), rep(300L, 2)),
    days = rep(60L, 10L),
    end_data_overrides = list(
      inv_days = c(30L, NA_integer_, 40L, 10L, 10L, 20L, 20L, 20L, 5L, 5L)))
  den <- neoipcr:::.division_denominators(x, "birth_weight")
  exposed <- neoipcr:::.exposure_by_department(x, "birth_weight")
  parts <- c("500–999 g", "1000–1499 g")
  withheld <- c("500–999 g" = FALSE, "1000–1499 g" = FALSE)
  expect_equal(unname(as.logical(neoipcr:::.family_joint_rule(
    den, exposed, parts, withheld, "inv", "exposure"))), c(FALSE, TRUE))
  expect_equal(unname(as.logical(neoipcr:::.family_joint_rule(
    den, exposed, parts, withheld, "inv", "whole"))), c(FALSE, TRUE))
})

test_that("a printed member with no day holds the further rows to a member with days", {
  # A report prints a member's none wherever it holds no day of it, so the
  # shown none stands among the printed when the further rows run — but
  # nothing beside a none gives a withheld row back, and the further row is
  # always a member holding a day in the report that takes it. The
  # non-invasive days fall in both reports, over two departments in
  # 500–999 g and drawn into 1000–1499 g by the joint rule, and their
  # further row shared among the reports is the support, the one member
  # holding a day in both: 500–999 g withholds the support's 170 days
  # beside the withheld non-invasive 70, whose sum the two printed rows
  # would give back, and 1000–1499 g withholds alike, leaving the invasive
  # none to print alone.
  x <- make_row_test_ds(1:13,
                        birth_weights = c(rep(700L, 5), rep(1200L, 5), rep(300L, 3)),
                        end_data_overrides = list(
                          inv_days = c(20L, 20L, 20L, 20L, 20L,
                                       0L, 0L, 0L, 0L, 0L, 0L, 0L, 0L),
                          niv_days = c(40L, 30L, 0L, 0L, 0L,
                                       30L, 15L, 15L, 0L, 0L, 0L, 0L, 0L),
                          vs_days = c(60L, 50L, 20L, 20L, 20L,
                                      30L, 15L, 15L, 0L, 0L, 0L, 0L, 0L)))
  counts <- c("500–999 g" = FALSE, "1000–1499 g" = FALSE)
  vs <- neoipcr:::.unit_withheld_decisions(x, "birth_weight", "vs", counts)
  inv <- neoipcr:::.unit_withheld_decisions(x, "birth_weight", "inv", counts)
  niv <- neoipcr:::.unit_withheld_decisions(x, "birth_weight", "niv", counts)
  expect_equal(unname(as.logical(vs$whole)), c(TRUE, TRUE))
  expect_equal(unname(as.logical(vs$exposure)), c(TRUE, TRUE))
  expect_equal(unname(as.logical(inv$whole)), c(FALSE, FALSE))
  expect_equal(unname(as.logical(inv$exposure)), c(FALSE, FALSE))
  expect_equal(unname(as.logical(niv$whole)), c(TRUE, TRUE))
  expect_equal(unname(as.logical(niv$exposure)), c(TRUE, TRUE))
})

test_that("the joint rule holds a family's further rows to a fixed point", {
  # API-DESIGN.md §13.11.2 lets no report stand as the only one withholding
  # a row while another holds a denominator of it, and a family's further
  # rows are held to that: the rules run on from what they drew in until
  # neither changes a decision. The cascade takes the invasive rows as the
  # non-invasive days' further row in 1000–1499 g; the rest holds no
  # invasive day, so the joint rule draws 500–999 g in too, and there the
  # cascade takes the non-invasive days, the printed member with fewest
  # days, as the further row of the invasive rows now withheld in every
  # report — leaving the support printed alone in both.
  x <- make_row_test_ds(1:13,
                        birth_weights = c(rep(700L, 5), rep(1200L, 5), rep(300L, 3)),
                        end_data_overrides = list(
                          inv_days = c(10L, 10L, 5L, 5L, 5L,
                                       8L, 8L, 8L, 20L, 20L, 0L, 0L, 0L),
                          niv_days = c(10L, 8L, 7L, 6L, 5L,
                                       30L, 20L, 0L, 0L, 0L, 5L, 5L, 5L),
                          vs_days = c(20L, 18L, 12L, 11L, 10L,
                                      38L, 28L, 8L, 20L, 20L, 10L, 10L, 10L)))
  counts <- c("500–999 g" = FALSE, "1000–1499 g" = FALSE)
  vs <- neoipcr:::.unit_withheld_decisions(x, "birth_weight", "vs", counts)
  inv <- neoipcr:::.unit_withheld_decisions(x, "birth_weight", "inv", counts)
  niv <- neoipcr:::.unit_withheld_decisions(x, "birth_weight", "niv", counts)
  expect_equal(unname(as.logical(vs$whole)), c(FALSE, FALSE))
  expect_equal(unname(as.logical(vs$exposure)), c(FALSE, FALSE))
  expect_equal(unname(as.logical(inv$whole)), c(TRUE, TRUE))
  expect_equal(unname(as.logical(inv$exposure)), c(TRUE, TRUE))
  expect_equal(unname(as.logical(niv$whole)), c(TRUE, TRUE))
  expect_equal(unname(as.logical(niv$exposure)), c(TRUE, TRUE))
})

test_that("a report that withholds every category with days withholds the Access share", {
  # The share's count is the Access row's substance-days, the categories'
  # days standing beside it, so where a report withholds every category
  # holding a day and theirs together meet the rule nowhere, the share
  # stands on exactly those withheld days and falls with them
  # (API-DESIGN.md §13.11.2). The Watch, Reserve, and not-classified days
  # of 1000–1499 g stand in the same two departments and fall to the
  # department rule, and the Access row holds no day, so it prints its none
  # in both reports.
  x <- make_row_test_ds(1:13,
                        birth_weights = c(rep(700L, 5), rep(1200L, 5), rep(300L, 3)))
  x$substanceDays <- make_test_substance_days(
    rep(14L + 0:12L, times = 4L),
    substance_code = rep(c("J01CA04", "J01XA02", "J01DI03", "J01CF04"),
                         each = 13L),
    days = c(rep(0L, 13),
             c(0L, 0L, 0L, 0L, 0L, 10L, 10L, 0L, 0L, 0L, 0L, 0L, 0L),
             c(0L, 0L, 0L, 0L, 0L, 8L, 8L, 0L, 0L, 0L, 0L, 0L, 0L),
             c(0L, 0L, 0L, 0L, 0L, 6L, 6L, 0L, 0L, 0L, 0L, 0L, 0L)))
  counts <- c("500–999 g" = FALSE, "1000–1499 g" = FALSE)
  access <- neoipcr:::.unit_withheld_decisions(x, "birth_weight", "a", counts)
  watch <- neoipcr:::.unit_withheld_decisions(x, "birth_weight", "w", counts)
  reserve <- neoipcr:::.unit_withheld_decisions(x, "birth_weight", "r", counts)
  not_classified <- neoipcr:::.unit_withheld_decisions(
    x, "birth_weight", "nc", counts)
  expect_equal(unname(as.logical(access$whole)), c(FALSE, FALSE))
  expect_equal(unname(as.logical(access$exposure)), c(FALSE, FALSE))
  expect_equal(unname(as.logical(watch$whole)), c(FALSE, TRUE))
  expect_equal(unname(as.logical(reserve$whole)), c(FALSE, TRUE))
  expect_equal(unname(as.logical(not_classified$whole)), c(FALSE, TRUE))
  expect_equal(unname(as.logical(access$access_share)), c(FALSE, TRUE))
  expect_equal(unname(as.logical(watch$access_share)), c(FALSE, TRUE))
})

test_that("a lone withheld category whose days fail the rule withholds the share", {
  # The Watch days are the only days the 1000–1499 g report holds, and
  # their 50 over three departments, one of them more than half, meet the
  # rule nowhere: every category
  # with days stands withheld, the Access row's none is not a day holding,
  # and the share's count is exactly the Watch days it gives back — so the
  # share falls with them (API-DESIGN.md §13.11.2).
  x <- make_row_test_ds(1:13,
                        birth_weights = c(rep(700L, 5), rep(1200L, 5), rep(300L, 3)))
  x$substanceDays <- make_test_substance_days(
    rep(14L + 0:12L, times = 4L),
    substance_code = rep(c("J01CA04", "J01XA02", "J01DI03", "J01CF04"),
                         each = 13L),
    days = c(rep(0L, 13),
             c(0L, 0L, 0L, 0L, 0L, 30L, 10L, 10L, 0L, 0L, 0L, 0L, 0L),
             rep(0L, 13), rep(0L, 13)))
  counts <- c("500–999 g" = FALSE, "1000–1499 g" = FALSE)
  access <- neoipcr:::.unit_withheld_decisions(x, "birth_weight", "a", counts)
  watch <- neoipcr:::.unit_withheld_decisions(x, "birth_weight", "w", counts)
  expect_equal(unname(as.logical(watch$whole)), c(FALSE, TRUE))
  expect_equal(unname(as.logical(access$access_share)), c(FALSE, TRUE))
})

test_that("categories withheld together on a side that meets the rule keep the share printed", {
  # The boundary the case above turns on: each category falls to the
  # department rule alone — the Watch and the Reserve days over two
  # departments each, the not-classified over one — but their days pooled
  # over five departments meet it, so the share stands on that side and
  # prints (API-DESIGN.md §13.11.2).
  x <- make_row_test_ds(1:13,
                        birth_weights = c(rep(700L, 5), rep(1200L, 5), rep(300L, 3)))
  x$substanceDays <- make_test_substance_days(
    rep(14L + 0:12L, times = 4L),
    substance_code = rep(c("J01CA04", "J01XA02", "J01DI03", "J01CF04"),
                         each = 13L),
    days = c(rep(0L, 13),
             c(0L, 0L, 0L, 0L, 0L, 30L, 10L, 0L, 0L, 0L, 0L, 0L, 0L),
             c(0L, 0L, 0L, 0L, 0L, 0L, 0L, 30L, 10L, 0L, 0L, 0L, 0L),
             c(0L, 0L, 0L, 0L, 0L, 0L, 0L, 0L, 0L, 30L, 0L, 0L, 0L)))
  counts <- c("500–999 g" = FALSE, "1000–1499 g" = FALSE)
  access <- neoipcr:::.unit_withheld_decisions(x, "birth_weight", "a", counts)
  watch <- neoipcr:::.unit_withheld_decisions(x, "birth_weight", "w", counts)
  reserve <- neoipcr:::.unit_withheld_decisions(x, "birth_weight", "r", counts)
  not_classified <- neoipcr:::.unit_withheld_decisions(
    x, "birth_weight", "nc", counts)
  expect_equal(unname(as.logical(watch$whole)), c(FALSE, TRUE))
  expect_equal(unname(as.logical(reserve$whole)), c(FALSE, TRUE))
  expect_equal(unname(as.logical(not_classified$whole)), c(FALSE, TRUE))
  expect_equal(unname(as.logical(access$access_share)), c(FALSE, FALSE))
})

test_that("the share follows the whole answer's Access row over a printing exposure row", {
  # The 500–999 g counts stand withheld, which carries into every category
  # row there and the share; in 1000–1499 g the Watch days fall to the
  # department rule, and the cascade takes the Access rows as their further
  # row on the whole figures, while the exposure answer prints the Access
  # rows. API-DESIGN.md §13.11.2 decides the share from the whole answer's
  # Access row, so the report withholds the share although its exposure row
  # prints; were the share decided from the exposure answer alone, it would
  # print over the withheld Access rows.
  x <- make_row_test_ds(1:13,
                        birth_weights = c(rep(700L, 5), rep(1200L, 5), rep(300L, 3)))
  x$substanceDays <- make_test_substance_days(
    rep(14L + 0:12L, times = 4L),
    substance_code = rep(c("J01CA04", "J01XA02", "J01DI03", "J01CF04"),
                         each = 13L),
    days = c(c(rep(10L, 5), rep(3L, 5), rep(10L, 3)),
             c(rep(10L, 5), 10L, 10L, 0L, 0L, 0L, rep(10L, 3)),
             c(rep(10L, 5), rep(20L, 5), rep(10L, 3)),
             c(rep(10L, 5), rep(5L, 5), rep(0L, 3))))
  counts <- c("500–999 g" = TRUE, "1000–1499 g" = FALSE)
  access <- neoipcr:::.unit_withheld_decisions(x, "birth_weight", "a", counts)
  watch <- neoipcr:::.unit_withheld_decisions(x, "birth_weight", "w", counts)
  reserve <- neoipcr:::.unit_withheld_decisions(x, "birth_weight", "r", counts)
  not_classified <- neoipcr:::.unit_withheld_decisions(
    x, "birth_weight", "nc", counts)
  expect_equal(unname(as.logical(access$whole)), c(FALSE, TRUE))
  expect_equal(unname(as.logical(access$exposure)), c(TRUE, FALSE))
  expect_equal(unname(as.logical(access$access_share)), c(TRUE, TRUE))
  expect_equal(unname(as.logical(watch$access_share)), c(TRUE, TRUE))
  expect_equal(unname(as.logical(watch$whole)), c(FALSE, TRUE))
  expect_equal(unname(as.logical(watch$exposure)), c(TRUE, TRUE))
  expect_equal(unname(as.logical(reserve$exposure)), c(TRUE, FALSE))
  expect_equal(unname(as.logical(not_classified$exposure)), c(TRUE, TRUE))
})

test_that("the share withheld in one report alone draws the other report's share in", {
  # §13.11.2 holds the withheld share to the joint rule as a further row:
  # the 1000–1499 g report withholds the Access row, whose days fail the rule,
  # and its counts, so its share falls, while the 500–999 g report prints a
  # share whose denominator holds days and the rest holds none. A report
  # withholding a row is never the only one not printing it where another part
  # has a denominator of it and the rest holds none, so the joint rule draws
  # the 500–999 g share in too. Watch stands printed in both reports' whole
  # answer: the rule draws in the share alone; in their exposure answer its
  # days stand withheld in both, carried into the 1000–1499 g report by its
  # counts and drawn into the other by the never-alone clause over those rows.
  x <- make_row_test_ds(1:13,
                        birth_weights = c(rep(700L, 5), rep(1200L, 5), rep(300L, 3)))
  x$substanceDays <- make_test_substance_days(
    rep(14L + 0:12L, times = 4L),
    substance_code = rep(c("J01CA04", "J01XA02", "J01DI03", "J01CF04"),
                         each = 13L),
    days = c(c(rep(0L, 5), 30L, 10L, 10L, 0L, 0L, rep(0L, 3)),
             c(rep(10L, 10), rep(0L, 3)),
             rep(0L, 13), rep(0L, 13)))
  counts <- c("500–999 g" = FALSE, "1000–1499 g" = TRUE)
  access <- neoipcr:::.unit_withheld_decisions(x, "birth_weight", "a", counts)
  watch <- neoipcr:::.unit_withheld_decisions(x, "birth_weight", "w", counts)
  expect_equal(unname(as.logical(access$whole)), c(FALSE, TRUE))
  expect_equal(unname(as.logical(watch$whole)), c(FALSE, FALSE))
  expect_equal(unname(as.logical(watch$exposure)), c(TRUE, TRUE))
  expect_equal(unname(as.logical(access$access_share)), c(TRUE, TRUE))
})

test_that("the further row in one report is the printed member with a day, not the one shown as none", {
  # Where a member falls to its own rule in one report alone, that report
  # picks its further row itself, with no shared row to take it from, and
  # the pick is among the printed members holding a day: a member shown as
  # none gives nothing of the withheld row back. The non-invasive rows are
  # short of exposed patients in 1000–1499 g, three in one department and
  # one in each of two others, while their days of 10, 10, and 5 stand, and
  # the shortfall withholds both answers there; the rest and the other
  # report hold no non-invasive day, so the row stands withheld in that
  # report alone. The invasive rows show no day there, the support prints
  # days of its own — the import derives them from the members' days —
  # and the cascade takes the support as the further row. The support and
  # the invasive rows print in 500–999 g: the taking is local to the
  # report that made it.
  x <- make_row_test_ds(1:13,
                        birth_weights = c(rep(700L, 5), rep(1200L, 5), rep(300L, 3)),
                        patients_per_department = c(1L, 1L, 1L, 1L, 1L, 3L,
                                                    1L, 1L, 1L, 1L, 1L, 1L, 1L),
                        end_data_overrides = list(
                          inv_days = c(10L, 10L, 10L, 0L, 0L,
                                       0L, 0L, 0L, 0L, 0L, 0L, 0L,
                                       5L, 5L, 5L),
                          niv_days = c(0L, 0L, 0L, 0L, 0L,
                                       4L, 3L, 3L, 10L, 5L, 0L, 0L,
                                       0L, 0L, 0L),
                          vs_days = c(10L, 10L, 10L, 0L, 0L,
                                      4L, 3L, 3L, 10L, 5L, 0L, 0L,
                                      5L, 5L, 5L)))
  counts <- c("500–999 g" = FALSE, "1000–1499 g" = FALSE)
  vs <- neoipcr:::.unit_withheld_decisions(x, "birth_weight", "vs", counts)
  inv <- neoipcr:::.unit_withheld_decisions(x, "birth_weight", "inv", counts)
  niv <- neoipcr:::.unit_withheld_decisions(x, "birth_weight", "niv", counts)
  expect_equal(unname(as.logical(vs$whole)), c(FALSE, TRUE))
  expect_equal(unname(as.logical(vs$exposure)), c(FALSE, TRUE))
  expect_equal(unname(as.logical(inv$whole)), c(FALSE, FALSE))
  expect_equal(unname(as.logical(inv$exposure)), c(FALSE, FALSE))
  expect_equal(unname(as.logical(niv$whole)), c(FALSE, TRUE))
  expect_equal(unname(as.logical(niv$exposure)), c(FALSE, TRUE))
})
