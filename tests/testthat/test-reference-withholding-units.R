# The §13.11.2 rule of one device, the ventilatory support, or an exposure
# factor: a report withholds every figure of it where its departments with
# days of it, or those with patients exposed to it, fall short of the pooled
# rule of §13.10.4 — the days read as the usage-density and device-associated
# tables read them, a blank leaving the department out, and the exposed
# patients as the exposed-patients table reads them, over known days — and
# the parts that print it not, the rest always among them, must meet that
# rule together; the counts of a report carry into its exposed-patients rows
# and seed the choice, which runs once by the unit's days. The engine answers
# per part, the whole unit and the exposed-patients rows apart. Departments
# 1–5 stand in 500–999 g, 6–10 in 1000–1499 g, and 11–13 in the rest.
test_that("the exposed-patients denominator counts known days over a blank, as that table reads them", {
  # Department 1's second stay leaves cvc_days blank; get_patient_exposure_days
  # adds none of that stay, so the department holds its first stay's 8 known
  # days and one exposed patient — while the same blank leaves the whole
  # department out of the plain day sums the device tables read, as the blank
  # unit day field test in the cascade file pins.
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

test_that("a blank day leaves its department out of the unit's days, which can withhold the unit", {
  # The 500–999 g days read 30 and 20: department 3's stay with the blank
  # leaves its 15 out of the department's total, as the device tables read
  # them, so the part fails on 2 departments although its exposed patients,
  # read over known days, stand at 3 and pass.
  x <- make_row_test_ds(1:13,
                        birth_weights = c(rep(700L, 5), rep(1200L, 5), rep(300L, 3)),
                        patients_per_department = c(1L, 1L, 2L, 1L, 1L,
                                                    rep(1L, 8)),
                        end_data_overrides = list(
                          cvc_days = c(30L, 20L, NA_integer_, 15L, 0L, 0L,
                                       30L, 20L, 15L, 0L, 0L,
                                       10L, 10L, 10L)))
  counts <- neoipcr:::.counts_withheld_decisions(x, "birth_weight")
  decisions <- neoipcr:::.unit_withheld_decisions(
    x, "birth_weight", "cvc", counts)
  expect_equal(unname(as.logical(decisions$whole)), c(TRUE, FALSE))
  expect_equal(unname(as.logical(decisions$exposure)), c(TRUE, FALSE))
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

test_that("a withheld counts report carries into the exposed-patients rows, chosen once by the unit's days", {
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

test_that("the ventilatory support has no exposed-patients rows, so both answers stand alike", {
  # The support's days fail in the 1000–1499 g part on 2 departments, the
  # side draws in the 500–999 g report by its days — and §13.6.2 holds no
  # support rows, so the exposure answer is the whole answer.
  x <- make_row_test_ds(1:13,
                        birth_weights = c(rep(700L, 5), rep(1200L, 5), rep(300L, 3)),
                        end_data_overrides = list(
                          vs_days = c(30L, 20L, 15L, 0L, 0L,
                                      50L, 40L, 0L, 0L, 0L,
                                      0L, 0L, 0L)))
  counts <- neoipcr:::.counts_withheld_decisions(x, "birth_weight")
  decisions <- neoipcr:::.unit_withheld_decisions(
    x, "birth_weight", "vs", counts)
  expect_equal(unname(as.logical(decisions$whole)), c(TRUE, TRUE))
  expect_identical(decisions$exposure, decisions$whole)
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
})

test_that("a department the import's own bounds drop stands in no exposed side", {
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
