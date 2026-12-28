# What a published reference stores of a usage row that stays left (§13.1.6): a
# stay whose form leaves a factor's day count blank leaves that row with its
# patient-days, so the row's days over its figure, taken from the patient-days of
# the table, give the patient-days of the stays that left. Where these come from
# fewer than 5 departments, the figure stands at 1 decimal or not at all.

# Seven departments of 10 patients with 1 stay each, 450 patient-days per
# department. `change` edits the stays before the dataset is built.
left_out_ds <- function(change = identity, n_departments = 7L) {
  n <- 10L * n_departments
  stays <- tibble::tibble(
    patient_key = seq_len(n), department_key = rep(seq_len(n_departments), each = 10L),
    patient_days = rep_len(c(30L, 45L, 60L, 50L, 40L), n),
    cvc_days = rep_len(c(12L, 0L, 9L, 21L, 3L), n),
    pvc_days = rep_len(c(8L, 7L, 0L, 5L, 11L), n),
    inv_days = 2L, niv_days = 5L, ab_days = 4L,
    human_milk_days = rep_len(c(20L, 40L, 55L, 41L, 30L), n),
    kangaroo_care_days = rep_len(c(10L, 5L, 0L, 20L, 12L), n)) |>
    change() |>
    dplyr::mutate(vs_days = .data$inv_days + .data$niv_days)
  make_clustered_calc_test_ds(
    stays, forms = tibble::tibble(event_type_key = "hap", stay = seq_len(n),
                                  dev_ass = rep_len(c("1", "2"), n)))
}
blank <- function(column, stays)
  function(frame) {
    frame[[column]][stays] <- NA_integer_
    frame
  }

figure_columns <- c("pooled", "ci_lower", "ci_upper", "no_interval",
                    "few_departments", "sparse_data", "df_low")
usage_row <- function(ref, factor) {
  row <- ref$usage_density_rate_table
  row <- row[as.character(row$factor) == factor, ]
  expect_equal(nrow(row), 1L, label = factor)
  row
}
contributors_of <- function(ref, row, table = "usage_density_rate_table") {
  entry <- ref$table_contributors
  entry <- entry[entry$table == table & entry$row %in% row, ]
  expect_equal(nrow(entry), 1L, label = row)
  unlist(entry[c("n_departments", "n_patients")], use.names = FALSE)
}
expect_withheld_figure <- function(ref, factor) {
  row <- usage_row(ref, factor)
  expect_true(all(is.na(row[figure_columns])), label = factor)
  for (part in figure_columns)
    expect_true(neoipcr:::withheld_is_withheld(
      ref$withheld, "usage_density_rate_table", part = part,
      keys = c(factor = factor)), label = paste(factor, part))
  expect_identical(contributors_of(ref, factor), c(NA_integer_, NA_integer_))
}

test_that("a department that leaves a factor blank on every form gives its patient-days to no reader", {
  ds <- left_out_ds(blank("kangaroo_care_days", 21:30), n_departments = 16L)
  ref <- calculate_reference_data(ds, use_cache = FALSE)
  expect_withheld_figure(ref, "kangaroo_care")
  # Its days and its quartiles stand, the other 15 departments' alone.
  row <- usage_row(ref, "kangaroo_care")
  expect_equal(row$n, 15L * 94L)
  expect_equal(row$quartile_departments, 15L)
  expect_equal(row$q2, round(94 / 450 * 100, 1))
  # The other rows stand as calculated.
  expect_equal(usage_row(ref, "cvc")$pooled, 20)
  expect_equal(contributors_of(ref, "cvc"), c(16L, 160L))
  # The calculation without the withholding shows what the figure would tell: 450
  # of 7,200 patient-days, and 10 of 160 patients.
  bare <- calculate_unwithheld_reference_data(ds, use_cache = FALSE)
  told <- usage_row(bare, "kangaroo_care")
  expect_equal(7200 - told$n / told$pooled * 100, 450)
  expect_equal(contributors_of(bare, "kangaroo_care"), c(15L, 150L))
  # Neither a file nor a benchmark holds the figure.
  file <- withr::local_tempfile(fileext = ".json")
  write_json(ref, file)
  written <- jsonlite::read_json(file, simplifyVector = TRUE)
  written <- written$usage_density_rate_table
  expect_true(is.na(written$pooled[written$factor == "kangaroo_care"]))
  own <- calculate_department_data(left_out_ds(n_departments = 1L),
                                   use_cache = FALSE)
  joined <- get_benchmark_data(own = own, ref = ref)$usage_density_rate_table
  joined <- joined[as.character(joined$factor) == "kangaroo_care", ]
  expect_true(is.na(joined$pooled_ref))
  expect_true(is.na(joined$ci_upper_ref))
  expect_equal(joined$n_ref, 1410L)
  expect_equal(joined$q2_ref, 20.9)
})

test_that("stays that 5 departments left blank leave the row as calculated", {
  ref <- calculate_reference_data(
    left_out_ds(blank("kangaroo_care_days", c(1L, 11L, 21L, 31L, 41L))),
    use_cache = FALSE)
  # Five stays of 30 patient-days and 10 days of the factor.
  expect_equal(usage_row(ref, "kangaroo_care")$pooled, 608 / 3000 * 100)
  expect_equal(contributors_of(ref, "kangaroo_care"), c(7L, 65L))
  # Withheld are the resistance categories alone, which no infectious agent of
  # the fixture has.
  expect_identical(unique(ref$withheld$key_column), "abr")
})

test_that("a figure stands at 1 decimal with its interval and its flag, beside 1 stay left out of a department and not beside 2 of the same", {
  # Ten departments of 20 stays of 50 patient-days, 18 with 1 and 2 with 2 days
  # of probiotics. One stay of 1 day is blank: 219 days over 9,950 patient-days
  # are 2.201 per 100 and over all 10,000 2.19, both 2.2, which 219 days give
  # over 9,734 patient-days or more, so that 1 decimal could hide up to 266 of
  # the 10,000.
  of_blank <- function(blanks, ...) {
    stays <- tibble::tibble(
      patient_key = 1:200, department_key = rep(1:10, each = 20L),
      patient_days = 50L, probiotic_days = rep(rep(1:2, c(18L, 2L)), 10))
    stays$probiotic_days[blanks] <- NA
    calculate_reference_data(make_clustered_calc_test_ds(stays),
                             use_cache = FALSE, ...)
  }
  ref <- of_blank(1L)
  row <- usage_row(ref, "probiotic")
  expect_identical(row$pooled, 2.2)
  expect_equal(row$n, 219L)
  # The interval of 219 days over the 10,000 patient-days, 1.871 to 2.547, with
  # the design effect that the 7 steps of §13.1.4 give over the departments
  # (1.3322), both quantiles of the beta distribution.
  expect_equal(c(row$ci_lower, row$ci_upper), c(1.8, 2.6))
  expect_false(row$no_interval)
  # The number of patients would tell of the 1 that is missing.
  expect_identical(contributors_of(ref, "probiotic"),
                   c(NA_integer_, NA_integer_))
  expect_false(neoipcr:::withheld_is_withheld(
    ref$withheld, "usage_density_rate_table", part = "pooled",
    keys = c(factor = "probiotic")))
  # Its flag tests the threshold of the calculation: the 219 days are 164
  # effective ones.
  expect_false(row$sparse_data)
  expect_true(usage_row(of_blank(1L, sparse_threshold = 200L),
                        "probiotic")$sparse_data)
  # Two stays of 1 department have 100 patient-days, which no figure hides,
  # whatever its own decimal leaves open.
  expect_withheld_figure(of_blank(1:2), "probiotic")
  # One stay in each of 4 departments has 50 of its own, and the figure stands:
  # 216 days over all 10,000 patient-days, 2.16, where the row's own 9,800 give
  # 2.204.
  four <- of_blank(c(1L, 21L, 41L, 61L))
  expect_identical(usage_row(four, "probiotic")$pooled, 2.2)
  expect_identical(contributors_of(four, "probiotic"),
                   c(NA_integer_, NA_integer_))
  # With 3 days for 1, 4 for 2, and 90 patient-days for each blank stay, the
  # figure and both limits lie below those over the row's own patient-days: 598
  # days over all 10,160 are 5.89 with the limits 5.37 and 6.44, and over the
  # row's own 9,800 they would be 6.10 with 5.57 and 6.67.
  stays <- tibble::tibble(
    patient_key = 1:200, department_key = rep(1:10, each = 20L),
    patient_days = 50L, probiotic_days = rep(rep(3:4, c(19L, 1L)), 10))
  stays[c(1L, 21L, 41L, 61L), c("patient_days", "probiotic_days")] <-
    list(90L, NA_integer_)
  row <- usage_row(calculate_reference_data(make_clustered_calc_test_ds(stays),
                                            use_cache = FALSE), "probiotic")
  expect_equal(c(row$pooled, row$ci_lower, row$ci_upper), c(5.9, 5.3, 6.5))

  # The limits rest on the table's patient-days. Of 3,005 days, 10 of the 10,013
  # patient-days are left out: 30.0 per 100 over both numbers, but the lower
  # limit is 28.98 over all and 29.01 over the row's own 10,003, which would
  # stand as 29.0 and so tell of them. The flag takes the threshold it is given:
  # 2,256 effective days are few beside 3,000.
  stays <- list(stay = 1:11, department = c(1:10, 10L),
                patient_days = c(1003, rep(1000, 9), 10),
                days = cbind(cvc = c(305, rep(300, 9), NA)))
  figure <- neoipcr:::.rounded_usage_figure(stays, "cvc", 16)
  expect_equal(c(figure$pooled, figure$ci_lower, figure$ci_upper),
               c(30, 28.9, 31.1))
  expect_false(figure$sparse_data)
  expect_true(neoipcr:::.rounded_usage_figure(stays, "cvc", 3000)$sparse_data)
})

test_that("a figure of 0.0 keeps its interval and its flags", {
  # Eight of 9 departments of 200 stays of 40 patient-days have 4 days of
  # kangaroo care each, and 1 stay of the ninth is blank: 32 days over 72,000
  # patient-days, 0.044 per 100, with the limits 0.028 and 0.067 at the design
  # effect 1.3843 of the 7 steps of §13.1.4.
  given <- function(departments, threshold = 16L) {
    stays <- tibble::tibble(
      patient_key = 1:1800, department_key = rep(1:9, each = 200L),
      patient_days = 40L, kangaroo_care_days = 0L)
    stays$kangaroo_care_days[(seq_len(departments) - 1L) * 200L + 1L] <- 4L
    stays$kangaroo_care_days[[1800L]] <- NA
    if (departments < 5L)
      stays$kangaroo_care_days[stays$department_key > departments] <- NA
    neoipcr:::.rounded_usage_figure(
      list(stay = stays$patient_key, department = stays$department_key,
           patient_days = stays$patient_days,
           days = cbind(kangaroo_care = stays$kangaroo_care_days)),
      "kangaroo_care", threshold)
  }
  eight <- given(8L)
  expect_equal(c(eight$pooled, eight$ci_lower, eight$ci_upper), c(0, 0, 0.1))
  expect_false(eight$no_interval)
  expect_false(eight$few_departments)
  expect_false(eight$sparse_data)
  # From 3 departments the row lacks its interval for their number.
  three <- given(3L)
  expect_true(three$no_interval)
  expect_true(three$few_departments)
})

# The patient-days left out of a row that the stored figure at 1 decimal allows
# beside the row's days and the table's patient-days: every number is tried.
possible_left_out <- function(days, table_days, figure) {
  tried <- 0:(table_days - days)
  tried[abs(round(days / (table_days - tried) * 100, 1) - figure) < 1e-9]
}

test_that("a figure stands at 1 decimal where this hides 100 patient-days and each department leaves out fewer", {
  withr::local_seed(20261224)
  seen <- c(calculated = 0L, rounded = 0L, withheld = 0L)
  several <- 0L
  for (network in 1:150) {
    # The smallest networks have about 8,000 patient-days.
    n <- sample(c(170L, 300L, 1500L), 1L)
    share <- sample(c(0.003, 0.02, 0.1, 0.5, 0.9), 1L) *
      stats::runif(1L, 0.8, 1.1)
    patient_days <- sample(5:90, n, replace = TRUE)
    days <- stats::rbinom(n, patient_days, share)
    departments <- sample.int(9L, n, replace = TRUE)
    gone <- which(departments <= sample.int(7L, 1L) &
                    stats::runif(n) <
                      sample(c(0.002, 0.01, 1), 1L, prob = c(1, 2, 1)))
    days[gone] <- NA
    of_few <- length(gone) > 0L && length(unique(departments[gone])) < 5L
    figures <- matrix(0, n, 4L,
                      dimnames = list(NULL, c("cvc", "vs", "inv", "niv")))
    figures[, "cvc"] <- days
    stored <- neoipcr:::.usage_row_storage(list(
      stay = seq_len(n), department = departments,
      patient_days = patient_days, days = figures))
    stored <- stored[stored$factor == "cvc", ]
    seen[[stored$figure]] <- seen[[stored$figure]] + 1L
    expect_identical(stored$contributors, !of_few)
    if (!of_few) {
      expect_identical(stored$figure, "calculated")
      next
    }
    known <- !is.na(days)
    total <- sum(days[known])
    if (total == 0) {
      expect_identical(stored$figure, "calculated")
      next
    }
    figure <- round(total / sum(patient_days) * 100, 1)
    open <- possible_left_out(total, sum(patient_days), figure)
    by_department <- tapply(patient_days[!known], departments[!known], sum)
    hidden <- max(open) >= 100 && all(by_department < 100) &&
      sum(patient_days) >= 8000
    expect_identical(stored$figure, if (hidden) "rounded" else "withheld",
                     label = paste(network, max(open), "open"))
    # A figure that stands is also that of the row's own patient-days, or no
    # more than 0.4 below it where several departments' stays are left out,
    # which have no more than 5 in 100 of the table's patient-days.
    if (hidden) {
      expect_lte(sum(by_department), 0.05 * sum(patient_days))
      own <- round(total / sum(patient_days[known]) * 100, 1)
      if (sum(by_department) < 100)
        expect_equal(own, figure)
      else
        expect_true(own - figure > -0.01 && own - figure < 0.41,
                    label = paste(network, own, "stored as", figure))
      several <- several + (sum(by_department) >= 100)
    }
  }
  # Every way of storing a figure has been tried, and figures that stand where
  # several departments leave out 100 patient-days together.
  expect_true(all(seen >= 5L), label = paste(names(seen), seen, collapse = ", "))
  expect_gte(several, 3L)
})

test_that("a figure stands at 1 decimal only in a table of 8,000 patient-days or more", {
  # Of 160 stays with 1 CVC-day each, 159 state it: 2.0 per 100 patient-days,
  # which hides 243 of the 8,000 or 7,999.
  stored <- function(last_stay) {
    days <- matrix(1, 160L, 4L,
                   dimnames = list(NULL, c("cvc", "vs", "inv", "niv")))
    days[[1L, "cvc"]] <- NA
    neoipcr:::.usage_row_storage(list(
      stay = 1:160, department = rep_len(1:10, 160L),
      patient_days = c(rep(50, 159L), last_stay), days = days))$figure[[1L]]
  }
  expect_identical(stored(50), "rounded")
  expect_identical(stored(49), "withheld")

  # A class's report goes by its own table. Ten departments of 40 stays of 50
  # patient-days have 1 day of probiotics each, a quarter of them at 700 g: 2.0
  # per 100 hides 537 of the 20,000 patient-days and 171 of the class's 5,000.
  stays <- tibble::tibble(
    patient_key = 1:400, department_key = rep(1:10, each = 40L),
    patient_days = 50L, probiotic_days = c(NA, rep(1L, 399L)))
  ds <- make_clustered_calc_test_ds(stays)
  ds$patients$birth_weight <- rep(c(700L, 1200L, 2000L, 2000L), 100L)
  expect_identical(
    usage_row(calculate_reference_data(ds, use_cache = FALSE), "probiotic")$pooled,
    2)
  expect_withheld_figure(
    calculate_reference_data(ds, edition = "500–999 g", use_cache = FALSE),
    "probiotic")
})

test_that("a figure stands at 1 decimal from 100 hidden patient-days on, and none above 100 per 100", {
  # The first department's only stay is blank. 15,004 days in 60,000
  # patient-days, 25.0 per 100, hide 103.8 of them, and 15,005 hide 99.8.
  stored <- function(cvc, patient_days)
    neoipcr:::.usage_row_storage(list(
      stay = 1:3, department = 1:3, patient_days = patient_days,
      days = cbind(cvc = cvc, vs = 0, inv = 0, niv = 0)))$figure[[1L]]
  expect_identical(stored(c(NA, 7502, 7502), c(50, 29950, 30000)), "rounded")
  expect_identical(stored(c(NA, 7502, 7503), c(50, 29950, 30000)), "withheld")
  # With the factor on every patient-day that is stated, 100.0 per 100, only
  # the 99 left out are hidden, since a figure over fewer patient-days would
  # pass 100, though 100.0 would read the same over 249 fewer.
  expect_identical(stored(c(NA, 149901, 150000), c(99, 149901, 150000)),
                   "withheld")
})

test_that("a row at 0 stands, since it tells nothing of its patient-days", {
  # Four of the 7 departments leave the factor blank on every form.
  ref <- calculate_reference_data(
    left_out_ds(\(frame) dplyr::mutate(
      frame, kangaroo_care_days = replace(rep(0L, dplyr::n()), 1:40, NA))),
    use_cache = FALSE)
  row <- usage_row(ref, "kangaroo_care")
  expect_equal(row$pooled, 0)
  expect_identical(contributors_of(ref, "kangaroo_care"),
                   c(NA_integer_, NA_integer_))
  # So it does in a table of 80 patient-days, which leaves no 100 of them open.
  days <- matrix(0, 2L, 4L,
                 dimnames = list(NULL, c("cvc", "vs", "inv", "niv")))
  days[[2L, "cvc"]] <- NA
  small <- neoipcr:::.usage_row_storage(list(
    stay = 1:2, department = 1:2, patient_days = c(40, 40), days = days))
  expect_identical(small$figure[small$factor == "cvc"], "calculated")
  expect_false(small$contributors[small$factor == "cvc"])
})

test_that("two rows whose left-out stays differ by 1 stay do not tell its patient-days", {
  # Five departments leave the CVC-days of 1 stay each blank, which tells
  # nothing of any of them, and the PVC-days of the same stays and of 1 more.
  five <- c(1L, 11L, 21L, 31L, 41L)
  ref <- calculate_reference_data(
    left_out_ds(\(frame) frame |> blank("cvc_days", five)() |>
                  blank("pvc_days", c(five, 53L))()),
    use_cache = FALSE)
  expect_equal(usage_row(ref, "cvc")$pooled, 570 / 3000 * 100)
  expect_withheld_figure(ref, "pvc")

  # So do they in a table of 60,000 patient-days, over all of which the second
  # row's 1 decimal reads the same: 2.0 over 59,700 and 1.99 over 60,000. It
  # would hide its 6 stays beside the table and not the 1 beside the other row.
  days <- matrix(1, 1200L, 5L,
                 dimnames = list(NULL, c("cvc", "pvc", "vs", "inv", "niv")))
  days[1:5, "cvc"] <- NA
  days[1:6, "pvc"] <- NA
  stored <- neoipcr:::.usage_row_storage(list(
    stay = 1:1200, department = rep_len(1:10, 1200L),
    patient_days = rep(50, 1200L), days = days))
  expect_identical(stored$figure[stored$factor == "cvc"], "calculated")
  expect_identical(stored$figure[stored$factor == "pvc"], "withheld")
})

# What .usage_row_storage() gives each factor of 1,200 stays of 50 patient-days
# in 10 departments with 1 day of every factor each, but for the stays that
# `blanks` names for a factor.
figures_beside <- function(blanks, department = rep_len(1:10, 1200L)) {
  factors <- union(c("cvc", "pvc", "ab", "vs", "inv", "niv"), names(blanks))
  days <- matrix(1, 1200L, length(factors), dimnames = list(NULL, factors))
  for (factor in names(blanks))
    days[blanks[[factor]], factor] <- NA
  days[, "vs"] <- days[, "inv"] + days[, "niv"]
  stored <- neoipcr:::.usage_row_storage(list(
    stay = 1:1200, department = department,
    patient_days = rep(50, 1200L), days = days))
  stats::setNames(stored$figure, stored$factor)
}

test_that("the 100 patient-days are each department's own, and those of all stays without a department together", {
  # Two stays of 50 patient-days leave the CVC-days blank.
  of_two <- function(departments)
    figures_beside(list(cvc = 1:2), c(departments, rep_len(1:10, 1198L)))[["cvc"]]
  expect_identical(of_two(c(1L, 2L)), "rounded")
  expect_identical(of_two(c(1L, NA)), "rounded")
  expect_identical(of_two(c(1L, 1L)), "withheld")
  expect_identical(of_two(c(NA, NA)), "withheld")
})

test_that("a row is compared with every row that stands exactly, and the one that leaves out more goes", {
  # The PVC-days are blank on the 5 stays of one of 2 other rows and on 1 more.
  for (like in list(1:6, 11:16)) {
    figures <- figures_beside(list(cvc = 1:5, ab = 11:15, pvc = like))
    expect_identical(figures[["pvc"]], "withheld")
    expect_identical(unname(figures[c("cvc", "ab")]),
                     c("calculated", "calculated"))
  }
  figures <- figures_beside(list(cvc = 1:6, pvc = 1:5))
  expect_identical(unname(figures[c("cvc", "pvc")]),
                   c("withheld", "calculated"))
})

test_that("the row of any ventilatory support leaves where it and its 2 kinds tell of 1 stay beside another row", {
  # INV-days and NIV-days are both blank on 5 stays, and each alone on 5 more,
  # so that the 3 rows give the patient-days of each of these groups. The
  # CVC-days are blank on the stays of 1 group and on 1 more, whose
  # patient-days the 4 rows would give together.
  for (group in list(1:6, 11:16, 21:26)) {
    figures <- figures_beside(
      list(inv = c(1:5, 11:15), niv = c(1:5, 21:25), cvc = group))
    expect_identical(figures[["vs"]], "withheld")
    expect_identical(unname(figures[c("inv", "niv", "cvc")]),
                     rep("calculated", 3L))
  }
  # So does it where a second row, which shares no stay with them, leaves out
  # fewer stays than the CVC-days' row or more.
  for (second in list(31:35, 31:37)) {
    figures <- figures_beside(
      list(inv = c(1:5, 11:15), niv = c(1:5, 21:25), cvc = 1:6, pvc = second))
    expect_identical(figures[["vs"]], "withheld")
    expect_identical(unname(figures[c("inv", "niv", "cvc", "pvc")]),
                     rep("calculated", 4L))
  }
  # So does it where 1 stay lacks both and the row of NIV-days, which only this
  # stay leaves, does not stand as calculated.
  figures <- figures_beside(list(inv = 1:6, niv = 1L))
  expect_identical(unname(figures[c("vs", "inv", "niv")]),
                   c("withheld", "calculated", "rounded"))
  # Beside a row alone that shares no stay with them, they stand.
  figures <- figures_beside(
    list(inv = c(1:5, 11:15), niv = c(1:5, 21:25), cvc = 31:35))
  expect_identical(unique(unname(figures)), "calculated")
})

test_that("the days of any ventilatory support tell nothing of a stay that answered 1 of its 2 kinds", {
  # The first stay leaves its INV-days blank and has 5 NIV-days, which the
  # INV-days and NIV-days together less those of any support would give.
  ref <- calculate_reference_data(
    left_out_ds(blank("inv_days", 1L), n_departments = 15L), use_cache = FALSE)
  support <- usage_row(ref, "vs")
  expect_true(is.na(support$n))
  expect_withheld_figure(ref, "vs")
  device_days <- function(ref, device) {
    row <- ref$dev_ass_incidence_density_rate_table
    row <- row[as.character(row$dev) == device, ]
    expect_equal(nrow(row), 1L, label = device)
    if (!is.na(row$n)) row$n / row$pooled * 1000
    else if (all(is.na(row[figure_columns]))) NA
  }
  expect_identical(device_days(ref, "vs"), NA)
  expect_identical(
    contributors_of(ref, "vs", "dev_ass_incidence_density_rate_table"),
    c(NA_integer_, NA_integer_))
  # Each kind keeps its days, and the quartiles stand.
  expect_equal(usage_row(ref, "inv")$n, 298L)
  expect_equal(usage_row(ref, "niv")$n, 750L)
  expect_equal(device_days(ref, "niv"), 750)
  expect_false(is.na(support$q2))
  # A stay that leaves its NIV-days blank would so tell its 2 INV-days.
  mirrored <- calculate_reference_data(left_out_ds(blank("niv_days", 1L)),
                                       use_cache = FALSE)
  expect_true(is.na(usage_row(mirrored, "vs")$n))
  expect_equal(usage_row(mirrored, "inv")$n, 140L)

  # Without NIV-days on that stay, the 3 numbers agree and tell nothing.
  none <- calculate_reference_data(
    left_out_ds(\(frame) frame |> blank("inv_days", 1L)() |>
                  dplyr::mutate(niv_days = replace(.data$niv_days, 1L, 0L))),
    use_cache = FALSE)
  expect_equal(usage_row(none, "vs")$n, 138L + 345L)
  expect_equal(device_days(none, "vs"), 483)
  # Beside it, 4 departments' stays without NIV-days hide nothing of the 5 days.
  zeros <- calculate_reference_data(
    left_out_ds(\(frame) frame |> blank("inv_days", seq(1L, 41L, 10L))() |>
                  dplyr::mutate(niv_days = replace(
                    .data$niv_days, seq(11L, 41L, 10L), 0L))),
    use_cache = FALSE)
  expect_true(is.na(usage_row(zeros, "vs")$n))
})

test_that("the rows of both kinds of ventilation and of any support do not tell together of stays that lack both", {
  # INV-days are blank on 1 stay in each of departments 1 to 5, NIV-days on
  # another, and both on 1 stay of department 6. The row of any support leaves
  # out all 11, so that the patient-days left out of the other 2 rows less its
  # own are those of the 1 stay, 30, though no 2 rows differ by few departments.
  first <- seq(1L, 41L, 10L)
  ds <- left_out_ds(\(frame) frame |>
                      blank("inv_days", c(first, 51L))() |>
                      blank("niv_days", c(first + 1L, 51L))())
  left_out <- function(ref, factor) {
    row <- usage_row(ref, factor)
    3150 - row$n / row$pooled * 100
  }
  bare <- calculate_unwithheld_reference_data(ds, use_cache = FALSE)
  expect_equal(left_out(bare, "inv") + left_out(bare, "niv") -
                 left_out(bare, "vs"), 30)
  ref <- calculate_reference_data(ds, use_cache = FALSE)
  expect_withheld_figure(ref, "vs")
  expect_equal(usage_row(ref, "vs")$n, 59L * 7L)
  expect_equal(left_out(ref, "inv"), left_out(bare, "inv"))
  expect_equal(left_out(ref, "niv"), left_out(bare, "niv"))
})

test_that("the rows and reports that leave out the same stay tell of it only whether it has 100 patient-days", {
  # The first of 1,500 stays, department 2's, has every count blank, in the
  # overall report and in that of a class with half of the stays. The reader has
  # every row's days, the patient-days of both tables, and what each figure is
  # stored as, and either no blank count of its own or, as department 1, a count
  # blank on each of `own`'s stays, whose patient-days it knows. It tries lengths
  # of the first stay up to 300 days, by the rule itself: what is left is all
  # lengths below 100 or all from there on.
  withr::local_seed(20261225)
  share <- c(vs = 0.36, cvc = 0.27, pvc = 0.21, inv = 0.12, niv = 0.24,
             ab = 0.18, human_milk = 0.62, probiotic = 0.05,
             kangaroo_care = 0.236)
  tried <- c(seq(0, 99, 3), seq(100, 300, 5))
  own <- c(cvc = 30L, pvc = 45L, ab = 36L, kangaroo_care = 62L, probiotic = 20L)
  stored <- function(length, table)
    neoipcr:::.usage_row_storage(list(
      stay = seq_len(nrow(table$own) + 2L),
      department = c(2L, rep(1L, nrow(table$own)), 3L),
      patient_days = c(length, table$own_patient_days,
                       table$patient_days - length),
      days = rbind(NA, table$own, table$days)))$figure
  standing <- c(0L, 0L)
  for (blanks in 0:1)
    for (length in c(46L, 63L, 99L, 100L, 124L, 149L, 211L)) {
      n <- 1500L
      reader <- seq_along(own)[blanks > 0L] + 1L
      patient_days <- c(length, sample(10:90, n - 1L, replace = TRUE))
      patient_days[reader] <- own[reader - 1L]
      days <- vapply(share, \(p) stats::rbinom(n, patient_days, p), numeric(n))
      days[cbind(reader, match(names(own), names(share))[reader - 1L])] <- NA
      # The class holds the reader's first, third, and fifth stay.
      tables <- lapply(list(1:1500, setdiff(1:750, c(3L, 5L))), \(covered) {
        mine <- intersect(covered, reader)
        others <- setdiff(covered, c(1L, reader))
        list(patient_days = length + sum(patient_days[others]),
             days = colSums(days[others, ]),
             own = days[mine, , drop = FALSE],
             own_patient_days = patient_days[mine])
      })
      seen <- lapply(tables, \(table) stored(length, table))
      standing[[blanks + 1L]] <- standing[[blanks + 1L]] +
        sum(unlist(seen) == "rounded")
      fits <- vapply(tried, \(length) identical(
        lapply(tables, \(table) stored(length, table)), seen), NA)
      expect_identical(tried[fits], tried[(tried < 100) == (length < 100L)],
                       label = paste("a stay of", length, "days, beside",
                                     length(reader), "blank stays of the reader"))
    }
  expect_true(all(standing > 5L), label = toString(standing))
})

test_that("stays without a department are no fifth department that hides the others", {
  days <- matrix(rep(c(1, 2, 1, 1), each = 60L), 60L,
                 dimnames = list(NULL, c("cvc", "vs", "inv", "niv")))
  days[1:5, "cvc"] <- NA
  stored <- function(fifth)
    neoipcr:::.usage_row_storage(list(
      stay = 1:60, department = c(1:4, fifth, rep_len(1:6, 55L)),
      patient_days = rep(10, 60L), days = days))$contributors[[1L]]
  expect_true(stored(5L))
  expect_false(stored(NA))
})

test_that("a stay of unknown patient-days, which no row counts, is no fifth department's either", {
  # Four departments leave the factor blank on a stay each, and a fifth on one
  # whose patient-days are unknown, which leaves the table too.
  ref <- calculate_reference_data(
    left_out_ds(\(frame) frame |>
                  blank("kangaroo_care_days", seq(1L, 41L, 10L))() |>
                  blank("patient_days", 41L)()),
    use_cache = FALSE)
  expect_withheld_figure(ref, "kangaroo_care")
})

test_that("a class's report tells nothing of the stays outside it, beside the overall report", {
  class_of <- function(blank_stays, change = identity) {
    ds <- left_out_ds(\(frame) frame |> change() |>
                        blank("kangaroo_care_days", blank_stays)())
    # Per department 5 patients of 700 g, 3 of 1200 g, and 2 of 2000 g.
    ds$patients$birth_weight <- rep_len(
      rep(c(700L, 1200L, 2000L), c(5L, 3L, 2L)), 70L)
    calculate_reference_data(ds, edition = "500–999 g", use_cache = FALSE)
  }
  expected <- 7 * (10 + 5 + 0 + 20 + 12) / (7 * 225) * 100
  # One stay outside both classes is blank: the overall report withholds its
  # figure, and the class's, which has every stay's answer, leaves too, since
  # the 2 classes' figures beside a later overall one would tell the stay's.
  expect_withheld_figure(class_of(10L), "kangaroo_care")
  # So does 1 of the other class.
  expect_withheld_figure(class_of(7L), "kangaroo_care")
  # Stays of 5 departments outside the class tell nothing.
  expect_equal(
    usage_row(class_of(c(10L, 20L, 30L, 40L, 50L)), "kangaroo_care")$pooled,
    expected)
  # Of 5 departments' stays outside the class, 4 lie in the other class, which
  # leaves 1 for a reader who has both classes' figures.
  expect_withheld_figure(class_of(c(7L, 17L, 27L, 37L, 50L)), "kangaroo_care")
  # A 0 of the class stands, as in the overall report.
  zero <- class_of(10L, \(frame) dplyr::mutate(frame, kangaroo_care_days = 0L))
  expect_equal(usage_row(zero, "kangaroo_care")$pooled, 0)
  expect_identical(contributors_of(zero, "kangaroo_care"),
                   c(NA_integer_, NA_integer_))
})

test_that("a class's figure at 1 decimal and its limits are those of its own stays", {
  # Ten departments of 40 stays of 50 patient-days, every other one at 700 g with
  # 1 day of probiotics and the others at 2000 g with 2. The first is blank: 199
  # days in the class's 10,000 patient-days, 1.99 per 100 with the limits 1.69
  # and 2.33 at the design effect 1.3322, where the whole network has 599 in
  # 20,000, 3.0.
  stays <- tibble::tibble(
    patient_key = 1:400, department_key = rep(1:10, each = 40L),
    patient_days = 50L, probiotic_days = c(NA, rep(2:1, 199L), 2L))
  ds <- make_clustered_calc_test_ds(stays)
  ds$patients$birth_weight <- rep(c(700L, 2000L), 200L)
  row <- usage_row(calculate_reference_data(ds, edition = "500–999 g",
                                            use_cache = FALSE), "probiotic")
  expect_equal(c(row$pooled, row$ci_lower, row$ci_upper), c(2, 1.6, 2.4))
})

test_that("a class's row leaves for a stay outside it that 1 decimal would hide, and for its days of 1 kind of ventilation", {
  # Ten departments of 40 stays of 50 patient-days, half of them at 700 g, with
  # 1 day of probiotics and 2 INV-days and 5 NIV-days each. The last stay weighs
  # 2000 g. Its patient-days would stay open over the 200 stays outside the
  # class: 199 days, 2.0 per 100 with it and without, leave 0 to 292 open.
  class_of <- function(column) {
    stays <- tibble::tibble(
      patient_key = 1:400, department_key = rep(1:10, each = 40L),
      patient_days = 50L, probiotic_days = 1L, inv_days = 2L, niv_days = 5L)
    stays[[column]][[400L]] <- NA
    stays$vs_days <- stays$inv_days + stays$niv_days
    ds <- make_clustered_calc_test_ds(stays)
    ds$patients$birth_weight <- rep(c(700L, 2000L), 200L)
    calculate_reference_data(ds, edition = "500–999 g", use_cache = FALSE)
  }
  expect_withheld_figure(class_of("probiotic_days"), "probiotic")
  support <- usage_row(class_of("inv_days"), "vs")
  expect_true(is.na(support$n))
  expect_true(is.na(support$pooled))
})
