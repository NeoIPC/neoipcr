# What a reference stores of its pooled intervals (§13.1.4 items 2 and 4): none
# from fewer than 5 contributing departments, with a flag that names this
# reason; from 5 on, but for the rate of surgical site infections, which needs
# more, the limits at 1 decimal, those of a share flagged sparse in
# whole percents and the upper one of a rate or ratio with at most 2 digits in a
# small row, rounded outwards, without the effective value and the degrees of
# freedom behind them; and a design effect at 1 decimal, rounded up.

# The figures of a table, a frame each, whatever prefix or suffix names their
# columns: the figure, its limits, and the two flags that speak of a missing
# interval.
figures_of <- function(tbl) {
  limits <- grep("^(tested_)?ci_lower(_|$)", names(tbl), value = TRUE)
  columns <- c("pooled", "ci_lower", "ci_upper", "no_interval",
               "few_departments")
  names(limits) <- sub("ci_lower", "pooled", limits, fixed = TRUE)
  lapply(limits, \(limit) stats::setNames(
    tbl[vapply(columns, \(name) sub("ci_lower", name, limit, fixed = TRUE), "")],
    columns))
}

# The figures of every table of `tables`, by table and figure. A sepsis has no
# tested share, so its row leaves that figure's columns empty and goes.
all_figures <- function(tables) {
  figures <- lapply(tables, figures_of)
  tested <- figures$infectious_agent_detection_rate_per_inf_type_table
  expect_identical(is.na(tested$tested_pooled$no_interval),
                   c(TRUE, FALSE, FALSE))
  figures$infectious_agent_detection_rate_per_inf_type_table$tested_pooled <-
    tested$tested_pooled[-1L, ]
  figures
}

test_that("no figure of a reference on 4 departments has an interval, and each names its departments as the reason", {
  tables <- calculate_interval_tables(calculate_reference_data, 4L)
  # No design effect either, which a department's edition would read.
  expect_true(all(is.na(tables$ssi_rate_table$design_effect)))
  figures <- all_figures(tables)
  for (slot in names(figures)) {
    for (figure in names(figures[[slot]])) {
      rows <- figures[[slot]][[figure]]
      where <- paste(slot, figure)
      expect_true(all(is.na(rows$ci_lower)), label = where)
      expect_true(all(is.na(rows$ci_upper)), label = where)
      expect_true(all(rows$no_interval), label = where)
      expect_identical(rows$few_departments, !is.na(rows$pooled),
                       label = where)
    }
    expect_true(any(purrr::list_rbind(figures[[slot]])$few_departments),
                label = slot)
    # The flag on few degrees of freedom speaks of an interval, and 4
    # departments always leave fewer than 8.
    expect_false(any(unlist(dplyr::select(
      tables[[slot]], tidyselect::contains("df_low"))), na.rm = TRUE),
      label = slot)
  }
})

test_that("from 5 departments on a reference stores its limits at 1 decimal, and nothing behind them", {
  tables <- calculate_interval_tables(calculate_reference_data, 5L)
  for (slot in names(tables))
    expect_false(any(grepl("effective_value|ci_df", names(tables[[slot]]))),
                 label = slot)
  figures <- all_figures(tables)
  for (slot in names(figures)) {
    rows <- purrr::list_rbind(figures[[slot]])
    expect_false(any(rows$few_departments), label = slot)
    # The rate of surgical site infections needs more departments than 5.
    expect_identical(any(!is.na(rows$ci_lower)), slot != "ssi_rate_table",
                     label = slot)
    limits <- c(rows$ci_lower, rows$ci_upper)
    expect_equal(limits, round(limits, 1), tolerance = 1e-12, label = slot)
  }
  ssi <- tables$ssi_rate_table
  expect_identical(ssi$below_interval_minimum, !is.na(ssi$pooled))
  expect_false(is.na(ssi$design_effect[ssi$row_kind == "overall"]))
})

test_that("from 5 departments on, a sparse share's limits stand in whole percents, a ratio's upper one has 2 digits, and every other limit 1 decimal", {
  # The kind of the figure in each row of a table, which decides the precision:
  # a share, a share of patient-days, or a ratio, as the rates are. In the tables
  # of the infectious agents detected, the Total is a ratio: it counts infectious
  # agents per 100 infections.
  kinds <- function(slot, tbl, figure) {
    kind <- if (slot == "usage_density_rate_table")
      ifelse(endsWith(as.character(tbl$factor), "_share"), "share",
             ifelse(tbl$factor %in% c("a", "w", "r", "nc"), "ratio", "days"))
    else if (slot == "antibiotic_utilization_table" && figure == "pooled")
      ifelse(tbl$row_type == "substance", "days", "ratio")
    else if (slot == "patients_exposed_table")
      ifelse(tbl$measure == "mean_days", "ratio", "share")
    else if (grepl("_detection_rate_per_agent_", slot))
      ifelse(tbl$level == 0L, "ratio", "share")
    else if (figure == "pooled_operations" ||
               grepl("^(ssi|incidence|dev_ass|abr_infection)_", slot)) "ratio"
    else "share"
    rep_len(kind, nrow(tbl))
  }
  is_whole <- \(x) abs(x - round(x)) < 1e-9
  tables <- calculate_interval_tables(calculate_reference_data, 5L)
  # The rate of surgical site infections has no limits from 5 departments.
  expect_true(all(is.na(tables$ssi_rate_table$ci_upper)))
  rows <- purrr::list_rbind(purrr::imap(tables, \(tbl, slot) {
    limits <- grep("^(tested_)?ci_lower(_|$)", names(tbl), value = TRUE)
    purrr::list_rbind(lapply(limits, \(limit) {
      column <- \(name) tbl[[sub("ci_lower", name, limit, fixed = TRUE)]]
      figure <- sub("ci_lower", "pooled", limit, fixed = TRUE)
      tibble::tibble(
        kind = kinds(slot, tbl, figure), figure = paste(slot, .env$figure),
        lower = column("ci_lower"), upper = column("ci_upper"),
        sparse = column("sparse_data"))
    }))
  }))
  rows <- rows[!is.na(rows$lower), ]
  expect_setequal(paste(rows$kind, rows$sparse),
                  c("share TRUE", "share FALSE", "days FALSE", "ratio TRUE",
                    "ratio FALSE"))
  ratio <- rows$kind == "ratio"
  expect_identical((is_whole(rows$lower) & is_whole(rows$upper))[!ratio],
                   (rows$kind == "share" & rows$sparse)[!ratio])
  coarse <- ratio & rows$upper >= 10
  expect_equal(rows$upper[coarse], signif(rows$upper[coarse], 2))
  for (sparse in c(TRUE, FALSE)) {
    expect_true(any(coarse & rows$upper >= 100 & rows$sparse == sparse))
    expect_false(all(is_whole(rows$lower[ratio & rows$sparse == sparse])))
  }
  # Below 10, the upper limit of a ratio has its decimal.
  small <- rows$figure == "surgery_rate_table pooled_operations"
  expect_true(all(ratio[small] & rows$upper[small] < 10))
  expect_false(any(is_whole(rows$upper[small])))
})

test_that("a reference stores its quartiles and their limits at 1 decimal, each the departments' own to that decimal", {
  # Nine departments, 3 times over: their patient-days and sepses, whose rates
  # no 1 decimal gives. From 20 departments on every limit is closed.
  days <- c(612L, 845L, 1130L, 407L, 968L, 733L, 519L, 1262L, 351L)
  sepses <- c(5L, 12L, 9L, 2L, 16L, 4L, 7L, 11L, 1L)
  ref <- calculate_reference_data(
    repeat_departments(make_clustered_calc_test_ds(
      tibble::tibble(patient_key = 1:9, department_key = 1:9,
                     patient_days = days),
      forms = tibble::tibble(event_type_key = "bsi", stay = rep(1:9, sepses)))),
    use_cache = FALSE)
  rates <- sort(rep(sepses / days * 1000, 3))
  row <- ref$incidence_density_rate_table
  row <- row[row$inf == "bsi", ]
  expect_equal(unlist(row[c("q1", "q2", "q3")], use.names = FALSE),
               round(stats::quantile(rates, c(0.25, 0.5, 0.75), names = FALSE),
                     1))
  # Of the 27 departments, the first quartile's interval runs between the 3rd
  # and the 12th, the median's between the 8th and the 20th, and the third
  # quartile's between the 16th and the 25th, each lower limit rounded down and
  # each upper one up.
  expect_equal(
    unlist(row[c("q1_ci_lower", "q2_ci_lower", "q3_ci_lower")],
           use.names = FALSE), floor(rates[c(3, 8, 16)] * 10) / 10)
  expect_equal(
    unlist(row[c("q1_ci_upper", "q2_ci_upper", "q3_ci_upper")],
           use.names = FALSE), ceiling(rates[c(12, 20, 25)] * 10) / 10)

  # The shares followed up for a secondary BSI have quartiles without limits: of
  # 1 to 5 of 7 infections, each in 3 departments, they are 2, 3, and 4 of 7.
  followed_up <- neoipcr:::followup_share_quartiles(
    tibble::tibble(event_type_key = "nec", total_n = 7L,
                   followup_rate = rep(1:5, 3) / 7 * 100), "nec")
  expect_equal(
    unlist(followed_up[c("followup_q1", "followup_q2", "followup_q3")],
           use.names = FALSE), c(28.6, 42.9, 57.1))

  # The shares of the patients with an antibiotic who received a substance: 1 to
  # 6 of the 7 patients of each of 9 departments have amoxicillin, all of them
  # sparfloxacin. In order they are 1, 1, 2, 3, 3, 4, 5, 5, and 6 of 7. With
  # these departments 3 times over, the 8th and the 20th of 27 limit the median:
  # 2 and 5 of 7.
  received <- c(1L, 2L, 3L, 4L, 5L, 6L, 1L, 3L, 5L)
  first <- 7L * (rep(1:9, received) - 1L) + sequence(received)
  ref <- calculate_reference_data(
    repeat_departments(make_clustered_calc_test_ds(
      tibble::tibble(patient_key = 1:63, department_key = rep(1:9, each = 7L),
                     patient_days = 50L, ab_days = 5L),
      substances = tibble::tibble(
        stay = c(1:63, first), days = 5L,
        substance_code = rep(c("J01MA09", "J01CA04"), c(63L, length(first)))))),
    use_cache = FALSE)
  row <- ref$antibiotic_utilization_table
  row <- row[row$row_id %in% "J01CA04", ]
  expect_equal(c(row$q1_share, row$q2_share, row$q3_share), c(28.6, 42.9, 71.4))
  expect_equal(c(row$q2_ci_lower_share, row$q2_ci_upper_share), c(28.5, 71.5))

  # Every quartile of every table, whatever prefix or suffix names it. The
  # tables named here show quartiles; in the others, the fixture's departments
  # have too few counts of a row to enter it, but in the surgical site infection
  # table, where all enter with too few procedures to pass the display test.
  tables <- calculate_interval_tables(calculate_reference_data, 20L)
  for (slot in c("usage_density_rate_table", "antibiotic_utilization_table",
                 "surgery_rate_table", "incidence_density_rate_table",
                 "dev_ass_incidence_density_rate_table",
                 "infectious_agent_detection_rate_per_agent_table",
                 "infectious_agent_detection_rate_per_agent_ontology_table",
                 "abr_infection_rate_table",
                 "abr_infection_rate_ontology_table"))
    expect_true(any(!is.na(dplyr::select(
      tables[[slot]], tidyselect::matches("^q2(_|$)") &
        !tidyselect::contains("_ci_")))), label = slot)
  for (slot in names(tables)) {
    columns <- grep("^(tested_|followup_)?q[123](_ci_(lower|upper))?(_|$)",
                    names(tables[[slot]]), value = TRUE)
    columns <- setdiff(columns, grep("_open", columns, value = TRUE))
    expect_gt(length(columns), 0L, label = slot)
    values <- unlist(tables[[slot]][columns])
    expect_equal(values, round(values, 1), tolerance = 1e-12, label = slot)
  }
})

test_that("stays without a department are no fifth department of a reference", {
  # The same 5 departments' records, the last one's without a department: they
  # count in the figures, and the 4 departments that are left give no figure an
  # interval and no design effect.
  no_department <- function(ds, department) {
    for (slot in c("patients", "enrollments", "events"))
      for (key in grep("department_key$", names(ds[[slot]]), value = TRUE))
        ds[[slot]][[key]][ds[[slot]][[key]] %in% department] <- NA_integer_
    ds
  }
  ref <- calculate_reference_data(
    no_department(make_reference_interval_ds(5L), 5L), use_cache = FALSE)
  whole <- calculate_reference_data(make_reference_interval_ds(5L),
                                    use_cache = FALSE)
  expect_identical(ref$n_departments, 4L)
  slots <- names(ref)[vapply(ref, \(slot) is.data.frame(slot) &&
                               any(grepl("ci_lower", names(slot))), NA)]
  slots <- setdiff(slots, c("ssi_rate_table", "surgery_rate_table"))
  figures <- all_figures(ref[slots])
  for (slot in slots) {
    rows <- purrr::list_rbind(figures[[slot]])
    expect_identical(
      rows$pooled,
      purrr::list_rbind(all_figures(whole[slots])[[slot]])$pooled,
      label = slot)
    expect_true(all(is.na(rows$ci_lower)), label = slot)
    expect_true(all(rows$few_departments[!is.na(rows$pooled)]), label = slot)
    entering <- unlist(dplyr::select(
      ref[[slot]], tidyselect::contains("quartile_departments")))
    expect_true(all(entering <= 4L, na.rm = TRUE), label = slot)
  }
  contributing <- ref$table_contributors$n_departments
  expect_identical(max(contributing, na.rm = TRUE), 4L)

  # A department enters the quartiles of the shares of patients with a substance
  # from 5 patients with an antibiotic on. Each has 6 here, as those without a
  # department have.
  treated <- no_department(make_clustered_calc_test_ds(
    tibble::tibble(patient_key = 1:30, department_key = rep(1:5, each = 6L),
                   patient_days = 50L, ab_days = 5L),
    substances = tibble::tibble(stay = 1:30, substance_code = "J01CA04",
                                days = 5L)), 5L)
  shares <- get_antibiotic_utilization_table(treated, use_cache = FALSE)
  expect_gt(nrow(shares), 0L)
  expect_identical(unique(shares$quartile_departments_share), 4L)
})

test_that("a department's own table never names its departments as a reason", {
  tables <- calculate_interval_tables(calculate_department_data, 1L)
  for (slot in names(tables)) {
    flags <- unlist(dplyr::select(
      tables[[slot]], tidyselect::contains("few_departments")))
    expect_gt(length(flags), 0L, label = slot)
    expect_false(any(flags, na.rm = TRUE), label = slot)
  }
})

test_that("a pooled 0 from 5 departments lacks its interval for the 0, one from 4 for its departments as well", {
  row <- function(n_dep) {
    ds <- make_clustered_calc_test_ds(tibble::tibble(
      patient_key = seq_len(n_dep), department_key = seq_len(n_dep),
      patient_days = 100L))
    r <- get_incidence_density_rate_table(ds, use_cache = FALSE)
    r[r$inf == "bsi", ]
  }
  expect_equal(row(5L)$pooled, 0)
  expect_true(row(5L)$no_interval)
  expect_false(row(5L)$few_departments)
  expect_equal(row(4L)$pooled, 0)
  expect_true(row(4L)$no_interval)
  expect_true(row(4L)$few_departments)
})

# Every way to share `events` events over `exposure` units of the denominator
# out to members of the kinds `kinds`, a data frame of their events `y` and
# denominators `w`: one row per way, one column per kind, the number of members
# of the kind. `members` fixes how many there are.
splits_of <- function(kinds, events, exposure, members = NULL) {
  found <- list()
  place <- function(i, events, exposure, members, taken) {
    if (i > nrow(kinds)) {
      if (events == 0 && exposure == 0 && (is.null(members) || members == 0))
        found[[length(found) + 1L]] <<- taken
      return(invisible())
    }
    y <- kinds$y[[i]]
    w <- kinds$w[[i]]
    most <- min(exposure %/% w, if (y > 0) events %/% y,
                if (!is.null(members)) members)
    for (k in 0:most)
      place(i + 1L, events - k * y, exposure - k * w,
            if (!is.null(members)) members - k, c(taken, k))
  }
  place(1L, events, exposure, members, integer())
  do.call(rbind, found)
}

test_that("a stored share, its limits, and its flags keep single departments' counts protected", {
  # A reader's department has 1 of the row's events over 4 of its denominator,
  # and the row 6 over 20 in `n_dep` departments. Every split of the remaining 5
  # over 16 among the other departments is tried; those whose stored row equals
  # another split's are not told apart. The row's quartiles, which are single
  # departments' own values where 5 enter them, are not part of this count.
  kinds <- expand.grid(y = 0:5, w = 15:1)
  kinds <- kinds[kinds$y <= kinds$w, ]
  told_apart <- function(n_dep) {
    splits <- splits_of(kinds, 5, 16, members = n_dep - 1L)
    stored <- apply(splits, 1L, \(k) {
      row <- neoipcr:::.wired_rate_figure(
        c(1, rep(kinds$y, k)), c(4, rep(kinds$w, k)), multiplier = 100,
        role = "reference", family = "binomial", basis = "denominator")
      paste(unlist(row), collapse = " ")
    })
    c(splits = length(stored), rows = length(unique(stored)),
      singled_out = sum(table(stored) == 1L))
  }
  # From 3 and 4 departments the row stores the same whatever the split is.
  expect_identical(told_apart(3L)[["rows"]], 1L)
  expect_identical(told_apart(4L)[["rows"]], 1L)
  # From 5 on, the limits of so small a share stand in whole percents.
  five <- told_apart(5L)
  expect_identical(five[["splits"]], 696L)
  expect_identical(five[["singled_out"]], 0L)
})

test_that("a stored design effect keeps the counts of the patients' procedures and SSIs protected, also beside the number of patients", {
  # Every way 12 SSIs and 16 or 24 procedures can fall to patients with 1 to 3
  # procedures and no more SSIs than these, at least 5 of whom have an SSI, as
  # the 5 departments of a stored effect ask. A reference also stores the row's
  # number of patients in `table_contributors`.
  singled_out <- function(n_ssi, n_procedures) {
    kinds <- expand.grid(y = 0:n_ssi, w = 3:1)
    kinds <- kinds[kinds$y <= kinds$w, ]
    patterns <- splits_of(kinds, n_ssi, n_procedures)
    patterns <- patterns[rowSums(patterns[, kinds$y > 0]) >= 5L, ]
    stored <- apply(patterns, 1L, \(k)
      neoipcr:::.stored_design_effect(neoipcr:::.design_effect(
        rep(kinds$y, k), rep(kinds$w, k), family = "poisson")$effect))
    alone <- function(key) sum(table(key) == 1L)
    c(patterns = length(stored), effect = alone(stored),
      with_patients = alone(paste(stored, rowSums(patterns))))
  }
  small <- singled_out(12, 16)
  expect_identical(small[["patterns"]], 407L)
  expect_lte(small[["effect"]], 1L)
  expect_lte(small[["with_patients"]], 1L)
  large <- singled_out(12, 24)
  expect_identical(large[["patterns"]], 5475L)
  expect_lte(large[["effect"]], 1L)
  expect_lte(large[["with_patients"]], 6L)
})

test_that("a surgical site infection row stores its design effect only where 5 departments have an SSI", {
  # Six departments of 4 patients with 1 procedure each, 3 SSIs on the first
  # patient of the departments given. Both rows have enough departments for an
  # effect, whatever an interval needs.
  overall <- function(departments) {
    row <- get_ref_ssi_rate_table(make_ssi_min_ds(
      rep("PAK.FC.AA", 24L), rep(1:6, each = 4L),
      ssi_cases = rep(4L * departments - 3L, each = 3L)), use_cache = FALSE)
    row[row$row_kind == "overall", ]
  }
  five <- overall(1:5)
  expect_equal(five$n_ssi, 15L)
  expect_false(five$few_departments)
  # Five patients of 24 with 3 SSIs each: 2.761 by the 7 steps of §13.1.4.
  expect_equal(five$design_effect, 2.8)
  four <- overall(1:4)
  expect_equal(four$n_ssi, 12L)
  expect_false(four$few_departments)
  expect_true(is.na(four$design_effect))
})
