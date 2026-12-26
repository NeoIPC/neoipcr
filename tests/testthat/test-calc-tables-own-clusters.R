# A department's own figures over days, infections, detections, and follow-ups
# take their patients as the clusters of the design effect (§13.1.4 item 4), and
# every sparse-data flag tests the figure's own effective number against the
# dataset's threshold (§13.1.2).

test_that("a department's figures cluster in its patients, every table's on the quantity its flag names", {
  own <- calculate_department_data(make_unequal_patients_ds(),
                                   use_cache = FALSE)
  # The 7 steps of §13.1.4 worked out in matrices on the patients' counts, apart
  # from the package. Clustered in the one department, no figure would have a
  # design effect, and the interval of the 10 sepses over 260 days would run
  # from 18.4 to 70.7. The effective value is the count over the design effect
  # for a rate over days, the denominator over it for a share.
  expect_figure <- function(slot, rows, pooled, lower, upper, effective, df,
                            n_patients, suffix = "") {
    row <- own[[slot]][rows(own[[slot]]) %in% TRUE, ]
    expect_equal(nrow(row), 1L, label = slot)
    values <- unlist(row[paste0(
      c("pooled", "ci_lower", "ci_upper", "effective_value", "ci_df",
        "n_contributing_patients"), suffix)], use.names = FALSE)
    expect_equal(values, c(pooled, lower, upper, effective, df, n_patients),
                 tolerance = 1e-5, label = paste(slot, suffix))
  }
  # 4, 2, 1, 1, 1, and 1 sepses over 100, 60, 40, 30, 20, and 10 patient-days.
  expect_figure("incidence_density_rate_table", \(t) t$inf == "bsi",
                38.4615, 10.6482, 97.6802, 4.07577, 3.2056, 6)
  # 3 and 1 of them associated with a CVC, over half as many CVC-days.
  expect_figure("dev_ass_incidence_density_rate_table", \(t) t$dev == "cvc",
                30.7692, 2.27019, 130.627, 1.51855, 3.2056, 6)
  # 2 and 1 with MRSA, over the patient-days.
  expect_figure("abr_infection_rate_table",
                \(t) t$abr == "mrsa" & t$group == "Total",
                11.5385, 0.517781, 56.178, 1.22273, 3.2056, 6)
  # 3 of 4, 1 of 2, 0 of 1, 1 of 1, 1 of 1, and 1 of 1 sepses with an agent.
  expect_figure("infectious_agent_detection_rate_per_inf_type_table",
                \(t) t$inf == "bsi",
                70, 17.7901, 98.4249, 4.29269, 3.375, 6)
  # Gram-positive cocci in 3 of the first patient's 5 infections with an agent,
  # 2 of them its NEC's secondary BSI, in 1 of 1 of the second, fourth, and
  # fifth, and in 0 of 1 of the third and the sixth.
  cocci <- \(t) t$group == "Gram-positive cocci"
  expect_figure("infectious_agent_detection_rate_per_agent_table", cocci,
                60, 8.96563, 97.4202, 3.48502, 2.7931, 6)
  # Among the sepses alone, 3 of 3, 1 of 1 three times, and 0 of 1.
  expect_figure("infectious_agent_detection_rate_per_agent_table", cocci,
                85.7143, 2.17845, 100, 1.17143, 2.21356, 5, suffix = "_bsi")
  # 2 of 3, 1 of 1, and 0 of 1 results resistant.
  expect_figure("infectious_agent_resistance_rate_table",
                \(t) t$abr == "mrsa" & cocci(t),
                60, 0.00145193, 100, 0.565362, 1.53492, 3)
  # 3 of 3, 1 of 1 twice, and 0 of 1 detections with a result.
  expect_figure("resistance_test_rate_table",
                \(t) t$abr == "mrsa" & t$cond == "routine",
                83.3333, 0.013898, 100, 0.504234, 1.7124, 4)
  # 2 of 3, 0 of 1, and 1 of 2 NEC with a secondary BSI.
  expect_figure("secondary_bsi_rate_table", \(t) t$event_type_key == "nec",
                50, 0.00980636, 99.9902, 0.838705, 1.66667, 3)
})

# The sparse-data flag of every figure of `tbl`, beside what it tests: each
# flag's column names it, its effective value and `no_interval` those of the
# same prefix and suffix. The mean days per exposed patient, the one figure
# without an interval by rule, tests its effective number alone (§13.1.2).
sparse_flags <- function(tbl) {
  flags <- grep("sparse_data", names(tbl), value = TRUE)
  lapply(stats::setNames(nm = flags), \(flag) {
    column <- \(name) tbl[[sub("sparse_data", name, flag, fixed = TRUE)]]
    by_rule <- if ("measure" %in% names(tbl)) tbl$measure == "mean_days"
      else FALSE
    tibble::tibble(sparse = tbl[[flag]], effective = column("effective_value"),
                   no_interval = column("no_interval") & !by_rule)
  })
}

test_that("every sparse-data flag of a department's tables tests its stored effective value at the dataset's threshold", {
  clear <- integer()
  for (threshold in c(1, 40)) {
    tables <- calculate_interval_tables(calculate_department_data, 5L,
                                        sparse_threshold = threshold)
    for (slot in names(tables)) {
      flags <- sparse_flags(tables[[slot]])
      for (flag in names(flags)) {
        f <- flags[[flag]]
        # A sepsis has no tested share, whose columns stay empty.
        f <- f[!is.na(f$sparse), ]
        expect_identical(
          f$sparse,
          f$no_interval | is.na(f$effective) | f$effective < threshold,
          label = paste(slot, flag, "at", threshold))
      }
      clear[[paste(slot, threshold)]] <-
        sum(!purrr::list_rbind(flags)$sparse, na.rm = TRUE)
    }
  }
  # The premise: in every table, the two thresholds flag different figures.
  for (slot in names(tables))
    expect_gt(clear[[paste(slot, 1)]], clear[[paste(slot, 40)]], label = slot)
})

test_that("every sparse-data flag of a reference's tables tests the dataset's threshold", {
  # A reference stores no effective value, so the flags show what they test by
  # turning: in every table, a figure clear at the smallest threshold, and none
  # at a threshold no figure reaches.
  clear_at <- function(threshold)
    vapply(calculate_interval_tables(calculate_reference_data, 5L,
                                     sparse_threshold = threshold),
           \(tbl) sum(!unlist(dplyr::select(
             tbl, tidyselect::contains("sparse_data"))), na.rm = TRUE),
           integer(1))
  low <- clear_at(1)
  for (slot in names(low))
    expect_gt(low[[slot]], 0L, label = slot)
  expect_identical(sum(clear_at(1e6)), 0L)
})
