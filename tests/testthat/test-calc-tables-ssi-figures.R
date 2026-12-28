# The figures of a reference over surgical site infections alone, outside the
# table of their rate: the 2 shares of the table by infection type, the share
# with a secondary BSI, and the SSI columns of the table of the infectious
# agents detected over the reporting groups. Each has an interval only where the rate itself has the
# departments and procedures for one and 20 infections stand in the figure's own
# denominator (§13.1.4, item 2).

# `per_department` operations in each department, of which `ssi` have a
# superficial SSI, dealt to the departments in turn. The first `tested` of these
# have a culture, the first `positive` a positive one, naming an infectious
# agent, every third of them an Escherichia coli and the others a Staphylococcus
# aureus. The first `followed` are followed up for a secondary BSI, found with
# the same infectious agent in the first `found`.
make_ssi_figures_ds <- function(per_department, ssi, tested, positive,
                                followed = tested, found = 5L,
                                departments = length(per_department)) {
  department <- rep(seq_along(per_department), per_department)
  turn <- ave(seq_along(department), department, FUN = seq_along)
  dealt <- order(turn, department)
  cases <- sort(dealt[department[dealt] <= departments][seq_len(ssi)])
  ds <- make_ssi_min_ds(rep("MAA.FA.AA", length(department)), department, cases)
  # The order in which the SSIs were dealt, so that no department has only
  # tested or only untested ones.
  i <- rank(match(cases, dealt))
  code <- function(yes, no) factor(ifelse(i <= yes, "1", ifelse(i <= no, "0", "-1")),
                                   levels = c("1", "0", "-1"))
  ds$ssiData$organisms_superf <- code(positive, tested)
  ds$ssiData$sec_bsi <- code(found, followed)
  agent <- ifelse(i %% 3 == 0, 1807L, 934L)
  own <- which(i <= positive)
  secondary <- which(i <= found)
  ds$infectiousAgentFindings <- make_test_iaf(
    ds$ssiData$event_key[c(own, secondary)],
    pathogen_key = agent[c(own, secondary)],
    secondary_bsi = rep(c(FALSE, TRUE), c(length(own), length(secondary))))
  neoipcr:::new_cache(ds)
}

# 8 departments of 12 or 13 operations, 100 in all: what the rate needs.
at_minimum <- c(rep(12L, 4L), rep(13L, 4L))

# The SSI figures of the tables of `ds`, a row each: the name, the denominator,
# the figure, and the columns beside it.
ssi_figures <- function(ds, reference = TRUE) {
  figure <- function(tbl, name, denominator, prefix = "", suffix = "") {
    column <- \(of) tbl[[paste0(prefix, of, suffix)]]
    tibble::tibble(
      figure = name, denominator = denominator, pooled = column("pooled"),
      ci_lower = column("ci_lower"), ci_upper = column("ci_upper"),
      no_interval = column("no_interval"),
      few_departments = column("few_departments"),
      below = column("below_interval_minimum"),
      sparse_data = column("sparse_data"))
  }
  by_type <- get_infectious_agent_detection_rate_per_inf_type_table(
    ds, use_cache = FALSE, include_quartiles = reference)
  by_type <- by_type[by_type$inf == "ssi", ]
  secondary <- get_secondary_bsi_rate_table(
    ds, use_cache = FALSE, include_quartiles = reference)
  secondary <- secondary[secondary$event_type_key == "ssi", ]
  agents <- get_infectious_agent_detection_rate_per_agent_table(
    ds, use_cache = FALSE, include_quartiles = reference)
  # The rows that stand for the infectious agents not shown have no figure.
  agents <- agents[!endsWith(dplyr::coalesce(agents$node_id, ""), "~not_shown"), ]
  dplyr::bind_rows(
    figure(by_type, "tested", by_type$total, prefix = "tested_"),
    figure(by_type, "positive", by_type$tested),
    figure(secondary, "secondary BSI", secondary$followup_n),
    figure(agents, paste("agents", dplyr::coalesce(agents$node_id, "Total")),
           agents$total_ssi, suffix = "_ssi"))
}

test_that("a reference's figures over surgical site infections alone have an interval only from 20 of these in the denominator", {
  # The denominators of the tested share, the positive share, the share with a
  # secondary BSI, and the infectious agents: 21, 20, 20, and 19 first.
  cases <- list(c(ssi = 21L, tested = 20L, positive = 19L),
                c(ssi = 20L, tested = 19L, positive = 18L),
                c(ssi = 22L, tested = 21L, positive = 20L))
  for (n in cases) {
    figures <- ssi_figures(make_ssi_figures_ds(
      at_minimum, n[["ssi"]], n[["tested"]], n[["positive"]]))
    where <- paste(n, collapse = " ")
    denominators <- c(n[["ssi"]], n[["tested"]], n[["tested"]])
    expect_identical(figures$denominator[1:3], denominators, label = where)
    expect_true(all(figures$denominator[-(1:3)] == n[["positive"]]), label = where)
    expect_identical(figures$below, figures$denominator < 20L, label = where)
    # The figure stands either way. A node that every infection has, as Bacteria,
    # has no interval for its 100%.
    expect_false(anyNA(figures$pooled), label = where)
    whole <- figures$pooled == 100 & !grepl("Total", figures$figure)
    expect_identical(figures$no_interval, figures$below | whole, label = where)
    expect_identical(is.na(figures$ci_lower), figures$no_interval, label = where)
    expect_identical(is.na(figures$ci_upper), figures$no_interval, label = where)
    expect_true(all(figures$sparse_data[figures$no_interval]), label = where)
    expect_false(any(figures$few_departments), label = where)
  }
})

test_that("a reference's figures over surgical site infections alone have no interval where the rate lacks the departments or procedures for one", {
  figures <- function(per_department, ...)
    ssi_figures(make_ssi_figures_ds(per_department, 24L, 23L, 22L, ...))
  above <- figures(at_minimum)
  expect_false(any(above$below))
  expect_true(any(!above$no_interval))
  missed <- list("a procedure less" = replace(at_minimum, 1L, 11L),
                 "a department less" = rep(20L, 7L))
  for (of in names(missed)) {
    below <- figures(missed[[of]])
    expect_true(all(below$below), label = of)
    expect_true(all(is.na(below$ci_lower) & is.na(below$ci_upper)), label = of)
    expect_equal(below$pooled, above$pooled, label = of)
  }
  # Where fewer than 5 departments have such an infection, that alone is the
  # reason a figure gives.
  few <- figures(at_minimum, departments = 4L)
  expect_true(all(few$few_departments & few$no_interval))
  expect_false(any(few$below))
})

test_that("the figures over other infections and a department's own have no such minimum", {
  ds <- make_ssi_figures_ds(rep(8L, 6L), 12L, 11L, 10L)
  own <- ssi_figures(ds, reference = FALSE)
  expect_false(any(own$below))
  expect_false(anyNA(c(own$ci_lower, own$ci_upper)))

  # Pneumonias in 6 departments, few and without an operation in the network.
  hap <- make_clustered_calc_test_ds(
    tibble::tibble(patient_key = 1:12, department_key = rep(1:6, 2L),
                   patient_days = 30L),
    forms = tibble::tibble(event_type_key = "hap", stay = 1:12,
                           sec_bsi = rep(c("1", "0", "0"), 4L),
                           test_result = rep(c("1", "0"), 6L)),
    findings = tibble::tibble(form = c(1L, 3L, 5L, 7L, 9L, 11L), pathogen_key = 934L))
  by_type <- get_infectious_agent_detection_rate_per_inf_type_table(hap, use_cache = FALSE)
  row <- by_type[by_type$inf == "hap", ]
  expect_false(row$no_interval)
  expect_false(row$below_interval_minimum)
  # The SSI columns of the agents' table alone hold the flag.
  agents <- get_infectious_agent_detection_rate_per_agent_table(hap, use_cache = FALSE)
  expect_identical(grep("below_interval_minimum", names(agents), value = TRUE),
                   "below_interval_minimum_ssi")
})

test_that("the table by infection type shows no quartiles of a share of the surgical site infections below the minimum", {
  # 15 departments of 6 operations, enough for the quartiles and too few for an
  # interval, and of 7, enough for both. Each has 5 SSIs, most of them tested.
  shares <- function(operations) {
    tbl <- get_infectious_agent_detection_rate_per_inf_type_table(
      make_ssi_figures_ds(rep(operations, 15L), 75L, 75L, 50L), use_cache = FALSE)
    tbl[tbl$inf == "ssi", ]
  }
  below <- shares(6L)
  expect_true(below$below_interval_minimum)
  expect_true(all(is.na(below[c("q1", "q2", "q3", "q1_ci_upper", "q3_ci_lower")])))
  expect_identical(below$quartile_departments, 15L)
  above <- shares(7L)
  expect_false(above$below_interval_minimum)
  expect_false(anyNA(above[c("q1", "q2", "q3")]))
})

test_that("the infectious agents per 100 surgical site infections end at the most that a form can name, and their upper limit has at most 2 digits", {
  # 20 SSIs with an infectious agent in each of their 6 slots.
  ds <- make_ssi_figures_ds(at_minimum, 20L, 20L, 20L, found = 20L)
  ds$infectiousAgentFindings <- make_test_iaf(
    rep(ds$ssiData$event_key, each = 6L), index = rep(1:3, 40L),
    pathogen_key = rep(c(934L, 1807L, 2273L, 2345L, 6L, 1000L), 20L),
    secondary_bsi = rep(rep(c(FALSE, TRUE), each = 3L), 20L))
  ds <- neoipcr:::new_cache(ds)
  total <- \(ds) get_infectious_agent_detection_rate_per_agent_table(
    ds, use_cache = FALSE)[1L, ]
  expect_equal(total(ds)$pooled_ssi, 600)
  expect_gt(total(ds)$ci_upper_ssi, 600)
  expect_equal(total(with_agent_slots(ds))$ci_upper_ssi, 600)

  sparse <- total(make_ssi_figures_ds(at_minimum, 22L, 21L, 20L))
  expect_true(sparse$sparse_data_ssi)
  expect_false(sparse$no_interval_ssi)
  expect_equal(sparse$ci_upper_ssi, signif(sparse$ci_upper_ssi, 2))

  # 50 SSIs with an infectious agent each, in 12 departments: neither sparse nor
  # of few departments, where the limit of another ratio would stand at 138.
  many <- total(make_ssi_figures_ds(rep(10L, 12L), 50L, 50L, 50L))
  expect_false(many$sparse_data_ssi)
  expect_equal(many$ci_upper_ssi, 140)
})

test_that("the benchmark says of no row that one side lacks that its surgical site infections are too few", {
  ds <- make_ssi_figures_ds(at_minimum, 20L, 19L, 18L)
  ref <- calculate_reference_data(ds, use_cache = FALSE)
  # A department with a yeast, which no other has found, and without a coccus.
  mine <- make_ssi_figures_ds(8L, 6L, 6L, 6L)
  mine$infectiousAgentFindings$pathogen_key[] <- 2273L
  own <- calculate_department_data(mine, use_cache = FALSE)
  bench <- get_benchmark_data(
    own = own, ref = ref)$infectious_agent_detection_rate_per_agent_table
  yeasts <- bench[bench$node_id %in% "yeasts", ]
  expect_equal(yeasts$n_ssi_own, 6L)
  expect_false(yeasts$below_interval_minimum_ssi_own)
  expect_true(is.na(yeasts$below_interval_minimum_ssi_ref))
  cocci <- bench[bench$node_id %in% "gram-positive-cocci", ]
  expect_equal(cocci$n_ssi_own, 0L)
  expect_false(cocci$below_interval_minimum_ssi_own)
  expect_true(cocci$below_interval_minimum_ssi_ref)
})

test_that("a department's figure over surgical site infections takes the effect of the row above where the reference holds one back below the minimum", {
  # As the reference stores its rows: the effect of the first one is held back
  # for its few events, and the second one's stands.
  network <- list(kind = "reference", id = "x", tables = list(
    infectious_agent_detection_rate_per_agent_table = tibble::tibble(
      node_id = c("child", "parent"), parent_id = c("parent", NA),
      pooled_ssi = c(20, 60), total_ssi = 18L, no_interval_ssi = TRUE,
      few_departments_ssi = FALSE, below_interval_minimum_ssi = TRUE,
      design_effect_ssi = c(NA, 1.4))))
  effect <- function(network)
    neoipcr:::.network_row_effect(
      network, "infectious_agent_detection_rate_per_agent_table")(
        list(node_id = "child"), suffix = "_ssi")
  expect_identical(effect(network), 1.4)
  # A 0 has nothing to estimate an effect from, and so none held back.
  network$tables[[1L]]$pooled_ssi[[1L]] <- 0
  expect_identical(effect(network), NA_real_)
})
