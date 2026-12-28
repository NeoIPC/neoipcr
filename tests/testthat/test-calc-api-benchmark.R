# Tests for R/calc-api.R: the rows, counts, and order of the tables
# get_benchmark_data() joins, the infectious-agent tables above all.

test_that("get_benchmark_data gives a department the reference's rows of each infectious-agent table, in the reference's order, at 0 over its own denominator", {
  # The reference: Escherichia coli (1807) with third-generation cephalosporin
  # resistance (3GCR) and Staphylococcus aureus (934) as methicillin-resistant
  # S. aureus (MRSA) in department 1, Klebsiella pneumoniae (390) 3GCR
  # resistant and E. coli not in department 2, each a sepsis of its own, and
  # two more departments like each. The
  # department: E. coli 3GCR resistant and Candida albicans (2273), which the
  # reference lacks, each a sepsis of its own, over 50 patient-days.
  ref_ds <- repeat_departments(make_infection_calc_test_ds(
    forms = tibble::tibble(event_type_key = "bsi",
                           department_key = c(1L, 1L, 2L, 2L)),
    findings = tibble::tibble(
      form = 1:4,
      pathogen_key = c(1807L, 934L, 390L, 1807L),
      `3gcr` = c("yes", NA, "yes", "no"),
      car = NA_character_,
      cor = NA_character_,
      mrsa = c(NA, "yes", NA, NA),
      vre = NA_character_),
    patient_days = c(100L, 100L)))
  own_ds <- make_infection_calc_test_ds(
    forms = tibble::tibble(event_type_key = "bsi",
                           department_key = c(1L, 1L)),
    findings = tibble::tibble(
      form = 1:2,
      pathogen_key = c(1807L, 2273L),
      `3gcr` = c("yes", NA),
      car = NA_character_,
      cor = NA_character_,
      mrsa = NA_character_,
      vre = NA_character_),
    patient_days = 50L)
  own <- calculate_department_data(own_ds, use_cache = FALSE)
  ref <- calculate_reference_data(ref_ds, use_cache = FALSE)
  benchmark <- get_benchmark_data(own = own, ref = ref)
  expect_equal(nrow(benchmark$not_comparable), 0L)

  key <- function(t)
    if ("abr" %in% names(t)) paste(t$abr, t$node_id) else paste(t$node_id)
  parent_key <- function(t)
    if ("abr" %in% names(t)) paste(t$abr, t$parent_id) else paste(t$parent_id)
  for (slot in tree_tables()) {
    joined <- benchmark[[slot]]
    rows <- key(joined)
    # Every row of either dataset, once, the reference's in its order.
    expect_setequal(rows, union(key(own[[slot]]), key(ref[[slot]])))
    expect_equal(anyDuplicated(rows), 0L)
    expect_identical(rows[rows %in% key(ref[[slot]])], key(ref[[slot]]),
                     label = slot)
    # Each row follows its parent.
    child <- !is.na(joined$parent_id)
    expect_true(all(match(parent_key(joined)[child], rows) < which(child)),
                label = slot)
  }

  # The infectious agents detected over the reporting groups: the
  # department's Candida albicans adds a group the reference lacks, after the
  # reference's rows.
  detected <- benchmark$infectious_agent_detection_rate_per_agent_table
  expect_identical(
    detected$node_id,
    c(NA, "gram_reaction|positive", "gram_reaction|negative",
      "oxygen_requirement|facultative-anaerobic", "bacteria",
      "enterobacterales", "gram-positive-cocci", "fungi", "yeasts"))
  # The department has 2 infections with an infectious agent in the tree,
  # both sepsis, and none with S. aureus.
  cocci <- detected[detected$node_id %in% "gram-positive-cocci", ]
  expect_identical(cocci$n_own, 0L)
  expect_identical(cocci$total_own, 2L)
  expect_identical(cocci$pooled_own, 0)
  expect_identical(cocci$ci_lower_own, 0)
  # The backfilled share row stands at 0 of the department's two
  # infections, on the Clopper-Pearson upper limit a share's zero takes
  # over that denominator (§13.1.4 item 4 gives the family).
  expect_equal(cocci$ci_upper_own,
               neoipcr:::.clopper_pearson_ci(0L, 2L, scale = 100)$upper)
  expect_identical(cocci$n_bsi_own, 0L)
  expect_identical(cocci$total_bsi_own, 2L)
  expect_identical(cocci$pooled_bsi_own, 0)
  expect_identical(cocci$total_hap_own, 0L)
  expect_identical(cocci$pooled_hap_own, NA_real_)
  expect_identical(cocci$n_total_only_own, NA_integer_)
  # The reference does not show Candida, so its side of the row stays empty.
  yeasts <- detected[detected$node_id %in% "yeasts", ]
  expect_identical(yeasts$n_own, 1L)
  expect_true(all(is.na(yeasts[endsWith(names(yeasts), "_ref")])))

  # The density of infections with resistant infectious agents: the
  # department's MRSA block has its Total alone.
  density <- benchmark$abr_infection_rate_table
  mrsa <- density[density$abr == "mrsa", ]
  expect_identical(mrsa$node_id, ref$abr_infection_rate_table$node_id[
    ref$abr_infection_rate_table$abr == "mrsa"])
  expect_true(all(mrsa$n_own == 0L))
  expect_true(all(mrsa$total_own == 50L))
  expect_true(all(mrsa$pooled_own == 0))
  # The block's Total stands in the department's own table at 0, and the
  # rows the department's table lacks arrive as the benchmark's backfilled
  # zeros, whose interval the repair fills over the same raw days. These
  # pins hold the values, not the method behind them: one patient leaves a
  # design effect of 1, so nothing here separates the days fallback from
  # the events rule - the device-associated raw-device-days test in
  # test-calc-tables.R does - and a zero numerator prints the same upper
  # limit under the gamma-rate and the Poisson family over one exposure.
  total <- is.na(mrsa$node_id)
  expect_equal(mrsa$ci_upper_own[total],
               neoipcr:::.gamma_rate_ci(0, 50, multiplier = 1000)$upper)
  expect_equal(mrsa$ci_upper_own[!total],
               rep(neoipcr::neoipc_poisson_ci(0L, 50L, multiplier = 1000)$upper,
                   sum(!total)))

  # The resistance rates: the department has no infection in the MRSA rows'
  # denominators, so they have no rate.
  rates <- benchmark$infectious_agent_resistance_rate_table
  mrsa <- rates[rates$abr == "mrsa", ]
  expect_gt(nrow(mrsa), 0L)
  expect_true(all(mrsa$n_own == 0L))
  expect_true(all(mrsa$total_own == 0L))
  expect_true(all(is.na(mrsa$pooled_own)))
  expect_true(all(is.na(mrsa$ci_upper_own)))
  expect_true(all(mrsa$tested_n_own == 0L))
  expect_true(all(mrsa$tested_total_own == 0L))
  expect_true(all(is.na(mrsa$tested_pooled_own)))
})

test_that("get_benchmark_data gives a department all its patient-days on a density row it lacks, though its Total leaves it out", {
  # The reference: Escherichia coli (1807) with third-generation cephalosporin
  # resistance (3GCR) and Staphylococcus aureus (934) as MRSA in department 1,
  # and Klebsiella pneumoniae (390) without a 3GCR result in department 2,
  # each a sepsis of its own
  # over 100 patient-days per department; a sepsis without an infectious
  # agent in department 3, over 40 patient-days; and two more departments like
  # each.
  # The department: E. coli and the genus Kluyvera (9), neither with a 3GCR
  # result, which takes it out of the 3GCR Total, over 50 patient-days. It
  # lacks a row only where it detected no infectious agent at or beneath it, so
  # it enters the row at 0.
  ref_ds <- repeat_departments(make_infection_calc_test_ds(
    forms = tibble::tibble(event_type_key = "bsi",
                           department_key = c(1L, 1L, 2L, 3L)),
    findings = tibble::tibble(
      form = 1:3,
      pathogen_key = c(1807L, 934L, 390L),
      `3gcr` = c("yes", NA, NA),
      car = NA_character_,
      cor = NA_character_,
      mrsa = c(NA, "yes", NA),
      vre = NA_character_),
    patient_days = c(100L, 100L, 40L)))
  own_ds <- make_infection_calc_test_ds(
    forms = tibble::tibble(event_type_key = "bsi",
                           department_key = c(1L, 1L)),
    findings = tibble::tibble(
      form = 1:2,
      pathogen_key = c(1807L, 9L),
      `3gcr` = NA_character_,
      car = NA_character_,
      cor = NA_character_,
      mrsa = NA_character_,
      vre = NA_character_),
    patient_days = 50L)
  own <- calculate_department_data(own_ds, use_cache = FALSE)
  ref <- calculate_reference_data(ref_ds, use_cache = FALSE)
  benchmark <- get_benchmark_data(own = own, ref = ref)
  density <- benchmark$abr_infection_rate_ontology_table
  gcr <- density[density$abr == "3gcr", ]

  # The department's 3GCR Total leaves it out, while the rows of
  # K. pneumoniae, which it lacks, hold it at 0 over its 50 patient-days, as
  # does every row of the MRSA block, all of which it lacks.
  expect_equal(gcr$total_own[is.na(gcr$node_id)], 0L)
  klebsiella <- gcr[gcr$node_id %in% c("LPSN|genus/klebsiella",
                                       "LPSN|species/klebsiella-pneumoniae"), ]
  expect_equal(nrow(klebsiella), 2L)
  expect_true(all(klebsiella$n_own == 0L))
  expect_true(all(klebsiella$total_own == 50L))
  mrsa <- density[density$abr == "mrsa" & !is.na(density$node_id), ]
  expect_gt(nrow(mrsa), 0L)
  expect_true(all(mrsa$total_own == 50L))

  # The row of Kluyvera, which the reference lacks, stays empty on its side.
  kluyvera <- gcr[gcr$node_id %in% "LPSN|genus/kluyvera", ]
  expect_equal(nrow(kluyvera), 1L)
  expect_equal(kluyvera$n_own, 0L)
  expect_true(all(is.na(kluyvera[endsWith(names(kluyvera), "_ref")])))
})

test_that("a department with its patient-days withheld gives a lacking density row no rate", {
  # A dataset whose overview counts stand withheld carries a whole-table mark
  # on `n_patient_days`, blanking its total. A density row of the
  # resistant-agent table that such a department lacks is filled from that blank
  # slot: the row keeps the zero count the rule gives it, but the absent
  # denominator leaves it no rate, and the join raises nothing. A
  # withheld count stays withheld for the benchmark, not only for the report
  # that prints it.
  ref_ds <- repeat_departments(make_infection_calc_test_ds(
    forms = tibble::tibble(event_type_key = "bsi",
                           department_key = c(1L, 1L, 2L, 3L)),
    findings = tibble::tibble(
      form = 1:3,
      pathogen_key = c(1807L, 934L, 390L),
      `3gcr` = c("yes", NA, NA),
      car = NA_character_,
      cor = NA_character_,
      mrsa = c(NA, "yes", NA),
      vre = NA_character_),
    patient_days = c(100L, 100L, 40L)))
  own_ds <- make_infection_calc_test_ds(
    forms = tibble::tibble(event_type_key = "bsi",
                           department_key = c(1L, 1L)),
    findings = tibble::tibble(
      form = 1:2,
      pathogen_key = c(1807L, 9L),
      `3gcr` = NA_character_,
      car = NA_character_,
      cor = NA_character_,
      mrsa = NA_character_,
      vre = NA_character_),
    patient_days = 50L)
  own <- withhold_cells(
    calculate_department_data(own_ds, use_cache = FALSE), "n_patient_days")
  expect_true(is.na(own$n_patient_days$total))
  ref <- calculate_reference_data(ref_ds, use_cache = FALSE)

  benchmark <- expect_no_error(get_benchmark_data(own = own, ref = ref))
  density <- benchmark$abr_infection_rate_ontology_table
  # The genus Klebsiella, a row the department lacks, is held over the
  # department's now-absent patient-days.
  klebsiella <- density[density$abr == "3gcr" &
                          density$node_id %in% "LPSN|genus/klebsiella", ]
  expect_identical(nrow(klebsiella), 1L)
  expect_identical(klebsiella$n_own, 0L)
  expect_true(is.na(klebsiella$total_own))
  expect_true(is.na(klebsiella$pooled_own))
})

test_that("get_benchmark_data gives a department its own counts on a resistance block's rows, a value recorded for a category that cannot apply included", {
  # The department's only 3GCR result: Staphylococcus aureus (934) recorded
  # resistant, a category the list does not apply to it. The reference holds
  # the department and another one, whose Escherichia coli (1807) is not 3GCR
  # resistant, and two more like each.
  aureus <- tibble::tibble(form = 1L, pathogen_key = 934L, `3gcr` = "yes")
  coli <- tibble::tibble(form = 2L, pathogen_key = 1807L, `3gcr` = "no")
  own <- calculate_department_data(make_sepsis_findings_test_ds(aureus),
                                   use_cache = FALSE)
  ref <- calculate_reference_data(
    make_sepsis_reference_test_ds(dplyr::bind_rows(aureus, coli),
                                 department_key = 1:2),
    use_cache = FALSE)
  benchmark <- get_benchmark_data(own = own, ref = ref)
  expect_equal(nrow(benchmark$not_comparable), 0L)

  # The rows S. aureus lies beneath: the Bacteria, and over the reporting
  # groups the facultative anaerobes, the other department's E. coli among
  # them too.
  beneath <- c("bacteria", "oxygen_requirement|facultative-anaerobic",
               "LPSN|domain/bacteria")
  for (slot in c(neoipcr:::abr_infection_rate_table_names,
                 neoipcr:::infectious_agent_resistance_rate_table_names)) {
    joined <- benchmark[[slot]]
    gcr <- joined[joined$abr == "3gcr" & !is.na(joined$node_id), ]
    at <- gcr$node_id %in% beneath
    expect_gt(sum(at), 0L)
    # The department's infection, one of the 3 the reference counts there.
    expect_identical(gcr$n_own[at], rep(1L, sum(at)), label = slot)
    expect_identical(gcr$n_ref[at], rep(3L, sum(at)), label = slot)
    expect_identical(gcr$n_own[!at], rep(0L, sum(!at)), label = slot)
    if (slot %in% neoipcr:::infectious_agent_resistance_rate_table_names) {
      expect_identical(gcr$total_own[at], rep(1L, sum(at)), label = slot)
      expect_identical(gcr$total_ref[at], rep(6L, sum(at)), label = slot)
    }
  }
})

test_that("get_benchmark_data gives a department its residual row where another department of the reference records an infectious agent beneath the node", {
  # The department records the genus Staphylococcus (481) alone; the
  # reference holds it and another department with Staphylococcus aureus
  # (934).
  genus <- tibble::tibble(form = 1L, pathogen_key = 481L)
  aureus <- tibble::tibble(form = 2L, pathogen_key = 934L)
  own <- calculate_department_data(make_sepsis_findings_test_ds(genus),
                                   use_cache = FALSE)
  ref <- calculate_reference_data(
    make_sepsis_reference_test_ds(dplyr::bind_rows(genus, aureus),
                                 department_key = 1:2),
    use_cache = FALSE)
  benchmark <- get_benchmark_data(own = own, ref = ref)

  detected <- benchmark$infectious_agent_detection_rate_per_agent_ontology_table
  genus_row <- detected[detected$node_id %in% "LPSN|genus/staphylococcus", ]
  residual <- detected[
    detected$node_id %in% "LPSN|genus/staphylococcus~n.o.s.", ]
  expect_identical(genus_row$n_own, 1L)
  expect_identical(residual$n_own, genus_row$n_own)
  expect_identical(residual$total_own, genus_row$total_own)
  expect_identical(residual$n_ref, 3L)
})

test_that("get_benchmark_data keeps a residual row last among its node's children, after a child the reference lacks", {
  # The reference: the genus Enterococcus (503), not vancomycin-resistant
  # Enterococcus (VRE), in department 1, and Enterococcus faecium (1865), VRE,
  # in department 2, so that the genus has a residual row. The department:
  # Enterococcus faecalis (2345), VRE, which the reference lacks.
  ref <- calculate_reference_data(
    make_sepsis_reference_test_ds(
      tibble::tibble(form = 1:2, pathogen_key = c(503L, 1865L),
                     vre = c("no", "yes")),
      department_key = 1:2),
    use_cache = FALSE)
  own <- calculate_department_data(
    make_sepsis_findings_test_ds(
      tibble::tibble(form = 1L, pathogen_key = 2345L, vre = "yes")),
    use_cache = FALSE)
  benchmark <- get_benchmark_data(own = own, ref = ref)
  expect_equal(nrow(benchmark$not_comparable), 0L)

  genus <- "LPSN|genus/enterococcus"
  faecium <- "LPSN|species/enterococcus-faecium"
  faecalis <- "LPSN|species/enterococcus-faecalis"
  residual <- paste0(genus, "~n.o.s.")
  children <- function(tbl) tbl$node_id[tbl$parent_id %in% genus]

  # The infectious agents detected over the full ontology, and the VRE block
  # of both resistance tables over it: the reference's E. faecium, then the
  # department's E. faecalis, then the reference's residual row.
  vre <- function(tbl) tbl[tbl$abr == "vre", ]
  for (case in list(
    list(slot = "infectious_agent_detection_rate_per_agent_ontology_table",
         block = identity),
    list(slot = "abr_infection_rate_ontology_table", block = vre),
    list(slot = "infectious_agent_resistance_rate_ontology_table",
         block = vre))) {
    expect_identical(children(case$block(ref[[case$slot]])),
                     c(faecium, residual), label = case$slot)
    expect_identical(children(case$block(own[[case$slot]])), faecalis,
                     label = case$slot)
    expect_identical(children(case$block(benchmark[[case$slot]])),
                     c(faecium, faecalis, residual), label = case$slot)
  }
})

test_that("get_benchmark_data keeps the summary block above the tree, a summary row the reference lacks in the classification's order", {
  # The reference: Escherichia coli (1807) in two departments, recorded
  # carbapenem resistant in one. The department: Staphylococcus aureus (934)
  # and Acinetobacter baumannii (1660), carbapenem resistant, which add a
  # Gram-positive and an aerobic summary row the reference lacks.
  ref <- calculate_reference_data(
    make_sepsis_reference_test_ds(
      tibble::tibble(form = 1:2, pathogen_key = 1807L, car = c("yes", "no")),
      department_key = 1:2),
    use_cache = FALSE)
  own <- calculate_department_data(
    make_sepsis_findings_test_ds(
      tibble::tibble(form = 1:2, pathogen_key = c(934L, 1660L),
                     car = c(NA, "yes"))),
    use_cache = FALSE)
  benchmark <- get_benchmark_data(own = own, ref = ref)

  # The reference's rows in its order, each row the department adds after
  # its reference siblings.
  expect_identical(
    benchmark$infectious_agent_detection_rate_per_agent_table$node_id,
    c(NA, "gram_reaction|positive", "gram_reaction|negative",
      "oxygen_requirement|aerobic", "oxygen_requirement|facultative-anaerobic",
      "bacteria", "enterobacterales", "gram-negative-bacilli",
      "non-fermenting-gram-negative-bacilli", "gram-positive-cocci"))
  car <- c("gram_reaction|negative", "oxygen_requirement|aerobic",
           "oxygen_requirement|facultative-anaerobic", "bacteria",
           "enterobacterales", "gram-negative-bacilli",
           "non-fermenting-gram-negative-bacilli")
  density <- benchmark$abr_infection_rate_table
  expect_identical(density$node_id[density$abr == "car"], c(NA, car))
  rates <- benchmark$infectious_agent_resistance_rate_table
  expect_identical(rates$node_id[rates$abr == "car"], car)
})

test_that("get_benchmark_data keeps the reference's order of the summary rows attribute by attribute, a summary row it lacks within its attribute's run by the classification's order", {
  # The reference: Escherichia coli (1807), carbapenem not resistant, and
  # Bacteroides fragilis (1296), each in a department of its own. The
  # department: Staphylococcus aureus (934), Campylobacter jejuni (47), and
  # Acinetobacter baumannii (1660), carbapenem resistant, which add the
  # summary rows Gram-positive, oxygen requirement not determined, and
  # aerobic, which the reference lacks.
  ref <- calculate_reference_data(
    make_sepsis_reference_test_ds(
      tibble::tibble(form = 1:2, pathogen_key = c(1807L, 1296L),
                     car = c("no", NA)),
      department_key = 1:2),
    use_cache = FALSE)
  own <- calculate_department_data(
    make_sepsis_findings_test_ds(
      tibble::tibble(form = 1:3, pathogen_key = c(934L, 47L, 1660L),
                     car = c(NA, NA, "yes"))),
    use_cache = FALSE)
  values <- neoipcr:::internal_infectious_agent_attribute_values
  summary_ids <- paste0(values$attribute, "|", values$key)
  groups_slots <- c(
    neoipcr:::infectious_agent_detection_table_names[["groups"]],
    neoipcr:::abr_infection_rate_table_names[["groups"]],
    neoipcr:::infectious_agent_resistance_rate_table_names[["groups"]])
  block_of <- function(tbl)
    if ("abr" %in% names(tbl)) as.character(tbl$abr) else rep("", nrow(tbl))

  # No digest covers the classification's order of the attribute values, so
  # a release of the list that orders them otherwise gives the same stamps,
  # and a reference calculated under it lays out its summary rows in that
  # order. Such a reference: the calculated one with the summary rows of each
  # block reversed.
  for (slot in groups_slots) {
    tbl <- ref[[slot]]
    blocks <- block_of(tbl)
    rows <- seq_len(nrow(tbl))
    for (b in unique(blocks)) {
      summary <- which(tbl$node_id %in% summary_ids & blocks == b)
      rows[summary] <- rev(summary)
    }
    ref[[slot]] <- tbl[rows, ]
  }
  benchmark <- get_benchmark_data(own = own, ref = ref)
  expect_equal(nrow(benchmark$not_comparable), 0L)

  # Each block holds the reference's summary rows in the reference's order.
  for (slot in groups_slots) {
    joined <- benchmark[[slot]]
    for (b in unique(block_of(ref[[slot]]))) {
      theirs <- ref[[slot]]$node_id[
        block_of(ref[[slot]]) == b & ref[[slot]]$node_id %in% summary_ids]
      ours <- joined$node_id[block_of(joined) == b]
      expect_identical(ours[ours %in% theirs], theirs,
                       label = paste(slot, b))
    }
  }

  # The infectious agents detected: the Total, then the summary block, its
  # attributes in the reference's order, the oxygen requirement before the
  # Gram reaction. The run of the oxygen requirement
  # holds the reference's rows obligately and facultatively anaerobic, in its
  # order; the aerobic row opens it, the classification ordering no value the
  # reference holds of the attribute before the aerobic one; and the row of
  # the oxygen requirement not determined follows the facultatively anaerobic
  # row, which the reference places last of the values the classification
  # orders before it. The run of the Gram reaction follows, the Gram-positive
  # row before the reference's Gram-negative row. The tree follows.
  detected <- benchmark$infectious_agent_detection_rate_per_agent_table
  opening <- c(NA, "oxygen_requirement|aerobic",
               "oxygen_requirement|obligate-anaerobic",
               "oxygen_requirement|facultative-anaerobic",
               "oxygen_requirement|not-determined",
               "gram_reaction|positive", "gram_reaction|negative")
  expect_identical(detected$node_id[seq_along(opening)], opening)
  expect_false(any(detected$node_id[-seq_along(opening)] %in% summary_ids))
  # The carbapenem and the colistin blocks, in the order the reference's
  # blocks of the table show: the reference's E. coli rows, reversed, the
  # oxygen requirement first, the aerobic row of the department's
  # A. baumannii, which the reference holds in no block, opening its run,
  # before the facultatively anaerobic row.
  summary_rows <- c("oxygen_requirement|aerobic",
                    "oxygen_requirement|facultative-anaerobic",
                    "gram_reaction|negative")
  for (category in c("car", "cor")) {
    density <- benchmark$abr_infection_rate_table
    density <- density$node_id[density$abr == category]
    expect_identical(density[seq_len(4L)], c(NA, summary_rows),
                     label = category)
    expect_false(any(density[-seq_len(4L)] %in% summary_ids))
    rates <- benchmark$infectious_agent_resistance_rate_table
    rates <- rates$node_id[rates$abr == category]
    expect_identical(rates[seq_len(3L)], summary_rows, label = category)
    expect_false(any(rates[-seq_len(3L)] %in% summary_ids))
  }
})

# The `node_id`s of the summary rows, in the bundled classification's order of
# the attributes and their values.
bundled_summary_ids <- function() {
  values <- neoipcr:::internal_infectious_agent_attribute_values
  paste0(values$attribute, "|", values$key)
}

# The calculated dataset `ds` as a release of the infectious-agent list that
# orders the attribute values as `node_ids` does would lay it out: the summary
# rows of each block of its tables over the reporting groups in that order,
# on the rows they hold. No digest covers that order, so such a dataset
# carries the stamps `ds` carries.
with_summary_order <- function(ds, node_ids) {
  for (slot in groups_tables()) {
    tbl <- ds[[slot]]
    blocks <- if ("abr" %in% names(tbl)) as.character(tbl$abr)
              else rep("", nrow(tbl))
    rows <- seq_len(nrow(tbl))
    for (b in unique(blocks)) {
      summary <- which(tbl$node_id %in% node_ids & blocks == b)
      rows[summary] <- summary[order(match(tbl$node_id[summary], node_ids))]
    }
    ds[[slot]] <- tbl[rows, ]
  }
  ds
}

# The `node_id`s of the summary rows of the block of the resistance category
# `category` of `tbl`, in their order: those among `ids`, by default the
# bundled classification's.
block_summary_ids <- function(tbl, category, ids = bundled_summary_ids())
  tbl$node_id[tbl$abr %in% category & tbl$node_id %in% ids]

# The calculated dataset `ds` whose blocks of the resistance category `category`,
# in its two resistance tables over the reporting groups, hold the summary rows
# `node_ids` in this order, as those of a dataset with other infectious agents can:
# the block's own row of that key, or else another one under that key.
with_block_summary <- function(ds, category, node_ids) {
  values <- neoipcr:::internal_infectious_agent_attribute_values
  for (slot in c("abr_infection_rate_table",
                 "infectious_agent_resistance_rate_table")) {
    tbl <- ds[[slot]]
    summary <- which(tbl$abr %in% category &
                       tbl$node_id %in% bundled_summary_ids())
    before <- seq_len(min(summary) - 1L)
    held <- summary[match(node_ids, tbl$node_id[summary], nomatch = 1L)]
    after <- setdiff(seq_len(nrow(tbl)), c(before, summary))
    tbl <- tbl[c(before, held, after), ]
    at <- length(before) + seq_along(node_ids)
    tbl$node_id[at] <- node_ids
    tbl$group[at] <- values$name[match(node_ids, bundled_summary_ids())]
    ds[[slot]] <- tbl
  }
  ds
}

# The calculated dataset `ds` as a release of the infectious-agent list that
# keys the summary rows `names(keys)` as `keys` would lay it out, in each of
# its tables over the reporting groups. The digest of the tree over the
# reporting groups covers the values' keys, so datasets calculated under such
# a release are joined only with one another: every dataset of a benchmark
# is re-keyed alike, and the stamps they all keep stand in for that
# release's.
with_summary_keys <- function(ds, keys) {
  for (slot in groups_tables()) {
    rekeyed <- ds[[slot]]$node_id %in% names(keys)
    ds[[slot]]$node_id[rekeyed] <- unname(keys[ds[[slot]]$node_id[rekeyed]])
  }
  ds
}

test_that("get_benchmark_data gives a table whose rows are infectious agents the order of the first reference dataset joined into it, or else of the first dataset that holds it", {
  # A department of Escherichia coli (1807) and Staphylococcus aureus (934),
  # and a reference of the same infectious agents in two departments, each
  # also as a release of the list that orders the Gram-negative value before
  # the Gram-positive one would lay it out, with the same stamps.
  swapped <- c("gram_reaction|positive", "gram_reaction|negative")
  release <- bundled_summary_ids()
  release[match(swapped, release)] <- rev(swapped)
  agents <- tibble::tibble(form = 1:2, pathogen_key = c(1807L, 934L))
  own <- calculate_department_data(make_sepsis_findings_test_ds(agents),
                                   use_cache = FALSE)
  ref <- calculate_reference_data(
    make_sepsis_reference_test_ds(agents, department_key = 1:2),
    use_cache = FALSE)
  own_swapped <- with_summary_order(own, release)
  ref_swapped <- with_summary_order(ref, release)
  slot <- "infectious_agent_detection_rate_per_agent_table"
  summary_rows <- function(ds)
    ds[[slot]]$node_id[ds[[slot]]$node_id %in% bundled_summary_ids()]
  positive_first <- c("gram_reaction|positive", "gram_reaction|negative",
                      "oxygen_requirement|facultative-anaerobic")
  negative_first <- positive_first[c(2L, 1L, 3L)]
  expect_identical(summary_rows(own), positive_first)
  expect_identical(summary_rows(ref), positive_first)
  expect_identical(summary_rows(own_swapped), negative_first)
  expect_identical(summary_rows(ref_swapped), negative_first)

  # 1. A reference whose table is not joined gives it no order, so the
  #    department passed before it keeps its own.
  changed <- ref_swapped
  stamps <- changed$metadata$rate_definitions
  stamps$version[stamps$table == slot] <-
    stamps$version[stamps$table == slot] + 1L
  changed$metadata$rate_definitions <- stamps
  r <- benchmark_warnings(get_benchmark_data(own = own, ref = changed))
  expect_identical(r$value$not_comparable,
                   tibble::tibble(table = slot, dataset = "ref"))
  expect_identical(summary_rows(r$value), positive_first)

  # 2. Of two references joined after the department, the first gives the
  #    order, whichever it is.
  for (case in list(
    list(label = "ref, ref_swapped", first = ref, second = ref_swapped,
         expected = positive_first),
    list(label = "ref_swapped, ref", first = ref_swapped, second = ref,
         expected = negative_first))) {
    benchmark <- get_benchmark_data(own = own, ref1 = case$first,
                                    ref2 = case$second)
    expect_equal(nrow(benchmark$not_comparable), 0L, label = case$label)
    expect_identical(summary_rows(benchmark), case$expected,
                     label = case$label)
  }

  # 3. Of two departments benchmarked against each other, the first gives
  #    the order, whichever it is.
  for (case in list(
    list(label = "own, own_swapped", first = own, second = own_swapped,
         expected = positive_first),
    list(label = "own_swapped, own", first = own_swapped, second = own,
         expected = negative_first))) {
    benchmark <- get_benchmark_data(d1 = case$first, d2 = case$second)
    expect_equal(nrow(benchmark$not_comparable), 0L, label = case$label)
    expect_identical(summary_rows(benchmark), case$expected,
                     label = case$label)
  }
})

test_that("get_benchmark_data keeps an attribute's summary rows together where the reference orders its values otherwise", {
  # The reference: Escherichia coli (1807) and Staphylococcus aureus (934),
  # each in a department of its own, calculated under a release of the list
  # that orders the Gram-negative value before the Gram-positive one. The
  # department: Acinetobacter baumannii (1660), which adds the aerobic row
  # the reference lacks.
  swapped <- c("gram_reaction|positive", "gram_reaction|negative")
  release <- bundled_summary_ids()
  release[match(swapped, release)] <- rev(swapped)
  ref <- with_summary_order(
    calculate_reference_data(
      make_sepsis_reference_test_ds(
        tibble::tibble(form = 1:2, pathogen_key = c(1807L, 934L)),
        department_key = 1:2),
      use_cache = FALSE),
    release)
  own <- calculate_department_data(
    make_sepsis_findings_test_ds(
      tibble::tibble(form = 1L, pathogen_key = 1660L)),
    use_cache = FALSE)
  expect_identical(
    ref$infectious_agent_detection_rate_per_agent_table$node_id[seq_len(4L)],
    c(NA, "gram_reaction|negative", "gram_reaction|positive",
      "oxygen_requirement|facultative-anaerobic"))
  benchmark <- get_benchmark_data(own = own, ref = ref)
  expect_equal(nrow(benchmark$not_comparable), 0L)

  # The run of the Gram reaction, in the reference's order, then that of the
  # oxygen requirement, which the aerobic row opens, before the reference's
  # facultatively anaerobic row: the classification orders no value the
  # reference holds of the attribute before the aerobic one.
  detected <- benchmark$infectious_agent_detection_rate_per_agent_table
  opening <- c(NA, "gram_reaction|negative", "gram_reaction|positive",
               "oxygen_requirement|aerobic",
               "oxygen_requirement|facultative-anaerobic")
  expect_identical(detected$node_id[seq_along(opening)], opening)
  expect_false(
    any(detected$node_id[-seq_along(opening)] %in% bundled_summary_ids()))
})

test_that("get_benchmark_data places a summary row the reference lacks in its attribute's run where the reference orders the attributes otherwise", {
  # The reference: Acinetobacter baumannii (1660), calculated under a release
  # of the list that orders the oxygen requirement before the Gram reaction.
  # The department: Staphylococcus aureus (934), which adds the facultatively
  # anaerobic and the Gram-positive rows the reference lacks, and the MRSA
  # block, which the reference lacks whole.
  ids <- bundled_summary_ids()
  release <- c(ids[startsWith(ids, "oxygen_requirement|")],
               ids[startsWith(ids, "gram_reaction|")])
  ref <- with_summary_order(
    calculate_reference_data(
      make_sepsis_reference_test_ds(
        tibble::tibble(form = 1L, pathogen_key = 1660L)),
      use_cache = FALSE),
    release)
  own <- calculate_department_data(
    make_sepsis_findings_test_ds(
      tibble::tibble(form = 1L, pathogen_key = 934L)),
    use_cache = FALSE)
  expect_identical(
    ref$infectious_agent_detection_rate_per_agent_table$node_id[seq_len(3L)],
    c(NA, "oxygen_requirement|aerobic", "gram_reaction|negative"))
  benchmark <- get_benchmark_data(own = own, ref = ref)
  expect_equal(nrow(benchmark$not_comparable), 0L)

  # The run of the oxygen requirement, the facultatively anaerobic row after
  # the reference's aerobic row, which the classification orders before it,
  # then that of the Gram reaction, the Gram-positive row before the
  # reference's Gram-negative row, the classification ordering no value the
  # reference holds of the attribute before it.
  detected <- benchmark$infectious_agent_detection_rate_per_agent_table
  opening <- c(NA, "oxygen_requirement|aerobic",
               "oxygen_requirement|facultative-anaerobic",
               "gram_reaction|positive", "gram_reaction|negative")
  expect_identical(detected$node_id[seq_along(opening)], opening)
  expect_false(any(detected$node_id[-seq_along(opening)] %in% ids))
  # The MRSA block, of which the reference holds no row: its attributes in
  # the order the reference's carbapenem and colistin blocks show, the oxygen
  # requirement first.
  for (slot in c("abr_infection_rate_table",
                 "infectious_agent_resistance_rate_table")) {
    expect_identical(
      ref[[slot]]$node_id[ref[[slot]]$abr %in% c("car", "cor") &
                            ref[[slot]]$node_id %in% ids],
      rep(c("oxygen_requirement|aerobic", "gram_reaction|negative"), 2L),
      label = slot)
    expect_identical(block_summary_ids(benchmark[[slot]], "mrsa"),
                     c("oxygen_requirement|facultative-anaerobic",
                       "gram_reaction|positive"),
                     label = slot)
  }
})

test_that("get_benchmark_data lays out a block the reference holds partly in the order of the attributes its other blocks show", {
  # The reference: Staphylococcus aureus (934) and Escherichia coli (1807), each
  # in a department of its own, calculated
  # under a release of the list that orders the oxygen requirement before the
  # Gram reaction. Its 3GCR block holds the facultatively anaerobic row
  # alone, and its MRSA block both
  # attributes, in that release's order. The department:
  # E. coli, 3GCR resistant, which adds the Gram-negative row
  # to the 3GCR block.
  ids <- bundled_summary_ids()
  release <- c(ids[startsWith(ids, "oxygen_requirement|")],
               ids[startsWith(ids, "gram_reaction|")])
  ref <- with_summary_order(
    calculate_reference_data(
      make_sepsis_reference_test_ds(
        tibble::tibble(form = 1:2, pathogen_key = c(934L, 1807L)),
        department_key = 1:2),
      use_cache = FALSE),
    release) |>
    with_block_summary("3gcr", "oxygen_requirement|facultative-anaerobic")
  own <- calculate_department_data(
    make_sepsis_findings_test_ds(
      tibble::tibble(form = 1L, pathogen_key = 1807L, `3gcr` = "yes")),
    use_cache = FALSE)
  benchmark <- get_benchmark_data(own = own, ref = ref)
  expect_equal(nrow(benchmark$not_comparable), 0L)

  # In both resistance tables over the reporting groups, the 3GCR block in
  # the order of the attributes the reference's MRSA block shows, the oxygen
  # requirement first, the MRSA block as the reference holds it.
  for (slot in c("abr_infection_rate_table",
                 "infectious_agent_resistance_rate_table")) {
    expect_identical(block_summary_ids(ref[[slot]], "3gcr"),
                     "oxygen_requirement|facultative-anaerobic", label = slot)
    expect_identical(block_summary_ids(ref[[slot]], "mrsa"),
                     c("oxygen_requirement|facultative-anaerobic",
                       "gram_reaction|positive"), label = slot)
    expect_identical(block_summary_ids(benchmark[[slot]], "3gcr"),
                     c("oxygen_requirement|facultative-anaerobic",
                       "gram_reaction|negative"), label = slot)
    expect_identical(block_summary_ids(benchmark[[slot]], "mrsa"),
                     block_summary_ids(ref[[slot]], "mrsa"), label = slot)
  }
})

test_that("get_benchmark_data lays out a block the reference holds partly in the order of the values its other blocks show", {
  # The reference: Escherichia coli (1807), not 3GCR resistant, and
  # Acinetobacter baumannii (1660), not carbapenem resistant, each in a
  # department of its own, calculated under a release of the list that
  # orders the facultatively anaerobic value before the aerobic one. Its
  # carbapenem block holds both values, in that release's order, and its
  # 3GCR block, whose category the list applies to E. coli and not to
  # A. baumannii, the facultatively anaerobic one alone. The department:
  # A. baumannii recorded 3GCR resistant, a category the list does not apply
  # to it, which adds the aerobic row to the 3GCR block.
  swapped <- c("oxygen_requirement|aerobic",
               "oxygen_requirement|facultative-anaerobic")
  release <- bundled_summary_ids()
  release[match(swapped, release)] <- rev(swapped)
  ref <- with_summary_order(
    calculate_reference_data(
      make_sepsis_reference_test_ds(
        tibble::tibble(form = 1:2, pathogen_key = c(1807L, 1660L),
                       `3gcr` = c("no", NA), car = c(NA, "no")),
        department_key = 1:2),
      use_cache = FALSE),
    release)
  own <- calculate_department_data(
    make_sepsis_findings_test_ds(
      tibble::tibble(form = 1L, pathogen_key = 1660L, `3gcr` = "yes")),
    use_cache = FALSE)
  benchmark <- get_benchmark_data(own = own, ref = ref)
  expect_equal(nrow(benchmark$not_comparable), 0L)

  # In both resistance tables over the reporting groups, the 3GCR block in
  # the order of the values the reference's carbapenem block shows, the
  # aerobic row after the facultatively anaerobic one, although the bundled
  # classification orders it first.
  for (slot in c("abr_infection_rate_table",
                 "infectious_agent_resistance_rate_table")) {
    expect_identical(block_summary_ids(ref[[slot]], "car"),
                     c("gram_reaction|negative", rev(swapped)), label = slot)
    expect_identical(block_summary_ids(ref[[slot]], "3gcr"),
                     c("gram_reaction|negative",
                       "oxygen_requirement|facultative-anaerobic"),
                     label = slot)
    expect_identical(block_summary_ids(benchmark[[slot]], "3gcr"),
                     c("gram_reaction|negative", rev(swapped)), label = slot)
  }
})

test_that("get_benchmark_data keeps the order of every block of the reference where a later block holds a value before those an earlier block holds", {
  # The reference: Escherichia coli (1807) and Pseudomonas pertucinogena
  # (1691), not 3GCR resistant, and Acinetobacter baumannii (1660), not
  # carbapenem resistant, each in a department of its own. Its 3GCR block,
  # whose category the list applies to E. coli and P. pertucinogena and not
  # to A. baumannii, holds the facultatively anaerobic row and the row of the
  # oxygen requirement not determined; its carbapenem block holds the aerobic
  # row before both. The department: A. baumannii recorded 3GCR resistant, a
  # category the list does not apply to it, which adds the aerobic row to the
  # 3GCR block.
  ref <- calculate_reference_data(
    make_sepsis_reference_test_ds(
      tibble::tibble(form = 1:3, pathogen_key = c(1807L, 1691L, 1660L),
                     `3gcr` = c("no", "no", NA), car = c(NA, NA, "no")),
      department_key = 1:3),
    use_cache = FALSE)
  own <- calculate_department_data(
    make_sepsis_findings_test_ds(
      tibble::tibble(form = 1L, pathogen_key = 1660L, `3gcr` = "yes")),
    use_cache = FALSE)
  benchmark <- get_benchmark_data(own = own, ref = ref)
  expect_equal(nrow(benchmark$not_comparable), 0L)

  # In both resistance tables over the reporting groups, the carbapenem block
  # as the reference holds it, and the 3GCR block with the aerobic row before
  # the facultatively anaerobic one, as the carbapenem block orders them.
  oxygen <- c("oxygen_requirement|aerobic",
              "oxygen_requirement|facultative-anaerobic",
              "oxygen_requirement|not-determined")
  for (slot in c("abr_infection_rate_table",
                 "infectious_agent_resistance_rate_table")) {
    expect_identical(block_summary_ids(ref[[slot]], "3gcr"),
                     c("gram_reaction|negative", oxygen[-1L]), label = slot)
    expect_identical(block_summary_ids(ref[[slot]], "car"),
                     c("gram_reaction|negative", oxygen), label = slot)
    expect_identical(block_summary_ids(benchmark[[slot]], "car"),
                     c("gram_reaction|negative", oxygen), label = slot)
    expect_identical(block_summary_ids(benchmark[[slot]], "3gcr"),
                     c("gram_reaction|negative", oxygen), label = slot)
  }
})

test_that("get_benchmark_data places first, of two attributes or two values the reference's blocks let come next, the one the classification orders first", {
  # 1. The reference: Escherichia coli (1807) and Enterococcus faecalis (2345),
  #    each in a department of its own. Its
  #    3GCR block holds the facultatively anaerobic row, its VRE block the
  #    Gram-positive row, and no block both attributes. The department:
  #    E. coli, 3GCR resistant, which adds the Gram-negative
  #    row to the 3GCR block, before the reference's facultatively anaerobic
  #    row, the classification ordering the Gram reaction first.
  ref <- calculate_reference_data(
    make_sepsis_reference_test_ds(
      tibble::tibble(form = 1:2, pathogen_key = c(1807L, 2345L)),
      department_key = 1:2),
    use_cache = FALSE) |>
    with_block_summary("3gcr", "oxygen_requirement|facultative-anaerobic") |>
    with_block_summary("car", character()) |>
    with_block_summary("cor", character()) |>
    with_block_summary("vre", "gram_reaction|positive")
  own <- calculate_department_data(
    make_sepsis_findings_test_ds(
      tibble::tibble(form = 1L, pathogen_key = 1807L, `3gcr` = "yes")),
    use_cache = FALSE)
  benchmark <- get_benchmark_data(own = own, ref = ref)
  expect_equal(nrow(benchmark$not_comparable), 0L)
  for (slot in c("abr_infection_rate_table",
                 "infectious_agent_resistance_rate_table")) {
    expect_identical(block_summary_ids(ref[[slot]], "3gcr"),
                     "oxygen_requirement|facultative-anaerobic", label = slot)
    expect_identical(block_summary_ids(ref[[slot]], "vre"),
                     "gram_reaction|positive", label = slot)
    expect_identical(
      ref[[slot]]$node_id[ref[[slot]]$node_id %in% bundled_summary_ids()],
      c("oxygen_requirement|facultative-anaerobic", "gram_reaction|positive"),
      label = slot)
    expect_identical(block_summary_ids(benchmark[[slot]], "3gcr"),
                     c("gram_reaction|negative",
                       "oxygen_requirement|facultative-anaerobic"),
                     label = slot)
  }

  # 2. The reference: Escherichia coli (1807) and Staphylococcus aureus
  #    (934), each in a department of its own. Its blocks of 3GCR,
  #    carbapenems, and colistin hold the Gram-negative row, its MRSA block
  #    the Gram-positive row, and no block both. The department:
  #    Streptococcus parvulus (26), Gram-positive, carbapenem resistant, which
  #    adds the Gram-positive row and the row of the oxygen requirement not
  #    determined to the carbapenem block.
  ref <- calculate_reference_data(
    make_sepsis_reference_test_ds(
      tibble::tibble(form = 1:2, pathogen_key = c(1807L, 934L)),
      department_key = 1:2),
    use_cache = FALSE)
  own <- calculate_department_data(
    make_sepsis_findings_test_ds(
      tibble::tibble(form = 1L, pathogen_key = 26L, car = "yes")),
    use_cache = FALSE)
  benchmark <- get_benchmark_data(own = own, ref = ref)
  expect_equal(nrow(benchmark$not_comparable), 0L)

  # In both resistance tables over the reporting groups, the carbapenem block
  # with the Gram-positive row before the Gram-negative one, as the
  # classification orders them, then the run of the oxygen requirement.
  for (slot in c("abr_infection_rate_table",
                 "infectious_agent_resistance_rate_table")) {
    for (category in c("3gcr", "car", "cor"))
      expect_identical(block_summary_ids(ref[[slot]], category),
                       c("gram_reaction|negative",
                         "oxygen_requirement|facultative-anaerobic"),
                       label = paste(slot, category))
    expect_identical(block_summary_ids(ref[[slot]], "mrsa"),
                     c("gram_reaction|positive",
                       "oxygen_requirement|facultative-anaerobic"),
                     label = slot)
    expect_identical(block_summary_ids(benchmark[[slot]], "car"),
                     c("gram_reaction|positive", "gram_reaction|negative",
                       "oxygen_requirement|facultative-anaerobic",
                       "oxygen_requirement|not-determined"),
                     label = slot)
  }
})

test_that("get_benchmark_data keeps the order that the reference's blocks give two values through others, although no block holds both", {
  # The department: Campylobacter sputorum subsp. bubulus (22),
  # Gram-negative, its oxygen requirement not determined, to which the list
  # applies no category, and Acinetobacter baumannii (1660), aerobic, both
  # recorded carbapenem resistant, which add the row of the oxygen
  # requirement not determined to the carbapenem block. The reference holds
  # Escherichia coli (1807) and A. baumannii, each in a department of its own,
  # and is
  # calculated under a release of the list that orders the oxygen
  # requirement not determined before the facultatively anaerobic one, and
  # that before the aerobic one, the bundled classification ordering them
  # the other way round. Three cases:
  #   1. Its 3GCR block holds
  #      the row not determined before the facultatively anaerobic one, and
  #      its blocks of carbapenems and colistin the facultatively anaerobic
  #      row before the aerobic one: no block holds the aerobic row and the
  #      row not determined together, but the blocks order them through the
  #      facultatively anaerobic row.
  #   2. No block holds the
  #      facultatively anaerobic row, so the blocks order the aerobic row and
  #      the row not determined neither directly nor through others.
  #   3. The merge of the blocks' orders, `.merge_chains()`, given the orders
  #      of two blocks that link two values through a third, and of three
  #      blocks that link them through two others, the classification
  #      ranking the last value of each link first.
  negative <- "gram_reaction|negative"
  aerobic <- "oxygen_requirement|aerobic"
  facultative <- "oxygen_requirement|facultative-anaerobic"
  undetermined <- "oxygen_requirement|not-determined"
  release <- bundled_summary_ids()
  release[match(c(aerobic, facultative, undetermined), release)] <-
    c(undetermined, facultative, aerobic)
  own <- calculate_department_data(
    make_sepsis_findings_test_ds(
      tibble::tibble(form = 1:2, pathogen_key = c(22L, 1660L), car = "yes")),
    use_cache = FALSE)
  calculated <- with_summary_order(
    calculate_reference_data(
      make_sepsis_reference_test_ds(
        tibble::tibble(form = 1:2, pathogen_key = c(1807L, 1660L)),
        department_key = 1:2),
      use_cache = FALSE),
    release)
  cases <- list(
    linked = list(
      gcr = c(negative, undetermined, facultative),
      car = c(negative, facultative, aerobic),
      expected = c(negative, undetermined, facultative, aerobic)),
    unlinked = list(
      gcr = c(negative, undetermined),
      car = c(negative, aerobic),
      expected = c(negative, aerobic, undetermined)))
  for (name in names(cases))
    cases[[name]]$ref <- calculated |>
      with_block_summary("3gcr", cases[[name]]$gcr) |>
      with_block_summary("car", cases[[name]]$car) |>
      with_block_summary("cor", cases[[name]]$car)

  # Cases 1 and 2: in both resistance tables over the reporting groups, the
  # carbapenem block with the row not determined before the aerobic one, as
  # the reference's blocks order them through the facultatively anaerobic
  # row, and, without that row, after the aerobic one, as the classification
  # orders them.
  for (name in names(cases)) {
    case <- cases[[name]]
    benchmark <- get_benchmark_data(own = own, ref = case$ref)
    expect_equal(nrow(benchmark$not_comparable), 0L, label = name)
    for (slot in c("abr_infection_rate_table",
                   "infectious_agent_resistance_rate_table")) {
      label <- paste(name, slot)
      expect_identical(block_summary_ids(case$ref[[slot]], "3gcr"),
                       case$gcr, label = label)
      for (category in c("car", "cor"))
        expect_identical(block_summary_ids(case$ref[[slot]], category),
                         case$car, label = paste(label, category))
      expect_identical(block_summary_ids(benchmark[[slot]], "car"),
                       case$expected, label = label)
    }
  }

  # Case 3: the order the blocks give, through a third value and through two
  # others, not the classification's.
  merge <- neoipcr:::.merge_chains
  expect_identical(merge(list(c("a", "c"), c("c", "b")),
                         \(x) match(x, c("b", "a", "c"))),
                   c("a", "c", "b"))
  expect_identical(merge(list(c("a", "c"), c("c", "d"), c("d", "b")),
                         \(x) match(x, c("b", "a", "c", "d"))),
                   c("a", "c", "d", "b"))
})

test_that("get_benchmark_data places a value that the reference's blocks let come next before one that a block makes wait, although the classification orders the waiting one first", {
  # The reference, each infectious agent in a department of its own and
  # calculated under a release of the list that orders the oxygen
  # requirement not determined before the facultatively anaerobic one, and
  # that before the aerobic one, the bundled classification ordering them
  # the other way round: Escherichia coli (1807) and
  # Acinetobacter baumannii (1660), Gram-negative, and Staphylococcus aureus
  # (934). Its blocks of carbapenems and colistin hold the
  # aerobic row, the carbapenem block after the row not determined, which the
  # 3GCR block holds too, and its MRSA block the facultatively anaerobic row:
  # no block holds the facultatively anaerobic row with another value of the
  # oxygen requirement, nor links it to one. The department: E. coli,
  # facultatively anaerobic, and A. baumannii, aerobic, both recorded 3GCR
  # resistant, which add the facultatively anaerobic and the aerobic row to
  # the 3GCR block and the facultatively anaerobic row to the carbapenem
  # block.
  negative <- "gram_reaction|negative"
  positive <- "gram_reaction|positive"
  aerobic <- "oxygen_requirement|aerobic"
  facultative <- "oxygen_requirement|facultative-anaerobic"
  undetermined <- "oxygen_requirement|not-determined"
  release <- bundled_summary_ids()
  release[match(c(aerobic, facultative, undetermined), release)] <-
    c(undetermined, facultative, aerobic)
  ref <- with_summary_order(
    calculate_reference_data(
      make_sepsis_reference_test_ds(
        tibble::tibble(form = 1:3, pathogen_key = c(1807L, 1660L, 934L)),
        department_key = 1:3),
      use_cache = FALSE),
    release) |>
    with_block_summary("3gcr", c(negative, undetermined)) |>
    with_block_summary("car", c(negative, undetermined, aerobic)) |>
    with_block_summary("cor", c(negative, aerobic))
  own <- calculate_department_data(
    make_sepsis_findings_test_ds(
      tibble::tibble(form = 1:2, pathogen_key = c(1807L, 1660L),
                     `3gcr` = "yes")),
    use_cache = FALSE)
  benchmark <- get_benchmark_data(own = own, ref = ref)
  expect_equal(nrow(benchmark$not_comparable), 0L)

  # In both resistance tables over the reporting groups, the blocks of 3GCR
  # and carbapenems with the facultatively anaerobic row first of the oxygen
  # requirement, since the blocks let it come first, then the row not
  # determined, and last the aerobic row, which the carbapenem block makes
  # wait for that row, although the classification orders it first.
  for (slot in c("abr_infection_rate_table",
                 "infectious_agent_resistance_rate_table")) {
    expect_identical(block_summary_ids(ref[[slot]], "3gcr"),
                     c(negative, undetermined), label = slot)
    expect_identical(block_summary_ids(ref[[slot]], "car"),
                     c(negative, undetermined, aerobic), label = slot)
    expect_identical(block_summary_ids(ref[[slot]], "cor"),
                     c(negative, aerobic), label = slot)
    expect_identical(block_summary_ids(ref[[slot]], "mrsa"),
                     c(positive, facultative), label = slot)
    for (category in c("3gcr", "car"))
      expect_identical(block_summary_ids(benchmark[[slot]], category),
                       c(negative, facultative, undetermined, aerobic),
                       label = paste(slot, category))
  }

  # The merge of the blocks' orders, `.merge_chains()`: of the elements the
  # chains let come next, the first by the classification, so that one a
  # chain makes wait follows a free one the classification ranks after it.
  expect_identical(neoipcr:::.merge_chains(list(c("c", "a"), "b"),
                                           \(x) match(x, c("a", "b", "c"))),
                   c("b", "c", "a"))
})

test_that("get_benchmark_data places, of the values the reference's blocks let come next, one the bundle lacks after those it holds", {
  # The reference: Escherichia coli (1807) and Staphylococcus aureus (934),
  # each in a department of its own. The department: Streptococcus
  # parvulus (26), Gram-positive, carbapenem resistant. Both calculated under
  # a release of the list that keys the Gram-negative value `gram-negative`,
  # which the bundle lacks. The reference's blocks of 3GCR, carbapenems, and
  # colistin hold the Gram-negative row, its MRSA block the Gram-positive
  # row, and no block both; the department adds the Gram-positive row and
  # the row of the oxygen requirement not determined to the carbapenem block.
  keys <- c("gram_reaction|negative" = "gram_reaction|gram-negative")
  ref <- with_summary_keys(
    calculate_reference_data(
      make_sepsis_reference_test_ds(
        tibble::tibble(form = 1:2, pathogen_key = c(1807L, 934L)),
        department_key = 1:2),
      use_cache = FALSE),
    keys)
  own <- with_summary_keys(
    calculate_department_data(
      make_sepsis_findings_test_ds(
        tibble::tibble(form = 1L, pathogen_key = 26L, car = "yes")),
      use_cache = FALSE),
    keys)
  benchmark <- get_benchmark_data(own = own, ref = ref)
  expect_equal(nrow(benchmark$not_comparable), 0L)

  # In both resistance tables over the reporting groups, the carbapenem block
  # with the Gram-positive row before the Gram-negative one, whose value the
  # classification lacks, then the run of the oxygen requirement.
  ids <- c(bundled_summary_ids(), unname(keys))
  for (slot in c("abr_infection_rate_table",
                 "infectious_agent_resistance_rate_table")) {
    for (category in c("3gcr", "car", "cor"))
      expect_identical(block_summary_ids(ref[[slot]], category, ids),
                       c("gram_reaction|gram-negative",
                         "oxygen_requirement|facultative-anaerobic"),
                       label = paste(slot, category))
    expect_identical(block_summary_ids(ref[[slot]], "mrsa", ids),
                     c("gram_reaction|positive",
                       "oxygen_requirement|facultative-anaerobic"),
                     label = slot)
    expect_identical(block_summary_ids(benchmark[[slot]], "car", ids),
                     c("gram_reaction|positive", "gram_reaction|gram-negative",
                       "oxygen_requirement|facultative-anaerobic",
                       "oxygen_requirement|not-determined"),
                     label = slot)
  }
})

test_that("get_benchmark_data places first, of two values the bundle lacks that the reference's blocks let come next, the one the reference's table shows first", {
  # The reference: Escherichia coli (1807) and Staphylococcus aureus (934),
  # each in a department of its own. The department: Streptococcus
  # parvulus (26), Gram-positive, carbapenem resistant. Both calculated under
  # a release of the list that keys the Gram-negative value `g-negative` and
  # the Gram-positive one `g-positive`, neither of which the bundle holds.
  # The reference's table shows the Gram-negative row first, in its blocks
  # of 3GCR, carbapenems, and colistin, and the Gram-positive row only in its
  # MRSA block, after them; the department adds the Gram-positive row and the
  # row of the oxygen requirement not determined to the carbapenem block.
  keys <- c("gram_reaction|negative" = "gram_reaction|g-negative",
            "gram_reaction|positive" = "gram_reaction|g-positive")
  ref <- with_summary_keys(
    calculate_reference_data(
      make_sepsis_reference_test_ds(
        tibble::tibble(form = 1:2, pathogen_key = c(1807L, 934L)),
        department_key = 1:2),
      use_cache = FALSE),
    keys)
  own <- with_summary_keys(
    calculate_department_data(
      make_sepsis_findings_test_ds(
        tibble::tibble(form = 1L, pathogen_key = 26L, car = "yes")),
      use_cache = FALSE),
    keys)
  benchmark <- get_benchmark_data(own = own, ref = ref)
  expect_equal(nrow(benchmark$not_comparable), 0L)

  # In both resistance tables over the reporting groups, the carbapenem block
  # with the Gram-negative row before the Gram-positive one, in the order in
  # which the reference's table first shows them, then the run of the oxygen
  # requirement.
  ids <- c(bundled_summary_ids(), unname(keys))
  for (slot in c("abr_infection_rate_table",
                 "infectious_agent_resistance_rate_table")) {
    expect_identical(ref[[slot]]$node_id[ref[[slot]]$node_id %in% keys],
                     c(rep("gram_reaction|g-negative", 3L),
                       "gram_reaction|g-positive"),
                     label = slot)
    expect_identical(block_summary_ids(own[[slot]], "car", ids),
                     c("gram_reaction|g-positive",
                       "oxygen_requirement|not-determined"),
                     label = slot)
    expect_identical(block_summary_ids(benchmark[[slot]], "car", ids),
                     c("gram_reaction|g-negative", "gram_reaction|g-positive",
                       "oxygen_requirement|facultative-anaerobic",
                       "oxygen_requirement|not-determined"),
                     label = slot)
  }
})

test_that("get_benchmark_data places an attribute of which the reference holds no row in a table by the classification's order", {
  # Two cases, each a reference in two departments whose resistance tables
  # over the reporting groups hold summary rows of one attribute only, and a
  # department that adds a row of the other attribute to the reference's
  # block:
  #   1. Both hold Escherichia coli (1807), 3GCR resistant. The reference's 3GCR
  #      block holds the facultatively anaerobic row alone, and its other blocks
  #      no summary row. The department adds the
  #      Gram-negative row, before the reference's attribute, the
  #      classification ordering the Gram reaction first.
  #   2. Both hold Enterococcus faecalis (2345), VRE. The reference's one block,
  #      VRE, holds the Gram-positive row alone. The department adds the
  #      facultatively anaerobic row, after the reference's attribute.
  cases <- list(
    list(agent = 1807L, category = "3gcr", others = c("car", "cor"),
         held = "oxygen_requirement|facultative-anaerobic",
         expected = c("gram_reaction|negative",
                      "oxygen_requirement|facultative-anaerobic")),
    list(agent = 2345L, category = "vre", others = character(),
         held = "gram_reaction|positive",
         expected = c("gram_reaction|positive",
                      "oxygen_requirement|facultative-anaerobic")))
  for (case in cases) {
    findings <- function(form) {
      findings <- tibble::tibble(form = form, pathogen_key = case$agent)
      findings[[case$category]] <- "yes"
      findings
    }
    ref <- calculate_reference_data(
      make_sepsis_reference_test_ds(findings(1:2), department_key = 1:2),
      use_cache = FALSE) |>
      with_block_summary(case$category, case$held)
    for (category in case$others)
      ref <- with_block_summary(ref, category, character())
    own <- calculate_department_data(
      make_sepsis_findings_test_ds(findings(1L)), use_cache = FALSE)
    benchmark <- get_benchmark_data(own = own, ref = ref)
    expect_equal(nrow(benchmark$not_comparable), 0L)

    for (slot in c("abr_infection_rate_table",
                   "infectious_agent_resistance_rate_table")) {
      label <- paste(slot, case$category)
      expect_identical(
        ref[[slot]]$node_id[ref[[slot]]$node_id %in% bundled_summary_ids()],
        case$held, label = label)
      expect_identical(block_summary_ids(benchmark[[slot]], case$category),
                       case$expected, label = label)
    }
  }
})

test_that("get_benchmark_data places two attributes of which the dataset whose order a table takes holds no row in the classification's order", {
  # The department: Escherichia coli (1807), 3GCR resistant, and
  # Staphylococcus aureus (934), MRSA, whose summary rows of the Gram
  # reaction and of the oxygen requirement share a place in each table over
  # the reporting groups, the dataset whose order the table takes holding no
  # summary row there. Two cases, both of Candida albicans (2273), to which
  # the list applies no category:
  #   1. a reference in two departments, whose order the table takes
  #      wherever it is passed;
  #   2. a department passed first, whose order the table takes for want of
  #      a reference.
  own <- calculate_department_data(
    make_sepsis_findings_test_ds(
      tibble::tibble(form = 1:2, pathogen_key = c(1807L, 934L),
                     `3gcr` = c("yes", NA), mrsa = c(NA, "yes"))),
    use_cache = FALSE)
  candida <- tibble::tibble(form = 1:2, pathogen_key = 2273L)
  cases <- list(
    reference = list(
      first = calculate_reference_data(
        make_sepsis_reference_test_ds(candida, department_key = 1:2),
        use_cache = FALSE),
      benchmark = \(first) get_benchmark_data(own = own, ref = first)),
    department = list(
      first = calculate_department_data(
        make_sepsis_findings_test_ds(candida), use_cache = FALSE),
      benchmark = \(first) get_benchmark_data(candida = first, own = own)))

  # In every table over the reporting groups, the run of the Gram reaction
  # before that of the oxygen requirement, as the classification orders
  # them: in the table of the infectious agents detected, and in the blocks
  # of both resistance tables, those of the categories the list applies to
  # E. coli and the MRSA block of S. aureus.
  gram_negative <- c("gram_reaction|negative",
                     "oxygen_requirement|facultative-anaerobic")
  gram_positive <- c("gram_reaction|positive",
                     "oxygen_requirement|facultative-anaerobic")
  for (name in names(cases)) {
    first <- cases[[name]]$first
    for (slot in groups_tables())
      expect_false(any(first[[slot]]$node_id %in% bundled_summary_ids()),
                   label = paste(name, slot))
    benchmark <- cases[[name]]$benchmark(first)
    expect_equal(nrow(benchmark$not_comparable), 0L, label = name)

    detected <- benchmark$infectious_agent_detection_rate_per_agent_table
    expect_identical(
      detected$node_id[detected$node_id %in% bundled_summary_ids()],
      c("gram_reaction|positive", "gram_reaction|negative",
        "oxygen_requirement|facultative-anaerobic"),
      label = name)
    for (slot in c("abr_infection_rate_table",
                   "infectious_agent_resistance_rate_table")) {
      for (category in c("3gcr", "car", "cor"))
        expect_identical(block_summary_ids(benchmark[[slot]], category),
                         gram_negative,
                         label = paste(name, slot, category))
      expect_identical(block_summary_ids(benchmark[[slot]], "mrsa"),
                       gram_positive, label = paste(name, slot))
    }
  }
})

test_that("get_benchmark_data places the summary rows the reference lacks that share a place in the classification's order, whatever order the datasets are joined in", {
  # The reference: Escherichia coli (1807) in two departments. Then three
  # departments: Acinetobacter baumannii (1660), which adds the aerobic row;
  # Clostridium tetani (42), which adds the Gram-variable row and the row of
  # the oxygen requirement not determined; and Bacteroides fragilis (1296),
  # which adds the obligately anaerobic row.
  ref <- calculate_reference_data(
    make_sepsis_reference_test_ds(
      tibble::tibble(form = 1:2, pathogen_key = 1807L),
      department_key = 1:2),
    use_cache = FALSE)
  department <- function(pathogen_key)
    calculate_department_data(
      make_sepsis_findings_test_ds(
        tibble::tibble(form = 1L, pathogen_key = pathogen_key)),
      use_cache = FALSE)
  departments <- list(baumannii = department(1660L), tetani = department(42L),
                      fragilis = department(1296L))

  # The Gram-variable row closes the run of the Gram reaction, after the
  # reference's Gram-negative row, and the aerobic row opens that of the
  # oxygen requirement, before the reference's facultatively anaerobic row;
  # the obligately anaerobic row precedes the row of the oxygen requirement
  # not determined, both after the reference's facultatively anaerobic row,
  # whether the departments are joined with B. fragilis after C. tetani or
  # before it.
  opening <- c(NA, "gram_reaction|negative", "gram_reaction|variable",
               "oxygen_requirement|aerobic",
               "oxygen_requirement|facultative-anaerobic",
               "oxygen_requirement|obligate-anaerobic",
               "oxygen_requirement|not-determined")
  for (joined in list(c("baumannii", "tetani", "fragilis"),
                      c("baumannii", "fragilis", "tetani"))) {
    benchmark <- do.call(get_benchmark_data,
                         c(list(ref = ref), departments[joined]))
    expect_equal(nrow(benchmark$not_comparable), 0L)
    detected <- benchmark$infectious_agent_detection_rate_per_agent_table
    label <- paste(joined, collapse = ", ")
    expect_identical(detected$node_id[seq_along(opening)], opening,
                     label = label)
    expect_false(
      any(detected$node_id[-seq_along(opening)] %in% bundled_summary_ids()),
      label = label)
  }
})

test_that("get_benchmark_data keeps the order of a reference benchmarked alone whose summary row has a value the bundle lacks", {
  # The reference: Escherichia coli (1807) and Staphylococcus aureus (934),
  # each in a department of its own, as a later release of the list that
  # keys the Gram-negative value `gram-negative` would lay it out.
  ref <- calculate_reference_data(
    make_sepsis_reference_test_ds(
      tibble::tibble(form = 1:2, pathogen_key = c(1807L, 934L)),
      department_key = 1:2),
    use_cache = FALSE)
  for (slot in groups_tables()) {
    renamed <- ref[[slot]]$node_id %in% "gram_reaction|negative"
    expect_true(any(renamed), label = slot)
    ref[[slot]]$node_id[renamed] <- "gram_reaction|gram-negative"
  }
  benchmark <- get_benchmark_data(ref = ref)

  key <- function(t)
    if ("abr" %in% names(t)) paste(t$abr, t$node_id) else paste(t$node_id)
  for (slot in groups_tables())
    expect_identical(key(benchmark[[slot]]), key(ref[[slot]]), label = slot)
})

test_that("get_benchmark_data places a summary row whose value the bundle lacks, which only a department holds, last in its attribute's run", {
  # The reference: Escherichia coli (1807) and Staphylococcus aureus (934),
  # each in a department of its own. The department: Clostridium tetani (42)
  # and Ureaplasma (158), which add the rows Gram-variable, not classified by
  # the Gram stain, and of the oxygen requirement not determined; both
  # calculated under a release of the list that keys the Gram-variable value
  # `indeterminate`, which the bundle lacks.
  ref <- calculate_reference_data(
    make_sepsis_reference_test_ds(
      tibble::tibble(form = 1:2, pathogen_key = c(1807L, 934L)),
      department_key = 1:2),
    use_cache = FALSE)
  own <- calculate_department_data(
    make_sepsis_findings_test_ds(
      tibble::tibble(form = 1:2, pathogen_key = c(42L, 158L))),
    use_cache = FALSE)
  slot <- "infectious_agent_detection_rate_per_agent_table"
  renamed <- own[[slot]]$node_id %in% "gram_reaction|variable"
  expect_equal(sum(renamed), 1L)
  own[[slot]]$node_id[renamed] <- "gram_reaction|indeterminate"
  benchmark <- get_benchmark_data(own = own, ref = ref)
  expect_equal(nrow(benchmark$not_comparable), 0L)

  # The run of the Gram reaction: the reference's rows, the row not
  # classified by the Gram stain after them, the classification ordering both
  # values before its own, and the row whose value the bundle lacks last;
  # then that of the oxygen requirement.
  detected <- benchmark[[slot]]
  opening <- c(NA, "gram_reaction|positive", "gram_reaction|negative",
               "gram_reaction|none", "gram_reaction|indeterminate",
               "oxygen_requirement|facultative-anaerobic",
               "oxygen_requirement|not-determined")
  expect_identical(detected$node_id[seq_along(opening)], opening)
  expect_false(any(detected$node_id[-seq_along(opening)] %in%
                     c(bundled_summary_ids(), "gram_reaction|indeterminate")))
})

test_that("get_benchmark_data places a summary row the reference lacks by none of the reference's rows whose value the bundle lacks", {
  # The reference: Escherichia coli (1807) and Staphylococcus aureus (934),
  # each in a department of its own, as a later release of the list that
  # keys the Gram-negative value `gram-negative` would lay it out. The
  # department: Clostridium tetani (42) and Ureaplasma (158), which add the
  # Gram-variable row, the row not classified by the Gram stain, and the row
  # of the oxygen requirement not determined.
  ref <- calculate_reference_data(
    make_sepsis_reference_test_ds(
      tibble::tibble(form = 1:2, pathogen_key = c(1807L, 934L)),
      department_key = 1:2),
    use_cache = FALSE)
  for (slot in groups_tables()) {
    renamed <- ref[[slot]]$node_id %in% "gram_reaction|negative"
    expect_true(any(renamed), label = slot)
    ref[[slot]]$node_id[renamed] <- "gram_reaction|gram-negative"
  }
  own <- calculate_department_data(
    make_sepsis_findings_test_ds(
      tibble::tibble(form = 1:2, pathogen_key = c(42L, 158L))),
    use_cache = FALSE)
  benchmark <- get_benchmark_data(own = own, ref = ref)
  expect_equal(nrow(benchmark$not_comparable), 0L)

  # The run of the Gram reaction: the reference's Gram-positive row, the only
  # one of its rows whose value the classification orders before the
  # department's values, which follow it in the classification's order; then
  # the reference's row whose value the classification lacks, after which
  # the classification places none of them; then the run of the oxygen
  # requirement.
  detected <- benchmark$infectious_agent_detection_rate_per_agent_table
  opening <- c(NA, "gram_reaction|positive", "gram_reaction|variable",
               "gram_reaction|none", "gram_reaction|gram-negative",
               "oxygen_requirement|facultative-anaerobic",
               "oxygen_requirement|not-determined")
  expect_identical(detected$node_id[seq_along(opening)], opening)
  expect_false(any(detected$node_id[-seq_along(opening)] %in%
                     c(bundled_summary_ids(), "gram_reaction|gram-negative")))
})

test_that("get_benchmark_data keeps the summary rows the reference lacks whose values the bundle lacks, and the siblings it lacks, in the order the datasets are passed", {
  # The reference: Escherichia coli (1807) and Staphylococcus aureus (934),
  # each in a department of its own. Two departments, calculated under a
  # release of the list that keys the Gram-variable value `indeterminate`
  # and the value not classified by the Gram stain `not-classified`, neither
  # of which the bundle holds: Clostridium tetani (42), which adds the
  # Gram-variable row, the row of the oxygen requirement not determined, and
  # the group of the anaerobes beneath the Bacteria; and Ureaplasma (158),
  # which adds the row not classified by the Gram stain and the group of the
  # other bacteria beneath the Bacteria.
  ref <- calculate_reference_data(
    make_sepsis_reference_test_ds(
      tibble::tibble(form = 1:2, pathogen_key = c(1807L, 934L)),
      department_key = 1:2),
    use_cache = FALSE)
  slot <- "infectious_agent_detection_rate_per_agent_table"
  department <- function(pathogen_key, bundled, released) {
    ds <- calculate_department_data(
      make_sepsis_findings_test_ds(
        tibble::tibble(form = 1L, pathogen_key = pathogen_key)),
      use_cache = FALSE)
    renamed <- ds[[slot]]$node_id %in% bundled
    expect_equal(sum(renamed), 1L)
    ds[[slot]]$node_id[renamed] <- released
    ds
  }
  departments <- list(
    tetani = department(42L, "gram_reaction|variable",
                        "gram_reaction|indeterminate"),
    ureaplasma = department(158L, "gram_reaction|none",
                            "gram_reaction|not-classified"))
  released <- c(tetani = "gram_reaction|indeterminate",
                ureaplasma = "gram_reaction|not-classified")
  groups <- c(tetani = "anaerobes", ureaplasma = "other-bacteria")

  # Whichever order the departments are passed in, the run of the Gram
  # reaction holds the reference's rows, then the departments' rows whose
  # values the bundle lacks, which share the last place of the run, in that
  # order; and beneath the Bacteria, the reference's groups precede the
  # departments' groups, in that order too.
  for (passed in list(c("tetani", "ureaplasma"), c("ureaplasma", "tetani"))) {
    benchmark <- do.call(get_benchmark_data,
                         c(list(ref = ref), departments[passed]))
    expect_equal(nrow(benchmark$not_comparable), 0L)
    detected <- benchmark[[slot]]
    label <- paste(passed, collapse = ", ")
    opening <- c(NA, "gram_reaction|positive", "gram_reaction|negative",
                 unname(released[passed]),
                 "oxygen_requirement|facultative-anaerobic",
                 "oxygen_requirement|not-determined")
    expect_identical(detected$node_id[seq_along(opening)], opening,
                     label = label)
    expect_identical(detected$node_id[detected$parent_id %in% "bacteria"],
                     c("enterobacterales", "gram-positive-cocci",
                       unname(groups[passed])),
                     label = label)
  }
})

test_that("get_benchmark_data lays out the summary rows whose values neither the reference nor the bundle holds in each block in their order in the joined table, which can differ between blocks", {
  # The reference: Escherichia coli (1807) in two departments, which holds
  # the facultatively anaerobic row alone of the oxygen requirement. Two
  # departments, both calculated under a release of the list that keys the
  # obligately anaerobic value `anaerobic-x` and the value of the oxygen
  # requirement not determined `undetermined-x`, neither of which the bundle
  # holds:
  #   1. `d1`: Bacteroides vulgatus (197), obligately anaerobic, to which
  #      the list applies carbapenems alone, and Pasteurella canis (491),
  #      oxygen requirement not determined, colistin alone;
  #   2. `d2`: Streptococcus parvulus (26), Gram-positive, oxygen requirement
  #      not determined, carbapenems alone, and Prevotella tannerae (526),
  #      obligately anaerobic, colistin alone.
  # Department 1 adds one value to the carbapenem block and the other to the
  # colistin block, and department 2 adds them the other way round.
  anaerobic <- "oxygen_requirement|anaerobic-x"
  undetermined <- "oxygen_requirement|undetermined-x"
  keys <- c("oxygen_requirement|obligate-anaerobic" = anaerobic,
            "oxygen_requirement|not-determined" = undetermined)
  ref <- with_summary_keys(
    calculate_reference_data(
      make_sepsis_reference_test_ds(
        tibble::tibble(form = 1:2, pathogen_key = 1807L),
        department_key = 1:2),
      use_cache = FALSE),
    keys)
  department <- function(pathogen_key)
    with_summary_keys(
      calculate_department_data(
        make_sepsis_findings_test_ds(
          tibble::tibble(form = 1:2, pathogen_key = pathogen_key)),
        use_cache = FALSE),
      keys)
  departments <- list(d1 = department(c(197L, 491L)),
                      d2 = department(c(26L, 526L)))
  ids <- c(bundled_summary_ids(), unname(keys))
  for (slot in c("abr_infection_rate_table",
                 "infectious_agent_resistance_rate_table")) {
    expect_false(any(ref[[slot]]$node_id %in% keys), label = slot)
    expect_identical(
      block_summary_ids(departments$d1[[slot]], c("car", "cor"), ids),
      c("gram_reaction|negative", anaerobic,
        "gram_reaction|negative", undetermined),
      label = slot)
    expect_identical(
      block_summary_ids(departments$d2[[slot]], c("car", "cor"), ids),
      c("gram_reaction|positive", undetermined,
        "gram_reaction|negative", anaerobic),
      label = slot)
  }

  # In both resistance tables over the reporting groups, the run of the
  # oxygen requirement of each block ends with the two values the
  # departments add, in the order in which the department passed first adds
  # them to that block, so that the carbapenem and the colistin blocks order
  # them otherwise, whichever department is passed first.
  opening <- c("gram_reaction|negative",
               "oxygen_requirement|facultative-anaerobic")
  cases <- list(
    list(passed = c("d1", "d2"),
         car = c(anaerobic, undetermined), cor = c(undetermined, anaerobic)),
    list(passed = c("d2", "d1"),
         car = c(undetermined, anaerobic), cor = c(anaerobic, undetermined)))
  for (case in cases) {
    benchmark <- do.call(get_benchmark_data,
                         c(list(ref = ref), departments[case$passed]))
    expect_equal(nrow(benchmark$not_comparable), 0L)
    for (slot in c("abr_infection_rate_table",
                   "infectious_agent_resistance_rate_table")) {
      label <- paste(slot, paste(case$passed, collapse = ", "))
      expect_identical(block_summary_ids(benchmark[[slot]], "car", ids),
                       c("gram_reaction|positive", opening, case$car),
                       label = label)
      expect_identical(block_summary_ids(benchmark[[slot]], "cor", ids),
                       c(opening, case$cor), label = label)
    }
  }
})

test_that("get_benchmark_data places a summary row of an attribute the bundle lacks as a top-level row of the tree, where the reference places it", {
  # The reference: Escherichia coli (1807) and Staphylococcus aureus (934),
  # each in a department of its own, as a version of neoipcr whose bundle
  # has an attribute of spore formation would lay it out, its Gram-negative
  # row in each table over the reporting groups re-keyed as that attribute's
  # row `spore_formation|none`. Only such a version calculates a dataset
  # holding the attribute, whose digest of the tree over the reporting groups
  # then differs from this version's, so it is benchmarked alone.
  ref <- calculate_reference_data(
    make_sepsis_reference_test_ds(
      tibble::tibble(form = 1:2, pathogen_key = c(1807L, 934L)),
      department_key = 1:2),
    use_cache = FALSE)
  for (slot in groups_tables()) {
    rekeyed <- ref[[slot]]$node_id %in% "gram_reaction|negative"
    expect_true(any(rekeyed), label = slot)
    ref[[slot]]$node_id[rekeyed] <- "spore_formation|none"
  }
  expect_identical(
    ref$infectious_agent_detection_rate_per_agent_table$node_id[seq_len(4L)],
    c(NA, "gram_reaction|positive", "spore_formation|none",
      "oxygen_requirement|facultative-anaerobic"))
  benchmark <- get_benchmark_data(ref = ref)

  # The summary block of the Gram reaction and the oxygen requirement; then
  # the tree, whose first top-level row is the row of spore formation, which
  # the reference places before the Bacteria.
  expect_identical(
    benchmark$infectious_agent_detection_rate_per_agent_table$node_id,
    c(NA, "gram_reaction|positive",
      "oxygen_requirement|facultative-anaerobic", "spore_formation|none",
      "bacteria", "enterobacterales", "gram-positive-cocci"))
  # The 3GCR block of E. coli in both resistance tables, the density of
  # infections with resistant infectious agents opening it with the block's
  # Total.
  gcr <- c("oxygen_requirement|facultative-anaerobic", "spore_formation|none",
           "bacteria", "enterobacterales")
  for (case in list(list(slot = "abr_infection_rate_table",
                         expected = c(NA, gcr)),
                    list(slot = "infectious_agent_resistance_rate_table",
                         expected = gcr))) {
    joined <- benchmark[[case$slot]]
    expect_identical(joined$node_id[joined$abr == "3gcr"], case$expected,
                     label = case$slot)
  }
})

test_that("get_benchmark_data gives a department without a detection any category applies to the reference's rows of the resistance rates, at 0 over 0", {
  # The reference: Escherichia coli (1807), 3GCR resistant, and
  # Staphylococcus aureus (934), MRSA. The department: Candida albicans
  # (2273), to which the list applies no category, without a result.
  ref <- calculate_reference_data(
    make_sepsis_reference_test_ds(
      tibble::tibble(form = 1:2, pathogen_key = c(1807L, 934L),
                     `3gcr` = c("yes", NA), mrsa = c(NA, "yes")),
      department_key = 1:2),
    use_cache = FALSE)
  own <- calculate_department_data(
    make_sepsis_findings_test_ds(
      tibble::tibble(form = 1L, pathogen_key = 2273L)),
    use_cache = FALSE)
  benchmark <- get_benchmark_data(own = own, ref = ref)

  for (slot in neoipcr:::infectious_agent_resistance_rate_table_names) {
    # The department's table has no rows, but its columns.
    expect_equal(nrow(own[[slot]]), 0L)
    expect_gt(ncol(own[[slot]]), 0L)
    joined <- benchmark[[slot]]
    expect_identical(paste(joined$abr, joined$node_id),
                     paste(ref[[slot]]$abr, ref[[slot]]$node_id), label = slot)
    expect_gt(nrow(joined), 0L)
    zero <- rep(0L, nrow(joined))
    none <- rep(NA_real_, nrow(joined))
    expect_identical(joined$n_own, zero, label = slot)
    expect_identical(joined$total_own, zero, label = slot)
    expect_identical(joined$pooled_own, none, label = slot)
    expect_identical(joined$tested_n_own, zero, label = slot)
    expect_identical(joined$tested_total_own, zero, label = slot)
    expect_identical(joined$tested_pooled_own, none, label = slot)
  }
})

# The columns of `rows`, rows of a benchmark table, that hold a value of the
# dataset named `ref`.
ref_values <- function(rows) {
  columns <- names(rows)[endsWith(names(rows), "_ref")]
  columns[vapply(rows[columns], \(column) any(!is.na(column)), logical(1))]
}

test_that("get_benchmark_data leaves the reference's side of a row that the reference lacks empty", {
  # The reference: 15 departments of 100 patient-days, each with 5 sepsis with
  # Escherichia coli (1807). The department: Enterococcus faecalis (2345),
  # VRE, which the reference lacks. Fewer than 3 departments found it, which
  # says nothing of whether none did, so no cell there may read as a 0.
  ref <- calculate_reference_data(
    make_sepsis_reference_test_ds(
      tibble::tibble(form = 1:25, pathogen_key = 1807L),
      department_key = rep(1:5, each = 5)),
    use_cache = FALSE)
  own <- calculate_department_data(
    make_sepsis_findings_test_ds(
      tibble::tibble(form = 1L, pathogen_key = 2345L, vre = "yes")),
    use_cache = FALSE)
  benchmark <- get_benchmark_data(own = own, ref = ref)

  # The infectious agents detected.
  for (slot in neoipcr:::infectious_agent_detection_table_names) {
    joined <- benchmark[[slot]]
    lacking <- !joined$node_id %in% ref[[slot]]$node_id
    expect_gt(sum(lacking), 0L)
    expect_false(any(is.na(joined$n_own[lacking])), label = slot)
    expect_identical(ref_values(joined[lacking, ]), character(), label = slot)
    expect_identical(unique(joined$quartile_departments_ref[!lacking]), 15L,
                     label = slot)
  }
  # The infections with resistant infectious agents: no infectious agent of the
  # reference can be VRE, so its Total of the block is withheld, too.
  for (slot in c(neoipcr:::abr_infection_rate_table_names,
                 neoipcr:::infectious_agent_resistance_rate_table_names)) {
    joined <- benchmark[[slot]]
    vre <- joined[joined$abr == "vre", ]
    expect_gt(sum(!is.na(vre$node_id)), 0L)
    expect_false(any(is.na(vre$n_own)), label = slot)
    expect_identical(ref_values(vre), character(), label = slot)
  }
})

test_that("get_benchmark_data leaves a row of the resistance rates empty that the reference lacks inside a block it holds", {
  # The reference: 15 departments of 100 patient-days, each with 5 sepsis with
  # Escherichia coli (1807), each with a 3GCR result, 1 of them resistant.
  ref <- calculate_reference_data(
    make_sepsis_reference_test_ds(
      tibble::tibble(form = 1:25, pathogen_key = 1807L,
                     `3gcr` = rep(c("yes", "no", "no", "no", "no"), 5)),
      department_key = rep(1:5, each = 5)),
    use_cache = FALSE)
  # A department with rows the reference lacks inside the 3GCR block, whose
  # quartiles the reference's departments enter: Klebsiella pneumoniae (390),
  # 3GCR resistant, beside E. faecalis, VRE. Over the full ontology its genus
  # and species are rows the reference lacks; over the reporting groups it
  # shares E. coli's rows.
  klebsiella <- calculate_department_data(
    make_sepsis_findings_test_ds(
      tibble::tibble(form = 1:2, pathogen_key = c(2345L, 390L),
                     vre = c("yes", NA), `3gcr` = c(NA, "yes"))),
    use_cache = FALSE)
  benchmark <- get_benchmark_data(own = klebsiella, ref = ref)
  expect_equal(nrow(benchmark$not_comparable), 0L)
  # In the 3GCR block, the reference's 15 departments enter the quartiles of
  # the rows it holds; the rows it lacks there and the VRE rows stay empty.
  ontology <- neoipcr:::infectious_agent_resistance_rate_table_names[[
    "ontology"]]
  for (slot in neoipcr:::infectious_agent_resistance_rate_table_names) {
    source <- ref[[slot]]
    joined <- benchmark[[slot]]
    gcr <- joined[joined$abr == "3gcr", ]
    lacking <- !gcr$node_id %in% source$node_id[source$abr == "3gcr"]
    expect_identical(sort(gcr$node_id[lacking]),
                     if (slot == ontology)
                       c("LPSN|genus/klebsiella",
                         "LPSN|species/klebsiella-pneumoniae")
                     else character(),
                     label = slot)
    expect_identical(gcr$quartile_departments_ref,
                     dplyr::if_else(lacking, NA_integer_, 15L), label = slot)
    expect_identical(ref_values(gcr[lacking, ]), character(), label = slot)
    vre <- joined[joined$abr == "vre", ]
    expect_gt(nrow(vre), 0L)
    expect_identical(ref_values(vre), character(), label = slot)
  }
})

test_that("get_benchmark_data gives a department 0 with its interval on a row that only the reference holds", {
  # The reference: 15 departments of 100 patient-days, each with 5 sepsis with
  # Escherichia coli (1807). The department: Enterococcus faecalis (2345), VRE.
  ref <- calculate_reference_data(
    make_sepsis_reference_test_ds(
      tibble::tibble(form = 1:25, pathogen_key = 1807L),
      department_key = rep(1:5, each = 5)),
    use_cache = FALSE)
  own <- calculate_department_data(
    make_sepsis_findings_test_ds(
      tibble::tibble(form = 1L, pathogen_key = 2345L, vre = "yes")),
    use_cache = FALSE)
  benchmark <- get_benchmark_data(own = own, ref = ref)

  for (slot in neoipcr:::infectious_agent_detection_table_names) {
    joined <- benchmark[[slot]]
    # The 0 stands over the total the rows share and
    # keeps its interval, and the one patient with an infection contributes to
    # it, as to the department's own rows.
    own_lacking <- !joined$node_id %in% own[[slot]]$node_id
    expect_gt(sum(own_lacking), 0L, label = slot)
    own_row <- joined[own_lacking, ][1, ]
    expect_equal(own_row[["n_own"]], 0L, label = slot)
    expect_false(is.na(own_row[["ci_upper_own"]]), label = slot)
    expect_identical(own_row[["no_interval_own"]], FALSE, label = slot)
    expect_identical(own_row[["df_low_own"]], FALSE, label = slot)
    expect_identical(own_row[["few_patients_own"]], TRUE, label = slot)
    expect_equal(own_row[["n_contributing_patients_own"]], 1L, label = slot)
    # Here the department reports one infection, so its backfilled share's
    # effective value is that denominator of 1, below the threshold and
    # sparse: the flag is the engine's, not a hard-set TRUE.
    expect_equal(own_row[["effective_value_own"]], own_row[["total_own"]],
                 label = slot)
    expect_identical(own_row[["sparse_data_own"]], TRUE, label = slot)
  }
})

test_that("a 0 the benchmark fills for a department carries its number of patients, and few_patients below 9 alone", {
  # The reference holds Escherichia coli resistant to 3GCR and a carbapenem, the
  # department only Staphylococcus aureus and amoxicillin, so the benchmark fills
  # its side of the E. coli and carbapenem rows. Every patient has patient-days
  # and one sepsis with an agent, so all of them contribute to each filled row,
  # as they do to the department's own rows over the same denominators.
  ref <- calculate_reference_data(
    make_clustered_calc_test_ds(
      tibble::tibble(patient_key = 1:5, department_key = 1:5,
                     patient_days = 50L, ab_days = 5L),
      forms = tibble::tibble(event_type_key = "bsi", stay = 1:5),
      findings = tibble::tibble(form = 1:5, pathogen_key = 1807L,
                                `3gcr` = "yes"),
      substances = tibble::tibble(stay = 1:5, substance_code = "J01DH02",
                                  days = 5L)),
    use_cache = FALSE)
  filled <- function(n_patients) {
    patients <- seq_len(n_patients)
    own <- calculate_department_data(
      make_clustered_calc_test_ds(
        tibble::tibble(patient_key = patients, department_key = 1L,
                       patient_days = 50L, ab_days = 5L),
        forms = tibble::tibble(event_type_key = "bsi", stay = patients),
        findings = tibble::tibble(form = patients, pathogen_key = 934L,
                                  mrsa = "no"),
        substances = tibble::tibble(stay = patients,
                                    substance_code = "J01CA04", days = 5L)),
      use_cache = FALSE)
    bm <- get_benchmark_data(own = own, ref = ref)
    row <- function(slot, where) {
      tbl <- bm[[slot]]
      tbl <- tbl[where(tbl) %in% TRUE, ]
      expect_equal(nrow(tbl), 1L, label = slot)
      expect_equal(tbl$n_own, 0L, label = slot)
      expect_false(tbl$no_interval_own, label = slot)
      tibble::tibble(few = tbl$few_patients_own,
                     n = tbl$n_contributing_patients_own)
    }
    dplyr::bind_rows(
      row("antibiotic_utilization_table", \(t) t$row_id == "J01DH02"),
      row("abr_infection_rate_table",
          \(t) t$abr == "3gcr" & t$group == "Enterobacterales"),
      row("infectious_agent_detection_rate_per_agent_table",
          \(t) t$group == "Enterobacterales"))
  }
  nine <- filled(9L)
  expect_equal(nine$n, rep(9L, 3L))
  expect_identical(nine$few, rep(FALSE, 3L))
  eight <- filled(8L)
  expect_equal(eight$n, rep(8L, 3L))
  expect_identical(eight$few, rep(TRUE, 3L))
})

# One dataset per side of a benchmark whose sides share no infectious agent, no
# substance, and no resistance: `patients` patients of 50 patient-days, the
# patients of `nec` with a necrotizing enterocolitis and its secondary
# bloodstream infection, the others with a sepsis, each with the infectious
# agent `agent`, the resistance `resistance`, and 5 days of `substance`.
make_benchmark_side_ds <- function(patients, department, agent, resistance,
                                   substance, nec = integer()) {
  is_nec <- patients %in% nec
  findings <- tibble::tibble(form = patients, pathogen_key = agent,
                             secondary_bsi = is_nec)
  findings[[resistance]] <- "yes"
  make_clustered_calc_test_ds(
    tibble::tibble(patient_key = patients, department_key = department,
                   patient_days = 50L, ab_days = 5L),
    forms = tibble::tibble(event_type_key = ifelse(is_nec, "nec", "bsi"),
                           stay = patients,
                           sec_bsi = ifelse(is_nec, "1", NA)),
    findings = findings,
    substances = tibble::tibble(stay = patients, substance_code = substance,
                                days = 5L))
}

test_that("a 0 the benchmark fills for a department carries the number of patients of its own infection type", {
  # Three patients with a sepsis and seven with a necrotizing enterocolitis,
  # each with Staphylococcus aureus, beside a reference of Escherichia coli.
  own <- calculate_department_data(
    make_benchmark_side_ds(1:10, 1L, 934L, "mrsa", "J01CA04", nec = 4:10),
    use_cache = FALSE)
  ref <- calculate_reference_data(
    make_benchmark_side_ds(1:5, 1:5, 1807L, "3gcr", "J01DH02"),
    use_cache = FALSE)
  tbl <- get_benchmark_data(
    own = own, ref = ref)$infectious_agent_detection_rate_per_agent_table
  row <- tbl[tbl$group %in% "Enterobacterales", ]
  expect_equal(row$n_own, 0L)
  expect_equal(row$n_contributing_patients_own, 10L)
  expect_false(row$few_patients_own)
  expect_equal(row$n_contributing_patients_bsi_own, 3L)
  expect_true(row$few_patients_bsi_own)
  expect_equal(row$n_contributing_patients_nec_own, 7L)
  expect_true(row$few_patients_nec_own)
})

test_that("a 0 the benchmark fills for a reference names its departments as the reason from 4 of them, and not from 5", {
  own <- calculate_department_data(
    make_benchmark_side_ds(1:3, 1L, 934L, "mrsa", "J01CA04"),
    use_cache = FALSE)
  few <- function(n_dep) {
    departments <- seq_len(n_dep)
    ref <- calculate_reference_data(
      make_benchmark_side_ds(departments, departments, 1807L, "3gcr",
                             "J01DH02"), use_cache = FALSE)
    # The rows of the infection types are the same for every dataset, so a
    # reference lacks one only if its table was stored without it.
    infections <- ref$incidence_density_rate_table
    ref$incidence_density_rate_table <- infections[infections$inf != "si", ]
    bm <- get_benchmark_data(own = own, ref = ref)
    # The flag of the one row of `slot` that `is_row` finds in the benchmark and
    # the reference lacks. `suffix` names the figure.
    filled <- function(slot, is_row, suffix = "") {
      expect_false(any(is_row(ref[[slot]]) %in% TRUE), label = slot)
      row <- bm[[slot]][is_row(bm[[slot]]) %in% TRUE, ]
      expect_equal(nrow(row), 1L, label = slot)
      expect_equal(row[[paste0("pooled", suffix, "_ref")]], 0, label = slot)
      expect_true(row[[paste0("no_interval", suffix, "_ref")]], label = slot)
      row[[paste0("few_departments", suffix, "_ref")]]
    }
    substance <- \(t) t$row_id == "J01CA04"
    c(rate = filled("incidence_density_rate_table", \(t) t$inf == "si"),
      substance = filled("antibiotic_utilization_table", substance),
      substance_share = filled("antibiotic_utilization_table", substance,
                               "_share"))
  }
  four <- few(4L)
  expect_true(all(four), label = toString(names(four)[!four]))
  five <- few(5L)
  expect_false(any(five), label = toString(names(five)[five]))
})

test_that("the benchmark keeps a department's unknown days of a factor apart from none", {
  # The department's forms leave the catheter days blank and state 0 days of
  # human milk. The count of the first is unknown, that of the second 0.
  ref <- calculate_reference_data(make_reference_interval_ds(5L),
                                  use_cache = FALSE)
  ds <- make_reference_interval_ds(1L)
  ds$surveillanceEndData$cvc_days <- NA_integer_
  ds$surveillanceEndData$human_milk_days <- 0L
  own <- calculate_department_data(ds, use_cache = FALSE)
  joined <- get_benchmark_data(own = own, ref = ref)$usage_density_rate_table
  days <- stats::setNames(joined$days_own, joined$factor)
  expect_identical(days[["cvc"]], NA_integer_)
  expect_identical(days[["human_milk"]], 0L)
  expect_identical(joined$rate_own[joined$factor == "cvc"], NA_real_)
  expect_equal(joined$rate_own[joined$factor == "human_milk"], 0)
})

test_that("get_benchmark_data completes an unnamed dataset's side by its role", {
  # A dataset passed without an argument name joins under its bare column
  # names; the rows it lacks stand by their side's role exactly as a named
  # side's do: a group node reads as 0 on a department's side and stays empty on
  # a reference's. The surgery fill's unnamed-side case stands in its own test.
  rich_ds <- repeat_departments(make_calc_test_ds())
  poor_ds <- make_infection_calc_test_ds(
    tibble::tibble(event_type_key = "bsi"))
  own_rich <- calculate_department_data(rich_ds, use_cache = FALSE)
  ref_poor <- calculate_reference_data(poor_ds, use_cache = FALSE)
  ref_rich <- calculate_reference_data(rich_ds, use_cache = FALSE)
  own_poor <- calculate_department_data(poor_ds, use_cache = FALSE)
  # The unnamed case reaches the benchmark through a dataset written before
  # the contributors slot and the index of withheld cells: one that carries
  # either must be named, so the
  # bare-name shape strips the slots, as a stored older dataset holds none.
  ref_poor[c("table_contributors", "withheld")] <- NULL
  own_poor$table_contributors <- NULL

  bare_ref_benchmark <- get_benchmark_data(own = own_rich, ref_poor)
  bare_own_benchmark <- get_benchmark_data(ref = ref_rich, own_poor)

  agent_slot <- "infectious_agent_detection_rate_per_agent_table"
  detected <- bare_ref_benchmark[[agent_slot]]
  lacking_agent <- !detected$node_id %in% ref_poor[[agent_slot]]$node_id
  expect_gt(sum(lacking_agent), 0L)
  bare <- intersect(names(detected),
                    setdiff(names(ref_poor[[agent_slot]]),
                            c("level", "rank", "node_id", "parent_id", "group")))
  expect_true(all(c("n", "total", "no_interval", "q1_ci_lower_open") %in% bare))
  expect_true(all(is.na(detected[lacking_agent, bare])))
  # The department holds no named detection, so its denominator is 0 and its side
  # stands figure-less over it, with the flags of its role.
  detected_own <- bare_own_benchmark[[agent_slot]]
  lacking_own <- !detected_own$node_id %in% own_poor[[agent_slot]]$node_id
  expect_gt(sum(lacking_own), 0L)
  own_row <- detected_own[lacking_own, ][1, ]
  expect_equal(own_row[["n"]], 0L)
  expect_equal(own_row[["total"]], 0L)
  expect_true(is.na(own_row[["pooled"]]))
  expect_true(is.na(own_row[["effective_value"]]))
  expect_true(isTRUE(own_row[["no_interval"]]))
  expect_true(isTRUE(own_row[["sparse_data"]]))
  expect_identical(own_row[["few_patients"]], TRUE)
})

test_that("the benchmark holds the antibiotic group of no ATC5 code as one row carrying both datasets' days", {
  # The fixture's metadata gives J01CA04, the substance its antibiotic
  # entries record, no ATC5 group, so every antibiotic utilization table
  # built from the fixture holds one group row whose `row_id` is NA.
  ds <- make_calc_test_ds()
  other <- ds
  other$substanceDays$days <- c(4L, 4L, 4L)
  own <- calculate_department_data(ds, use_cache = FALSE)
  ref <- calculate_reference_data(other, use_cache = FALSE)
  own_no_code <- own$antibiotic_utilization_table[
    is.na(own$antibiotic_utilization_table$row_id), ]
  ref_no_code <- ref$antibiotic_utilization_table[
    is.na(ref$antibiotic_utilization_table$row_id), ]
  expect_equal(nrow(own_no_code), 1L)
  expect_equal(nrow(ref_no_code), 1L)
  benchmark <- get_benchmark_data(own = own, ref = ref)
  joined <- benchmark$antibiotic_utilization_table
  no_code <- joined[is.na(joined$row_id), ]
  expect_equal(nrow(no_code), 1L)
  expect_equal(no_code$n_own, own_no_code$n)
  expect_equal(no_code$n_ref, ref_no_code$n)
})

test_that("the benchmark holds a substance the other dataset lacks as a rate of 0 over its own Kish effective patients, on the department side with its row's own interval", {
  # The department used J01CA04 only; the reference recorded J01CR02. Each
  # side backfills a row the other holds to a count of 0 over its own
  # patients, not an empty cell: the department's side takes its row's own
  # family over its Kish effective number of its patients - the same
  # denominator its own 0-event row of the column rests on - Clopper-Pearson
  # for a substance and the gamma interval for a group (§13.1.3) - and the
  # reference's side the rate of 0 with both bounds empty, as a reference's
  # pooled 0 has no interval (API design §13.1.4 item 2).
  mk <- function(code) {
    ds <- make_calc_test_ds()
    ds$substanceDays$substance_code <- code
    ds
  }
  own <- calculate_department_data(mk("J01CA04"), use_cache = FALSE)
  ref <- calculate_reference_data(mk("J01CR02"), use_cache = FALSE)
  ant <- get_benchmark_data(own = own, ref = ref)$antibiotic_utilization_table

  # The reference recorded J01CR02, the department never used it.
  cr02 <- ant[ant$row_id %in% "J01CR02", ]
  expect_identical(cr02$n_own, 0L)
  expect_identical(cr02$pooled_own, 0)
  expect_identical(cr02$ci_lower_own, 0)
  # The substance's own family over the department's Kish effective number of
  # its patients, the denominator its own 0-event row takes: a share's exact
  # Clopper-Pearson upper limit, standing inside the measure's whole (§13.1.3).
  expect_equal(cr02$ci_upper_own,
               neoipcr:::.clopper_pearson_ci(0, own$metadata$kish_effective_patients,
                                            scale = 1000)$upper)
  # The group the reference's substance belongs to, backfilled onto the
  # department's side alike, takes the gamma interval over that same Kish
  # effective number: the same 0 over the same denominator, two families, two
  # bounds (§13.1.3).
  cr <- ant[ant$row_type == "atc5" & ant$row_id %in% "J01CR", ]
  expect_identical(cr$n_own, 0L)
  expect_identical(cr$pooled_own, 0)
  expect_equal(cr$ci_upper_own,
               neoipcr:::.gamma_rate_ci(0, own$metadata$kish_effective_patients,
                                         multiplier = 1000)$upper)
  expect_false(isTRUE(all.equal(cr02$ci_upper_own, cr$ci_upper_own)))
  # The backfilled row also reads its share: 0 of the department's
  # patients given any antibiotic, with Clopper-Pearson's bounds on that
  # count (§13.1.3).
  expect_identical(cr02$n_receiving_own, 0L)
  expect_equal(cr02$pooled_share_own, 0)
  expect_identical(cr02$ci_lower_share_own, 0)
  expect_equal(cr02$ci_upper_share_own,
               stats::qbeta(0.975, 1, cr02$n_any_antibiotic_own) * 100)
  # The repaired share row reads as the genuine zero share on its own side: an
  # effective value of the department's patients given any antibiotic (the
  # effective denominator a share of patients is flagged on, §13.1.2), no
  # degrees of freedom, the interval it prints flagged sparse only where that
  # denominator falls below 16 and not low on degrees of freedom, the
  # few-patients flag the once-counted share leaves clear, and a contributing
  # count of the same patients given any antibiotic.
  expect_equal(cr02$effective_value_share_own, cr02$n_any_antibiotic_own)
  expect_true(is.na(cr02$ci_df_share_own))
  expect_false(cr02$no_interval_share_own)
  expect_equal(cr02$sparse_data_share_own, cr02$n_any_antibiotic_own < 16)
  expect_false(cr02$df_low_share_own)
  expect_false(cr02$few_patients_share_own)
  expect_identical(cr02$n_contributing_patients_share_own,
                   cr02$n_any_antibiotic_own)
  # The department used J01CA04, the reference never recorded it: the
  # backfilled 0 on its side is a reference's pooled 0, and a pooled 0 of
  # a reference has no interval (API design §13.1.4 item 2); its share
  # reads 0 over the reference's own patients given any antibiotic,
  # without bounds, as that row's figure leaves no design effect to
  # estimate.
  ca04 <- ant[ant$row_id %in% "J01CA04", ]
  expect_identical(ca04$n_ref, 0L)
  expect_identical(ca04$pooled_ref, 0)
  expect_true(is.na(ca04$ci_lower_ref))
  expect_true(is.na(ca04$ci_upper_ref))
  expect_equal(ca04$pooled_share_ref, 0)
  expect_true(is.na(ca04$ci_lower_share_ref))
  expect_true(is.na(ca04$ci_upper_share_ref))
  # The repaired reference share row carries the same flags as a pooled 0: no
  # interval, for the fixture's 2 departments too few of them, sparse and not
  # low on degrees of freedom, and - a reference's share rests on its
  # departments, not a patient count - no few-patients flag and no contributing
  # count.
  expect_true(ca04$few_departments_ref)
  expect_true(ca04$few_departments_share_ref)
  expect_true(ca04$no_interval_share_ref)
  expect_true(ca04$sparse_data_share_ref)
  expect_false(ca04$df_low_share_ref)
  expect_false(ca04$few_patients_share_ref)
  expect_true(is.na(ca04$n_contributing_patients_share_ref))
  # The repaired reference row shows no share quartiles, so each open-side
  # flag reads TRUE with its bound empty - the open-row state the engine
  # stores for a quartile block without values, and what the rate's open
  # flags on the same repaired row already say (§13.1.4 item 1).
  qside <- rep(c("lower", "upper"), 3L)
  share_bounds_ref <- paste0("q", rep(1:3, each = 2L), "_ci_", qside,
                             "_share_ref")
  share_open_ref <- paste0("q", rep(1:3, each = 2L), "_ci_", qside,
                           "_open_share_ref")
  for (col in share_bounds_ref)
    expect_true(is.na(ca04[[col]]), label = col)
  for (col in share_open_ref)
    expect_true(isTRUE(ca04[[col]]), label = col)
})

test_that("the benchmark backfill keeps its interval on the department side and stands without one on the reference side", {
  # The department used J01CA04 only; the reference recorded J01CR02. On
  # the row each side lacks, the backfilled 0 reads a rate of 0 over the
  # side's own patients: the department's side keeps the interval its row's
  # own family gives over its Kish effective number of its patients - the
  # same denominator its own 0-event row rests on - while the reference's
  # side, whose figure is a pooled 0, keeps both bounds empty (§13.1.4
  # item 2).
  mk <- function(code) {
    ds <- make_calc_test_ds()
    ds$substanceDays$substance_code <- code
    ds
  }
  own <- calculate_department_data(mk("J01CA04"), use_cache = FALSE)
  ref <- calculate_reference_data(mk("J01CR02"), use_cache = FALSE)
  ant <- get_benchmark_data(own = own, ref = ref)$antibiotic_utilization_table

  cr02 <- ant[ant$row_id %in% "J01CR02", ]
  expect_identical(cr02$pooled_own, 0)
  expect_identical(cr02$ci_lower_own, 0)
  expect_equal(cr02$ci_upper_own,
               neoipcr:::.clopper_pearson_ci(0, own$metadata$kish_effective_patients,
                                            scale = 1000)$upper)

  ca04 <- ant[ant$row_id %in% "J01CA04", ]
  expect_identical(ca04$pooled_ref, 0)
  expect_true(is.na(ca04$ci_lower_ref))
  expect_true(is.na(ca04$ci_upper_ref))
})

test_that("the benchmark's backfilled rows read a share of 0 over the side's patients given any antibiotic, the department side with its bounds", {
  # The department gave its six infants the Access substance J01CA04 and
  # never J01CR02; the reference recorded J01CR02. The J01CR02 row on the
  # department's side reads 0 of the six infants given any antibiotic: 0
  # per cent with Clopper-Pearson's bounds on 0 of 6 (§13.1.3), not the
  # empty share it left before. The J01CA04 row on the reference's side
  # reads the share of 0 over its own infants given any antibiotic and
  # stands without bounds there, as a reference's pooled 0 has none
  # (§13.1.4 item 2).
  mk <- function(code) {
    make_patient_entry_test_ds(
      n_dep = 1L, patients_per_department = 6L, stay_days = 10L,
      entries = tibble::tibble(patient_key = 1:6, substance_code = code,
                               days = 3L))
  }
  own <- calculate_department_data(mk("J01CA04"), use_cache = FALSE)
  ref <- calculate_reference_data(mk("J01CR02"), use_cache = FALSE)
  ant <- get_benchmark_data(own = own, ref = ref)$antibiotic_utilization_table

  cr02 <- ant[ant$row_id %in% "J01CR02", ]
  expect_identical(cr02$n_receiving_own, 0L)
  expect_equal(unique(ant$n_any_antibiotic_own), 6L)
  expect_equal(cr02$pooled_share_own, 0)
  expect_identical(cr02$ci_lower_share_own, 0)
  expect_equal(cr02$ci_upper_share_own, stats::qbeta(0.975, 1, 6) * 100)
  # The group row of the reference's substance, backfilled onto the
  # department's side the same way, reads its share of 0 alike.
  cr <- ant[ant$row_type == "atc5" & ant$row_id %in% "J01CR", ]
  expect_equal(cr$pooled_share_own, 0)
  expect_equal(cr$ci_upper_share_own, stats::qbeta(0.975, 1, 6) * 100)
  ca04 <- ant[ant$row_id %in% "J01CA04", ]
  expect_identical(ca04$n_receiving_ref, 0L)
  expect_equal(unique(ant$n_any_antibiotic_ref), 6L)
  expect_equal(ca04$pooled_share_ref, 0)
  expect_true(is.na(ca04$ci_lower_share_ref))
  expect_true(is.na(ca04$ci_upper_share_ref))
})

test_that("the benchmark's department-side backfilled 0 of a substance reads the exact Clopper-Pearson over its own Kish effective patients, the group the exact gamma", {
  # The department holds five infants of 100 patient-days each, 500
  # patient-days, and recorded only the Access substance J01CA04; the
  # reference recorded J01CR02. The department's own table builds no row
  # for a substance it never used, so the column's only 0 is the
  # backfilled one, and it prints its row's own family over the department's
  # Kish effective number of its patients - 5 here, the denominator its own
  # 0-event row would rest on - the substance the Clopper-Pearson limit of
  # its share, the group the gamma limit of its rate (§13.1.3). A share or a
  # rate over the raw 500 patient-days would print a bound some seventy times
  # too narrow, what its own 0-event row does not print.
  mk <- function(code) {
    make_patient_entry_test_ds(
      n_dep = 1L, patients_per_department = 5L, stay_days = 100L,
      entries = tibble::tibble(patient_key = 1:5, substance_code = code,
                               days = 10L))
  }
  own <- calculate_department_data(mk("J01CA04"), use_cache = FALSE)
  ref <- calculate_reference_data(mk("J01CR02"), use_cache = FALSE)
  ant <- get_benchmark_data(own = own, ref = ref)$antibiotic_utilization_table
  cr02 <- ant[ant$row_id %in% "J01CR02", ]
  expect_identical(cr02$n_own, 0L)
  expect_equal(cr02$ci_upper_own,
               neoipcr:::.clopper_pearson_ci(0, own$metadata$kish_effective_patients,
                                            scale = 1000)$upper)
  cr <- ant[ant$row_type == "atc5" & ant$row_id %in% "J01CR", ]
  expect_equal(cr$ci_upper_own,
               neoipcr:::.gamma_rate_ci(0, own$metadata$kish_effective_patients,
                                         multiplier = 1000)$upper)
  # The department's own table holds no row for the unused substance: the
  # backfilled row is the column's only zero, so no second bound exists
  # for it to disagree with.
  expect_false("J01CR02" %in%
                 own$antibiotic_utilization_table$row_id)
  # The reference side keeps its state: a rate of 0 without an interval,
  # as a reference's pooled 0 has none (§13.1.4 item 2).
  ca04 <- ant[ant$row_id %in% "J01CA04", ]
  expect_identical(ca04$pooled_ref, 0)
  expect_true(is.na(ca04$ci_lower_ref))
  expect_true(is.na(ca04$ci_upper_ref))
})

test_that("the benchmark's backfill reaches an unnamed first dataset's rate and share alike", {
  # get_benchmark_data(own, ref = ref) leaves the first dataset unnamed,
  # its columns without a suffix. The repair works by the side's role, not
  # by its suffix: on that side too the backfill reads its own patients
  # given any antibiotic, the rows only the other side holds read a share
  # of 0 over that count with the department's Clopper-Pearson bounds on
  # 0 of it, and the rate columns take the department's backfilled rate -
  # a pooled 0 with the row's own family over the department's Kish effective
  # number of its patients, as on a named side (§13.7 and §13.1.3). A side
  # whose table holds no row at all reads 0 in n_any_antibiotic there, never
  # its own count arriving in some other row.
  mk <- function(code) {
    make_patient_entry_test_ds(
      n_dep = 1L, patients_per_department = 6L, stay_days = 10L,
      entries = tibble::tibble(patient_key = 1:6, substance_code = code,
                               days = 3L))
  }
  own <- calculate_department_data(mk("J01CA04"), use_cache = FALSE)
  ref <- calculate_reference_data(mk("J01CR02"), use_cache = FALSE)
  ant <- get_benchmark_data(own, ref = ref)$antibiotic_utilization_table
  cr02 <- ant[ant$row_id %in% "J01CR02", ]
  expect_equal(unique(ant$n_any_antibiotic), 6L)
  expect_identical(cr02$n_receiving, 0L)
  expect_equal(cr02$pooled_share, 0)
  expect_identical(cr02$ci_lower_share, 0)
  expect_equal(cr02$ci_upper_share, stats::qbeta(0.975, 1, 6) * 100)
  # The unnamed side's rate columns on that backfilled row: the same
  # department-side repair a named side gets - the known 0 and the substance's
  # Clopper-Pearson bounds over the department's Kish effective number of its
  # patients.
  expect_equal(cr02$pooled, 0)
  expect_equal(cr02$ci_lower, 0)
  expect_equal(cr02$ci_upper,
               neoipcr:::.clopper_pearson_ci(0, own$metadata$kish_effective_patients,
                                            scale = 1000)$upper)
  # The unnamed side's own substance row keeps the rate its table built.
  ca04 <- ant[ant$row_id %in% "J01CA04", ]
  expect_false(is.na(ca04$pooled))
  # And an empty department dataset passed unnamed, first: its table
  # holds no row, so its side reads 0 in every row of the joined table.
  empty_ds <- make_patient_entry_test_ds(
    n_dep = 1L, patients_per_department = 5L, stay_days = 10L)
  empty <- calculate_department_data(empty_ds, use_cache = FALSE)
  expect_equal(nrow(empty$antibiotic_utilization_table), 0L)
  ant0 <- get_benchmark_data(empty, ref = ref)$antibiotic_utilization_table
  expect_gt(nrow(ant0), 0L)
  expect_true(all(ant0$n_any_antibiotic == 0L))
  expect_true(all(c("no_interval_share", "sparse_data_share", "df_low_share",
                    "few_patients_share", "n_contributing_patients_share")
                  %in% names(ant0)))
  expect_true(all(is.na(ant0$pooled_share)))
  expect_true(all(is.na(ant0$ci_lower_share)))
  # The join-lacking rows take the share builder's no-denominator row: with
  # no patient given any antibiotic, nothing divides the count, so the figure
  # and its bounds stay empty above, and the row flags itself as it does at
  # the builder - no interval, sparse, no low degrees of freedom, and a
  # contributing count of 0; a share that counts its patients once never takes
  # the few-patients flag (§13.1.2).
  expect_true(all(ant0$no_interval_share))
  expect_true(all(ant0$sparse_data_share))
  expect_false(any(ant0$few_patients_share))
  expect_true(all(!ant0$df_low_share))
  expect_identical(unique(ant0$n_contributing_patients_share), 0L)
})

test_that("the benchmark keeps rates and bounds empty over a side's 0 patient-days, the backfilled row and the department's own row alike", {
  # The department's stays end at 0 patient-days; the reference recorded
  # J01CR02 over its own patient-days. The department holds no denominator
  # to carry a rate, so its backfilled reference row stays empty: a pooled
  # 0 and its interval would claim an exposure the department does not have.
  own_ds <- make_calc_test_ds()
  own_ds$substanceDays$substance_code <- "J01CA04"
  own_ds$surveillanceEndData$patient_days <- 0L
  ref_ds <- make_calc_test_ds()
  ref_ds$substanceDays$substance_code <- "J01CR02"
  own <- calculate_department_data(own_ds, use_cache = FALSE)
  ref <- calculate_reference_data(ref_ds, use_cache = FALSE)
  ant <- get_benchmark_data(own = own, ref = ref)$antibiotic_utilization_table

  cr02 <- ant[ant$row_id %in% "J01CR02", ]
  expect_identical(cr02$n_own, 0L)
  expect_true(is.na(cr02$pooled_own))
  expect_true(is.na(cr02$ci_lower_own))
  expect_true(is.na(cr02$ci_upper_own))

  # The department's own substance reads the same 0 patient-days: the 9
  # days its substance entries recorded still stand in the count, while
  # the rate over no patient-days stays empty beside the interval that
  # denominator already leaves empty.
  ca04 <- ant[ant$row_id %in% "J01CA04", ]
  expect_identical(ca04$n_own, 9L)
  expect_identical(ca04$pooled_own, NA_real_)
  expect_identical(ca04$ci_lower_own, NA_real_)
  expect_identical(ca04$ci_upper_own, NA_real_)
})

test_that("the benchmark fills the backfilled rates of a third dataset's rows, not only the first two's", {
  # Three datasets, each on a substance the others lack. The fill reaches
  # the third dataset's columns too: a backfilled row reads a rate of 0 over
  # the side's own patients - its Kish effective number on a department's
  # side - with the row's own interval there and without an interval on a
  # reference side, as a reference's pooled 0 has none (API design §13.1.4
  # item 2).
  mk <- function(code) {
    ds <- make_calc_test_ds()
    ds$substanceDays$substance_code <- code
    ds
  }
  own <- calculate_department_data(mk("J01CA04"), use_cache = FALSE)
  ref <- calculate_reference_data(mk("J01CR02"), use_cache = FALSE)
  old <- calculate_reference_data(mk("J01CF01"), use_cache = FALSE)
  ant <- get_benchmark_data(own = own, ref = ref, old = old)$antibiotic_utilization_table

  cf01 <- ant[ant$row_id %in% "J01CF01", ]
  expect_identical(cf01$n_old, 9L)
  expect_identical(cf01$pooled_own, 0)
  expect_identical(cf01$ci_lower_own, 0)
  expect_gt(cf01$ci_upper_own, 0)
  expect_identical(cf01$pooled_ref, 0)
  expect_true(is.na(cf01$ci_lower_ref))
  expect_true(is.na(cf01$ci_upper_ref))

  # The third dataset's own side, reached by the fill from the other two's
  # rows: a rate of 0 over its patient-days, without an interval, as its
  # dataset is a reference.
  ca04 <- ant[ant$row_id %in% "J01CA04", ]
  expect_identical(ca04$n_old, 0L)
  expect_identical(ca04$pooled_old, 0)
  expect_true(is.na(ca04$ci_lower_old))
  expect_true(is.na(ca04$ci_upper_old))
})

test_that("the benchmark's backfilled 0 of a dataset serialized without the Kish number reads the exact Poisson over its raw patient-days, distinct from the Kish bound", {
  # A dataset whose metadata carries the Kish number backfills its
  # department-side 0 over that number, matching its own 0-event row. A
  # dataset serialized before the slot existed gives no way to derive it,
  # so its backfilled 0 keeps the exact Poisson over the raw patient-days -
  # a bound distinct from the Clopper-Pearson and gamma ones the Kish number
  # gives (API design §13.1.3; NEOIPC-PERMANENT(kish-from-metadata)). The slot
  # therefore changes the repair, and the two datasets do not read one bound.
  # The department used J01CA04 only; the reference recorded J01CR02.
  mk <- function(code) {
    make_patient_entry_test_ds(
      n_dep = 1L, patients_per_department = 5L, stay_days = 100L,
      entries = tibble::tibble(patient_key = 1:5, substance_code = code,
                               days = 10L))
  }
  own <- calculate_department_data(mk("J01CA04"), use_cache = FALSE)
  kish <- own$metadata$kish_effective_patients
  expect_equal(kish, 5)
  ref <- calculate_reference_data(mk("J01CR02"), use_cache = FALSE)
  with_slot <- get_benchmark_data(own = own, ref = ref)
  own$metadata$kish_effective_patients <- NULL
  expect_false('kish_effective_patients' %in% names(own$metadata))
  ant <- get_benchmark_data(own = own, ref = ref)$antibiotic_utilization_table
  cr02 <- ant[ant$row_id %in% "J01CR02", ]
  expect_identical(cr02$n_own, 0L)
  expect_identical(cr02$pooled_own, 0)
  days <- own$n_patient_days$total
  # Without the slot the substance's backfilled 0 takes the exact Poisson over
  # the raw patient-days, not the Clopper-Pearson its Kish number would give.
  expect_equal(cr02$ci_upper_own,
               neoipcr:::neoipc_poisson_ci(0, days, multiplier = 1000)$upper)
  # The dataset that carries the slot reads the Kish bound instead, so the two
  # differ figure for figure: the repair does read the slot (§13.1.3).
  cr02_with <- with_slot$antibiotic_utilization_table
  cr02_with <- cr02_with[cr02_with$row_id %in% "J01CR02", ]
  expect_equal(cr02_with$ci_upper_own,
               neoipcr:::.clopper_pearson_ci(0, kish, scale = 1000)$upper)
  expect_false(isTRUE(all.equal(cr02$ci_upper_own, cr02_with$ci_upper_own)))
  expect_equal(cr02$pooled_own, cr02_with$pooled_own)
  cr <- ant[ant$row_type == "atc5" & ant$row_id %in% "J01CR", ]
  expect_equal(cr$ci_upper_own,
               neoipcr:::neoipc_poisson_ci(0, days, multiplier = 1000)$upper)
  expect_identical(cr02$n_receiving_own, 0L)
  expect_identical(cr02$ci_lower_share_own, 0)
  expect_equal(cr02$ci_upper_share_own, stats::qbeta(0.975, 1, 5) * 100)
  # The reference side keeps its state: a rate of 0 without an interval,
  # as a reference's pooled 0 has none (§13.1.4 item 2).
  ca04 <- ant[ant$row_id %in% "J01CA04", ]
  expect_identical(ca04$pooled_ref, 0)
  expect_true(is.na(ca04$ci_lower_ref))
  expect_true(is.na(ca04$ci_upper_ref))
})

test_that("the benchmark keeps the surgery share empty for a side without patients", {
  # The department holds no patient, so no share of infants operated on
  # reads off its side: every row keeps its counts with an empty share,
  # since a share over no patients is empty. Both sides carry all nine
  # rows; the operations measure
  # still reads on the department's side, where its one procedure supplies
  # its own operated-on denominator. The reference's own 3 patients, one in
  # each of 3 departments, carry a group it did not operate as a share of 0 with no interval: a reference's
  # pooled 0 has none (API design §13.1.4 item 2).
  own_ds <- make_calc_test_ds()
  own_ds$patients <- own_ds$patients[0L, ]
  # The department's procedure stands in a group the reference does not
  # operate, and the reference's hernia is a group the department holds no
  # procedure of.
  own_ds$surgeryData$main_procedure_code <- "KBF.QQ.AB"
  own <- calculate_department_data(own_ds, use_cache = FALSE)
  ref <- calculate_reference_data(
    make_ssi_min_ds(rep("PAM.MK.AA", 3L), 1:3), use_cache = FALSE)
  surgery <- get_benchmark_data(own = own, ref = ref)$surgery_rate_table

  # The department's rows for its own procedure: counts stand, shares over
  # no patients are empty, and the operations measure reads one per infant
  # operated on.
  own_rows <- surgery[surgery$pro_cat %in% c("overall", "abdominal_surgery"), ]
  expect_equal(nrow(own_rows), 2L)
  expect_equal(own_rows$n_operations_own, c(1L, 1L))
  expect_identical(own_rows$pooled_share_own, rep(NA_real_, 2L))
  expect_equal(own_rows$pooled_operations_own, c(1, 1))
  # The hernia row on the department's side: no procedure there, so a share
  # over no patients stays empty and the operations measure over none too.
  hernia_own <- surgery[surgery$pro_cat == "inguinal_umbilical_hernia_repair", ]
  expect_identical(hernia_own$n_operations_own, 0L)
  expect_identical(hernia_own$pooled_share_own, NA_real_)
  expect_identical(hernia_own$pooled_operations_own, NA_real_)
  # The abdominal row on the reference's side: no operation over its own
  # three patients, so a share of 0 without an interval, and operations
  # over none.
  abdominal_ref <- surgery[surgery$pro_cat == "abdominal_surgery", ]
  expect_identical(abdominal_ref$n_patients_operated_ref, 0L)
  expect_identical(abdominal_ref$pooled_share_ref, 0)
  expect_true(is.na(abdominal_ref$ci_lower_share_ref))
  expect_true(is.na(abdominal_ref$ci_upper_share_ref))
  expect_identical(abdominal_ref$pooled_operations_ref, NA_real_)
})


test_that("the benchmark gives no number of the Watch and the Reserve share on the side whose dataset lacks their rows", {
  # Watch days in every department, and Reserve days in none.
  ds <- make_calc_test_ds()
  ds$substanceDays$substance_code <- "J01XA02"
  ref <- calculate_reference_data(ds, use_cache = FALSE)
  own <- calculate_department_data(ds, use_cache = FALSE, ref = ref)
  shares <- c("watch_share", "reserve_share")
  without <- function(dataset) {
    tbl <- dataset$usage_density_rate_table
    dataset$usage_density_rate_table <- tbl[!tbl$factor %in% shares, ]
    dataset
  }
  rows_of <- function(tbl) {
    tbl <- tbl[tbl$factor %in% shares, ]
    tbl[order(match(tbl$factor, shares)), ]
  }
  both <- rows_of(get_benchmark_data(own = own, ref = ref)$usage_density_rate_table)
  expect_identical(both$days_own, c(9L, 0L))
  expect_identical(both$n_ref, c(9L, 0L))
  for (lacking in c("own", "ref")) {
    datasets <- list(own = own, ref = ref)
    datasets[[lacking]] <- without(datasets[[lacking]])
    for (order in list(c("own", "ref"), c("ref", "own"))) {
      joined <- rows_of(do.call(
        get_benchmark_data, datasets[order])$usage_density_rate_table)
      expect_identical(as.character(joined$factor), shares)
      of_lacking <- endsWith(names(joined), paste0("_", lacking))
      figures <- grep("^(days|n|rate|pooled|ci_lower|ci_upper)_(own|ref)$",
                      names(joined), value = TRUE)
      where <- paste(lacking, "lacking,", order[[1L]], "first")
      expect_true(all(is.na(joined[intersect(figures, names(joined)[of_lacking])])),
                  label = where)
      # The other side's figures stand as they do beside both.
      others <- setdiff(figures, names(joined)[of_lacking])
      expect_identical(as.list(joined[others]), as.list(both[others]), label = where)
    }
  }
})

test_that("the benchmark leaves the Access share row empty on the side whose dataset predates it, and fills a category row's rate without an interval", {
  # The department recorded the Access substance J01CA04, the reference the
  # substance J01CF04, for which its AWaRe metadata names no category. The
  # reference's table here stands as a dataset serialized before the Access
  # share row existed: it holds no row for the not-classified category and
  # none for the Access share. The not-classified row is backfilled onto its
  # side at a count of 0 over its own patient-days and fills to that rate of 0,
  # without an interval: the side is a reference's, and a reference's pooled 0
  # has no interval (§13.1.4 item 2). The Access share stays empty, its count
  # included, since the dataset says nothing of it.
  own_ds <- make_calc_test_ds()
  ref_ds <- make_calc_test_ds()
  ref_ds$substanceDays$substance_code <- "J01CF04"
  own <- calculate_reference_data(own_ds, use_cache = FALSE)
  ref <- calculate_reference_data(ref_ds, use_cache = FALSE)
  stored <- ref$usage_density_rate_table
  ref$usage_density_rate_table <- stored[
    !stored$factor %in% c("access_share", "nc"), ]

  joined <- get_benchmark_data(own = own, ref = ref)$usage_density_rate_table

  share <- joined[joined$factor %in% "access_share", ]
  expect_equal(nrow(share), 1L)
  expect_identical(share$n_own, 9L)
  expect_identical(share$pooled_own, 100)
  expect_true(is.na(share$ci_lower_own))
  expect_identical(share$n_ref, NA_integer_)
  expect_true(is.na(share$pooled_ref))
  expect_true(is.na(share$ci_lower_ref))
  expect_true(is.na(share$ci_upper_ref))

  nc <- joined[joined$factor %in% "nc", ]
  expect_equal(nrow(nc), 1L)
  expect_identical(nc$n_ref, 0L)
  expect_identical(nc$pooled_ref, 0)
  expect_true(is.na(nc$ci_lower_ref))
  expect_true(is.na(nc$ci_upper_ref))
})

test_that("the benchmark runs over a surgery table serialized before the share
           columns and keeps those columns absent", {
  # The reference's table here stands as a dataset serialized before the
  # surgery table held its share columns: the table of the procedures per
  # 100 patients over all patients, its counts, its rate and the rate's
  # exact Poisson interval, the quartile columns, and the reference class -
  # and none of the patients-operated-on columns. Only the overall row and
  # the groups with procedures stand, as the serialized table gave. Its
  # rows join and their counts stand, but the joined table gains no share
  # column for that side. A row that one side lacks stays empty there.
  ds <- make_ssi_min_ds(rep("PAM.MK.AA", 3L), 1:3)
  own <- calculate_department_data(ds, use_cache = FALSE)
  ref <- calculate_reference_data(ds, use_cache = FALSE)
  # A row the serialized format still holds (it counts procedures, and the
  # old shape rows every group whose procedures it counts) and one it
  # leaves out (no procedure of its group, which the old shape never rowed).
  first_group <- \(rows) as.character(
    dplyr::filter(rows, .data$pro_cat != "overall")$pro_cat[1L])
  own_lacking <- first_group(
    dplyr::filter(ref$surgery_rate_table, .data$n_operations > 0L))
  era_lacking <- first_group(
    dplyr::filter(own$surgery_rate_table, .data$n_operations == 0L))
  old <- ref$surgery_rate_table |>
    dplyr::filter(.data$pro_cat == "overall" | .data$n_operations > 0L)
  era <- old |>
    dplyr::reframe(
      pro_cat = as.character(.data$pro_cat), n = .data$n_operations,
      pooled = .data$n_operations / .data$n_patients * 100) |>
    dplyr::bind_cols(neoipcr:::poisson_ci_cols(
      old$n_operations, old$n_patients, multiplier = 100)) |>
    dplyr::mutate(
      q1 = NA_real_, q2 = NA_real_, q3 = NA_real_,
      q1_ci_lower = NA_real_, q1_ci_upper = NA_real_,
      q2_ci_lower = NA_real_, q2_ci_upper = NA_real_,
      q3_ci_lower = NA_real_, q3_ci_upper = NA_real_)
  class(era) <- c("neoipcr_tbl_sr_ref", class(era))
  ref$surgery_rate_table <- era
  own$surgery_rate_table <- own$surgery_rate_table[
    own$surgery_rate_table$pro_cat != own_lacking, ]
  joined <- get_benchmark_data(own = own, ref = ref)$surgery_rate_table

  expect_false(any(c("pooled_share_ref", "ci_lower_share_ref",
                     "ci_upper_share_ref") %in% names(joined)))
  # What the serialized side brings joins under its own old names, the
  # overall row's count unchanged.
  expect_true(all(c("n_ref", "pooled_ref", "ci_lower_ref", "ci_upper_ref") %in%
                    names(joined)))
  expect_equal(joined$n_ref[joined$pro_cat == "overall"], old$n_operations[1L])
  # The row the serialized format never held, and the one the department lacks.
  row <- joined[joined$pro_cat == era_lacking, ]
  expect_true(all(is.na(row[c("n_ref", "pooled_ref", "ci_lower_ref")])))
  row <- joined[joined$pro_cat == own_lacking, ]
  expect_true(all(is.na(row[
    grep("_own$", names(joined), value = TRUE)])))
})

test_that("the benchmark's n_any_antibiotic reads each side's own count on the backfilled rows too", {
  # The department used J01CA04 only; the reference recorded J01CR02. Each
  # side's count of patients given any antibiotic is the same in every row
  # of the joined table, the rows backfilled from the other dataset's table
  # included: the column counts the dataset, not the row (API design
  # §13.7).
  mk <- function(code) {
    ds <- make_calc_test_ds()
    ds$substanceDays$substance_code <- code
    ds
  }
  own <- calculate_department_data(mk("J01CA04"), use_cache = FALSE)
  ref <- calculate_reference_data(mk("J01CR02"), use_cache = FALSE)
  ant <- get_benchmark_data(own = own, ref = ref)$antibiotic_utilization_table

  expect_gt(unique(own$antibiotic_utilization_table$n_any_antibiotic), 0L)
  expect_equal(unique(ant$n_any_antibiotic_own),
               unique(own$antibiotic_utilization_table$n_any_antibiotic))
  expect_equal(unique(ant$n_any_antibiotic_ref),
               unique(ref$antibiotic_utilization_table$n_any_antibiotic))
})

test_that("the benchmark's n_any_antibiotic reads 0 for a side whose antibiotic utilization table holds no row", {
  # The department recorded no antibiotic at all, so its utilization table
  # stands empty; the reference's rows join onto it. A side whose table
  # holds no row had no patient given any antibiotic, and its column reads
  # 0 in every row, the reference's own count beside it unchanged.
  own_ds <- make_calc_test_ds()
  own_ds$substanceDays <- own_ds$substanceDays[0L, ]
  own <- calculate_department_data(own_ds, use_cache = FALSE)
  ref <- calculate_reference_data(make_calc_test_ds(), use_cache = FALSE)
  expect_equal(nrow(own$antibiotic_utilization_table), 0L)
  ant <- get_benchmark_data(own = own, ref = ref)$antibiotic_utilization_table

  expect_gt(nrow(ant), 0L)
  expect_true(all(ant$n_any_antibiotic_own == 0L))
  expect_equal(unique(ant$n_any_antibiotic_ref),
                unique(ref$antibiotic_utilization_table$n_any_antibiotic))
})

test_that("get_benchmark_data leaves a table the reference does not store standing on the department's own rows", {
  # A per-class report benchmarks its department against a reference narrowed to
  # the same class, which stores only the four tables that report prints
  # (§13.11.2). The reference carries `NULL` where it stores none of the others,
  # which the benchmark reads as a table a dataset does not hold: it joins none of
  # the reference, and the department's own rows stand with their own columns and
  # no reference column beside them. A table the reference simply stores none of
  # is not a comparability failure — only a stamp mismatch is — so `not_comparable`
  # names none of it. §13.7 is the probe: a class report prints none of it.
  class_bounds <- list(birth_weight_from = 1000L, birth_weight_to = 1499L)
  own <- calculate_department_data(make_calc_test_ds(), use_cache = FALSE)
  ref <- calculate_reference_data(
    make_calc_test_ds(), edition = class_bounds, use_cache = FALSE)
  expect_null(ref$antibiotic_utilization_table)

  bm <- get_benchmark_data(own = own, ref = ref)
  expect_equal(nrow(bm$not_comparable), 0L)
  ant <- bm$antibiotic_utilization_table
  expect_true("n_any_antibiotic_own" %in% names(ant))
  expect_false("n_any_antibiotic_ref" %in% names(ant))
})

test_that("get_benchmark_data backfills a 0 share over its denominator, flagged against the threshold", {
  # A department of 20 confirmed Escherichia coli (1807) infections benchmarked
  # against a reference of Enterococcus faecalis (2345) it does not report. The
  # reference's rows backfill a 0 on the department's side over the total those
  # rows share - 20 infections - so the backfilled 0 stands over its denominator
  # and its department's sparse flag is the engine's, read against the
  # threshold, not a hard-set TRUE. 20 sits above the default 16 and below 40,
  # so the same row is not sparse at 16 and sparse at 40: the repair reads the
  # dataset's threshold rather than a literal. The reference's own side keeps
  # its pooled 0's sparse flag whatever the denominator (§13.1.4 item 2).
  dept <- make_sepsis_findings_test_ds(
    tibble::tibble(form = 1:20, pathogen_key = 1807L),
    department_key = rep(1:5, each = 4L))
  ref_ds <- make_sepsis_findings_test_ds(
    tibble::tibble(form = 1:10, pathogen_key = 2345L),
    department_key = rep(1:5, each = 2L))
  bench_at <- function(threshold) {
    own <- calculate_department_data(
      dept, sparse_threshold = threshold, use_cache = FALSE)
    ref <- calculate_reference_data(
      ref_ds, sparse_threshold = threshold, use_cache = FALSE)
    list(own = own, benchmark = get_benchmark_data(own = own, ref = ref))
  }
  at16 <- bench_at(16L)
  at40 <- bench_at(40L)
  for (slot in neoipcr:::infectious_agent_detection_table_names) {
    lacking <- !at16$benchmark[[slot]]$node_id %in% at16$own[[slot]]$node_id
    expect_gt(sum(lacking), 0L, label = slot)
    row16 <- at16$benchmark[[slot]][lacking, ][1, ]
    row40 <- at40$benchmark[[slot]][
      !at40$benchmark[[slot]]$node_id %in% at16$own[[slot]]$node_id, ][1, ]
    expect_equal(row16[["total_own"]], 20, label = slot)
    expect_equal(row16[["effective_value_own"]], 20, label = slot)
    expect_identical(row16[["no_interval_own"]], FALSE, label = slot)
    expect_identical(row16[["sparse_data_own"]], FALSE, label = slot)
    expect_identical(row40[["sparse_data_own"]], TRUE, label = slot)
    expect_identical(row16[["sparse_data_ref"]], TRUE, label = slot)
  }
})

test_that("the benchmark joins the department SSI table beside the reference's", {
  ref <- calculate_reference_data(make_ssi_network_ds(), use_cache = FALSE)
  own <- calculate_department_data(make_ssi_department_ds(), use_cache = FALSE,
                                   ref = ref)
  bm <- get_benchmark_data(own = own, ref = ref)
  expect_true("ssi_rate_table" %in% names(bm))
  ssi <- bm$ssi_rate_table

  # Joined on the public triple; the reference's own design effect rides beside
  # the department's, suffixed per dataset.
  expect_true(all(c("row_kind", "level", "parent_group") %in% names(ssi)))
  expect_true(all(c("n_ssi_own", "n_procedures_own", "ci_upper_own",
                    "sparse_data_own") %in% names(ssi)))
  expect_true(all(c("n_ssi_ref", "ci_upper_ref", "design_effect_ref") %in% names(ssi)))
  expect_false("design_effect_own" %in% names(ssi))

  # The whole fixed row set, so the overall row stands once and the
  # department's own counts carry over unchanged.
  expect_identical(sum(ssi$row_kind == "overall"), 1L)
  expect_equal(
    unname(ssi$n_ssi_own[ssi$row_kind == "overall"]),
    unname(own$ssi_rate_table$n_ssi[own$ssi_rate_table$row_kind == "overall"]))
  expect_equal(
    unname(ssi$n_ssi_ref[ssi$row_kind == "overall"]),
    unname(ref$ssi_rate_table$n_ssi[ref$ssi_rate_table$row_kind == "overall"]))

  # The join introduced nothing not comparable.
  expect_false("ssi_rate_table" %in% bm$not_comparable$table)
})

test_that("the benchmark leaves the SSI table out of a comparison across more than one non-reference dataset", {
  # No minimum cell gates a view across partners (§13.10.4), so the benchmark
  # leaves the SSI table out when it faces more than one non-reference dataset.
  ref <- calculate_reference_data(make_ssi_network_ds(), use_cache = FALSE)
  one <- calculate_department_data(make_ssi_department_ds(), use_cache = FALSE,
                                   ref = ref)
  two <- calculate_department_data(make_ssi_network_ds(), use_cache = FALSE,
                                   ref = ref)
  bm <- get_benchmark_data(one = one, two = two, ref = ref)
  expect_false("ssi_rate_table" %in% names(bm))
  expect_false("ssi_rate_table" %in% bm$not_comparable$table)
})

test_that("the benchmark carries a single non-reference dataset's SSI table even with no reference beside it", {
  # get_benchmark_data(own = own) is one caller's own import with no reference
  # beside it, and its SSI data meets no other partner's, so the minimum-cell
  # reason to drop the table does not apply: the one-dataset guard keeps it with
  # or without a reference.
  own <- calculate_department_data(make_ssi_department_ds(), use_cache = FALSE)
  bm <- get_benchmark_data(own = own)
  expect_true("ssi_rate_table" %in% names(bm))
  expect_false("ssi_rate_table" %in% bm$not_comparable$table)
})

test_that("get_benchmark_data keeps a procedure group only the reference operates in together and nested, its strata and remainder beneath the group row", {
  # The department operates in abdominal surgery alone. The reference operates
  # in abdominal surgery and in inguinal and umbilical hernia repair, which the
  # department lacks, holding procedures there in the clean-contaminated
  # stratum and in the remainder. Every procedure group stands in the table,
  # the empty ones at 0, so the group row is in both tables; only the stratum
  # and the remainder beneath it are the reference's alone. A bare join of the
  # two tables places those two rows at the bottom, after the department's own
  # last group, detaching them from their group row; the joined table holds
  # them nested beneath it instead (§13.10.4).
  own_ds <- make_test_ds(
    patients = make_test_patients(1),
    enrollments = make_test_enrollments(1, department_key = 1L),
    events = make_test_events(
      n = 4, enrollment_keys = rep(1L, 4), patient_keys = rep(1L, 4),
      event_type_keys = c("pro", "pro", "pro", "ssi"),
      occurredAt = as.Date("2024-01-01") + c(0L, 1L, 2L, 10L),
      enrollment_department_key = rep(1L, 4)),
    surgeryData = make_test_surgery_data(
      1:3, main_procedure_code = rep("PAK.FC.AA", 3L)),
    ssiData = make_test_ssi_data(
      4L, infection_type = attrib_ssi_type("1"), infection_present = FALSE))
  # The reference's inguinal procedures divide by wound class: the first ten
  # are clean-contaminated, the next ten fall in the remainder. Three
  # departments operate, since the reference's table has no row beside the
  # overall one where fewer do.
  department <- rep(1:3, length.out = 20L)
  ref_ds <- make_test_ds(
    patients = make_test_patients(20, department_key = department),
    enrollments = make_test_enrollments(20, department_key = department),
    events = make_test_events(
      n = 60, enrollment_keys = rep(seq_len(20), times = 3L),
      patient_keys = rep(seq_len(20), times = 3L),
      event_type_keys = c(rep("pro", 20), rep("pro", 20), rep("ssi", 20)),
      occurredAt = as.Date("2024-01-01") +
        c(rep(0L, 20), rep(20L, 20), rep(10L, 20)),
      enrollment_department_key = rep(department, times = 3L)),
    surgeryData = make_test_surgery_data(
      1:40,
      main_procedure_code = c(rep("PAK.FC.AA", 20L), rep("PAM.MK.AA", 20L)),
      wound_class = factor(c(rep("1", 20L), rep("2", 10L), rep("1", 10L)),
                           levels = c("1", "2", "3", "4"))),
    ssiData = make_test_ssi_data(
      41:60, infection_type = attrib_ssi_type(rep("1", 20L)),
      infection_present = rep(FALSE, 20L)))
  own <- calculate_department_data(own_ds, use_cache = FALSE)
  ref <- calculate_reference_data(ref_ds, use_cache = FALSE)
  benchmark <- get_benchmark_data(own = own, ref = ref)
  ssi <- benchmark$ssi_rate_table
  group <- "inguinal_umbilical_hernia_repair"

  # The whole group: its group row, its strata, and its remainder. The
  # department's own table holds the group row alone; the stratum and the
  # remainder reach the join from the reference alone.
  family <- function(tbl)
    (tbl$row_kind == "group" & tbl$level == group) |
      (tbl$row_kind %in% c("stratum", "remainder") & tbl$parent_group == group)
  expect_equal(sum(family(own$ssi_rate_table)), 1L)
  expect_true(all(c("stratum", "remainder") %in%
                    ref$ssi_rate_table$row_kind[family(ref$ssi_rate_table)]))
  expect_equal(nrow(benchmark$not_comparable), 0L)

  # The three rows stand as one nested run, the group row opening it and its
  # remainder closing it: the block from the group row to the group's last
  # child holds those rows alone, no other group's rows interleaved.
  pos <- which(family(ssi))
  block <- ssi[seq(pos[1L], max(pos)), ]
  expect_identical(nrow(block), length(pos),
                   label = "the group only the reference operates in is contiguous")
  expect_identical(block$row_kind, c("group", "stratum", "remainder"))
  expect_true(all(block$parent_group[-1L] == group),
              label = "the stratum and the remainder beneath the group row")

  # The whole table, not the one group: the join returns it in the order the
  # builder lays its rows out, which the reference's own table carries untouched.
  # The reference operates in every group the joined table holds, so its builder
  # order is the whole nested layout. The join's reorder and the builder's
  # construction order are two encodings of that layout; this holds them to one
  # order, so a change to either that the other does not follow is caught here.
  triple <- function(tbl)
    list(row_kind = tbl$row_kind, level = tbl$level,
         parent_group = tbl$parent_group)
  expect_identical(triple(ssi), triple(ref$ssi_rate_table),
                   label = "the joined SSI table is in the reference builder's order")
})

test_that("the benchmark keeps the pooled row ahead of the earliest member of its pool", {
  # The reference pools the two groups standing below the minimum, abdominal
  # surgery and inguinal hernia repair, into the one row of §13.10.2 item 3,
  # which its build places ahead of the earliest member in §13.9.2 order —
  # abdominal surgery — while its neurosurgery row stands open. The department
  # operates in abdominal surgery alone, so the benchmark's join finds no
  # partner for the pooled row and appends it at the bottom, detaching it from
  # the members it reports; the order restores the builder's placing. The
  # joined table must then read in the reference's own row order, so the pin
  # takes the whole sequence, not just the pooled row.
  ref <- calculate_reference_data(make_pool_ds(), use_cache = FALSE)
  own <- calculate_department_data(make_ssi_department_ds(), use_cache = FALSE,
                                   ref = ref)
  bm <- get_benchmark_data(own = own, ref = ref)
  ssi <- bm$ssi_rate_table
  triples <- function(t)
    paste(t$row_kind, t$level, t$parent_group, sep = "|")

  pooled_at <- which(ssi$row_kind == "pooled")
  abdominal_at <- which(ssi$row_kind == "group" &
                          ssi$level == "abdominal_surgery")
  inguinal_at <- which(ssi$row_kind == "group" &
                         ssi$level == "inguinal_umbilical_hernia_repair")
  expect_length(pooled_at, 1L)
  expect_lt(pooled_at, abdominal_at)
  expect_lt(abdominal_at, inguinal_at)
  # The whole order against the builder's: the fixed row set is shared and the
  # pooled row is the reference's only extra, so the joined sequence can only
  # stand equal to the reference's while every row keeps its placing.
  expect_identical(triples(ssi), triples(ref$ssi_rate_table))
})

test_that("the benchmark places the pooled row alike whichever reference joins first", {
  # A benchmark may hold several reference editions, and every edition brings
  # its own `pooled_groups` column to the join, all-NA from an edition that
  # pooled nothing; the columns stand in argument order. The row's members
  # must therefore be read from the column carrying them, not the first, so
  # the pooled row stands ahead of its earliest member whichever order the
  # two references arrive in.
  pooled_ref <- calculate_reference_data(make_pool_ds(), use_cache = FALSE)
  plain_ref <- calculate_reference_data(make_ssi_network_ds(),
                                        use_cache = FALSE)
  own <- calculate_department_data(make_ssi_department_ds(), use_cache = FALSE,
                                   ref = pooled_ref)
  for (ssi in list(
    get_benchmark_data(own = own, plain = plain_ref,
                       pool = pooled_ref)$ssi_rate_table,
    get_benchmark_data(own = own, pool = pooled_ref,
                       plain = plain_ref)$ssi_rate_table)) {
    pooled_at <- which(ssi$row_kind == "pooled")
    abdominal_at <- which(ssi$row_kind == "group" &
                            ssi$level == "abdominal_surgery")
    expect_length(pooled_at, 1L)
    expect_lt(pooled_at, abdominal_at)
  }
})
