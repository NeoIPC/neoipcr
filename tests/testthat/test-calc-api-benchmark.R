# Tests for R/calc-api.R: the rows, counts, and order of the tables
# get_benchmark_data() joins, the infectious-agent tables above all.

test_that("get_benchmark_data gives a department the reference's rows of each infectious-agent table, in the reference's order, at 0 over its own denominator", {
  # The reference: Escherichia coli (1807) with third-generation cephalosporin
  # resistance (3GCR) and Staphylococcus aureus (934) as methicillin-resistant
  # S. aureus (MRSA) in department 1, Klebsiella pneumoniae (390) 3GCR
  # resistant and E. coli not in department 2, each a sepsis of its own. The
  # department: E. coli 3GCR resistant and Candida albicans (2273), which the
  # reference lacks, each a sepsis of its own, over 50 patient-days.
  ref_ds <- with_antibiotic_entries(make_infection_calc_test_ds(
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
  own_ds <- with_antibiotic_entries(make_infection_calc_test_ds(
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
    patient_days = 50L))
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
  expect_equal(cocci$ci_upper_own, neoipcr::neoipc_wilson_ci(0L, 2L)$upper * 100)
  expect_identical(cocci$n_bsi_own, 0L)
  expect_identical(cocci$total_bsi_own, 2L)
  expect_identical(cocci$pooled_bsi_own, 0)
  expect_identical(cocci$total_hap_own, 0L)
  expect_identical(cocci$pooled_hap_own, NA_real_)
  expect_identical(cocci$n_total_only_own, NA_integer_)
  # The reference has 4 such infections and none with Candida.
  yeasts <- detected[detected$node_id %in% "yeasts", ]
  bacteria <- detected[detected$node_id %in% "bacteria", ]
  expect_identical(yeasts$n_ref, 0L)
  expect_identical(yeasts$total_ref, 4L)
  expect_identical(yeasts$pooled_ref, 0)
  # A reference's pooled 0 keeps no interval (§13.1.4, item 2): the row
  # stores no limits and carries the two flags that say so.
  expect_identical(yeasts$ci_lower_ref, NA_real_)
  expect_identical(yeasts$ci_upper_ref, NA_real_)
  expect_identical(yeasts$no_interval_ref, TRUE)
  expect_identical(yeasts$sparse_data_ref, TRUE)
  expect_identical(yeasts$quartile_departments_ref,
                   bacteria$quartile_departments_ref)
  expect_identical(yeasts$q1_ref, NA_real_)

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

test_that("get_benchmark_data gives a dataset all its patient-days on a density row it lacks, whatever departments its Totals leave out", {
  # The reference: Escherichia coli (1807) with third-generation cephalosporin
  # resistance (3GCR) and Staphylococcus aureus (934) as MRSA in department 1,
  # and Klebsiella pneumoniae (390) without a 3GCR result in department 2,
  # which takes department 2 out of the 3GCR Total, each a sepsis of its own
  # over 100 patient-days per department; and a sepsis without an infectious
  # agent in department 3, over 40 patient-days, too few to enter quartiles.
  # The department: E. coli and the genus Kluyvera (9), neither with a 3GCR
  # result, which takes it out of the 3GCR Total, over 50 patient-days. A
  # dataset lacks a row only where none of its departments detected an
  # infectious agent at or beneath it, so all of them enter the row at 0.
  ref_ds <- with_antibiotic_entries(make_infection_calc_test_ds(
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
  own_ds <- with_antibiotic_entries(make_infection_calc_test_ds(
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
    patient_days = 50L))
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

  # The reference's 3GCR Total leaves department 2 out, while the row of
  # Kluyvera, which the reference lacks, holds all 3 departments at 0 over
  # their 240 patient-days, the 2 with at least 50 of them in its quartiles.
  expect_equal(gcr$total_ref[is.na(gcr$node_id)], 140L)
  expect_equal(gcr$quartile_departments_ref[is.na(gcr$node_id)], 1L)
  expect_equal(ref$n_patient_days$quartile_departments, 2L)
  kluyvera <- gcr[gcr$node_id %in% "LPSN|genus/kluyvera", ]
  expect_equal(nrow(kluyvera), 1L)
  expect_equal(kluyvera$n_ref, 0L)
  expect_equal(kluyvera$total_ref, 240L)
  expect_equal(kluyvera$quartile_departments_ref, 2L)
  expect_identical(kluyvera$pooled_ref, 0)
  # The reference's 0 on this row keeps no interval (§13.1.4, item 2).
  expect_identical(kluyvera$ci_lower_ref, NA_real_)
  expect_identical(kluyvera$ci_upper_ref, NA_real_)
  expect_identical(kluyvera$no_interval_ref, TRUE)
  expect_identical(kluyvera$sparse_data_ref, TRUE)
  expect_identical(kluyvera$q1_ref, NA_real_)
})

test_that("get_benchmark_data gives a department its own counts on a resistance block's rows, a value recorded for a category that cannot apply included", {
  # The department's only 3GCR result: Staphylococcus aureus (934) recorded
  # resistant, a category the list does not apply to it. The reference holds
  # the department and another one, whose Escherichia coli (1807) is not 3GCR
  # resistant.
  aureus <- tibble::tibble(form = 1L, pathogen_key = 934L, `3gcr` = "yes")
  coli <- tibble::tibble(form = 2L, pathogen_key = 1807L, `3gcr` = "no")
  own <- calculate_department_data(make_sepsis_findings_test_ds(aureus),
                                   use_cache = FALSE)
  ref <- calculate_reference_data(
    make_sepsis_findings_test_ds(dplyr::bind_rows(aureus, coli),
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
    # The department's infection, the one the reference counts there.
    expect_identical(gcr$n_own[at], rep(1L, sum(at)), label = slot)
    expect_identical(gcr$n_ref[at], rep(1L, sum(at)), label = slot)
    expect_identical(gcr$n_own[!at], rep(0L, sum(!at)), label = slot)
    if (slot %in% neoipcr:::infectious_agent_resistance_rate_table_names) {
      expect_identical(gcr$total_own[at], rep(1L, sum(at)), label = slot)
      expect_identical(gcr$total_ref[at], rep(2L, sum(at)), label = slot)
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
    make_sepsis_findings_test_ds(dplyr::bind_rows(genus, aureus),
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
  expect_identical(residual$n_ref, 1L)
})

test_that("get_benchmark_data keeps a residual row last among its node's children, after a child the reference lacks", {
  # The reference: the genus Enterococcus (503), not vancomycin-resistant
  # Enterococcus (VRE), in department 1, and Enterococcus faecium (1865), VRE,
  # in department 2, so that the genus has a residual row. The department:
  # Enterococcus faecalis (2345), VRE, which the reference lacks.
  ref <- calculate_reference_data(
    make_sepsis_findings_test_ds(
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
    make_sepsis_findings_test_ds(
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
    make_sepsis_findings_test_ds(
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
    make_sepsis_findings_test_ds(agents, department_key = 1:2),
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
      make_sepsis_findings_test_ds(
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
      make_sepsis_findings_test_ds(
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
  # The reference: Staphylococcus aureus (934), recorded 3GCR resistant, a
  # category the list does not apply to it, in two departments, calculated
  # under a release of the list that orders the oxygen requirement before the
  # Gram reaction. Its 3GCR block holds the facultatively anaerobic row
  # alone, no 3GCR block having a Gram-positive row, and its MRSA block both
  # attributes, in that release's order. The department:
  # Escherichia coli (1807), 3GCR resistant, which adds the Gram-negative row
  # to the 3GCR block.
  ids <- bundled_summary_ids()
  release <- c(ids[startsWith(ids, "oxygen_requirement|")],
               ids[startsWith(ids, "gram_reaction|")])
  ref <- with_summary_order(
    calculate_reference_data(
      make_sepsis_findings_test_ds(
        tibble::tibble(form = 1:2, pathogen_key = 934L, `3gcr` = "yes"),
        department_key = 1:2),
      use_cache = FALSE),
    release)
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
      make_sepsis_findings_test_ds(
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
    make_sepsis_findings_test_ds(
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
  # 1. The reference: Streptococcus pneumoniae (126), recorded 3GCR
  #    resistant, and Kytococcus sedentarius (28), recorded VRE, categories
  #    the list does not apply to them, each in a department of its own. Its
  #    3GCR block holds the facultatively anaerobic row, its VRE block the
  #    Gram-positive row, and no block both attributes. The department:
  #    Escherichia coli (1807), 3GCR resistant, which adds the Gram-negative
  #    row to the 3GCR block, before the reference's facultatively anaerobic
  #    row, the classification ordering the Gram reaction first.
  ref <- calculate_reference_data(
    make_sepsis_findings_test_ds(
      tibble::tibble(form = 1:2, pathogen_key = c(126L, 28L),
                     `3gcr` = c("yes", NA), vre = c(NA, "yes")),
      department_key = 1:2),
    use_cache = FALSE)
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
    make_sepsis_findings_test_ds(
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
  # requirement not determined to the carbapenem block. Each reference holds
  # each of its infectious agents in a department of its own and is
  # calculated under a release of the list that orders the oxygen
  # requirement not determined before the facultatively anaerobic one, and
  # that before the aerobic one, the bundled classification ordering them
  # the other way round. Three cases:
  #   1. The reference: Escherichia coli (1807); C. sputorum subsp. bubulus,
  #      recorded not 3GCR resistant; and A. baumannii. Its 3GCR block holds
  #      the row not determined before the facultatively anaerobic one, and
  #      its blocks of carbapenems and colistin the facultatively anaerobic
  #      row before the aerobic one: no block holds the aerobic row and the
  #      row not determined together, but the blocks order them through the
  #      facultatively anaerobic row.
  #   2. The same reference without E. coli: no block holds the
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
  reference <- function(pathogen_key, gcr)
    with_summary_order(
      calculate_reference_data(
        make_sepsis_findings_test_ds(
          tibble::tibble(form = seq_along(pathogen_key),
                         pathogen_key = pathogen_key, `3gcr` = gcr),
          department_key = seq_along(pathogen_key)),
        use_cache = FALSE),
      release)
  cases <- list(
    linked = list(
      ref = reference(c(1807L, 22L, 1660L), c(NA, "no", NA)),
      gcr = c(negative, undetermined, facultative),
      car = c(negative, facultative, aerobic),
      expected = c(negative, undetermined, facultative, aerobic)),
    unlinked = list(
      ref = reference(c(22L, 1660L), c("no", NA)),
      gcr = c(negative, undetermined),
      car = c(negative, aerobic),
      expected = c(negative, aerobic, undetermined)))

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
  # the other way round: Campylobacter sputorum subsp. bubulus (22),
  # Gram-negative, its oxygen requirement not determined, recorded not
  # resistant to third-generation cephalosporins or carbapenems;
  # Acinetobacter baumannii (1660), aerobic; and Staphylococcus aureus (934),
  # facultatively anaerobic. Its blocks of carbapenems and colistin hold the
  # aerobic row, the carbapenem block after the row not determined, which the
  # 3GCR block holds too, and its MRSA block the facultatively anaerobic row:
  # no block holds the facultatively anaerobic row with another value of the
  # oxygen requirement, nor links it to one. The department: Escherichia coli
  # (1807), facultatively anaerobic, and A. baumannii, both recorded 3GCR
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
      make_sepsis_findings_test_ds(
        tibble::tibble(form = 1:3, pathogen_key = c(22L, 1660L, 934L),
                       `3gcr` = c("no", NA, NA), car = c("no", NA, NA)),
        department_key = 1:3),
      use_cache = FALSE),
    release)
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
      make_sepsis_findings_test_ds(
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
      make_sepsis_findings_test_ds(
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
  #   1. The reference: Streptococcus pneumoniae (126), recorded 3GCR
  #      resistant, a category the list does not apply to it, nor any other:
  #      its one block, 3GCR, holds the facultatively anaerobic row, no 3GCR
  #      block having a Gram-positive row. The department:
  #      Escherichia coli (1807), 3GCR resistant, which adds the
  #      Gram-negative row, before the reference's attribute, the
  #      classification ordering the Gram reaction first.
  #   2. The reference: Kytococcus sedentarius (28), recorded VRE, a category
  #      the list does not apply to it, nor any other: its one block, VRE,
  #      holds the Gram-positive row, no VRE block having an aerobic row. The
  #      department: Enterococcus faecalis (2345), VRE, which adds the
  #      facultatively anaerobic row, after the reference's attribute.
  cases <- list(
    list(reference = 126L, department = 1807L, category = "3gcr",
         held = "oxygen_requirement|facultative-anaerobic",
         expected = c("gram_reaction|negative",
                      "oxygen_requirement|facultative-anaerobic")),
    list(reference = 28L, department = 2345L, category = "vre",
         held = "gram_reaction|positive",
         expected = c("gram_reaction|positive",
                      "oxygen_requirement|facultative-anaerobic")))
  for (case in cases) {
    findings <- function(form, pathogen_key) {
      findings <- tibble::tibble(form = form, pathogen_key = pathogen_key)
      findings[[case$category]] <- "yes"
      findings
    }
    ref <- calculate_reference_data(
      make_sepsis_findings_test_ds(findings(1:2, case$reference),
                                   department_key = 1:2),
      use_cache = FALSE)
    own <- calculate_department_data(
      make_sepsis_findings_test_ds(findings(1L, case$department)),
      use_cache = FALSE)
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
        make_sepsis_findings_test_ds(candida, department_key = 1:2),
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
    make_sepsis_findings_test_ds(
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
    make_sepsis_findings_test_ds(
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
    make_sepsis_findings_test_ds(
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
    make_sepsis_findings_test_ds(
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
    make_sepsis_findings_test_ds(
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
      make_sepsis_findings_test_ds(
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
    make_sepsis_findings_test_ds(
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
    make_sepsis_findings_test_ds(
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

test_that("get_benchmark_data gives a row the reference lacks the number of departments that enter the reference's quartiles of the rows it shares, and none for the resistance rates", {
  # The reference: 5 departments of 100 patient-days, each with 5 sepsis with
  # Escherichia coli (1807). The department: Enterococcus faecalis (2345),
  # VRE, which the reference lacks.
  ref <- calculate_reference_data(
    make_sepsis_findings_test_ds(
      tibble::tibble(form = 1:25, pathogen_key = 1807L),
      department_key = rep(1:5, each = 5)),
    use_cache = FALSE)
  own <- calculate_department_data(
    make_sepsis_findings_test_ds(
      tibble::tibble(form = 1L, pathogen_key = 2345L, vre = "yes")),
    use_cache = FALSE)
  benchmark <- get_benchmark_data(own = own, ref = ref)

  # The infectious agents detected: every row shares the reference's
  # denominator of its infections with an infectious agent in the tree, which
  # its 5 departments enter.
  for (slot in neoipcr:::infectious_agent_detection_table_names) {
    source <- ref[[slot]]
    shared <- unique(source$quartile_departments[!is.na(source$node_id)])
    expect_identical(shared, 5L, label = slot)
    joined <- benchmark[[slot]]
    lacking <- !joined$node_id %in% source$node_id
    expect_gt(sum(lacking), 0L)
    expect_identical(joined$quartile_departments_ref[lacking],
                     rep(shared, sum(lacking)), label = slot)
  }
  # The density of infections with resistant infectious agents: the rows of
  # the VRE block below its Total are the department's alone, and take the
  # departments that enter the reference's VRE Total.
  for (slot in neoipcr:::abr_infection_rate_table_names) {
    source <- ref[[slot]]
    total <- source$quartile_departments[
      source$abr == "vre" & is.na(source$node_id)]
    expect_identical(total, 5L, label = slot)
    joined <- benchmark[[slot]]
    vre <- joined[joined$abr == "vre" & !is.na(joined$node_id), ]
    expect_gt(nrow(vre), 0L)
    expect_false(any(vre$node_id %in%
                       source$node_id[source$abr == "vre"]))
    expect_identical(vre$quartile_departments_ref, rep(total, nrow(vre)),
                     label = slot)
  }
  # The resistance rates: the reference has no VRE row, and none of its
  # departments has a tested infection on the department's, so none enters
  # their quartiles.
  for (slot in neoipcr:::infectious_agent_resistance_rate_table_names) {
    source <- ref[[slot]]
    expect_false(any(source$abr == "vre"), label = slot)
    joined <- benchmark[[slot]]
    vre <- joined[joined$abr == "vre", ]
    expect_gt(nrow(vre), 0L)
    expect_identical(vre$quartile_departments_ref, rep(0L, nrow(vre)),
                     label = slot)
  }
})

test_that("get_benchmark_data gives a row of the resistance rates the reference lacks no department in its quartiles where the reference's departments enter those of the rows they hold", {
  # The reference: 5 departments of 100 patient-days, each with 5 sepsis with
  # Escherichia coli (1807), each with a 3GCR result, 1 of them resistant. The
  # department: Enterococcus faecalis (2345), VRE, which the reference lacks.
  ref <- calculate_reference_data(
    make_sepsis_findings_test_ds(
      tibble::tibble(form = 1:25, pathogen_key = 1807L,
                     `3gcr` = rep(c("yes", "no", "no", "no", "no"), 5)),
      department_key = rep(1:5, each = 5)),
    use_cache = FALSE)
  own <- calculate_department_data(
    make_sepsis_findings_test_ds(
      tibble::tibble(form = 1L, pathogen_key = 2345L, vre = "yes")),
    use_cache = FALSE)
  benchmark <- get_benchmark_data(own = own, ref = ref)

  for (slot in neoipcr:::infectious_agent_resistance_rate_table_names) {
    # Each of the reference's 5 departments enters the quartiles of its 3GCR
    # rows, with 5 infections with a result.
    source <- ref[[slot]]
    gcr <- source$quartile_departments[source$abr == "3gcr"]
    expect_gt(length(gcr), 0L)
    expect_identical(gcr, rep(5L, length(gcr)), label = slot)
    # The VRE rows are the department's alone: no infection of the reference
    # has a result for VRE in an infectious agent of their nodes, so none of
    # its departments enters their quartiles.
    expect_false(any(source$abr == "vre"), label = slot)
    joined <- benchmark[[slot]]
    vre <- joined[joined$abr == "vre", ]
    expect_gt(nrow(vre), 0L)
    expect_identical(vre$quartile_departments_ref, rep(0L, nrow(vre)),
                     label = slot)
  }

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
  # In the 3GCR block, the reference's 5 departments enter the quartiles of
  # the rows it holds and none those of the rows it lacks; no department
  # enters those of the VRE rows.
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
                     dplyr::if_else(lacking, 0L, 5L), label = slot)
    vre <- joined[joined$abr == "vre", ]
    expect_gt(nrow(vre), 0L)
    expect_identical(vre$quartile_departments_ref, rep(0L, nrow(vre)),
                     label = slot)
  }
})

test_that("get_benchmark_data leaves a backfilled reference row's quartiles open, not bare NA", {
  # The reference: 5 departments of 100 patient-days, each with 5 sepsis with
  # Escherichia coli (1807). The department: Enterococcus faecalis (2345),
  # VRE, which the reference lacks. The reference's side of those rows is
  # backfilled: its quartiles stand unknown, which the open-bound columns
  # state - TRUE on every side, the limits `NA` - with no zero-department
  # note and no department counts.
  ref <- calculate_reference_data(
    make_sepsis_findings_test_ds(
      tibble::tibble(form = 1:25, pathogen_key = 1807L),
      department_key = rep(1:5, each = 5)),
    use_cache = FALSE)
  own <- calculate_department_data(
    make_sepsis_findings_test_ds(
      tibble::tibble(form = 1L, pathogen_key = 2345L, vre = "yes")),
    use_cache = FALSE)
  benchmark <- get_benchmark_data(own = own, ref = ref)

  open_sides <- paste0("q", rep(1:3, each = 2L), "_ci_",
                       rep(c("lower", "upper"), 3L), "_open_ref")
  for (slot in neoipcr:::infectious_agent_detection_table_names) {
    joined <- benchmark[[slot]]
    lacking <- !joined$node_id %in% ref[[slot]]$node_id
    expect_gt(sum(lacking), 0L, label = slot)
    row <- joined[lacking, ][1, ]
    for (side in open_sides) {
      expect_true(isTRUE(row[[side]]), label = paste(slot, side))
    }
    expect_identical(row[["q1_zero_note_ref"]], FALSE, label = slot)
    expect_true(is.na(row[["q1_ci_lower_ref"]]), label = slot)
    # The repair leaves the row in the engine's row-without-departments
    # state: no degrees-of-freedom flags, and the reference's role asks for
    # neither of them set.
    expect_identical(row[["df_low_ref"]], FALSE, label = slot)
    expect_identical(row[["few_patients_ref"]], FALSE, label = slot)
    # The denominator the rows share is known, so the zero's effective
    # value is a known 0.
    expect_equal(row[["effective_value_ref"]], 0, label = slot)
    # The mirror case: a node only the reference holds, backfilled on the
    # department's side. Its 0 stands over the total the rows share and
    # keeps its interval, its contributing patients are unknowable, and its
    # department's role sets few_patients.
    own_lacking <- !joined$node_id %in% own[[slot]]$node_id
    expect_gt(sum(own_lacking), 0L, label = slot)
    own_row <- joined[own_lacking, ][1, ]
    expect_equal(own_row[["n_own"]], 0L, label = slot)
    expect_false(is.na(own_row[["ci_upper_own"]]), label = slot)
    expect_identical(own_row[["no_interval_own"]], FALSE, label = slot)
    expect_identical(own_row[["df_low_own"]], FALSE, label = slot)
    expect_identical(own_row[["few_patients_own"]], TRUE, label = slot)
    expect_equal(own_row[["effective_value_own"]], 0, label = slot)
  }
})

test_that("get_benchmark_data leaves a backfilled surgery reference row in the open-row state", {
  # The department's dataset holds procedures the reference dataset lacks;
  # the reference's side of those rows is join-repaired: its counts stay at
  # the join's, it stores no figure, and its quartiles state the unknown as
  # the quartile functions state it - every side open, no zero-department
  # note - while `no_interval` and `sparse_data` say the row prints none
  # and the side's role gives the remaining flags, FALSE for a reference.
  own_ds <- make_calc_test_ds()
  ref_ds <- make_infection_calc_test_ds(
    tibble::tibble(event_type_key = "bsi"))
  ref <- calculate_reference_data(ref_ds, use_cache = FALSE)
  own <- calculate_department_data(own_ds, use_cache = FALSE)
  joined <- get_benchmark_data(own = own, ref = ref)$surgery_rate_table
  lacking <- !joined$pro_cat %in% ref$surgery_rate_table$pro_cat
  expect_gt(sum(lacking), 0L)
  row <- joined[lacking, ][1, ]
  open_sides <- paste0("q", rep(1:3, each = 2L), "_ci_",
                       rep(c("lower", "upper"), 3L), "_open_ref")
  for (side in open_sides)
    expect_true(isTRUE(row[[side]]), label = side)
  expect_identical(row[["q1_zero_note_ref"]], FALSE)
  expect_true(is.na(row[["q1_ci_lower_ref"]]))
  expect_true(isTRUE(row[["no_interval_ref"]]))
  expect_true(isTRUE(row[["sparse_data_ref"]]))
  expect_identical(row[["df_low_ref"]], FALSE)
  expect_identical(row[["few_patients_ref"]], FALSE)
  expect_true(is.na(row[["pooled_ref"]]))
  expect_identical(row[["n_ref"]], 0L)
  expect_true(is.na(row[["effective_value_ref"]]))
  expect_true(is.na(row[["ci_df_ref"]]))
})

test_that("get_benchmark_data repairs an unnamed dataset's side by its role", {
  # A dataset passed without an argument name joins under its bare column
  # names; its backfilled zero rows stand by their side's role exactly as a
  # named side's do: the reference's row without its figure stores no limits
  # and says so, with the reference's role on the remaining flags, and the
  # department's zero keeps the filled interval and the department's flags.
  rich_ds <- make_calc_test_ds()
  poor_ds <- make_infection_calc_test_ds(
    tibble::tibble(event_type_key = "bsi"))
  own_rich <- calculate_department_data(rich_ds, use_cache = FALSE)
  ref_poor <- calculate_reference_data(poor_ds, use_cache = FALSE)
  ref_rich <- calculate_reference_data(rich_ds, use_cache = FALSE)
  own_poor <- calculate_department_data(poor_ds, use_cache = FALSE)
  open_sides <- paste0("q", rep(1:3, each = 2L), "_ci_",
                       rep(c("lower", "upper"), 3L), "_open")

  bare_ref_benchmark <- get_benchmark_data(own = own_rich, ref_poor)
  bare_ref <- bare_ref_benchmark$surgery_rate_table
  lacking <- !bare_ref$pro_cat %in% ref_poor$surgery_rate_table$pro_cat
  expect_gt(sum(lacking), 0L)
  row <- bare_ref[lacking, ][1, ]
  for (side in open_sides)
    expect_true(isTRUE(row[[side]]), label = side)
  expect_identical(row[["q1_zero_note"]], FALSE)
  expect_true(is.na(row[["pooled"]]))
  expect_identical(row[["n"]], 0L)
  expect_true(isTRUE(row[["no_interval"]]))
  expect_true(isTRUE(row[["sparse_data"]]))
  expect_identical(row[["few_patients"]], FALSE)
  expect_identical(row[["df_low"]], FALSE)

  bare_own_benchmark <- get_benchmark_data(ref = ref_rich, own_poor)
  bare_own <- bare_own_benchmark$surgery_rate_table
  lacking <- !bare_own$pro_cat %in% own_poor$surgery_rate_table$pro_cat
  expect_gt(sum(lacking), 0L)
  row <- bare_own[lacking, ][1, ]
  # The department's own surgery table holds no quartile columns, so the
  # repair's quartile flags have nowhere to stand on its side; the figure
  # and its flags do as a named department's do.
  expect_identical(row[["n"]], 0L)
  expect_equal(row[["ci_lower"]], 0)
  expect_false(is.na(row[["ci_upper"]]))
  expect_identical(row[["no_interval"]], FALSE)
  expect_true(isTRUE(row[["sparse_data"]]))
  expect_identical(row[["few_patients"]], TRUE)
  expect_identical(row[["df_low"]], FALSE)
  expect_equal(row[["effective_value"]], 0)

  # The infectious-agent table takes the same repair on a bare side: the
  # lacking group nodes print at 0 with their quartile sides open and the
  # side's role flags under the bare names. The fixture's reference holds no
  # named detection, so every group node's denominator is 0 and both sides
  # stand figure-less over it - only the role flags differ, and the
  # department's few_patients is what the unnamed side's role alone cannot
  # produce without the repair.
  agent_slot <- "infectious_agent_detection_rate_per_agent_table"
  detected <- bare_ref_benchmark[[agent_slot]]
  lacking_agent <- !detected$node_id %in% ref_poor[[agent_slot]]$node_id
  expect_gt(sum(lacking_agent), 0L)
  agent_row <- detected[lacking_agent, ][1, ]
  for (side in open_sides)
    expect_true(isTRUE(agent_row[[side]]), label = side)
  expect_identical(agent_row[["q1_zero_note"]], FALSE)
  expect_true(is.na(agent_row[["q1_ci_lower"]]))
  expect_identical(agent_row[["df_low"]], FALSE)
  expect_identical(agent_row[["few_patients"]], FALSE)
  expect_equal(agent_row[["n"]], 0L)
  expect_equal(agent_row[["total"]], 0L)
  expect_true(is.na(agent_row[["pooled"]]))
  expect_true(is.na(agent_row[["effective_value"]]))
  expect_true(isTRUE(agent_row[["no_interval"]]))
  expect_true(isTRUE(agent_row[["sparse_data"]]))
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
