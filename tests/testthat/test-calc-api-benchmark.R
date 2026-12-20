# Tests for R/calc-api.R: the rows, counts, and order of the tables
# get_benchmark_data() joins, the infectious-agent tables above all.

test_that("get_benchmark_data gives a department the reference's rows of each infectious-agent table, in the reference's order, at 0 over its own denominator", {
  # The reference: Escherichia coli (1807) with third-generation cephalosporin
  # resistance (3GCR) and Staphylococcus aureus (934) as methicillin-resistant
  # S. aureus (MRSA) in department 1, Klebsiella pneumoniae (390) 3GCR
  # resistant and E. coli not in department 2, each a sepsis of its own. The
  # department: E. coli 3GCR resistant and Candida albicans (2273), which the
  # reference lacks, each a sepsis of its own, over 50 patient-days.
  ref_ds <- make_infection_calc_test_ds(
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
    patient_days = c(100L, 100L))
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
  expect_equal(yeasts$ci_upper_ref, neoipcr::neoipc_wilson_ci(0L, 4L)$upper * 100)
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
  expect_equal(mrsa$ci_upper_own,
               rep(neoipcr::neoipc_poisson_ci(0L, 50L, multiplier = 1000)$upper,
                   nrow(mrsa)))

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
  ref_ds <- make_infection_calc_test_ds(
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
    patient_days = c(100L, 100L, 40L))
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
  expect_equal(kluyvera$ci_upper_ref,
               neoipcr::neoipc_poisson_ci(0L, 240L, multiplier = 1000)$upper)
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

test_that("the benchmark holds a substance the other dataset lacks as a rate of 0 over its own patient-days, on the department side with its row's own interval", {
  # The department used J01CA04 only; the reference recorded J01CR02. Each
  # side backfills a row the other holds to a count of 0 over its own
  # patient-days, not an empty cell: the department's side takes its row's
  # own method on the Kish effective number of its patients, which its
  # metadata carries, as its own 0 does (§13.1.3) - Clopper-Pearson for a
  # substance, the gamma interval for a group - and the reference's side
  # the rate of 0 with both bounds empty, as a reference's pooled 0 has no
  # interval (API design §13.1.4 item 2).
  mk <- function(code) {
    ds <- make_calc_test_ds()
    ds$substanceDays$substance_code <- code
    ds
  }
  own <- calculate_department_data(mk("J01CA04"), use_cache = FALSE)
  ref <- calculate_reference_data(mk("J01CR02"), use_cache = FALSE)
  ant <- get_benchmark_data(own = own, ref = ref)$antibiotic_utilization_table

  kish <- own$metadata$kish_effective_patients
  expect_true(is.numeric(kish) && length(kish) == 1L && kish > 0)
  # The reference recorded J01CR02, the department never used it.
  cr02 <- ant[ant$row_id %in% "J01CR02", ]
  expect_identical(cr02$n_own, 0L)
  expect_identical(cr02$pooled_own, 0)
  expect_identical(cr02$ci_lower_own, 0)
  # The same Clopper-Pearson upper limit the department's own substance
  # row reads at 0 days, not the exact Poisson of the raw patient-days:
  # the same 0 in the same column may not stand at two bounds (§13.1.3).
  expect_equal(cr02$ci_upper_own, stats::qbeta(0.975, 1, kish) * 1000)
  expect_false(isTRUE(all.equal(
    cr02$ci_upper_own,
    neoipcr::neoipc_poisson_ci(0L, own$n_patient_days$total,
                               multiplier = 1000)$upper)))
  # The group the reference's substance belongs to, backfilled onto the
  # department's side alike, takes the gamma interval's upper limit on
  # the same Kish number (§13.1.4 item 4).
  cr <- ant[ant$row_type == "atc5" & ant$row_id %in% "J01CR", ]
  expect_identical(cr$n_own, 0L)
  expect_identical(cr$pooled_own, 0)
  expect_equal(cr$ci_upper_own, stats::qgamma(0.975, 1) / kish * 1000)
  # The backfilled row also reads its share: 0 of the department's
  # patients given any antibiotic, with Clopper-Pearson's bounds on that
  # count (§13.1.3).
  expect_identical(cr02$n_receiving_own, 0L)
  expect_equal(cr02$pooled_share_own, 0)
  expect_identical(cr02$ci_lower_share_own, 0)
  expect_equal(cr02$ci_upper_share_own,
               stats::qbeta(0.975, 1, cr02$n_any_antibiotic_own) * 100)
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
})

test_that("the benchmark backfill keeps its interval on the department side and stands without one on the reference side", {
  # The department used J01CA04 only; the reference recorded J01CR02. On
  # the row each side lacks, the backfilled 0 reads a rate of 0 over the
  # side's own patient-days: the department's side keeps the interval its
  # row's own method gives it on the Kish effective number of its
  # patients, as its own 0 does (§13.1.3), while the reference's side,
  # whose figure is a pooled 0, keeps both bounds empty (§13.1.4 item 2).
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
  kish <- own$metadata$kish_effective_patients
  expect_true(is.numeric(kish) && kish > 0)
  expect_equal(cr02$ci_upper_own,
               neoipcr:::.clopper_pearson_ci(0, kish, scale = 1000)$upper)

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

test_that("the benchmark's department-side backfilled 0 of a substance reads the same upper limit as the department's own 0, not the exact Poisson of the patient-days", {
  # The department holds five infants of 100 patient-days each, 500
  # patient-days whose Kish effective number of patients is 5, and
  # recorded only the Access substance J01CA04; the reference recorded
  # J01CR02. The department's own substance row at 0 days would carry the
  # Clopper-Pearson upper limit of 0 out of the five effective patients,
  # 522 per 1000; its backfilled J01CR02 row takes that same upper limit,
  # where the exact Poisson of 0 over the 500 raw patient-days would read
  # 7.4, the same 0 in the same column at two bounds (§13.1.3). The group
  # row's own method is the gamma interval on the same number, as in the
  # department edition.
  mk <- function(code) {
    make_patient_entry_test_ds(
      n_dep = 1L, patients_per_department = 5L, stay_days = 100L,
      entries = tibble::tibble(patient_key = 1:5, substance_code = code,
                               days = 10L))
  }
  own <- calculate_department_data(mk("J01CA04"), use_cache = FALSE)
  ref <- calculate_reference_data(mk("J01CR02"), use_cache = FALSE)
  expect_equal(own$metadata$kish_effective_patients, 5)
  ant <- get_benchmark_data(own = own, ref = ref)$antibiotic_utilization_table
  cr02 <- ant[ant$row_id %in% "J01CR02", ]
  expect_identical(cr02$n_own, 0L)
  expect_equal(cr02$ci_upper_own, 521.8238, tolerance = 1e-4)
  exact <- neoipcr:::neoipc_poisson_ci(0, own$n_patient_days$total,
                                       multiplier = 1000)
  expect_equal(exact$upper, 7.4, tolerance = 0.1)
  expect_false(isTRUE(all.equal(cr02$ci_upper_own, exact$upper)))
  cr <- ant[ant$row_type == "atc5" & ant$row_id %in% "J01CR", ]
  expect_equal(cr$ci_upper_own, stats::qgamma(0.975, 1) / 5 * 1000)
  # The reference side keeps its state: a rate of 0 without an interval,
  # as a reference's pooled 0 has none (§13.1.4 item 2).
  ca04 <- ant[ant$row_id %in% "J01CA04", ]
  expect_identical(ca04$pooled_ref, 0)
  expect_true(is.na(ca04$ci_lower_ref))
  expect_true(is.na(ca04$ci_upper_ref))
})

test_that("the benchmark's backfill reaches an unnamed first dataset's share, leaving its rate columns as the join left them", {
  # get_benchmark_data(own, ref = ref) leaves the first dataset unnamed,
  # its columns without a suffix. On that side the backfill reads its own
  # patients given any antibiotic in every row, and the rows only the other
  # side holds read a share of 0 over that count, with the department's
  # Clopper-Pearson bounds on 0 of it (§13.7). Its rate columns stay
  # as the pre-existing fill leaves them: fix_zero_event_ci() fills a named
  # side's backfilled rate only, so an unnamed side's pooled rate and its
  # bounds stand empty on the backfilled rows. A side whose table holds no
  # row at all reads 0 in n_any_antibiotic there, never its own count
  # arriving in some other row.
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
  # The unnamed side's rate columns on that backfilled row: the join left
  # them empty, and the rate fill skips the unnamed side, so they stay so.
  expect_true(is.na(cr02$pooled))
  expect_true(is.na(cr02$ci_lower))
  expect_true(is.na(cr02$ci_upper))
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
  expect_true(all(is.na(ant0$pooled_share)))
  expect_true(all(is.na(ant0$ci_lower_share)))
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
  # the side's own patient-days, with the row's own interval on the
  # department's side and without an interval on either reference side,
  # as a reference's pooled 0 has none (API design §13.1.4 item 2).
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

test_that("the benchmark's backfilled 0 of a dataset serialized without the Kish number keeps the exact Poisson on its patient-days", {
  # NEOIPC-PERMANENT(kish-from-metadata): a department dataset serialized
  # before its metadata carried the Kish number gives no way to derive it
  # afterwards, so its backfilled 0 stays on the exact Poisson of the
  # raw patient-days, as the code comment in fix_zero_event_ci() says
  # (§13.1.3). The department used J01CA04 only; the reference
  # recorded J01CR02. The J01CR02 row reads 0 over the department's raw
  # patient-days with the exact Poisson's bounds, not the Clopper-Pearson
  # bound on the Kish effective number the modern metadata slot carries;
  # its share reads 0 of the department's patients given any antibiotic
  # with the department side's bounds, which no such slot conditions.
  mk <- function(code) {
    make_patient_entry_test_ds(
      n_dep = 1L, patients_per_department = 5L, stay_days = 100L,
      entries = tibble::tibble(patient_key = 1:5, substance_code = code,
                               days = 10L))
  }
  own <- calculate_department_data(mk("J01CA04"), use_cache = FALSE)
  expect_equal(own$metadata$kish_effective_patients, 5)
  own$metadata$kish_effective_patients <- NULL
  expect_false('kish_effective_patients' %in% names(own$metadata))
  ref <- calculate_reference_data(mk("J01CR02"), use_cache = FALSE)
  ant <- get_benchmark_data(own = own, ref = ref)$antibiotic_utilization_table
  cr02 <- ant[ant$row_id %in% "J01CR02", ]
  expect_identical(cr02$n_own, 0L)
  expect_identical(cr02$pooled_own, 0)
  days <- own$n_patient_days$total
  exact <- neoipcr:::neoipc_poisson_ci(0, days, multiplier = 1000)
  expect_identical(cr02$ci_lower_own, exact$lower)
  expect_equal(cr02$ci_upper_own, exact$upper)
  kish <- neoipcr:::.kish_effective_number(rep(100, 5))
  cp <- neoipcr:::.clopper_pearson_ci(0, kish, scale = 1000)
  expect_false(isTRUE(all.equal(cr02$ci_upper_own, cp$upper)))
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
  # rows, so the join backfills no category row; the operations measure
  # still reads on the department's side, where its one procedure supplies
  # its own operated-on denominator. The reference's own 3 patients carry a
  # group it did not operate as a share of 0 with no interval: a reference's
  # pooled 0 has none (API design §13.1.4 item 2).
  own_ds <- make_calc_test_ds()
  own_ds$patients <- own_ds$patients[0L, ]
  # The department's procedure stands in a group the reference does not
  # operate, and the reference's hernia is a group the department holds no
  # procedure of.
  own_ds$surgeryData$main_procedure_code <- "KBF.QQ.AB"
  own <- calculate_department_data(own_ds, use_cache = FALSE)
  ref <- calculate_reference_data(make_calc_test_ds(), use_cache = FALSE)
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

  # A row the side truly lacks stays empty there too, where a side with
  # patients would read a share of 0: the backfill leaves the share and its
  # bounds alone because the side has no patients to take a share of.
  own_gapped <- own
  own_gapped$surgery_rate_table <- own$surgery_rate_table[
    own$surgery_rate_table$pro_cat != "inguinal_umbilical_hernia_repair", ]
  gapped <- get_benchmark_data(own = own_gapped, ref = ref)$surgery_rate_table
  hernia_gap <- gapped[gapped$pro_cat == "inguinal_umbilical_hernia_repair", ]
  expect_identical(hernia_gap$n_operations_own, 0L)
  expect_identical(hernia_gap$pooled_share_own, NA_real_)
  expect_true(is.na(hernia_gap$ci_lower_share_own))
  expect_true(is.na(hernia_gap$ci_upper_share_own))
})

test_that("a backfilled surgery row reads as a zero row of its side, in
           either role", {
  # A row one side of the benchmark lacks is a share of 0 of no infant
  # operated on over that side's patients, and the row says so: its
  # denominator is the side's own patients, the department's 0 keeps its
  # interval and the reference's 0 takes none (§13.1.4, item 2).
  ds <- make_calc_test_ds()
  srt <- "surgery_rate_table"
  own <- calculate_department_data(ds, use_cache = FALSE)
  ref <- calculate_reference_data(ds, use_cache = FALSE)
  # A procedure group row, the way a stored table really lacks one: the
  # overall row never leaves the fixed set of rows.
  lacking <- own[[srt]]$pro_cat[2]
  ref_gap <- ref
  ref_gap[[srt]] <- ref[[srt]][ref[[srt]]$pro_cat != lacking, ]
  merged_ref <- get_benchmark_data(own = own, ref = ref_gap)
  ref_row <- merged_ref[[srt]][merged_ref[[srt]]$pro_cat == lacking, ]
  expect_equal(ref_row$n_patients_operated_ref, 0L)
  expect_equal(ref_row$n_patients_ref, 3)
  expect_equal(ref_row$pooled_share_ref, 0)
  expect_true(is.na(ref_row$ci_lower_share_ref))
  expect_true(is.na(ref_row$ci_upper_share_ref))
  own_gap <- own
  own_gap[[srt]] <- own[[srt]][own[[srt]]$pro_cat != lacking, ]
  merged_own <- get_benchmark_data(own = own_gap, ref = ref)
  own_row <- merged_own[[srt]][merged_own[[srt]]$pro_cat == lacking, ]
  expect_equal(own_row$n_patients_operated_own, 0L)
  expect_equal(own_row$n_patients_own, 3)
  expect_equal(own_row$pooled_share_own, 0)
  expect_equal(own_row$ci_lower_share_own, 0)
  expect_equal(own_row$ci_upper_share_own,
               neoipcr:::.clopper_pearson_ci(0L, 3L, scale = 100)$upper)
})


test_that("the benchmark leaves the Access share row empty on the side whose dataset predates it, and fills a category row's rate without an interval", {
  # The department recorded the Access substance J01CA04, the reference the
  # substance J01CF04, for which its AWaRe metadata names no category. The
  # reference's table here stands as a dataset serialized before the Access
  # share row existed: it holds no row for the not-classified category and
  # none for the Access share. Both rows are backfilled onto its side at a
  # count of 0 over its own patient-days. The not-classified row is a rate per
  # 100 patient-days and fills to that rate of 0, without an interval: the
  # side is a reference's, and a reference's pooled 0 has no interval
  # (§13.1.4 item 2); the Access share counts substance-days over
  # substance-days, so no Poisson rate over patient-days belongs in it and its
  # backfilled state stays empty.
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
  expect_identical(share$n_ref, 0L)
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
  # column for that side, not even over the rows backfilled onto it, whose
  # counts read 0 and whose rate the backfill leaves empty. The department
  # side, whose table holds the full column set, fills as usual on the
  # backfilled row of its own: the share of 0 over its own patients with
  # Clopper-Pearson's upper limit of the 0.
  ds <- make_calc_test_ds()
  own <- calculate_department_data(ds, use_cache = FALSE)
  ref <- calculate_reference_data(ds, use_cache = FALSE)
  # A row the serialized format still holds (it counts procedures, and the
  # old shape rows every group whose procedures it counts) and one it
  # leaves out (no procedure of its group, which the old shape never rowed).
  own_lacking <- (ref$surgery_rate_table |>
                    dplyr::filter(.data$pro_cat != "overall",
                                  .data$n_operations > 0L))$pro_cat[1]
  era_lacking <- (own$surgery_rate_table |>
                    dplyr::filter(.data$pro_cat != "overall",
                                  .data$n_operations == 0L))$pro_cat[1]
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
  # The row the serialized format never held: its count backfills to 0 and
  # stays there, the backfilled rate and interval stand empty, and no share
  # of that side's fires.
  row <- joined[joined$pro_cat == era_lacking, ]
  expect_equal(row$n_ref, 0L)
  expect_true(is.na(row$pooled_ref))
  expect_true(is.na(row$ci_lower_ref))
  # The row the department lacks: its own counts backfill to 0, and the
  # fill fires on them over the side's own patients.
  filled <- joined[joined$pro_cat == own_lacking, ]
  expect_equal(filled$n_patients_operated_own, 0L)
  expect_equal(filled$n_patients_own, 3)
  expect_equal(filled$pooled_share_own, 0)
  expect_equal(filled$ci_lower_share_own, 0)
  expect_equal(filled$ci_upper_share_own,
               neoipcr:::.clopper_pearson_ci(0L, 3L, scale = 100)$upper)
})

test_that("the benchmark's surgery fill reaches an unnamed first dataset's rows", {
  # get_benchmark_data(own, ref = ref) leaves the first dataset unnamed, its
  # columns without a suffix. The surgery fill reads that side too: the row
  # the unnamed side's table lacks backfills its counts of the patients
  # operated on to 0 and takes the share of 0 over that side's own patients
  # with the department's Clopper-Pearson bounds, under the unsuffixed
  # names (API design §13.9.3); the operations measure takes no fill.
  own <- calculate_department_data(make_calc_test_ds(), use_cache = FALSE)
  ref <- calculate_reference_data(make_calc_test_ds(), use_cache = FALSE)
  lacking <- ref$surgery_rate_table$pro_cat[2]
  own$surgery_rate_table <- own$surgery_rate_table[
    own$surgery_rate_table$pro_cat != lacking, ]
  joined <- get_benchmark_data(own, ref = ref)$surgery_rate_table

  expect_true(all(c("pooled_share", "ci_lower_share", "ci_upper_share",
                    "n_patients_operated", "n_patients") %in%
                    names(joined)))
  row <- joined[joined$pro_cat == lacking, ]
  expect_identical(row$n_patients_operated, 0L)
  expect_equal(row$n_patients, 3)
  expect_equal(row$pooled_share, 0)
  expect_identical(row$ci_lower_share, 0)
  expect_equal(row$ci_upper_share,
               neoipcr:::.clopper_pearson_ci(0L, 3L, scale = 100)$upper)
  expect_true(is.na(row$pooled_operations))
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
  # are clean-contaminated, the next ten fall in the remainder.
  ref_ds <- make_test_ds(
    patients = make_test_patients(20),
    enrollments = make_test_enrollments(20, department_key = rep(1L, 20)),
    events = make_test_events(
      n = 60, enrollment_keys = rep(seq_len(20), times = 3L),
      patient_keys = rep(seq_len(20), times = 3L),
      event_type_keys = c(rep("pro", 20), rep("pro", 20), rep("ssi", 20)),
      occurredAt = as.Date("2024-01-01") +
        c(rep(0L, 20), rep(20L, 20), rep(10L, 20)),
      enrollment_department_key = c(rep(1L, 20), rep(2L, 20), rep(1L, 20))),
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
