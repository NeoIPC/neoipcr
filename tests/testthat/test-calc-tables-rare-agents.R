# The infectious agents that a reference shows (§13.8.2): the rows of those that at
# least 3 departments found, and beneath each node one row that stands for the
# others.

# A network of `n_dep` departments of 1 patient with 100 patient-days each.
# `agents` gives the departments with a sepsis by each infectious agent, named by
# its code: one infection per department and infectious agent.
make_agents_ds <- function(agents, n_dep = 6L) {
  forms <- purrr::list_rbind(purrr::imap(
    agents, \(departments, code) tibble::tibble(
      event_type_key = "bsi", stay = as.integer(departments),
      pathogen_key = as.integer(code))))
  make_clustered_calc_test_ds(
    tibble::tibble(patient_key = seq_len(n_dep), department_key = seq_len(n_dep),
                   patient_days = 100L),
    forms = forms[c("event_type_key", "stay")],
    findings = tibble::tibble(form = seq_len(nrow(forms)),
                              pathogen_key = forms$pathogen_key))
}

# Staphylococcus epidermidis (810) in 6 departments and Escherichia coli (1807) in
# 3; Klebsiella oxytoca (1451) and Staphylococcus aureus (934) in 2, Serratia
# marcescens (1827) and Candida albicans (2273) in 1; and "Not listed" (0).
rare_agents <- list(`810` = 1:6, `1807` = 1:3, `1451` = 4:5, `934` = 5:6,
                    `1827` = 6, `2273` = 2, `0` = 1)

detected <- function(x, rows, ...)
  get_infectious_agent_detection_rate_per_agent_table(
    x, use_cache = FALSE, rows = rows, ...)

not_shown <- "Further infectious agents, not shown"

test_that("a reference has a row for each infectious agent of 3 departments, and one beneath each node for the others", {
  x <- make_agents_ds(rare_agents)
  groups <- detected(x, "groups")
  expect_equal(
    paste(groups$level, groups$group, groups$n),
    c("0 Total 16", "1 Gram-positive 8", "1 Gram-negative 6",
      "1 Facultatively anaerobic 14", "1 Bacteria 14", "2 Gram-positive cocci 8",
      "2 Enterobacterales 6", paste("1", not_shown, 1)))
  # The Total counts "Not listed" beside them, as in a table of all rows.
  expect_equal(groups$n_total_only[[1L]], 1L)

  # Over the full ontology, 1 row stands for Staphylococcus aureus with the group
  # above it, for Klebsiella, for Serratia, and for the Fungi.
  species <- detected(x, "ontology")
  others <- species[species$group == not_shown, ]
  expect_equal(
    stats::setNames(others$n, others$parent_id),
    stats::setNames(
      c(2L, 2L, 1L, 1L),
      c("LPSN|genus/staphylococcus", "LPSN|family/enterobacteriaceae",
        "LPSN|order/enterobacterales", NA)))
  expect_equal(others$node_id,
               paste0(dplyr::coalesce(others$parent_id, ""), "~not_shown"))
  expect_true(all(c("Staphylococcus epidermidis", "Escherichia coli") %in%
                    species$group))
  # Each stands one level beneath its node and after the node's other rows.
  for (i in which(species$group == not_shown)) {
    parent <- match(species$parent_id[[i]], species$node_id)
    expect_equal(species$level[[i]],
                 if (is.na(parent)) 1L else species$level[[parent]] + 1L)
    beside <- which(species$parent_id %in% species$parent_id[[i]] &
                      !is.na(species$node_id))
    expect_equal(i, max(beside))
  }
  # It has its number and nothing else.
  measures <- setdiff(names(species), c("level", "node_id", "parent_id", "group",
                                        "n"))
  expect_true(all(is.na(unlist(others[measures]))))
  # The infections of the rows that are shown are counted as in a table of all
  # rows, those of the others in the rows above them.
  all_rows <- detected(x, "ontology", include_quartiles = FALSE)
  shown <- species[species$group != not_shown, ]
  expect_equal(shown$n, all_rows$n[match(shown$node_id, all_rows$node_id)])
  expect_equal(shown$total, all_rows$total[match(shown$node_id, all_rows$node_id)])
})

test_that("a department's own table shows every infectious agent", {
  x <- make_agents_ds(rare_agents)
  for (rows in c("groups", "ontology")) {
    own <- detected(x, rows, include_quartiles = FALSE)
    expect_false(any(grepl("~not_shown", own$node_id)), label = rows)
  }
  expect_true(all(c("Klebsiella oxytoca", "Serratia marcescens",
                    "Candida albicans", "Staphylococcus aureus") %in% own$group))
  # A reference of 2 departments shows none, but their number.
  few <- detected(make_agents_ds(list(`810` = 1:2, `1807` = 1), 2L), "groups")
  expect_equal(paste(few$group, few$n), c("Total 3", paste(not_shown, 3)))
})

# The infections of each row beneath the node `parent`, by the row's label.
beneath <- function(tbl, parent) {
  tbl <- tbl[tbl$parent_id %in% parent, ]
  stats::setNames(tbl$n, tbl$group)
}

# Staphylococcus aureus (934) in 5 departments, and in another one Staphylococcus
# argenteus (2778), of the same complex.
beside_a_rare_one <- list(`934` = 1:5, `2778` = 6)

test_that("an infectious agent of 3 departments keeps its row beside a rare one", {
  ref <- calculate_reference_data(make_agents_ds(beside_a_rare_one),
                                  use_cache = FALSE)
  species <- ref$infectious_agent_detection_rate_per_agent_ontology_table
  expect_equal(species$n[species$node_id %in% "NeoIPC|103"], 6L)
  expect_equal(beneath(species, "NeoIPC|103"),
               stats::setNames(c(5L, 1L), c("Staphylococcus aureus", not_shown)))
  # The tables of resistances and the contributors have the row as well.
  aureus <- "LPSN|species/staphylococcus-aureus"
  for (slot in c("abr_infection_rate_ontology_table",
                 "infectious_agent_resistance_rate_ontology_table"))
    expect_equal(sum(ref[[slot]]$node_id %in% aureus), 1L, label = slot)
  resistance <- ref$infectious_agent_resistance_rate_ontology_table
  expect_equal(resistance$tested_total[resistance$node_id %in% aureus], 5L)
  entries <- ref$table_contributors
  expect_equal(
    sum(entries$row %in% aureus &
          entries$table == "infectious_agent_detection_rate_per_agent_ontology_table"),
    1L)
  expect_false(grepl("argenteus", as.character(write_json(ref)), fixed = TRUE))

  # So does a residual row, beside Clostridioides difficile (219), a species of the
  # genus (1382).
  clostridioides <- function(agents)
    beneath(detected(make_agents_ds(agents), "ontology"),
            "LPSN|genus/clostridioides")
  expect_equal(
    clostridioides(list(`1382` = 1:3, `219` = 4:5)),
    stats::setNames(c(3L, 2L), c("Clostridioides n.o.s.", not_shown)))
  expect_equal(clostridioides(list(`1382` = 1:3, `219` = 4:6)),
               c(`Clostridioides difficile` = 3L, `Clostridioides n.o.s.` = 3L))
  # A residual row that is left out counts beneath the node that it is of.
  expect_equal(
    clostridioides(list(`1382` = 1:2, `219` = 3:5)),
    stats::setNames(c(3L, 2L), c("Clostridioides difficile", not_shown)))
})

test_that("an infection with two infectious agents that are not shown counts once in the row that stands for them", {
  # Klebsiella pneumoniae (390) in 3 departments, and in a 4th one sepsis with
  # both Klebsiella oxytoca (1451) and Klebsiella variicola (2264).
  x <- make_clustered_calc_test_ds(
    tibble::tibble(patient_key = 1:4, department_key = 1:4, patient_days = 100L),
    forms = tibble::tibble(event_type_key = "bsi", stay = 1:4),
    findings = tibble::tibble(form = c(1:4, 4L),
                              pathogen_key = c(390L, 390L, 390L, 1451L, 2264L)))
  expect_equal(beneath(detected(x, "ontology"), "LPSN|genus/klebsiella"),
               stats::setNames(c(3L, 1L), c("Klebsiella pneumoniae", not_shown)))
})

test_that("no row stands for summary rows that are left out", {
  # Beside Escherichia coli (1807) in 3 departments, Clostridioides difficile (219)
  # in 1, whose Gram reaction and oxygen requirement no other has.
  groups <- detected(make_agents_ds(list(`1807` = 1:3, `219` = 4)), "groups")
  others <- groups[groups$group == not_shown, ]
  expect_equal(others$parent_id, "bacteria")
  expect_equal(others$n, 1L)
})

test_that("one row stands for a node of fewer than 3 departments and all beneath it", {
  # Serratia marcescens (1827) and Serratia liquefaciens (1456) in 1 department
  # each; Klebsiella pneumoniae (390), oxytoca (1451), and variicola (2264) in 1
  # each, together in 3; and Escherichia coli (1807) in 3.
  species <- detected(
    make_agents_ds(list(`1827` = 1, `1456` = 2, `390` = 1, `1451` = 2,
                        `2264` = 3, `1807` = 4:6)), "ontology")
  # The genus Serratia has no row, and neither has a species of it.
  expect_false(any(grepl("serratia", species$node_id)))
  expect_equal(beneath(species, "LPSN|order/enterobacterales"),
               stats::setNames(c(6L, 2L), c("Enterobacteriaceae", not_shown)))
  # The genus Klebsiella has one, and no species of it.
  expect_equal(beneath(species, "LPSN|family/enterobacteriaceae"),
               c(Escherichia = 3L, Klebsiella = 3L))
  expect_equal(beneath(species, "LPSN|genus/klebsiella"),
               stats::setNames(3L, not_shown))
  expect_equal(sum(species$group == not_shown), 2L)
})

test_that("no name of an infectious agent that a reference does not show stands anywhere in its dataset", {
  x <- make_agents_ds(rare_agents)
  ref <- calculate_reference_data(x, use_cache = FALSE)
  tables <- names(ref)[vapply(ref, \(slot) "node_id" %in% names(slot), NA)]
  expect_length(tables, 6L)
  own <- calculate_department_data(x, use_cache = FALSE)
  stored <- as.character(write_json(ref))
  every <- unique(unlist(lapply(own[tables], \(t) t[c("node_id", "group")])))
  shown <- unique(unlist(lapply(ref[tables], \(t) t[c("node_id", "group")])))
  hidden <- setdiff(every, shown)
  expect_true(all(c("LPSN|species/klebsiella-oxytoca", "Klebsiella oxytoca",
                    "Fungi", "Serratia", "Staphylococcus aureus") %in% hidden))
  expect_true(grepl("\"LPSN|species/escherichia-coli\"", stored, fixed = TRUE))
  for (name in hidden)
    expect_false(grepl(paste0("\"", name, "\""), stored, fixed = TRUE),
                 label = name)
  # The contributors are stated for the rows that are shown.
  for (table in tables) {
    entries <- ref$table_contributors
    rows <- entries$row[entries$table == table & !is.na(entries$row)]
    expect_setequal(setdiff(rows, "Total"),
                    ref[[table]]$node_id[!is.na(ref[[table]]$node_id) &
                                           ref[[table]]$group != not_shown])
  }
  expect_equal(ref$metadata$infectious_agent_minimum_departments, 3L)
})

test_that("a resistance category is withheld where fewer than 3 departments found an infectious agent it applies to", {
  # Methicillin resistance applies to Staphylococcus aureus alone, which 2
  # departments found, and vancomycin resistance to the enterococci, which none
  # did: nothing tells the 2 apart. "Not listed", which the list applies every
  # category to, does not count as a third.
  figures <- function(ref, category) {
    of <- \(t) t[t$abr == category, ]
    c(tested = of(ref$resistance_test_rate_table)$total[[1L]],
      density = of(ref$abr_infection_rate_table)$n[[1L]],
      species = of(ref$abr_infection_rate_ontology_table)$n[[1L]])
  }
  ref <- calculate_reference_data(make_agents_ds(rare_agents), use_cache = FALSE)
  for (category in c("mrsa", "vre")) {
    expect_true(all(is.na(figures(ref, category))), label = category)
    expect_true(neoipcr:::withheld_is_withheld(
      ref$withheld, "resistance_test_rate_table", keys = c(abr = category)))
    expect_false(category %in% ref$infectious_agent_resistance_rate_table$abr)
  }
  expect_equal(figures(ref, "3gcr"), c(tested = 7, density = 0, species = 0))
  # With a third department, both tables have the category.
  more <- rare_agents
  more$`934` <- 4:6
  ref <- calculate_reference_data(make_agents_ds(more), use_cache = FALSE)
  expect_equal(figures(ref, "mrsa"), c(tested = 4, density = 0, species = 0))
  expect_true("mrsa" %in% ref$infectious_agent_resistance_rate_table$abr)
})

test_that("the benchmark leaves the reference empty where it does not show a department's infectious agent, and fills the department's zeros", {
  ref <- calculate_reference_data(make_agents_ds(rare_agents), use_cache = FALSE)
  own <- calculate_department_data(
    make_agents_ds(list(`810` = 1, `1451` = 1), 1L), use_cache = FALSE)
  joined <- get_benchmark_data(own = own, ref = ref)
  for (slot in c("infectious_agent_detection_rate_per_agent_ontology_table",
                 "abr_infection_rate_ontology_table",
                 "infectious_agent_resistance_rate_ontology_table")) {
    t <- joined[[slot]]
    if ("abr" %in% names(t))
      t <- t[t$abr == "3gcr", ]
    klebsiella <- t[t$node_id %in% "LPSN|species/klebsiella-oxytoca", ]
    expect_equal(nrow(klebsiella), 1L, label = slot)
    expect_false(is.na(klebsiella$n_own), label = slot)
    expect_true(all(is.na(klebsiella[grep("_ref$", names(t))])), label = slot)
    coli <- t[t$node_id %in% "LPSN|species/escherichia-coli", ]
    expect_equal(coli$n_own, 0L, label = slot)
    expect_false(is.na(coli$n_ref), label = slot)
  }
  t <- joined$infectious_agent_detection_rate_per_agent_ontology_table
  others <- t[t$group == not_shown, ]
  expect_equal(others$n_ref, c(2L, 2L, 1L, 1L))
  expect_true(all(is.na(others[grep("_own$", names(t))])))
  # The department's row that the reference lacks stands before the row that
  # stands for it.
  expect_equal(t$group[t$parent_id %in% "LPSN|family/enterobacteriaceae"],
               c("Escherichia", "Klebsiella", not_shown))
})

test_that("the benchmark holds both sides of a row beside a rare infectious agent", {
  ref <- calculate_reference_data(make_agents_ds(beside_a_rare_one),
                                  use_cache = FALSE)
  # A department with both species, and one with the frequent one alone.
  joined <- function(agents) {
    own <- calculate_department_data(make_agents_ds(agents, 1L),
                                     use_cache = FALSE)
    t <- get_benchmark_data(own = own, ref = ref)[[
      "infectious_agent_detection_rate_per_agent_ontology_table"]]
    t <- t[t$parent_id %in% "NeoIPC|103", ]
    list(group = t$group, own = t$n_own, ref = t$n_ref)
  }
  expect_equal(
    joined(list(`934` = 1, `2778` = 1)),
    list(group = c("Staphylococcus aureus", "Staphylococcus argenteus", not_shown),
         own = c(1L, 1L, NA), ref = c(5L, NA, 1L)))
  expect_equal(joined(list(`934` = 1)),
               list(group = c("Staphylococcus aureus", not_shown),
                    own = c(1L, NA), ref = c(5L, 1L)))
})
