# Tests for R/calc-api.R: the stamps a calculated table carries, the version of
# its rate definitions and the digests of the bundled tables it reads.

# --- Versions of the rate definitions and the benchmark's guard ------------

test_that("both calculation functions stamp every table they carry with the version of its rate definitions and the digests of what it reads from the infectious-agent list and the substance metadata", {
  ds <- make_calc_test_ds()
  own <- calculate_department_data(ds, use_cache = FALSE)
  ref <- calculate_reference_data(ds, use_cache = FALSE)
  provenance <- neoipcr:::internal_infectious_agent_ontology
  layout <- neoipcr:::infectious_agent_table_layout
  for (calculated in list(own, ref)) {
    md <- calculated$metadata
    expect_identical(md$neoipcr_version,
                     as.character(utils::packageVersion("neoipcr")))
    expect_identical(md$infectious_agent_tables, list(
      version = provenance$version,
      commit = provenance$commit,
      layout = layout))

    stamps <- md$rate_definitions
    expect_named(stamps, c("table", "version", "common_commensal_digest",
                           "concept_mapping_digest", "groups_tree_digest",
                           "ontology_tree_digest", "layout",
                           "applicability_digest", "aware_category_digest",
                           "atc5_group_digest"))
    # Every table, once, and nothing else.
    expect_setequal(stamps$table, calculated_tables(calculated))
    expect_equal(anyDuplicated(stamps$table), 0L)
    expect_type(stamps$version, "integer")
    expect_true(all(stamps$version >= 1L))
    # The rate definitions of the incidence densities split the sepsis kinds
    # on the common-commensal flags; the tables that count infectious agents
    # by their concept read the concept each Id names; the tables whose rows
    # are infectious agents read the tree of their version and are laid out
    # by the layout; and the resistance tables read to which infectious agents
    # each category applies.
    expect_identical(
      stamps$common_commensal_digest,
      ifelse(stamps$table == "incidence_density_rate_table",
             provenance$common_commensal_digest, NA_character_))
    expect_identical(
      stamps$concept_mapping_digest,
      ifelse(stamps$table %in% concept_tables(),
             provenance$concept_mapping_digest, NA_character_))
    expect_identical(
      stamps$groups_tree_digest,
      ifelse(stamps$table %in% groups_tables(),
             provenance$groups_tree_digest, NA_character_))
    expect_identical(
      stamps$ontology_tree_digest,
      ifelse(stamps$table %in% ontology_tables(),
             provenance$ontology_tree_digest, NA_character_))
    expect_identical(
      stamps$layout,
      ifelse(stamps$table %in% tree_tables(), layout, NA_integer_))
    expect_identical(
      stamps$applicability_digest,
      ifelse(stamps$table %in% applicability_tables(),
             provenance$applicability_digest, NA_character_))
    # The exposure rates read the AWaRe category the dataset's substance
    # metadata gives every substance, and the antibiotic use that category
    # and the ATC group, each a digest of the whole assignment.
    antimicrobials <- neoipcr:::.antimicrobial_digests(
      ds$metadata$antimicrobialSubstances)
    expect_identical(
      stamps$aware_category_digest,
      ifelse(stamps$table %in% c("usage_density_rate_table",
                                 "antibiotic_utilization_table"),
             antimicrobials$aware, NA_character_))
    expect_identical(
      stamps$atc5_group_digest,
      ifelse(stamps$table == "antibiotic_utilization_table",
             antimicrobials$atc5, NA_character_))
  }
  # Both editions now carry and stamp `ssi_rate_table` (§13.10): the department's
  # own surgical site infection rate rides beside the reference's, so the two
  # results stamp the same tables at the same versions.
  own_stamps <- own$metadata$rate_definitions
  ref_stamps <- ref$metadata$rate_definitions
  expect_true("ssi_rate_table" %in% own_stamps$table)
  expect_true("ssi_rate_table" %in% ref_stamps$table)
  expect_identical(own_stamps, ref_stamps)
  ssi_row <- own_stamps[own_stamps$table == "ssi_rate_table", , drop = FALSE]
  expect_equal(nrow(ssi_row), 1L)
  # The version the stamp carries is the package's own rate-definitions
  # version, read here rather than hard-coded: a legitimate raise must not
  # turn a correct stamping red.
  expect_identical(ssi_row$version,
                   neoipcr:::rate_definition_versions[["ssi_rate_table"]])
  expect_true(all(is.na(ssi_row$common_commensal_digest) &&
                    is.na(ssi_row$concept_mapping_digest) &&
                    is.na(ssi_row$groups_tree_digest) &&
                    is.na(ssi_row$ontology_tree_digest) &&
                    is.na(ssi_row$layout) &&
                    is.na(ssi_row$applicability_digest) &&
                    is.na(ssi_row$aware_category_digest) &&
                    is.na(ssi_row$atc5_group_digest)))
})

test_that("both calculation functions warn once where the findings hold codes the infectious-agent list lacks", {
  ds <- make_infection_calc_test_ds(
    forms = tibble::tibble(event_type_key = c("bsi", "bsi", "hap")),
    findings = tibble::tibble(
      form = c(1L, 1L, 2L, 3L),
      pathogen_key = c(99999999L, 1807L, 99999998L, 99999999L)))
  for (calculate in list(calculate_department_data, calculate_reference_data)) {
    warnings <- list()
    withCallingHandlers(
      calculate(ds, use_cache = FALSE),
      neoipcr_unknown_infectious_agent_code = function(w) {
        warnings[[length(warnings) + 1L]] <<- w
        invokeRestart("muffleWarning")
      })
    expect_length(warnings, 1L)
    expect_identical(warnings[[1]]$codes, c(99999998L, 99999999L))
    expect_match(conditionMessage(warnings[[1]]), "99999998, 99999999",
                 fixed = TRUE)
  }

  # Codes the list holds, "Not listed" and "Unidentifiable" among them, raise
  # none.
  known <- make_infection_calc_test_ds(
    forms = tibble::tibble(event_type_key = "bsi"),
    findings = tibble::tibble(form = 1L, pathogen_key = c(0L, 3561L, 1807L)))
  expect_no_warning(calculate_department_data(known, use_cache = FALSE),
                    class = "neoipcr_unknown_infectious_agent_code")
  expect_no_warning(calculate_reference_data(known, use_cache = FALSE),
                    class = "neoipcr_unknown_infectious_agent_code")
})

test_that("get_benchmark_data joins a table only where the versions of its rate definitions match, and otherwise keeps the rows of the datasets joined, the others adding no rows to a figure and their columns of any other table left empty, as its warning says", {
  ds <- make_calc_test_ds()
  own <- calculate_department_data(ds, use_cache = FALSE)
  ref <- calculate_reference_data(ds, use_cache = FALSE)
  matching <- benchmark_warnings(get_benchmark_data(own = own, ref = ref))
  expect_length(matching$warnings, 0L)
  expect_identical(
    matching$value$not_comparable,
    tibble::tibble(table = character(), dataset = character()))
  # The tables whose rows are not infectious agents join the two datasets'
  # rows on their keys, one row each. A reference table the SSI cascade removed
  # whole still counts as carried: the join keeps the department's rows and the
  # emptied reference side contributes none, so its joined reference columns —
  # the suffixed measures, the shared keys standing unsuffixed — all stand
  # missing. Which expectation a table takes follows the reference edition's own
  # withheld index through the helper the benchmark reads, so a fixture that
  # stops tripping the cascade falls back to the symmetric row-by-row case
  # without an edit here.
  for (table in c("usage_density_rate_table", "antibiotic_utilization_table",
                  "incidence_density_rate_table",
                  "dev_ass_incidence_density_rate_table", "n_infections",
                  "secondary_bsi_rate_table",
                  "infectious_agent_detection_rate_per_inf_type_table",
                  "resistance_test_rate_table",
                  "patients_exposed_table")) {
    if (neoipcr:::.withheld_removal_recorded(ref$withheld, table, character())) {
      expect_gt(nrow(own[[table]]), 0L,
                label = paste(table, "the department holds rows to keep"))
      expect_equal(nrow(matching$value[[table]]), nrow(own[[table]]),
                   label = table)
      ref_columns <- names(matching$value[[table]])[
        endsWith(names(matching$value[[table]]), "_ref")]
      expect_gt(length(ref_columns), 0L,
                label = paste(table, "the carried table joins reference columns"))
      for (column in ref_columns)
        expect_true(all(is.na(matching$value[[table]][[column]])),
                    label = paste(table, column))
    } else {
      expect_equal(nrow(matching$value[[table]]), nrow(ref[[table]]),
                   label = table)
      if ("n" %in% names(ref[[table]]))
        expect_equal(sort(matching$value[[table]]$n_ref), sort(ref[[table]]$n),
                     label = table)
    }
  }
  # Of the operations, the reference of these 2 departments has the overall row
  # alone, and the department a row for every procedure group.
  expect_equal(nrow(ref$surgery_rate_table), 1L)
  expect_equal(nrow(matching$value$surgery_rate_table),
               nrow(own$surgery_rate_table))

  for (table in calculated_tables(own)) {
    changed <- ref
    stamps <- changed$metadata$rate_definitions
    stamps$version[stamps$table == table] <-
      stamps$version[stamps$table == table] + 1L
    changed$metadata$rate_definitions <- stamps

    r <- benchmark_warnings(get_benchmark_data(own = own, ref = changed))
    expected <- tibble::tibble(table = table, dataset = "ref")
    expect_length(r$warnings, 1L)
    expect_identical(r$value$not_comparable, expected)
    expect_identical(r$warnings[[1]]$not_comparable, expected)
    expect_match(conditionMessage(r$warnings[[1]]), table, fixed = TRUE)
    expect_match(conditionMessage(r$warnings[[1]]), not_joined_bullet,
                 fixed = TRUE, label = table)
    expect_left_empty(r$value, own, table, "ref")
    # A change to one table's definitions leaves every other table joined.
    for (other in setdiff(calculated_tables(own), table))
      expect_identical(r$value[[other]], matching$value[[other]],
                       label = paste(table, other))

    # A dataset joined after the one left out fills none of its columns, and
    # the table is what the two others give, as the warning says: it keeps
    # the rows of every dataset joined, not those of the first alone.
    r <- benchmark_warnings(
      get_benchmark_data(own = own, old = changed, ref = ref))
    expect_identical(r$value$not_comparable,
                     tibble::tibble(table = table, dataset = "old"))
    expect_length(r$warnings, 1L)
    expect_match(conditionMessage(r$warnings[[1]]), not_joined_bullet,
                 fixed = TRUE, label = table)
    joined <- r$value[[table]]
    if (table %in% c("birth_weight_figure", "gestational_age_figure")) {
      for (part in names(joined))
        expect_false("old" %in% joined[[part]]$dataset)
      expect_identical(joined, matching$value[[table]], label = table)
    } else {
      old_cols <- grep("_old$", names(joined), value = TRUE)
      expect_gt(length(old_cols), 0L)
      for (col in old_cols)
        expect_true(all(is.na(joined[[col]])), label = paste(table, col))
      expect_identical(joined[setdiff(names(joined), old_cols)],
                       matching$value[[table]], label = table)
    }
  }
})

test_that("the benchmark reads a reference table removed whole as carried, not as a dataset that carries none", {
  # The SSI cascade empties the reference's completeness table whole. The
  # benchmark must still join it, its reference columns standing missing,
  # because the reference edition records that whole removal in its withheld
  # index; reading the empty table as absent would drop it from the join and
  # print the department's figures beside no reference at all.
  ds <- make_calc_test_ds()
  own <- calculate_department_data(ds, use_cache = FALSE)
  ref <- calculate_reference_data(ds, use_cache = FALSE)
  expect_equal(nrow(ref$resistance_test_rate_table), 0L,
               label = "the cascade emptied the reference's completeness table")
  joined <- get_benchmark_data(own = own, ref = ref)
  expect_gt(nrow(joined$resistance_test_rate_table), 0L,
            label = "the department's rows of the completeness table join")
  ref_columns <- names(joined$resistance_test_rate_table)[
    endsWith(names(joined$resistance_test_rate_table), "_ref")]
  expect_gt(length(ref_columns), 0L,
            label = "the carried whole-removed table joins its reference columns")
  for (column in ref_columns)
    expect_true(all(is.na(joined$resistance_test_rate_table[[column]])),
                label = paste0("the missing reference leaves `", column, "` NA"))
})

test_that("a release of the infectious-agent list makes a calculated dataset incomparable only for the tables that read what it changed", {
  ds <- make_calc_test_ds()
  own <- calculate_department_data(ds, use_cache = FALSE)
  ref <- calculate_reference_data(ds, use_cache = FALSE)
  matching <- get_benchmark_data(own = own, ref = ref)
  readers <- list(
    common_commensal_digest = "incidence_density_rate_table",
    concept_mapping_digest = concept_tables(),
    groups_tree_digest = groups_tables(),
    ontology_tree_digest = ontology_tables(),
    layout = tree_tables(),
    applicability_digest = applicability_tables())
  for (stamp in names(readers)) {
    changed <- ref
    stamps <- changed$metadata$rate_definitions
    read <- !is.na(stamps[[stamp]])
    stamps[[stamp]][read] <- if (stamp == "layout")
      stamps[[stamp]][read] + 1L
    else
      strrep("0", 64L)
    changed$metadata$rate_definitions <- stamps

    r <- benchmark_warnings(get_benchmark_data(own = own, ref = changed))
    expect_length(r$warnings, 1L)
    expect_setequal(r$value$not_comparable$table, readers[[stamp]])
    expect_true(all(r$value$not_comparable$dataset == "ref"))
    for (table in readers[[stamp]])
      expect_left_empty(r$value, own, table, "ref")
    for (table in setdiff(calculated_tables(own), readers[[stamp]]))
      expect_identical(r$value[[table]], matching[[table]],
                       label = paste(stamp, table))
  }

  # A release that changes nothing a table reads leaves every table
  # comparable.
  changed <- ref
  changed$metadata$infectious_agent_tables$version <- "0.0.0-other"
  changed$metadata$infectious_agent_tables$commit <- strrep("0", 40L)
  r <- benchmark_warnings(get_benchmark_data(own = own, ref = changed))
  expect_length(r$warnings, 0L)
  expect_equal(nrow(r$value$not_comparable), 0L)
})

# Every bundled table, as the derivation returns them.
bundled_tables <- function() list(
  classification = neoipcr:::internal_infectious_agent_classification,
  reporting_groups = neoipcr:::internal_infectious_agent_reporting_groups,
  attribute_values = neoipcr:::internal_infectious_agent_attribute_values,
  nodes = neoipcr:::internal_infectious_agent_nodes,
  closure = neoipcr:::internal_infectious_agent_closure)

# The provenance of a release of the list whose bundled tables are those of
# the bundle with `change` applied, with the digests it changes: each digest
# whose text changes is replaced by another value, which stands for the
# SHA-256 the build would record.
release_with <- function(change) {
  before <- neoipcr:::infectious_agent_digest_texts(bundled_tables())
  after <- neoipcr:::infectious_agent_digest_texts(change(bundled_tables()))
  provenance <- neoipcr:::internal_infectious_agent_ontology
  for (name in names(after)[after != before])
    provenance[[paste0(name, "_digest")]] <- rlang::hash(after[[name]])
  list(provenance = provenance, changed = names(after)[after != before])
}

test_that("a release that changes only the concept an Id names, only the full ontology, only the reporting groups, or only the applicability makes exactly the tables that read it incomparable", {
  ds <- make_calc_test_ds()
  own <- calculate_department_data(ds, use_cache = FALSE)
  ref <- calculate_reference_data(ds, use_cache = FALSE)
  matching <- get_benchmark_data(own = own, ref = ref)
  id_of <- function(x, name) x$input_id[x$input_name == name]

  # 1. A subspecies turned into a synonym of its species, on the path it had.
  concept <- function(tables) {
    x <- tables$classification
    species <- id_of(x, "Bifidobacterium longum")
    infantis <- x$input_id == id_of(x, "Bifidobacterium longum subsp. infantis")
    x$output_id[infantis] <- species
    x$output_name[infantis] <- "Bifidobacterium longum"
    tables$classification <- x
    tables
  }
  # 2. A record number corrected in the full ontology, a node without an Id.
  ontology <- function(tables) {
    old <- "LPSN|family/staphylococcaceae"
    new <- "LPSN|family/staphylococcaceae-1"
    nodes <- tables$nodes
    ontology_rows <- nodes$version == "ontology"
    nodes$node_id[ontology_rows & nodes$node_id == old] <- new
    nodes$parent_id[ontology_rows & nodes$parent_id %in% old] <- new
    closure <- tables$closure
    closure$node_id[closure$version == "ontology" & closure$node_id == old] <-
      new
    tables$nodes <- nodes
    tables$closure <- closure
    tables
  }
  # 3. A reporting group renamed.
  groups <- function(tables) {
    renamed <- "Gram-positive cocci of all kinds"
    tables$reporting_groups$name[
      tables$reporting_groups$key == "gram-positive-cocci"] <- renamed
    tables$nodes$name[tables$nodes$version == "groups" &
                        tables$nodes$node_id == "gram-positive-cocci"] <-
      renamed
    tables
  }
  # 4. Vancomycin resistance applied to a species of Candida.
  applicability <- function(tables) {
    x <- tables$classification
    x$applies_vre[x$input_id == id_of(x, "Candida albicans")] <- TRUE
    tables$classification <- x
    tables
  }

  for (case in list(
    list(change = concept, digest = "concept_mapping",
         tables = concept_tables()),
    list(change = ontology, digest = "ontology_tree",
         tables = ontology_tables()),
    list(change = groups, digest = "groups_tree", tables = groups_tables()),
    list(change = applicability, digest = "applicability",
         tables = applicability_tables()))) {
    release <- release_with(case$change)
    expect_identical(release$changed, c("classification", case$digest))
    changed <- ref
    changed$metadata$rate_definitions <-
      neoipcr:::.rate_definitions(
        release$provenance, ds$metadata$antimicrobialSubstances)

    r <- benchmark_warnings(get_benchmark_data(own = own, ref = changed))
    expect_length(r$warnings, 1L)
    expect_setequal(r$value$not_comparable$table, case$tables)
    expect_equal(nrow(r$value$not_comparable), length(case$tables))
    expect_true(all(r$value$not_comparable$dataset == "ref"))
    for (table in case$tables)
      expect_left_empty(r$value, own, table, "ref")
    for (table in setdiff(calculated_tables(own), case$tables))
      expect_identical(r$value[[table]], matching[[table]],
                       label = paste(case$digest, table))
  }
})

test_that("get_benchmark_data joins a dataset calculated before the datasets carried the versions of their rate definitions with no other dataset", {
  # NEOIPC-PERMANENT(dataset-format): see .rate_definition_stamps(). A
  # calculated dataset serialized before the stamps existed outlives the code
  # that wrote it; it counts, for every table, as calculated under other
  # definitions.
  ds <- make_calc_test_ds()
  own <- calculate_department_data(ds, use_cache = FALSE)
  ref <- calculate_reference_data(ds, use_cache = FALSE)
  unstamped <- function(calculated) {
    calculated$metadata$rate_definitions <- NULL
    calculated$metadata$infectious_agent_tables <- NULL
    calculated$metadata$neoipcr_version <- NULL
    calculated
  }
  tables <- calculated_tables(own)

  r <- benchmark_warnings(get_benchmark_data(own = own, ref = unstamped(ref)))
  expect_length(r$warnings, 1L)
  expect_setequal(r$value$not_comparable$table, tables)
  expect_equal(nrow(r$value$not_comparable), length(tables))
  expect_true(all(r$value$not_comparable$dataset == "ref"))
  expect_match(conditionMessage(r$warnings[[1]]), "calculate it again",
               fixed = TRUE)
  for (table in tables)
    expect_left_empty(r$value, own, table, "ref")

  # Placed first, its rows are kept and the versioned dataset's columns are
  # empty. The warning, which also names it to be calculated again, leaves
  # empty the tables of the versioned dataset alone, and says what they hold
  # of that dataset only.
  r <- benchmark_warnings(get_benchmark_data(ref = unstamped(ref), own = own))
  expect_setequal(r$value$not_comparable$table, tables)
  expect_true(all(r$value$not_comparable$dataset == "own"))
  expect_length(r$warnings, 1L)
  warned <- conditionMessage(r$warnings[[1]])
  expect_match(warned, "Left empty for `own`:", fixed = TRUE)
  expect_no_match(warned, "Left empty for `ref`", fixed = TRUE)
  expect_match(warned, not_joined_bullet, fixed = TRUE)

  # Two such datasets are not compared with each other either.
  r <- benchmark_warnings(
    get_benchmark_data(own = unstamped(own), ref = unstamped(ref)))
  expect_setequal(r$value$not_comparable$table, tables)
  expect_true(all(r$value$not_comparable$dataset == "ref"))

  # Such a dataset carries its infectious-agent tables in their earlier
  # shape: the table of the infectious agents detected and the density of
  # the infections with resistant infectious agents with `taxon` and
  # `.ontology_path` in place of `rank`, `node_id`, and `parent_id`, `abr` as
  # text, and the resistance rates per infectious agent as
  # `organism_resistance_rate_table`, without the ontology versions.
  earlier_slots <- c("infectious_agent_detection_rate_per_agent_table",
                     "abr_infection_rate_table")
  earlier <- function(calculated) {
    calculated <- unstamped(calculated)
    reshape <- function(tbl) {
      tbl$taxon <- dplyr::coalesce(tbl$rank, "none")
      tbl$.ontology_path <- dplyr::coalesce(tbl$node_id, "")
      if ("abr" %in% names(tbl))
        tbl$abr <- as.character(tbl$abr)
      tbl[setdiff(names(tbl), c("rank", "node_id", "parent_id"))]
    }
    calculated$organism_resistance_rate_table <-
      reshape(calculated$infectious_agent_resistance_rate_table)
    for (slot in earlier_slots)
      calculated[[slot]] <- reshape(calculated[[slot]])
    calculated[setdiff(tree_tables(), earlier_slots)] <- NULL
    calculated
  }
  old <- earlier(ref)
  # The earlier dataset's columns of a table, `suffix` appended to every
  # column but those that place and label a row.
  suffixed <- function(tbl, suffix) {
    row_cols <- intersect(c("abr", "level", "group"), names(tbl))
    names(tbl) <- ifelse(names(tbl) %in% row_cols, names(tbl),
                         paste0(names(tbl), suffix))
    tbl
  }
  # The earlier dataset's slot of each table whose rows are infectious agents,
  # by the benchmark's slot that holds it: its resistance rates per
  # infectious agent count as `infectious_agent_resistance_rate_table`.
  earlier_tables <- c(
    rlang::set_names(earlier_slots),
    infectious_agent_resistance_rate_table = "organism_resistance_rate_table")
  # What the benchmark keeps of the earlier dataset's table: every column but
  # the design effects a reference stores.
  kept_of <- function(table)
    old[[earlier_tables[[table]]]] |>
      dplyr::select(!tidyselect::contains("design_effect")) |>
      suffixed("_ref")
  # Every table the earlier dataset holds: all but the ontology versions.
  held <- setdiff(tables, ontology_tables())

  # Placed second, it is left out as before, its resistance rates per
  # infectious agent too, and the benchmark holds no slot of their earlier
  # name.
  r <- benchmark_warnings(get_benchmark_data(own = own, ref = old))
  expect_length(r$warnings, 1L)
  expect_setequal(r$value$not_comparable$table, held)
  expect_equal(nrow(r$value$not_comparable), length(held))
  expect_true(all(r$value$not_comparable$dataset == "ref"))
  expect_match(conditionMessage(r$warnings[[1]]),
               "`infectious_agent_resistance_rate_table`", fixed = TRUE)
  for (table in names(earlier_tables))
    expect_left_empty(r$value, own, table, "ref")
  expect_false("organism_resistance_rate_table" %in% names(r$value))

  # Placed first, its rows are kept as they are, in their order, and the
  # versioned dataset's columns are empty.
  r <- benchmark_warnings(get_benchmark_data(ref = old, own = own))
  expect_length(r$warnings, 1L)
  expect_setequal(r$value$not_comparable$table, held)
  expect_equal(nrow(r$value$not_comparable), length(held))
  expect_true(all(r$value$not_comparable$dataset == "own"))
  for (table in names(earlier_tables)) {
    joined <- r$value[[table]]
    kept <- kept_of(table)
    expect_identical(as.list(joined[names(kept)]), as.list(kept),
                     label = table)
    theirs <- grep("_own$", names(joined), value = TRUE)
    expect_gt(length(theirs), 0L)
    for (col in theirs)
      expect_true(all(is.na(joined[[col]])), label = paste(table, col))
  }
  expect_false("organism_resistance_rate_table" %in% names(r$value))

  # Alone, its tables are what it holds.
  r <- benchmark_warnings(get_benchmark_data(ref = old))
  expect_length(r$warnings, 0L)
  for (table in names(earlier_tables))
    expect_identical(as.list(r$value[[table]]),
                     as.list(kept_of(table)), label = table)
  expect_false("organism_resistance_rate_table" %in% names(r$value))

  # The earlier slot is read only from a dataset without stamps: a stamped
  # dataset's table under that name is not the benchmark's.
  renamed <- own
  renamed$organism_resistance_rate_table <-
    renamed$infectious_agent_resistance_rate_table
  renamed$infectious_agent_resistance_rate_table <- NULL
  r <- benchmark_warnings(get_benchmark_data(own = renamed, ref = ref))
  expect_length(r$warnings, 0L)
  expect_false(any(grepl(
    "_own$", names(r$value$infectious_agent_resistance_rate_table))))
})

test_that("get_benchmark_data reads a stamp a dataset lacks as missing, so that only the tables whose stamp carries it are not joined", {
  # NEOIPC-PERMANENT(dataset-format): see .rate_definition_stamps(). A
  # calculated dataset outlives the code that wrote it, and a later release
  # may add a stamp column, which a dataset calculated before it lacks: such
  # a dataset counts as calculated under other definitions only for the
  # tables whose stamp in the other dataset has a value in that column.
  ds <- make_calc_test_ds()
  own <- calculate_department_data(ds, use_cache = FALSE)
  ref <- calculate_reference_data(ds, use_cache = FALSE)
  matching <- get_benchmark_data(own = own, ref = ref)
  lacking <- ref
  lacking$metadata$rate_definitions$concept_mapping_digest <- NULL
  # The warning's claim that a dataset predates the stamps.
  predates <- "was calculated before calculated datasets carried"

  r <- benchmark_warnings(get_benchmark_data(own = own, ref = lacking))
  expect_length(r$warnings, 1L)
  expect_setequal(r$value$not_comparable$table, concept_tables())
  expect_equal(nrow(r$value$not_comparable), length(concept_tables()))
  expect_true(all(r$value$not_comparable$dataset == "ref"))
  expect_no_match(conditionMessage(r$warnings[[1]]), predates, fixed = TRUE)
  for (table in concept_tables())
    expect_left_empty(r$value, own, table, "ref")
  for (table in setdiff(calculated_tables(own), concept_tables()))
    expect_identical(r$value[[table]], matching[[table]], label = table)

  # Placed first, it is the other dataset whose tables are not joined.
  r <- benchmark_warnings(get_benchmark_data(ref = lacking, own = own))
  expect_length(r$warnings, 1L)
  expect_setequal(r$value$not_comparable$table, concept_tables())
  expect_true(all(r$value$not_comparable$dataset == "own"))
  expect_no_match(conditionMessage(r$warnings[[1]]), predates, fixed = TRUE)

  # Stamps without the table or the version they stamp are none: every table
  # of the dataset counts as calculated under other definitions.
  for (column in c("table", "version")) {
    unstamped <- ref
    unstamped$metadata$rate_definitions[[column]] <- NULL
    r <- benchmark_warnings(get_benchmark_data(own = own, ref = unstamped))
    expect_setequal(r$value$not_comparable$table, calculated_tables(own))
    expect_true(all(r$value$not_comparable$dataset == "ref"))
    expect_match(conditionMessage(r$warnings[[1]]), predates, fixed = TRUE,
                 label = column)
  }
})

test_that("the stamping stamps each table the result carries and nothing else, so that the surgical site infection table is stamped on both editions alike", {
  # Each result stamps exactly the rate tables it carries and no table it does
  # not (R/calc-api.R, "Versions of the rate definitions"). The surgical site
  # infection rate table is the one this exercises: both editions now carry and
  # stamp it (§13.10); the setequal over each result's own tables below pins that
  # nothing else is stamped.
  ds <- make_calc_test_ds()
  own <- calculate_department_data(ds, use_cache = FALSE)
  ref <- calculate_reference_data(ds, use_cache = FALSE)

  expect_true("ssi_rate_table" %in% ref$metadata$rate_definitions$table)
  expect_true("ssi_rate_table" %in% own$metadata$rate_definitions$table)
  for (calculated in list(own, ref))
    expect_setequal(calculated$metadata$rate_definitions$table,
                    calculated_tables(calculated))
})

test_that("get_benchmark_data compares the SSI table it joins for a single non-reference dataset, so a stamp difference in it surfaces as not-comparable", {
  ds <- make_calc_test_ds()
  own <- calculate_department_data(ds, use_cache = FALSE)
  ref <- calculate_reference_data(ds, use_cache = FALSE)

  # The surgical site infection table is a joined slot for a single non-reference
  # dataset facing a reference, so unlike the two-reference case below the comparison
  # reads its stamp. Raise the department's own version of it: the join then sees
  # the two sides' rate definitions differ and records the table not comparable.
  stamps <- own$metadata$rate_definitions
  stamps$version[stamps$table == "ssi_rate_table"] <-
    stamps$version[stamps$table == "ssi_rate_table"] + 1L
  own$metadata$rate_definitions <- stamps
  b <- expect_warning(
    get_benchmark_data(own = own, ref = ref),
    class = "neoipcr_tables_not_comparable")
  expect_true("ssi_rate_table" %in% b$not_comparable$table)
  # The difference is the SSI table's alone: no other joined table is listed.
  expect_false("surgery_rate_table" %in% b$not_comparable$table)
})

test_that("get_benchmark_data compares no table it does not join, so two reference datasets whose stamps differ only for the ssi_rate_table still join everywhere", {
  # Across two reference datasets the cross-partner guard leaves the SSI table
  # out of the joined slots (§13.10, §13.10.4), so the comparison reads neither
  # dataset's stamp of it: a difference in it raises no warning and blocks no
  # other table. Both datasets carry the table here; what the comparison reaches
  # is everything else, and it finds no difference.
  ds <- make_calc_test_ds()
  first <- calculate_reference_data(ds, use_cache = FALSE)
  second <- first
  stamps <- second$metadata$rate_definitions
  stamps$version[stamps$table == "ssi_rate_table"] <-
    stamps$version[stamps$table == "ssi_rate_table"] + 1L
  second$metadata$rate_definitions <- stamps

  b <- expect_no_warning(
    get_benchmark_data(first = first, second = second),
    class = "neoipcr_tables_not_comparable")
  expect_identical(b$not_comparable,
                   tibble::tibble(table = character(), dataset = character()))
  # Every table the benchmark joins carries both sides.
  surgery <- b$surgery_rate_table
  expect_true(all(c("n_patients_first", "n_patients_second") %in%
                    names(surgery)))
  usage <- b$usage_density_rate_table
  expect_true(any(grepl("_second$", names(usage))))
})
