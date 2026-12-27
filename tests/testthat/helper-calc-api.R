# Helpers of the provenance tests of R/calc-api.R, of which the benchmark tests
# use `groups_tables()`, `tree_tables()`, and `benchmark_warnings()` too, and the
# tests of the withheld cells the last of these.

# The tables of a calculated dataset: every slot but its metadata, the import's
# summaries, and the two companions that define no rates and carry no stamp, the
# index of the cells it withholds and the contributors of its pooled tables.
calculated_tables <- function(calculated)
  setdiff(names(calculated),
          c("metadata", "validationSummary", "reconciliationSummary", "withheld",
            "table_contributors"))

# The tables that read the tree of the infectious-agent list over the
# reporting groups, those that read it over the full ontology, those that
# count infectious agents by the concept each Id names, and those that read to
# which infectious agents each resistance category applies.
groups_tables <- function()
  c("infectious_agent_detection_rate_per_agent_table",
    "abr_infection_rate_table", "infectious_agent_resistance_rate_table")
ontology_tables <- function()
  c("infectious_agent_detection_rate_per_agent_ontology_table",
    "abr_infection_rate_ontology_table",
    "infectious_agent_resistance_rate_ontology_table")
tree_tables <- function() c(groups_tables(), ontology_tables())
concept_tables <- function() c(tree_tables(), "resistance_test_rate_table")
applicability_tables <- function()
  c("abr_infection_rate_table", "abr_infection_rate_ontology_table",
    "infectious_agent_resistance_rate_table",
    "infectious_agent_resistance_rate_ontology_table",
    "resistance_test_rate_table")

# `expr`, a call of get_benchmark_data(), with the warnings of class
# `neoipcr_tables_not_comparable` it raises: `value` and `warnings`.
benchmark_warnings <- function(expr) {
  warnings <- list()
  value <- withCallingHandlers(
    expr,
    neoipcr_tables_not_comparable = function(w) {
      warnings[[length(warnings) + 1L]] <<- w
      invokeRestart("muffleWarning")
    })
  list(value = value, warnings = warnings)
}

# The bullet of that warning which says what each table not joined holds of
# the datasets its "Left empty for" lines name.
not_joined_bullet <- paste(
  "Each such table keeps the rows of the datasets joined into it; a figure",
  "takes no rows from a dataset for which it is left empty, and any other",
  "such table leaves that dataset's columns empty.")

# Expect `benchmark` to hold the rows of the table `table` of `first`, the
# first dataset, named "own", and the columns of the dataset `name` of that
# table to be empty.
expect_left_empty <- function(benchmark, first, table, name) {
  joined <- benchmark[[table]]
  own <- first[[table]]
  if (table %in% c("birth_weight_figure", "gestational_age_figure")) {
    for (part in names(own)) {
      expect_false(name %in% joined[[part]]$dataset)
      expect_equal(sum(joined[[part]]$dataset == "own"), nrow(own[[part]]))
    }
    return(invisible())
  }
  if (!is.data.frame(own))
    own <- tibble::as_tibble(if (is.list(own)) own else list(n = own))
  theirs <- grep(paste0("_", name, "$"), names(joined), value = TRUE)
  expect_gt(length(theirs), 0L)
  for (col in theirs)
    expect_true(all(is.na(joined[[col]])), label = paste(table, col))
  expect_equal(nrow(joined), nrow(own))
  for (col in names(own)) {
    mine <- paste0(col, "_own")
    if (mine %in% names(joined))
      expect_equal(joined[[mine]], own[[col]], ignore_attr = TRUE,
                   label = paste(table, mine))
  }
}
