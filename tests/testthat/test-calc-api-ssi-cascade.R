# Tests for R/calc-api.R: the cascade that withholds the edition's other SSI
# figures where the SSI rate table withholds its overall cell. The withheld
# cell must not stay readable through the figures that count SSIs apart in
# the edition's other tables.

# The overall row of the SSI rate table, named by its full key.
.ssi_overall_key <- c(row_kind = "overall", level = NA, parent_group = NA)

# The table of the infectious agents detected over the reporting groups, whose
# columns by infection type print on, and the tables that leave the edition
# whole: the same table over the full ontology, which has the figures over all
# infection types alone, the resistance rates, the infections with resistant
# infectious agents, and the completeness of the testing.
.groups_slot <- "infectious_agent_detection_rate_per_agent_table"
.species_slot <- "infectious_agent_detection_rate_per_agent_ontology_table"
.whole_slots <- c(.species_slot,
                  "infectious_agent_resistance_rate_table",
                  "infectious_agent_resistance_rate_ontology_table",
                  "abr_infection_rate_table",
                  "abr_infection_rate_ontology_table",
                  "resistance_test_rate_table")

# The infectious-agent table's figures over all infection types, which hold the
# SSIs: the measure block with its interval and flags, the quartiles with their
# intervals and the count of departments entering them, and the agents counted
# in the Total only. Withheld with the SSI overall cell: the still-printing
# columns of the other infection types give the SSIs back through these
# (§13.8.3's column for all types with its Total).
.ssi_alltypes_columns <- c(
  "n", "total", "pooled", "ci_lower", "ci_upper",
  "no_interval", "few_departments", "sparse_data", "df_low",
  "few_patients", "n_contributing_patients",
  "q1", "q2", "q3", "q1_ci_lower", "q1_ci_upper", "q2_ci_lower",
  "q2_ci_upper", "q3_ci_lower", "q3_ci_upper",
  "q1_ci_lower_open", "q1_ci_upper_open", "q2_ci_lower_open",
  "q2_ci_upper_open", "q3_ci_lower_open", "q3_ci_upper_open",
  "q1_zero_note", "zero_departments", "entering_departments",
  "quartile_departments", "n_total_only")
# The all-types columns that hold a figure on the Total in these fixtures of six
# departments. Six are too few for quartiles, so the blanking of these is shown
# by the mark, not the value; the flags and the zero note beside those empty
# limits do hold their statement. `n_contributing_patients` is missing on a
# pooled figure by design and may not join the premise.
.ssi_alltypes_valued <- c(
  "n", "total", "pooled", "ci_lower", "ci_upper",
  "no_interval", "few_departments", "sparse_data", "df_low",
  "few_patients",
  "q1_ci_lower_open", "q1_ci_upper_open", "q2_ci_lower_open",
  "q2_ci_upper_open", "q3_ci_lower_open", "q3_ci_upper_open",
  "q1_zero_note",
  "quartile_departments", "n_total_only")
# The Tested share of the resistance-rate tables (§13.8.6) and the columns of
# the table of the completeness of antimicrobial susceptibility testing
# (§13.8.7): their denominators count the infections or the detections of every
# infection type, which the still-printing columns of the other types give the
# SSIs back from. The share has no quartiles (§13.8.6).
.tested_share_columns <- c("tested_n", "tested_total", "tested_pooled",
                           "tested_ci_lower", "tested_ci_upper")
# The measures of the completeness table that hold values in these fixtures; its
# quartile block, which needs 15 departments, stands empty.
.completeness_valued <- c("n", "total", "pooled", "ci_lower", "ci_upper",
                          "quartile_departments")
# The rate block of the resistance-rate tables (§13.8.6): the denominator, the
# rate, and its interval. Withheld with the SSI overall cell (§13.10.4): on a
# node whose tested detections in the category are all SSI detections, the
# still-printing counts of the other infection types give the denominator back,
# and the rate over it is the SSI rate.
.ssi_rate_columns <- c("total", "pooled", "ci_lower", "ci_upper")

# The tables with their rows read by row key rather than by position: two
# editions that print the same rows with a different sibling order realign, and
# what still differs is a value, not the order.
.by_row_key <- function(tbl) {
  key <- if (all(c("node_id", "group") %in% names(tbl)))
    interaction(as.character(tbl$node_id), as.character(tbl$group),
                drop = TRUE)
  else
    as.character(tbl$inf)
  tbl[order(key, method = "radix"), , drop = FALSE]
}

# The reference of a fixture, named by its function, calculated once for all
# tests.
.ssi_cascade_references <- new.env()
.ssi_cascade_reference <- function(fixture) {
  if (is.null(.ssi_cascade_references[[fixture]]))
    .ssi_cascade_references[[fixture]] <- calculate_reference_data(
      do.call(fixture, list()), use_cache = FALSE)
  .ssi_cascade_references[[fixture]]
}

.ssi_cascade_ds <- function()
  .ssi_cascade_reference("make_ssi_cascade_calc_ds")

.ssi_cascade_ssi_agent_ds <- function()
  .ssi_cascade_reference("make_ssi_cascade_ssi_agent_calc_ds")

.ssi_cascade_ssi_agent_alt_ds <- function()
  .ssi_cascade_reference("make_ssi_cascade_ssi_agent_alt_calc_ds")

.ssi_cascade_kept_agent_ds <- function()
  .ssi_cascade_reference("make_ssi_cascade_kept_agent_calc_ds")

.ssi_cascade_residual_ds <- function()
  .ssi_cascade_reference("make_ssi_cascade_residual_calc_ds")

# The rows of the tree within `tbl`: not the Total row (no key), and not a
# summary row of the reporting-groups table — those are keyed by the
# classification's attributes, the tree rows by the catalogue.
.agent_tree_rows <- function(tbl) {
  nid <- as.character(tbl$node_id)
  values <- neoipcr:::internal_infectious_agent_attribute_values
  summary <- paste0(values$attribute, "|", values$key)
  which(!is.na(nid) & !nid %in% summary)
}

# The tree of `tbl` in the order a marked edition must print it: every row
# behind its parent, each parent's whole subtree in one piece, and the children
# of every parent in the sibling comparator's order with no rates standing —
# by label and node_id, residual rows last.
.expect_agent_tree_order <- function(tbl, label) {
  rows <- .agent_tree_rows(tbl)
  expect_gt(length(rows), 2L,
            label = paste0(label, ": the tree has rows to order"))
  nid <- as.character(tbl$node_id[rows])
  pid <- as.character(tbl$parent_id[rows])
  group <- as.character(tbl$group[rows])
  pos <- stats::setNames(seq_along(nid), nid)
  has_parent <- !is.na(pid) & pid %in% nid
  expect_true(all(pos[pid[has_parent]] < seq_along(nid)[has_parent]),
              label = paste0(label, ": every row stands behind its parent"))
  for (p in unique(pid[has_parent])) {
    descendants <- character()
    frontier <- p
    while (length(frontier)) {
      kids <- setdiff(nid[!is.na(pid) & pid %in% frontier], descendants)
      descendants <- c(descendants, kids)
      frontier <- kids
    }
    span <- pos[c(p, descendants)]
    expect_identical(max(span) - min(span), length(span) - 1L,
                     label = paste0(label, ": the subtree of `", p,
                                    "` stands in one piece"))
    kids_idx <- order(pos[nid[!is.na(pid) & pid == p]])
    kid_nid <- nid[!is.na(pid) & pid == p][kids_idx]
    kid_group <- group[!is.na(pid) & pid == p][kids_idx]
    residual <- endsWith(kid_nid, "~n.o.s.")
    expect_identical(kid_nid, kid_nid[order(residual, kid_group, kid_nid)],
                     label = paste0(label, ": the children of `", p,
                                    "` stand by label, the residual row last"))
  }
}

test_that("withholding the SSI overall cell withholds the figures that count SSIs apart", {
  ref <- .ssi_cascade_ds()
  per_inf_type <- ref$infectious_agent_detection_rate_per_inf_type_table
  secondary <- ref$secondary_bsi_rate_table
  counts <- ref$n_infections
  agents <- ref[[.groups_slot]]
  ssi_columns <- c("n_ssi", "total_ssi", "pooled_ssi",
                   "ci_lower_ssi", "ci_upper_ssi", "no_interval_ssi",
                   "few_departments_ssi", "below_interval_minimum_ssi",
                   "sparse_data_ssi", "df_low_ssi", "few_patients_ssi")

  # The cells the cascade must blank hold values before, or the NA below
  # proves nothing: a green run on empty fixture cells would not show blanking.
  # The limits alone stand empty, since the fixture has no operation, and an
  # interval over SSIs needs these (§13.1.4 item 2).
  inf_ssi <- which(as.character(per_inf_type$inf) == "ssi")
  sec_ssi <- which(as.character(secondary$event_type_key) == "ssi")
  cnt_ssi <- which(as.character(counts$inf_type) == "ssi")
  expect_identical(length(inf_ssi), 1L)
  expect_identical(length(sec_ssi), 1L)
  expect_identical(length(cnt_ssi), 1L)
  expect_false(is.na(per_inf_type$total[inf_ssi]))
  expect_gte(secondary$total_n[sec_ssi], 1L)
  expect_gte(secondary$followup_n[sec_ssi], 1L)
  expect_false(is.na(secondary$pooled[sec_ssi]))
  expect_gte(counts$total[cnt_ssi], 1L)
  expect_true(all(ssi_columns %in% names(agents)))
  t <- which(agents$level == 0L)
  expect_identical(length(t), 1L)
  for (column in setdiff(ssi_columns, c("ci_lower_ssi", "ci_upper_ssi")))
    expect_false(
      is.na(agents[[column]][t]),
      label = paste0("`", column, "` holds a value on the Total, ",
                     "so its blanking is not vacuous"))

  withheld <- withhold_cells(ref, "ssi_rate_table", keys = .ssi_overall_key)
  index <- withheld$withheld

  expect_true(neoipcr:::withheld_is_withheld(
    index, "ssi_rate_table", keys = .ssi_overall_key))
  expect_true(neoipcr:::withheld_is_withheld(
    index, "infectious_agent_detection_rate_per_inf_type_table",
    keys = c(inf = "ssi")))
  expect_true(neoipcr:::withheld_is_withheld(
    index, "secondary_bsi_rate_table", keys = c(event_type_key = "ssi")))
  expect_true(neoipcr:::withheld_is_withheld(
    index, "n_infections", keys = c(inf_type = "ssi")))
  for (column in ssi_columns)
    expect_true(
      neoipcr:::withheld_is_withheld(index, .groups_slot, part = column),
      label = paste0("the withheld index marks `", column, "`"))

  # The blanking reaches the marked cells and only them: every figure the
  # edition keeps stands as it printed.
  after_inf_type <- withheld$infectious_agent_detection_rate_per_inf_type_table
  i <- which(as.character(after_inf_type$inf) == "ssi")
  expect_true(all(is.na(unlist(
    after_inf_type[i, setdiff(names(after_inf_type), "inf")]))))
  expect_equal(as.character(after_inf_type$inf),
               as.character(per_inf_type$inf))

  after_secondary <- withheld$secondary_bsi_rate_table
  i <- which(as.character(after_secondary$event_type_key) == "ssi")
  expect_true(all(is.na(unlist(after_secondary[
    i, setdiff(names(after_secondary), "event_type_key")]))))
  expect_equal(after_secondary$n[-i], secondary$n[-i])

  after_counts <- withheld$n_infections
  i <- which(as.character(after_counts$inf_type) == "ssi")
  expect_true(all(is.na(unlist(
    after_counts[i, setdiff(names(after_counts), "inf_type")]))))
  # The all-types row joins the withheld set; its own blanking has a test of
  # its own below.
  o <- which(as.character(after_counts$inf_type) == "overall")
  expect_equal(after_counts$total[-c(i, o)], counts$total[-c(i, o)])

  after <- withheld[[.groups_slot]]
  expect_true(all(vapply(
    after[ssi_columns], function(column) all(is.na(column)), logical(1))),
    label = "the table over the reporting groups withholds its every SSI column")
  kept <- setdiff(names(after), c(ssi_columns, .ssi_alltypes_columns,
                                  "design_effect"))
  # Read by row key: the cascade blanked the table's all-types rates, and its
  # rows re-read their order by what stands, so the kept figures align by row,
  # not by position.
  expect_equal(as.data.frame(.by_row_key(after[kept])),
               as.data.frame(.by_row_key(agents[kept])))
  # The table over the full ontology has no column of one infection type to
  # keep, and leaves the edition whole.
  expect_false(any(grepl("_(bsi|hap|nec|ssi)$", names(ref[[.species_slot]]))))
  expect_gt(nrow(ref[[.species_slot]]), 0L)
  expect_identical(nrow(withheld[[.species_slot]]), 0L)
})

test_that("withholding the SSI overall cell withholds the figures over all infection types", {
  ref <- .ssi_cascade_ds()
  counts <- ref$n_infections
  other_columns <- function(tbl)
    grep("_bsi$|_hap$|_nec$", names(tbl), value = TRUE)

  # The figures the cascade must withhold hold values before, on the Total or
  # somewhere else, or their blanking proves nothing: the all-types quartiles
  # stand empty in this fixture, whose six departments fall below the 15 that
  # quartiles need, so the mark, not the value, shows them withheld.
  cnt_overall <- which(as.character(counts$inf_type) == "overall")
  expect_identical(length(cnt_overall), 1L)
  expect_gte(counts$total[cnt_overall], 1L)
  tbl <- ref[[.groups_slot]]
  expect_true(all(.ssi_alltypes_columns %in% names(tbl)),
              label = "the table carries the all-types columns")
  t <- which(tbl$level == 0L)
  expect_identical(length(t), 1L)
  for (column in .ssi_alltypes_valued)
    expect_false(
      is.na(tbl[[column]][t]),
      label = paste0("`", column, "` holds a value on the Total, ",
                     "so its blanking is not vacuous"))
  expect_gt(length(other_columns(tbl)), 0L)
  # BSI and HAP hold figures on the Total, so the unchanged print of the
  # other types' columns below is not vacuous; NEC is empty, which the
  # cascade leaves as it is.
  expect_false(any(is.na(unlist(
    tbl[t, c("n_bsi", "total_bsi", "n_hap", "total_hap")]))))

  withheld <- withhold_cells(ref, "ssi_rate_table", keys = .ssi_overall_key)
  index <- withheld$withheld

  expect_true(neoipcr:::withheld_is_withheld(
    index, "n_infections", keys = c(inf_type = "overall")))
  for (column in .ssi_alltypes_columns)
    expect_true(
      neoipcr:::withheld_is_withheld(index, .groups_slot, part = column),
      label = paste0("the withheld index marks `", column, "`"))

  after_counts <- withheld$n_infections
  expect_true(all(is.na(unlist(
    after_counts[cnt_overall,
                 setdiff(names(after_counts), "inf_type")]))))
  expect_equal(as.character(after_counts$inf_type),
               as.character(counts$inf_type))
  after <- withheld[[.groups_slot]]
  expect_true(all(vapply(
    after[.ssi_alltypes_columns], function(column) all(is.na(column)),
    logical(1))),
    label = "the table withholds its every all-types column")
  # The other types' columns still print: no printed figure of theirs gives
  # the SSIs back.
  columns <- other_columns(after)
  expect_false(any(index$part[index$table == .groups_slot] %in% columns),
               label = "a mark of a column of one type")
  expect_equal(unname(unlist(after[which(after$level == 0L), columns])),
               unname(unlist(tbl[t, columns])))
})

test_that("no column of the SSIs or of all infection types survives the withheld SSI overall cell, in the reference or in the benchmark", {
  # Twenty departments, so that the pooled limits, the quartiles, and every
  # limit of these hold values to blank. The columns are read from the tables,
  # not named: whichever joins either block has to go with it, its flags
  # included.
  ref <- calculate_reference_data(make_reference_interval_ds(20L),
                                  use_cache = FALSE)
  # The SSIs' limits need operations, which this import has none of (§13.1.4 item
  # 2): they stand here as a reference with these stores them.
  ref[[.groups_slot]][c("ci_lower_ssi", "ci_upper_ssi")] <- list(20, 80)
  own <- calculate_department_data(make_reference_interval_ds(1L),
                                   use_cache = FALSE)
  withheld <- withhold_cells(ref, "ssi_rate_table", keys = .ssi_overall_key)
  benchmark <- get_benchmark_data(own = own, ref = withheld)
  other_types <- "_(bsi|hap|nec)$"
  layout <- c("node_id", "parent_id", "group", "level", "rank")
  for (slot in c(.groups_slot, .species_slot)) {
    blocks <- setdiff(grep(other_types, names(ref[[slot]]), value = TRUE,
                           invert = TRUE), layout)
    # The premise: the limits, the flags, the quartiles, and the network's
    # design effect stand in the table, that of all infection types over the
    # whole range at least: 10 patients of one class are few for the others.
    before <- ref[[slot]]
    expect_true(all(c("ci_lower", "no_interval", "q2_ci_upper_open",
                      "design_effect",
                      if (slot == .groups_slot)
                        c("ci_upper_ssi", "few_departments_ssi",
                          "design_effect_ssi")) %in% blocks))
    empty <- blocks[vapply(before[blocks], \(col) all(is.na(col)), logical(1))]
    few <- grepl("^design_effect_", empty)
    expect_true(all(empty[!few] %in% c("n_contributing_patients",
                                       "n_contributing_patients_ssi")),
                label = paste(slot, paste(empty, collapse = " ")))
    standing <- function(tbl, columns)
      columns[vapply(tbl[columns], \(col) any(!is.na(col)), logical(1))]
    expect_identical(standing(withheld[[slot]], blocks), character(),
                     label = slot)
    joined <- intersect(paste0(blocks, "_ref"), names(benchmark[[slot]]))
    expect_gt(length(joined), 20L, label = slot)
    expect_identical(standing(benchmark[[slot]], joined), character(),
                     label = slot)
  }
})

test_that("withholding the SSI overall cell withholds the Tested share and the testing completeness", {
  ref <- .ssi_cascade_ds()
  resistance_slots <- c("infectious_agent_resistance_rate_table",
                        "infectious_agent_resistance_rate_ontology_table")
  completeness <- ref$resistance_test_rate_table
  measures <- setdiff(names(completeness), c("abr", "cond"))

  # The figures the cascade must withhold hold values before, or their going
  # proves nothing; the quartile block of the completeness table stands empty
  # below the 15 departments that quartiles need, so its removal rests on the
  # whole-table cell alone. On this fixture, where the take takes no node, the
  # resistance and completeness tables still leave the edition whole: a
  # category's count beside the agent's printed detections of the other
  # infection types states the SSI the withheld cell hides — the removal
  # §13.10.4 keys on the overall cell alone, no less here than where the take
  # runs.
  expect_true(is.data.frame(completeness))
  expect_gt(nrow(completeness), 0L)
  expect_true(all(.completeness_valued %in% measures))
  for (column in .completeness_valued)
    expect_true(
      any(!is.na(completeness[[column]])),
      label = paste0("`", column, "` of the completeness table holds values, ",
                     "so its blanking is not vacuous"))
  for (slot in resistance_slots) {
    tbl <- ref[[slot]]
    expect_gt(nrow(tbl), 0L)
    expect_true(all(.tested_share_columns %in% names(tbl)),
                label = paste0("`", slot, "` carries the Tested share"))
    for (column in .tested_share_columns)
      expect_true(
        any(!is.na(tbl[[column]])),
        label = paste0("`", column, "` holds values in `", slot,
                       "` somewhere, so blanking the column is not vacuous"))
  }

  withheld <- withhold_cells(ref, "ssi_rate_table", keys = .ssi_overall_key)
  index <- withheld$withheld

  expect_true(neoipcr:::withheld_is_withheld(
    index, "resistance_test_rate_table"))
  removed <- neoipcr:::.withheld_removed_row_part
  expect_equal(nrow(withheld$resistance_test_rate_table), 0L,
               label = "the completeness table leaves the edition whole")
  for (slot in .whole_slots) {
    expect_equal(nrow(withheld[[slot]]), 0L,
                 label = paste0("`", slot, "` leaves the edition whole with ",
                                "the overall cell"))
    cells <- index[index$table == slot & index$part == removed, ]
    expect_identical(length(unique(cells$cell)), 1L,
                     label = paste0("one keyless cell records the removal of ",
                                    "the whole table `", slot, "`"))
    expect_true(all(is.na(cells$key_column)),
                label = paste0("the removal of `", slot, "` names no key"))
    # The whole-table removal answers every keyless query of its table, the
    # Tested share's columns among them: the figures go with the rows.
    for (column in .tested_share_columns)
      expect_true(
        neoipcr:::withheld_is_withheld(index, slot, part = column),
        label = paste0("the removal of `", slot, "` covers its column `",
                       column, "`"))
  }
})

test_that("withholding the SSI overall cell withholds the resistance rates' denominators, rates, and intervals", {
  ref <- .ssi_cascade_ds()
  resistance_slots <- c("infectious_agent_resistance_rate_table",
                        "infectious_agent_resistance_rate_ontology_table")
  for (slot in resistance_slots) {
    tbl <- ref[[slot]]
    expect_true(all(.ssi_rate_columns %in% names(tbl)),
                label = paste0("`", slot, "` carries the rate block"))
    for (column in .ssi_rate_columns)
      expect_true(
        any(!is.na(tbl[[column]])),
        label = paste0("`", column, "` holds values in `", slot,
                       "` somewhere, so its removal is not vacuous"))
  }

  withheld <- withhold_cells(ref, "ssi_rate_table", keys = .ssi_overall_key)
  index <- withheld$withheld
  for (slot in resistance_slots) {
    # The whole-table removal answers every keyless query of its table: the
    # numerators go with the rate figures, for a category's count beside the
    # agent's printed detections of the other types states the SSI the
    # withheld cell hides.
    for (column in c(.ssi_rate_columns, "n"))
      expect_true(
        neoipcr:::withheld_is_withheld(index, slot, part = column),
        label = paste0("the whole-table removal of `", slot, "` covers its ",
                       "column `", column, "`"))
    expect_equal(nrow(withheld[[slot]]), 0L,
                 label = paste0("`", slot, "` holds no row once the overall ",
                                "cell stands withheld"))
    valued <- which(!is.na(ref[[slot]]$n))
    expect_gt(length(valued), 0L,
              label = "the numerator holds values before the removal")
  }
})

# The rows of the table over the reporting groups that the cascade takes whole
# from these fixtures: the nodes of the edition's gram-positive agents, which
# stand in no infection of another type. By node_id and group, as the cascade
# names a taken row.
.ssi_taken_nodes <- function(ref) {
  tbl <- ref[[.groups_slot]]
  hits <- which(tbl$n_bsi == 0L & tbl$n_hap == 0L & tbl$n_nec == 0L)
  tibble::tibble(
    node_id = as.character(tbl$node_id[hits]),
    group = as.character(tbl$group[hits]))
}

test_that("an infectious agent found only in SSI loses its whole row to the cascade", {
  # The fixture places the edition's gram-positive agents in SSIs alone:
  # S. aureus with its mrsa result in the first, S. epidermidis in the
  # second, while the other infections grow gram-negative agents. The gram-
  # positive rows of the table over the reporting groups therefore hold 0 for
  # BSI, HAP, and NEC alike: printed, they state that at least one SSI grew a
  # gram-positive infectious agent, the disclosure the withheld overall cell
  # exists to prevent. The cascade takes each such row out of the edition: the
  # table no longer holds the row at all, and the index records it as removed
  # (§13.10.4). The row a caller withholds with a row-wide mark stands,
  # blanked, apart from this — a following test pins the difference.
  ref <- .ssi_cascade_ssi_agent_ds()
  groups <- ref[[.groups_slot]]
  taken <- .ssi_taken_nodes(ref)
  expect_setequal(taken$node_id,
                  c("gram_reaction|positive", "gram-positive-cocci"))
  hits <- which(as.character(groups$node_id) %in% taken$node_id)
  expect_true(all(groups$n_ssi[hits] > 0L),
              label = paste0("the SSI figures of the taken rows hold values, so ",
                             "their removal is not vacuous"))
  rest <- setdiff(seq_len(nrow(groups)), hits)
  expect_gt(length(rest), 1L)

  withheld <- withhold_cells(ref, "ssi_rate_table", keys = .ssi_overall_key)
  index <- withheld$withheld
  after <- withheld[[.groups_slot]]
  removed <- neoipcr:::.withheld_removed_row_part
  expect_false(any(taken$node_id %in% as.character(after$node_id)),
               label = "a taken row stands, blanked")
  for (i in seq_len(nrow(taken))) {
    keys <- c(node_id = taken$node_id[i], group = taken$group[i])
    expect_true(neoipcr:::withheld_is_withheld(index, .groups_slot, keys = keys),
                label = paste0("the row of `", keys[["node_id"]],
                               "` is marked whole"))
    expect_true(neoipcr:::withheld_is_withheld(
      index, .groups_slot, part = removed, keys = keys),
      label = paste0("the whole-row mark of `", keys[["node_id"]], "` names ",
                     "the row removed, apart from a row-wide mark that ",
                     "leaves it standing blanked"))
  }
  # A row standing beside detections of the other types keeps its figures.
  # The comparison is by row key: removal shifts the positions behind, and
  # the blanking of the all-types rates lets the rows re-read their order by
  # what stands, so the survivors align by row, not by position.
  expect_identical(nrow(after), length(rest),
                   label = "the number of rows without the taken ones")
  expect_equal(.by_row_key(after)$n_bsi, .by_row_key(groups[rest, ])$n_bsi)
  # A dataset whose table lost a taken row still passes the check that no
  # mark covers a value: the removed-row mark's invariant is the row's
  # absence, which the check enforces. A reference dataset carries the report
  # dataset's class, whose check is the one that runs the index over the
  # tables.
  expect_error(neoipcr:::check_neoipcr_rep_ds(withheld), NA)
})

test_that("a row beside enough detections of any other infection type stays, and one beside fewer leaves", {
  # The fixture sets HAPs with Staphylococcus aureus and NECs with
  # Staphylococcus epidermidis beside the two staphylococci's SSIs, with no BSI
  # of either: the row of the gram-positive cocci does not stand on SSIs alone,
  # and the take removes nothing. The counts are written by hand from the
  # fixture, not read back from the predicate.
  ref <- calculate_reference_data(make_ssi_cascade_hap_nec_calc_ds(),
                                  use_cache = FALSE)
  cocci <- "gram-positive-cocci"
  of_cocci <- function(ds)
    ds[[.groups_slot]][ds[[.groups_slot]]$node_id %in% cocci, ]
  others <- c("n_bsi", "n_hap", "n_nec")
  expect_equal(unlist(of_cocci(ref)[c("n_ssi", others)]),
               c(n_ssi = 6, n_bsi = 0, n_hap = 3, n_nec = 3))
  withheld <- withhold_cells(ref, "ssi_rate_table", keys = .ssi_overall_key)
  expect_equal(nrow(withheld[[.groups_slot]]), nrow(ref[[.groups_slot]]))
  expect_true(is.na(of_cocci(withheld)$n_ssi))
  expect_equal(unlist(of_cocci(withheld)[others]),
               c(n_bsi = 0, n_hap = 3, n_nec = 3))
  expect_error(neoipcr:::check_neoipcr_rep_ds(withheld), NA)
  # The keyless record of a removal stands all the same, so its presence says
  # nothing of the take.
  index <- withheld$withheld
  expect_identical(
    sum(index$table == .groups_slot &
          index$part == neoipcr:::.withheld_removed_row_part &
          is.na(index$key_column)),
    1L)

  # A reference has a row from 3 departments on. Beside 2 detections of the
  # other types, one department at least found the infectious agent in an SSI,
  # whichever type these are of.
  for (type in others)
    for (count in 3:2) {
      ds <- ref
      row <- which(ds[[.groups_slot]]$node_id %in% cocci)
      ds[[.groups_slot]][row, others] <- list(0L, 0L, 0L)
      ds[[.groups_slot]][[type]][row] <- count
      w <- withhold_cells(ds, "ssi_rate_table", keys = .ssi_overall_key)
      expect_identical(nrow(of_cocci(w)), if (count == 3L) 1L else 0L,
                       label = paste(type, count))
    }
})

test_that("a detection row that counts nothing at all leaves with the take", {
  # The take reads the rule's condition: every row whose other infection
  # types' counts all stand recorded at 0 leaves, whatever its own SSI count
  # says. Once the cascade blanks the SSI column, nothing tells such a row
  # from one that stood on SSI detections alone, and standing, it would
  # state the withheld cell through its presence. A calculated table holds
  # no row without detections, but a stored dataset can carry one.
  ref <- .ssi_cascade_ssi_agent_ds()
  slot <- "infectious_agent_detection_rate_per_agent_table"
  zero <- ref[[slot]][1, ]
  zero$node_id <- "zero-detection-node"
  for (column in c("n", "n_ssi", "n_bsi", "n_hap", "n_nec", "total",
                   "total_ssi", "total_bsi", "total_hap", "total_nec"))
    if (column %in% names(zero))
      zero[[column]] <- 0
  ds <- ref
  ds[[slot]] <- dplyr::bind_rows(ref[[slot]], zero)
  withheld <- withhold_cells(ds, "ssi_rate_table", keys = .ssi_overall_key)
  expect_false("zero-detection-node" %in% as.character(withheld[[slot]]$node_id),
               label = paste0("a row whose other types' counts all stand at 0 ",
                              "leaves the table with the take"))
  expect_false(any(withheld$withheld$part ==
                     neoipcr:::.withheld_removed_row_part &
                   withheld$withheld$key_value == "zero-detection-node",
                   na.rm = TRUE),
               label = paste0("the take is recorded without naming the row: no ",
                              "removal coordinate carries its node"))
  expect_error(neoipcr:::check_neoipcr_rep_ds(withheld), NA)
})

test_that("a row put back under a removed-row mark is refused", {
  # The invariant of a removed-row mark: the table holds no row the mark
  # covers. A row restored over a stored index — an older table joined to a
  # newer index — would else print a row the edition took out. The take of a
  # table the cascade touched is recorded under no keys, so the check reads
  # the refusal from the standing table: the row back carries the other types'
  # counts all recorded at 0, which §13.10.4 lets stand nowhere under a take.
  ref <- .ssi_cascade_ssi_agent_ds()
  slot <- .groups_slot
  withheld <- withhold_cells(ref, "ssi_rate_table", keys = .ssi_overall_key)
  taken <- .ssi_taken_nodes(ref)
  expect_true(any(withheld$withheld$table == slot &
                  withheld$withheld$part ==
                    neoipcr:::.withheld_removed_row_part &
                  is.na(withheld$withheld$key_column)),
              label = paste0("the index records `", slot,
                             "` as taken by a removal naming no key"))
  row <- which(as.character(ref[[slot]]$node_id) == taken$node_id[1])
  broken <- withheld
  broken[[slot]] <- dplyr::bind_rows(broken[[slot]], ref[[slot]][row, ])

  expect_error(neoipcr:::check_neoipcr_rep_ds(broken),
               class = "neoipcr_withheld_value")
})

test_that("a row put back into a table removed whole is refused", {
  # The invariant of a whole table's keyless removed-row cell: the table
  # holds no row at all. A row restored over a stored index — an older
  # table joined to a newer index — would else print a row the edition took
  # out whole, naming an agent the withheld cell hides.
  ref <- .ssi_cascade_ssi_agent_ds()
  withheld <- withhold_cells(ref, "ssi_rate_table", keys = .ssi_overall_key)
  for (slot in .whole_slots) {
    expect_equal(nrow(withheld[[slot]]), 0L)
    broken <- withheld
    broken[[slot]] <- dplyr::bind_rows(broken[[slot]], ref[[slot]][1, ])
    expect_error(neoipcr:::check_neoipcr_rep_ds(broken),
                 class = "neoipcr_withheld_value", label = slot)
  }
})

test_that("a stored species table with columns by infection type keeps its rows that state no SSI", {
  # NEOIPC-PERMANENT(dataset-format): a reference stored under a withheld overall
  # cell before the table over the full ontology lost these columns holds the
  # table with the rows that state no SSI, under the same keyless removal.
  ref <- .ssi_cascade_ssi_agent_ds()
  stored <- withhold_cells(ref, "ssi_rate_table", keys = .ssi_overall_key)
  stored$metadata$infectious_agent_minimum_departments <- NULL
  stored[[.species_slot]] <- stored[[.groups_slot]]
  expect_error(neoipcr:::check_neoipcr_rep_ds(stored), NA)
  stored[[.species_slot]]$n_bsi[2] <- 0L
  stored[[.species_slot]]$n_hap[2] <- 0L
  expect_error(neoipcr:::check_neoipcr_rep_ds(stored),
               class = "neoipcr_withheld_value")
})

test_that("a later mark of a row the take removed is absorbed", {
  # The take recorded the row as removed, so the index already covers its
  # coordinate. A mark of that coordinate now finds no row to blank — the
  # row left its table with the take — yet it asks for nothing the edition
  # does not already withhold. It must not be refused as naming no row, and
  # it must record nothing new: a second cell for a covered coordinate
  # would read as a fresh mark of a row the edition no longer has. It warns
  # with the class every coordinate naming no row carries, in that
  # coordinate's own words, which say nothing of the take.
  ref <- .ssi_cascade_ssi_agent_ds()
  slot <- .groups_slot
  withheld <- withhold_cells(ref, "ssi_rate_table", keys = .ssi_overall_key)
  taken <- .ssi_taken_nodes(ref)
  keys <- c(node_id = taken$node_id[1], group = taken$group[1])
  expect_true(neoipcr:::withheld_is_withheld(
    withheld$withheld, slot,
    part = neoipcr:::.withheld_removed_row_part, keys = keys),
    label = "the take records the row as removed before it is marked again")
  same <- NULL
  expect_warning(same <- withhold_cells(withheld, slot, keys = keys),
                 class = "neoipcr_withheld_no_row")
  expect_identical(same$withheld, withheld$withheld,
                   label = "the absorbed mark records no new cell")
  expect_identical(same[[slot]], withheld[[slot]],
                   label = "the absorbed mark changes no figure")
})

test_that("when the take runs, the resistance and completeness tables are withheld whole", {
  # §13.10.4: the take's removal leaves the resistant counts of the nodes it
  # took on the rows above them. The standing detection rows of this fixture
  # hold no other agent that can be the mrsa those rows count, so that count
  # is the withheld SSI's, and a row stating it names the agent the edition
  # hides. So the two resistance-rate tables, the two antibiotic-resistance
  # infection tables, and the table of the completeness of antimicrobial
  # susceptibility testing state nothing: no figure and no row. Nor does the
  # table of the infectious agents detected over the full ontology, whose
  # figures count the SSIs and which has no column without them.
  # The index records one keyless removed-row cell per table, which also
  # leaves the taken nodes unnamed in these tables. Where no node is
  # taken the removal runs the same way — a category's count states the SSI
  # taken node or not — pinned by the no-take test below.
  ref <- .ssi_cascade_ssi_agent_ds()
  slots <- .whole_slots
  expect_true(any(as.character(ref$infectious_agent_resistance_rate_table$abr) ==
                    "mrsa"),
              label = paste0("the fixture puts the SSI's mrsa count in the ",
                             "resistance tables, so the removal names rows ",
                             "that state the withheld detection"))
  withheld <- withhold_cells(ref, "ssi_rate_table", keys = .ssi_overall_key)
  removed <- neoipcr:::.withheld_removed_row_part
  for (slot in slots) {
    expect_gt(nrow(ref[[slot]]), 0L,
              label = paste0("`", slot, "` holds rows before the take, so ",
                             "the removal is not vacuous"))
    expect_equal(nrow(withheld[[slot]]), 0L,
                 label = paste0("`", slot, "` holds no row once the overall ",
                                "cell stands withheld: no figure and no row ",
                                "may state the SSI's agent"))
    cells <- withheld$withheld[withheld$withheld$table == slot &
                                 withheld$withheld$part == removed, ]
    expect_identical(length(unique(cells$cell)), 1L,
                     label = paste0("one cell records the removal of the whole ",
                                    "table `", slot, "`"))
    expect_true(all(is.na(cells$key_column)),
                label = paste0("the removal of `", slot,
                               "` names no key, leaving the taken nodes unnamed"))
    expect_true(neoipcr:::withheld_is_withheld(withheld$withheld, slot),
                label = paste0("every coordinate of `", slot,
                               "` reads as withheld under the whole-table removal"))
    # A row or figure of the removed table stands nowhere: a later mark of it
    # is absorbed by the whole-table cell, not refused as naming no row, and
    # warns with the class every coordinate naming no row carries.
    key_cols <- neoipcr:::.withheld_slot_keys(slot)
    keys <- stats::setNames(as.character(ref[[slot]][1, key_cols]), key_cols)
    same <- NULL
    expect_warning(same <- withhold_cells(withheld, slot, keys = keys),
                   class = "neoipcr_withheld_no_row")
    expect_identical(same$withheld, withheld$withheld,
                     label = paste0("the absorbed mark of `", slot,
                                    "` records no new cell"))
    # The whole-table cell covers the table's every coordinate under any keys,
    # so a mark mistyping a key reads as a coordinate already withheld and
    # is absorbed too: the table holds nothing the key could name.
    bogus <- stats::setNames(rep("no-such-value", length(key_cols)), key_cols)
    typed <- NULL
    expect_warning(typed <- withhold_cells(withheld, slot, keys = bogus),
                   class = "neoipcr_withheld_no_row")
    expect_identical(typed$withheld, withheld$withheld,
                     label = paste0("a mark of `", slot, "` with any keys is ",
                                    "absorbed over the whole-table removal"))
  }

  # Where no node is taken the same removal runs — a category's count states
  # the SSI taken node or not — pinned on a fixture built for that case by
  # the test below.
})

test_that("an earlier whole-table mark does not spare the table the cascade removes whole", {
  # An earlier mark of the completeness table is legal — its blanking
  # touches no count the take reads — and the cascade removes the table all
  # the same. A mark covers a blanking, never a removal: a blanked row still
  # stands, and a standing row states the agent the edition hides. The
  # whole-table removal then covers the coordinate the caller marked first.
  ref <- .ssi_cascade_ssi_agent_ds()
  slot <- "resistance_test_rate_table"
  expect_gt(nrow(ref[[slot]]), 0L)
  marked <- withhold_cells(ref, slot)
  withheld <- expect_no_error(
    withhold_cells(marked, "ssi_rate_table", keys = .ssi_overall_key))
  expect_equal(nrow(withheld[[slot]]), 0L,
               label = paste0("the cascade removes `", slot,
                              "` whole over the caller's earlier blanking"))
  cells <- withheld$withheld[withheld$withheld$table == slot &
                               withheld$withheld$part ==
                                 neoipcr:::.withheld_removed_row_part, ]
  expect_identical(length(unique(cells$cell)), 1L,
                   label = "the removal of the whole table stands recorded")
  expect_true(neoipcr:::withheld_is_withheld(withheld$withheld, slot),
              label = "the whole-table removal covers the earlier mark")
  expect_error(neoipcr:::check_neoipcr_rep_ds(withheld), NA)

  # The same with a keyed earlier mark: the completeness table stands outside
  # the tables the order refusal guards, because its marks blank nothing the
  # take reads. A row the caller withheld by its keys first goes with the
  # table all the same, and the index holds the caller's coordinate beside
  # the whole-table removal without contradiction.
  key_cols <- neoipcr:::.withheld_slot_keys(slot)
  hit <- which(as.character(ref[[slot]]$abr) == "mrsa")[1]
  expect_false(is.na(hit), label = "the fixture's completeness table has an mrsa row")
  keys <- stats::setNames(
    vapply(key_cols, function(k) as.character(ref[[slot]][[k]][hit]),
           character(1)),
    key_cols)
  keyed <- withhold_cells(ref, slot, part = "n", keys = keys)
  after <- expect_no_error(
    withhold_cells(keyed, "ssi_rate_table", keys = .ssi_overall_key))
  expect_equal(nrow(after[[slot]]), 0L,
               label = "the removal reaches the row the caller marked by key")
  expect_true(neoipcr:::withheld_is_withheld(after$withheld, slot,
                                            part = "n", keys = keys),
              label = "the caller's keyed mark stands in the index")
  expect_identical(sum(after$withheld$table == slot &
                         after$withheld$part ==
                           neoipcr:::.withheld_removed_row_part &
                         is.na(after$withheld$key_column)),
                   1L,
                    label = "the whole-table removal stands recorded beside it")
  keyed_cells <- after$withheld[after$withheld$table == slot &
                                  after$withheld$part == "n", ]
  expect_identical(length(unique(keyed_cells$cell)), 1L,
                   label = "the caller's keyed cell stands in its own right beside the removal")
  expect_error(neoipcr:::check_neoipcr_rep_ds(after), NA)
})

test_that("when no node is taken, the resistance and completeness tables still go whole", {
  # §13.10.4 keys the whole removal on the withheld overall cell alone. This
  # fixture takes no row: every detection row stands beside a count of another
  # infection type. The mrsa counts still come from the SSIs alone — two MRSA
  # detections beside one agent detection outside the SSIs state an SSI with
  # MRSA — so a standing row of the resistance or completeness tables states
  # the SSI part the withheld cell exists to hide; the rows the take spares
  # spare these tables' rows with it.
  ref <- .ssi_cascade_kept_agent_ds()
  slots <- .whole_slots
  groups <- ref[[.groups_slot]]
  expect_equal(nrow(.ssi_taken_nodes(ref)), 0L,
               label = "the number of rows standing on SSI detections alone")
  for (slot in setdiff(slots, .species_slot)) {
    mrsa <- ref[[slot]][as.character(ref[[slot]]$abr) == "mrsa", ]
    expect_true(any(mrsa$n > 0),
                label = paste0("the mrsa rows of `", slot, "` count the SSI's ",
                               "MRSA detections, so their removal is not vacuous"))
  }
  cocci <- groups[groups$node_id %in% "gram-positive-cocci", ]
  expect_equal(unlist(cocci[c("n_ssi", "n_bsi")]), c(n_ssi = 6, n_bsi = 3),
               label = paste0("the mrsa agent's row beside bloodstream ",
                              "detections"))

  withheld <- withhold_cells(ref, "ssi_rate_table", keys = .ssi_overall_key)
  removed <- neoipcr:::.withheld_removed_row_part
  index <- withheld$withheld
  expect_identical(sum(index$part == removed & !is.na(index$key_column)), 0L,
                   label = paste0("the removal records no keyed coordinate: ",
                                  "no node is taken, and the tables leave ",
                                  "under no keys"))
  for (slot in slots) {
    expect_equal(nrow(withheld[[slot]]), 0L,
                 label = paste0("`", slot, "` holds no row once the overall ",
                                "cell stands withheld, taken node or not"))
    expect_identical(names(withheld[[slot]]), names(ref[[slot]]),
                     label = paste0("the removal of `", slot,
                                    "` keeps the table's columns"))
    cells <- index[index$table == slot & index$part == removed, ]
    expect_identical(length(unique(cells$cell)), 1L,
                     label = paste0("one cell records the removal of the whole ",
                                    "table `", slot, "`"))
    expect_true(all(is.na(cells$key_column)),
                label = paste0("the removal of `", slot, "` names no key"))
  }
  after <- withheld[[.groups_slot]]
  expect_identical(nrow(after), nrow(groups),
                   label = "the number of rows where the take runs nowhere")
  kept <- after[after$node_id %in% "gram-positive-cocci", ]
  expect_true(is.na(kept$n_ssi),
              label = "the standing row's SSI figure is blanked")
  expect_equal(kept$n_bsi, 3,
               label = "the standing row keeps the detection outside the SSIs")
  expect_error(neoipcr:::check_neoipcr_rep_ds(withheld), NA)
})

test_that("a keyless mark of a table removed whole is absorbed", {
  # The index's coverage answers a keyless query when a keyless coordinate
  # covers it, so a later whole-table mark, or a mark of one measure without
  # keys, of a table the cascade removed whole records nothing — as a keyed
  # mark of it already does. A fresh duplicate cell would read as a second
  # decision about a table the edition no longer has.
  for (fixture in list(.ssi_cascade_ssi_agent_ds(), .ssi_cascade_kept_agent_ds())) {
    withheld <- withhold_cells(fixture, "ssi_rate_table",
                               keys = .ssi_overall_key)
    for (slot in .whole_slots) {
      expect_true(neoipcr:::withheld_is_withheld(withheld$withheld, slot),
                  label = paste0("the cascade removed `", slot,
                                 "` whole before the caller's keyless mark"))
      same <- expect_no_error(withhold_cells(withheld, slot))
      expect_identical(same$withheld, withheld$withheld,
                       label = paste0("the whole-table mark of `", slot,
                                      "` records no new cell"))
      parted <- expect_no_error(withhold_cells(withheld, slot, part = "n"))
      expect_identical(parted$withheld, withheld$withheld,
                       label = paste0("the `n` mark of `", slot,
                                      "` records no new cell"))
    }
  }
})

test_that("an empty completeness table counts as carried only under its recorded removal", {
  # Empty-means-absent is the completeness table's rule too, except where the
  # edition removed it whole: the keyless removal its index records is what
  # makes the benchmark read the table as carried, so the join's fills leave
  # its reference columns missing rather than the table vanishing. A frame of
  # the table emptied any other way stays absent from the benchmark: the join
  # skips it, and no reference column of the table stands in the benchmark's
  # output at all.
  ds <- make_ssi_cascade_ssi_agent_calc_ds()
  own <- calculate_department_data(ds, use_cache = FALSE)
  ref <- calculate_reference_data(ds, use_cache = FALSE)
  removed <- withhold_cells(ref, "ssi_rate_table", keys = .ssi_overall_key)
  expect_equal(nrow(removed$resistance_test_rate_table), 0L,
               label = "the cascade removed the completeness table whole")
  merged <- get_benchmark_data(own = own, ref = removed)
  ref_columns <- names(merged$resistance_test_rate_table)[
    endsWith(names(merged$resistance_test_rate_table), "_ref")]
  expect_gt(nrow(merged$resistance_test_rate_table), 0L,
            label = "the department's rows of the completeness table stand in the benchmark")
  expect_gt(length(ref_columns), 0L,
            label = paste0("the recorded whole removal makes the benchmark join ",
                           "the empty completeness table's reference columns"))
  expect_true(all(is.na(unlist(merged$resistance_test_rate_table[ref_columns]))),
              label = paste0("the carried empty table joins its reference ",
                             "columns as missing, not zero-filled"))
  emptied <- ref
  emptied$resistance_test_rate_table <-
    emptied$resistance_test_rate_table[0L, , drop = FALSE]
  plain <- get_benchmark_data(own = own, ref = emptied)
  expect_identical(names(plain$resistance_test_rate_table)[
    endsWith(names(plain$resistance_test_rate_table), "_ref")],
    character(),
    label = paste0("an empty table whose removal is not recorded stays absent: ",
                   "the join carries none of its reference columns"))
})

test_that("a benchmark leaves the reference side of a taken node empty", {
  # The department's benchmark row of a node the reference took whole reads
  # like the row of a node the reference does not show (§13.8.2): its
  # reference side stays empty. The withheld index does not tell the
  # taken row apart either: its keyless record of the cascade stands on
  # every edition whether or not a row left. Against a reference whose table
  # the cascade removed whole, no reference figure of any row stands:
  # zero-filling a table the reference took out whole would state reference
  # figures the reference never had.
  ds <- make_ssi_cascade_ssi_agent_calc_ds()
  own <- calculate_department_data(ds, use_cache = FALSE)
  ref <- calculate_reference_data(ds, use_cache = FALSE)
  withheld <- withhold_cells(ref, "ssi_rate_table", keys = .ssi_overall_key)
  plain <- get_benchmark_data(own = own, ref = ref)
  merged <- get_benchmark_data(own = own, ref = withheld)

  groups <- merged[[.groups_slot]]
  ref_columns <- names(groups)[endsWith(names(groups), "_ref")]
  taken <- groups[groups$node_id %in% .ssi_taken_nodes(ref)$node_id, ]
  expect_identical(nrow(taken), 2L)
  expect_true(all(taken$n_own > 0L),
              label = "the department's own figure of a taken node stands")
  expect_true(all(is.na(taken[ref_columns])),
              label = "the reference side of the taken nodes is empty")
  expect_false(any(is.na(
    groups$n_bsi_ref[!groups$node_id %in% taken$node_id])),
    label = "a missing count of the reference beside the other nodes")

  # Against a reference whose table the cascade removed whole, every reference
  # figure of every row is missing. The whole-removed tables all reach the
  # join and all keep the department's rows: the detection, resistance, and
  # antibiotic-resistance-infection tables by the columns that stand under their
  # empty rows, the completeness table because the whole removal the edition
  # recorded in its withheld index makes the benchmark read it as carried. Each
  # joins its reference columns, and every one of them is `NA`: the department's
  # figures print beside missing reference figures, never beside a table the
  # reference never joined. Zero-filling a table the reference took out whole
  # would state reference figures the reference never had.
  for (slot in .whole_slots) {
    expect_equal(nrow(withheld[[slot]]), 0L,
                 label = paste0("the cascade removed `", slot, "` whole"))
    expect_gt(nrow(merged[[slot]]), 0L,
              label = paste0("the department's rows of `", slot,
                             "` stand in the merge, so the absence below is not ",
                             "an absent table"))
    ref_columns <- names(merged[[slot]])[endsWith(names(merged[[slot]]), "_ref")]
    expect_gt(length(ref_columns), 0L,
              label = paste0("the whole-removed `", slot, "` joins its reference ",
                             "columns rather than dropping out of the join"))
    expect_true(any(!is.na(unlist(plain[[slot]][, ref_columns, drop = FALSE]))),
                label = paste0("the plain merge reads reference figures from `",
                               slot, "`, so the absence below is the removal"))
    for (column in ref_columns)
      expect_true(all(is.na(merged[[slot]][[column]])),
                  label = paste0("`", column, "` of the whole-removed `", slot,
                                 "` holds no reference figure the join filled"))
  }

  # Nothing on the merged row names the node's taking: the fill marker the
  # joins carry beside a withheld row is stripped once every join has run.
  marker <- neoipcr:::neoipcr_withheld_measure_column
  expect_false(any(c(marker, paste0(marker, "_ref")) %in% names(groups)),
               label = "the merged table carries no withheld marker column")
})

test_that("a mark of the infectious-agent tables before the withheld overall cell is refused", {
  # The take reads the detection tables' counts and removes the paired
  # tables' rows whatever they hold: a mark placed on them before the
  # overall cell would let the order of the calls decide what the edition
  # loses. The refusal therefore covers every mark of the six tables the
  # take reaches — a row-wide mark, a mark of one measure keyed or not,
  # and a whole-table mark — over the full-key call of the overall cell
  # and the whole-table call alike. The refusal runs before anything is
  # recorded, and the index entering it records no cascade mark. The mark of a
  # whole resistance category, which the calculation places itself, stands on
  # this fixture for the vancomycin resistance and is refused by none.
  ref <- .ssi_cascade_ssi_agent_ds()
  removed <- neoipcr:::.withheld_removed_row_part
  expect_true(neoipcr:::withheld_is_withheld(
    ref$withheld, "abr_infection_rate_table", keys = c(abr = "vre")))
  # `node` has a row in both tables, so the keyed marks name rows and the refusal
  # is not reached through a no-row refusal instead.
  build_cases <- function(det_slot, count, res_slot, abr_slot, node) {
    row_keys <- function(slot, columns) {
      tbl <- ref[[slot]]
      row <- tbl[which(tbl$node_id == node)[1], columns]
      expect_false(is.na(row$node_id), label = paste(slot, node))
      unlist(lapply(row, as.character))
    }
    abr <- ref[[abr_slot]][1, ]
    node_keys <- row_keys(det_slot, c("node_id", "group"))
    res_keys <- row_keys(res_slot, c("abr", "node_id", "group"))
    list(
      list(table = det_slot, part = "", keys = node_keys),
      list(table = det_slot, part = count, keys = node_keys),
      list(table = det_slot, part = count, keys = character()),
      list(table = det_slot, part = "total", keys = node_keys),
      list(table = res_slot, part = "", keys = res_keys),
      list(table = res_slot, part = "total", keys = res_keys),
      list(table = res_slot, part = "total", keys = character()),
      list(table = abr_slot, part = "", keys = character()),
      list(table = abr_slot, part = "total",
           keys = c(abr = as.character(abr$abr[1]),
                    node_id = as.character(abr$node_id[1]),
                    group = as.character(abr$group[1]))),
      list(table = abr_slot, part = "total", keys = character()))
  }
  cases <- c(
    build_cases(.groups_slot, "n_ssi",
                "infectious_agent_resistance_rate_table",
                "abr_infection_rate_table",
                node = "gram-positive-cocci"),
    build_cases(.species_slot, "n",
                "infectious_agent_resistance_rate_ontology_table",
                "abr_infection_rate_ontology_table",
                node = "LPSN|species/staphylococcus-aureus"))
  for (case in cases) {
    marked <- withhold_cells(ref, case$table, part = case$part,
                             keys = case$keys)
    expect_error(withhold_cells(marked, "ssi_rate_table",
                                keys = .ssi_overall_key),
                 class = "neoipcr_withheld_order",
                 label = paste0("a `", case$part, "` mark of `", case$table,
                                "` before the overall cell is refused"))
    expect_error(withhold_cells(marked, "ssi_rate_table"),
                 class = "neoipcr_withheld_order",
                 label = paste0("the whole SSI table over a `", case$part,
                                "` mark of `", case$table, "` is refused"))
    added <- marked$withheld[!marked$withheld$cell %in% ref$withheld$cell, ]
    expect_identical(unique(added$table), case$table,
                     label = paste0("the tables marked before the refusal over `",
                                    case$table, "`"))
  }

  # The refusal guards the cascade's trigger: a mark of another row of the
  # SSI table stands over an earlier `total` mark of the ontology
  # antibiotic-resistance table, as the blocks on the non-triggers show on
  # an unmarked dataset.
  ssi <- ref[["ssi_rate_table"]]
  d <- which(as.character(ssi$row_kind) == "depth")[[1]]
  earlier <- withhold_cells(ref, "abr_infection_rate_ontology_table",
                            part = "total")
  ok <- withhold_cells(earlier, "ssi_rate_table",
                       keys = c(row_kind = "depth",
                                level = as.character(ssi$level[d]),
                                parent_group = NA))
  expect_false(any(ok$withheld$part == removed),
               label = "the accepted non-trigger mark over an earlier mark sets the cascade off nowhere")
})

test_that("an earlier measure mark cannot empty the take's node set", {
  # The order the row-wide marks alone would miss: a whole-table mark of the
  # `n_ssi` column blanks the very count that table's take reads, so a take
  # allowed to run against that table afterwards would find no node to
  # take. The refusal answers the order before the take can run, over the
  # narrowing key of the overall row as over its full key.
  ref <- .ssi_cascade_ssi_agent_ds()
  detection <- .groups_slot
  expect_gt(nrow(.ssi_taken_nodes(ref)), 0L,
            label = "the fixture has nodes the take removes")
  marked <- withhold_cells(ref, detection, part = "n_ssi")
  expect_error(withhold_cells(marked, "ssi_rate_table",
                              keys = .ssi_overall_key),
               class = "neoipcr_withheld_order",
               label = "the take's node set cannot be emptied by an earlier measure mark")
  expect_error(withhold_cells(marked, "ssi_rate_table",
                              keys = c(row_kind = "overall")),
               class = "neoipcr_withheld_order",
               label = "an earlier measure mark refuses the narrowing key of the overall row too")
})

test_that("the withheld overall cell first takes the rows a later row-wide mark cannot shield", {
  # The legal order: withhold the overall cell first, so the cascade runs
  # over the recorded counts and takes the SSI-only nodes' rows in every
  # version of the detection table and its paired tables; a row-wide mark
  # placed afterwards finds the SSI-only rows already gone and blanks the
  # standing row it names. The refusal guards the take's first run, so a
  # further mark of the already-withheld overall row, by its full key or over
  # the whole table, records its coordinate beside the caller's later mark and
  # takes nothing further: the whole-table removals reach only the tables
  # they remove, and the SSI rate table is not among them.
  ref <- .ssi_cascade_ssi_agent_ds()
  detection <- .groups_slot
  withheld <- withhold_cells(ref, "ssi_rate_table", keys = .ssi_overall_key)
  taken <- .ssi_taken_nodes(ref)
  for (slot in c(detection, "infectious_agent_resistance_rate_table",
                 "abr_infection_rate_table"))
    expect_true(all(vapply(seq_len(nrow(taken)), function(i)
      !any(as.character(withheld[[slot]]$node_id) == taken$node_id[i] &
           as.character(withheld[[slot]]$group) == taken$group[i],
           na.rm = TRUE),
      logical(1))),
      label = paste0("the cascade removes every taken node's rows from `",
                     slot, "` before any caller mark"))

  standing <- withheld[[detection]]
  hits <- which(standing$n_bsi > 0 & !is.na(standing$node_id))
  if (length(hits) == 0L)
    rlang::abort(paste0("the cascade left no standing row of `", detection,
                        "` counting another infection type"))
  hit <- hits[1]
  keys <- c(node_id = as.character(standing$node_id[hit]),
            group = as.character(standing$group[hit]))
  expect_identical(sum(as.character(standing$node_id) == keys[["node_id"]],
                       na.rm = TRUE), 1L,
                   label = "the chosen row of the standing node stands before the caller's mark")
  layout <- neoipcr:::.withheld_row_layout_columns
  measures <- setdiff(
    names(withheld[[detection]])[
      vapply(withheld[[detection]], is.numeric, logical(1))], layout)
  marked <- withhold_cells(withheld, detection, keys = keys)
  expect_identical(nrow(marked[[detection]]), nrow(withheld[[detection]]),
                   label = "the later row-wide mark removes no row")
  expect_identical(
    sum(as.character(marked[[detection]]$node_id) == keys[["node_id"]],
        na.rm = TRUE), 1L,
    label = "the row the later mark names stands, blanked")
  marked_row <- which(as.character(marked[[detection]]$node_id) ==
                      keys[["node_id"]])
  expect_true(all(is.na(unlist(marked[[detection]][marked_row, measures]))),
              label = "the later row-wide mark blanks every measure of the row")
  expect_identical(sum(marked$withheld$part == neoipcr:::.withheld_removed_row_part),
                   sum(withheld$withheld$part == neoipcr:::.withheld_removed_row_part),
                   label = "the later row-wide mark adds no removed-row mark")

  # A repeat mark of the overall cell, by its full key or over the whole
  # table, adds its own coordinate and nothing else: every table the cascade
  # touched stands as the first run left it, and the index apart from the
  # new cell is the old one.
  touched <- c("infectious_agent_detection_rate_per_inf_type_table",
               "secondary_bsi_rate_table", "n_infections",
               .groups_slot, .whole_slots)
  index_without_last_cell <- function(index) {
    last <- max(index$cell)
    index[index$cell != last, ]
  }

  again <- withhold_cells(marked, "ssi_rate_table", keys = .ssi_overall_key)
  for (slot in touched)
    expect_identical(again[[slot]], marked[[slot]],
                     label = paste0("the repeated overall-cell mark leaves `",
                                    slot, "` as the first run left it"))
  expect_identical(again[["ssi_rate_table"]], marked[["ssi_rate_table"]],
                   label = paste0("the repeated overall-cell mark blanks no ",
                                  "further figure of the SSI rate table"))
  expect_identical(index_without_last_cell(again$withheld), marked$withheld,
                   label = "the repeated mark adds its own cell and nothing else")

  # The widening corner: the whole table names the withheld overall cell too,
  # and the cascade having run is what keeps the widened call from the
  # refusal. Its whole-table blank of the SSI rate table is the mark's own
  # coordinate; the tables the cascade touched are untouched by it.
  widened <- withhold_cells(marked, "ssi_rate_table")
  for (slot in touched)
    expect_identical(widened[[slot]], marked[[slot]],
                     label = paste0("the whole-table mark leaves `", slot,
                                    "` as the cascade left it"))
  expect_identical(index_without_last_cell(widened$withheld), marked$withheld,
                   label = "the whole-table mark records its own coordinate and nothing else")
})

test_that("the whole-table mark counts as the cascade's first run for a later overall mark", {
  # The widening read from the other side: a keyless whole-table mark of the
  # SSI rate table sets the cascade off itself, so the take has run under it.
  # A caller who then marks a standing row and withholds the overall cell by
  # its full key must be accepted: the refusal guards the take's first run,
  # and the whole-table mark was that run. `.withheld_ssi_overall_marked`, the
  # refusal's test for an already-marked overall cell, counts a keyless
  # whole-table mark of the SSI rate table as that mark as readily as a key
  # reaching the overall row; the keyless `wide` call below is that case.
  ref <- .ssi_cascade_ssi_agent_ds()
  detection <- .groups_slot
  taken <- .ssi_taken_nodes(ref)
  expect_gt(nrow(taken), 0L,
            label = "the fixture has nodes the take removes")
  wide <- withhold_cells(ref, "ssi_rate_table")
  expect_false(any(as.character(wide[[detection]]$node_id) %in% taken$node_id),
               label = "the whole-table mark itself ran the take")
  wide_again <- withhold_cells(wide, "ssi_rate_table")
  expect_identical(wide_again$withheld, wide$withheld,
                   label = "a repeated whole-table mark of the overall SSI cell is absorbed")
  standing <- wide[[detection]]
  hits <- which(standing$n_bsi > 0 & !is.na(standing$node_id))
  expect_gt(length(hits), 0L,
            label = "rows of other detections stand for the caller's mark")
  keys <- c(node_id = as.character(standing$node_id[hits[1]]),
            group = as.character(standing$group[hits[1]]))
  marked <- withhold_cells(wide, detection, keys = keys)
  final <- expect_no_error(withhold_cells(marked, "ssi_rate_table",
                                          keys = .ssi_overall_key))
  expect_identical(length(unique(final$withheld$cell)),
                   length(unique(marked$withheld$cell)) + 1L,
                   label = paste0("the full-key overall mark after the whole-table ",
                                  "mark records its own coordinate and starts no ",
                                  "second cascade"))
})

test_that("withholding another row of the SSI table sets the cascade off nowhere", {
  ref <- .ssi_cascade_ds()
  before <- ref$infectious_agent_detection_rate_per_inf_type_table
  i <- which(as.character(before$inf) == "ssi")
  expect_false(all(is.na(unlist(
    before[i, setdiff(names(before), "inf")]))))
  tbl <- ref$ssi_rate_table
  d <- which(as.character(tbl$row_kind) == "depth")[[1]]
  keys <- c(row_kind = "depth", level = as.character(tbl$level[d]),
            parent_group = NA)

  withheld <- withhold_cells(ref, "ssi_rate_table", keys = keys)
  index <- withheld$withheld

  expect_true(neoipcr:::withheld_is_withheld(
    index, "ssi_rate_table", keys = keys))
  # Beside the mark itself, the index holds what the calculation withheld: the
  # vancomycin resistance, which no infectious agent of the fixture can have.
  before_index <- ref$withheld
  expect_identical(index[index$cell %in% before_index$cell, ], before_index)
  expect_identical(
    unique(index$table[!index$cell %in% before_index$cell]), "ssi_rate_table",
    label = "the tables with a new coordinate")
  expect_equal(withheld$infectious_agent_detection_rate_per_inf_type_table,
               ref$infectious_agent_detection_rate_per_inf_type_table,
               ignore_attr = TRUE)
  after <- withheld$ssi_rate_table
  expect_true(all(is.na(unlist(
    after[d, setdiff(names(after),
                     c("row_kind", "level", "parent_group", "row_id"))]))))
})

test_that("withholding one measure of the overall SSI cell sets the cascade off nowhere", {
  # The cascade follows the overall cell as a whole: withholding a single
  # measure of it withholds that measure alone, with no figure of any other
  # table. A caller who knows the column of the suppressed cell may still
  # withhold it, and nothing more is disclosed than that one figure.
  ref <- .ssi_cascade_ds()
  ssi <- ref$ssi_rate_table
  o <- which(as.character(ssi$row_kind) == "overall")
  rest <- which(as.character(ssi$row_kind) != "overall")
  expect_identical(length(o), 1L)
  expect_false(is.na(ssi$n_ssi[o]))
  agents_before <- ref$infectious_agent_detection_rate_per_agent_table
  expect_true(any(!is.na(agents_before$n)))

  withheld <- withhold_cells(ref, "ssi_rate_table", part = "n_ssi",
                             keys = .ssi_overall_key)
  index <- withheld$withheld

  expect_true(neoipcr:::withheld_is_withheld(
    index, "ssi_rate_table", part = "n_ssi", keys = .ssi_overall_key))
  expect_identical(
    unique(index$table[!index$cell %in% ref$withheld$cell]), "ssi_rate_table")
  after <- withheld$ssi_rate_table
  expect_true(is.na(after$n_ssi[o]))
  expect_equal(unname(after$n_ssi[rest]), unname(ssi$n_ssi[rest]))
  expect_equal(withheld$infectious_agent_detection_rate_per_agent_table,
               agents_before, ignore_attr = TRUE)
})

test_that("withholding the whole SSI table sets the cascade off too", {
  ref <- .ssi_cascade_ds()
  expect_true(any(!is.na(
    ref$infectious_agent_detection_rate_per_agent_table$n)))

  withheld <- withhold_cells(ref, "ssi_rate_table")
  index <- withheld$withheld

  expect_true(neoipcr:::withheld_is_withheld(index, "n_infections",
                                             keys = c(inf_type = "ssi")))
  expect_true(neoipcr:::withheld_is_withheld(
    index, "infectious_agent_detection_rate_per_inf_type_table",
    keys = c(inf = "ssi")))
  after <- withheld$infectious_agent_detection_rate_per_inf_type_table
  i <- which(as.character(after$inf) == "ssi")
  expect_true(all(is.na(unlist(
    after[i, setdiff(names(after), "inf")]))))
  agents <- withheld$infectious_agent_detection_rate_per_agent_table
  expect_true(all(is.na(agents$n_ssi)))
  expect_true(all(is.na(agents$n)))
  # The key subset c(row_kind = "overall") names exactly the overall cell and
  # reaches it the same way: the cascade sets off there too.
  subset <- withhold_cells(ref, "ssi_rate_table",
                           keys = c(row_kind = "overall"))
  expect_true(neoipcr:::withheld_is_withheld(
    subset$withheld, "n_infections", keys = c(inf_type = "ssi")))
})

test_that("the cascade marks nothing where the dataset lacks the slot", {
  # A stored dataset written before a table joined the edition carries no
  # slot; the cascade names no coordinate for a figure the dataset holds
  # nowhere, and the marking goes through for the figures it does hold.
  stripped <- .ssi_cascade_ds()
  stripped$secondary_bsi_rate_table <- NULL
  stripped$resistance_test_rate_table <- NULL
  stripped$withheld <- stripped$withheld[
    stripped$withheld$table != "resistance_test_rate_table", ]
  stripped <- withhold_cells(stripped, "ssi_rate_table",
                             keys = .ssi_overall_key)

  expect_false(any(stripped$withheld$table == "secondary_bsi_rate_table"))
  expect_false(any(stripped$withheld$table == "resistance_test_rate_table"))
  expect_true(any(stripped$withheld$table == "n_infections"))
  expect_true(any(stripped$withheld$table ==
                    "infectious_agent_detection_rate_per_agent_table"))
})

test_that("the cascade marks no column the stored table lacks", {
  # A table stored before a figure joined the edition carries no column for
  # it; the cascade names no coordinate for a figure the dataset holds
  # nowhere, and marks the all-types columns it does hold. The tables that leave
  # whole stand differently under their removal: the cascade mints
  # no column mark on them at all, of a column they hold or lack alike.
  old <- .ssi_cascade_ds()
  old$infectious_agent_detection_rate_per_agent_table[
    c("q1", "n_total_only")] <- NULL
  old$infectious_agent_resistance_rate_table$tested_ci_lower <- NULL
  old <- withhold_cells(old, "ssi_rate_table", keys = .ssi_overall_key)
  marks <- old$withheld[
    old$withheld$table == "infectious_agent_detection_rate_per_agent_table", ]

  expect_false(any(c("q1", "n_total_only") %in% marks$part))
  expect_true(all(c("n", "q2", "quartile_departments") %in% marks$part))
  # No column mark of a column the stored table holds or lacks: the
  # whole-table cell covers them all.
  for (slot in c(.species_slot, "infectious_agent_resistance_rate_table",
                 "infectious_agent_resistance_rate_ontology_table"))
    expect_identical(unique(old$withheld$part[old$withheld$table == slot]),
                     neoipcr:::.withheld_removed_row_part,
                     label = paste0("the parts recorded of `", slot, "`"))
})

test_that("the cascade removes no whole row of a stored table without its key column", {
  # A table stored before `node_id` joined the edition can only be named by
  # the group; without the skip the row target's key would lose its absent
  # element, collapse to the group alone, and remove every row of that
  # group, not the rows standing on SSI detections alone. The column marks
  # go through, and a row beside detections of the other types keeps its
  # figures.
  ds <- .ssi_cascade_ssi_agent_ds()
  slot_tbl <- .groups_slot
  before_figures <- ds[[slot_tbl]]
  row_keeps <- which(before_figures$n_bsi > 0L)
  expect_gt(length(row_keeps), 0L,
            label = "the fixture holds rows with detections of other types")
  ds[[slot_tbl]]$node_id <- NULL

  withheld <- withhold_cells(ds, "ssi_rate_table", keys = .ssi_overall_key)
  marks <- withheld$withheld[withheld$withheld$table == slot_tbl, ]
  expect_false(any(marks$part %in% c("", neoipcr:::.withheld_removed_row_part)),
               label = paste0("no whole-row and no removed-row mark of the ",
                              "table without `node_id`"))
  expect_true("n_ssi" %in% marks$part,
              label = paste0("the SSI column of the table without `node_id` ",
                             "is marked, so the skip is not the table's silence"))
  after <- withheld[[slot_tbl]]
  expect_equal(unname(unlist(after[row_keeps, "n_bsi"])),
               unname(unlist(before_figures[row_keeps, "n_bsi"])))
})

test_that("marking the overall cell twice leaves one set of cascade marks", {
  ref <- .ssi_cascade_ds()

  once <- withhold_cells(ref, "ssi_rate_table", keys = .ssi_overall_key)
  twice <- withhold_cells(once, "ssi_rate_table", keys = .ssi_overall_key)

  cascade_cells <- function(index) {
    other <- index[index$table != "ssi_rate_table", ]
    unique(other$cell)
  }
  expect_gte(length(cascade_cells(once$withheld)), 1L)
  expect_setequal(cascade_cells(twice$withheld), cascade_cells(once$withheld))
  # A fresh set of marks beside the old ones would keep the cell sets equal
  # and double the index rows: the rows themselves stay single.
  expect_identical(
    nrow(twice$withheld[twice$withheld$table != "ssi_rate_table", ]),
    nrow(once$withheld[once$withheld$table != "ssi_rate_table", ]),
    label = "the second pass adds no cascade mark of any kind")
  # The SSI table's own overall row records a fresh cell each time, as any
  # repeated `withhold_cells()` does; the cascade adds none of its own.
  ssi_cells <- function(index) unique(index$cell[
    index$table == "ssi_rate_table"])
  expect_identical(length(ssi_cells(once$withheld)), 1L)
  expect_identical(length(ssi_cells(twice$withheld)), 2L)

  # With rows taken out, the second pass sees tables the first pass already
  # emptied of them: a removed row stands nowhere to be marked again, and
  # the removed-row marks stay single.
  agent_once <- withhold_cells(.ssi_cascade_ssi_agent_ds(), "ssi_rate_table",
                               keys = .ssi_overall_key)
  agent_twice <- withhold_cells(agent_once, "ssi_rate_table",
                                keys = .ssi_overall_key)
  removed_cells <- function(index) unique(index$cell[
    index$part == neoipcr:::.withheld_removed_row_part])
  expect_gte(length(removed_cells(agent_once$withheld)), 1L)
  expect_setequal(removed_cells(agent_twice$withheld),
                  removed_cells(agent_once$withheld))
  expect_identical(
    sum(agent_twice$withheld$part == neoipcr:::.withheld_removed_row_part),
    sum(agent_once$withheld$part == neoipcr:::.withheld_removed_row_part),
    label = "the second pass mints no duplicate removed-row marks")
})

# The cascade off the built-in minimum cell: the reference edition suppresses
# its own overall row when the cell stands below the §13.10.4 minimum, and the
# carriage of `calculate_reference_data()` runs every suppressed cell through
# `withhold_cells()`. No hand mark is set here: this is the figures going with
# the overall row the minimum itself withheld, which a hand-marked cell cannot
# pin because there the suppression never ran.
test_that("the minimum cell's withheld overall row takes the SSI figures with it", {
  fixture <- function() make_ssi_min_ds(
    code = rep("PAK.FC.AA", 5L), department = rep(1L, 5L),
    ssi_cases = c(1L, 2L))
  expect_no_warning(
    ref <- calculate_reference_data(fixture(), use_cache = FALSE),
    class = "neoipcr_withheld_no_row")
  # The edition that prints unsuppressed carries the same three tables: each
  # SSI row the cascade blanks below holds a value there, so no blank in
  # `ref` can rest on a cell the fixture left empty.
  dep <- calculate_department_data(fixture(), use_cache = FALSE)
  expect_identical(dep$n_infections$total[dep$n_infections$inf_type == "ssi"],
                   2L)
  dep_per_inf_type <- dep$infectious_agent_detection_rate_per_inf_type_table
  expect_false(is.na(dep_per_inf_type$total[
    as.character(dep_per_inf_type$inf) == "ssi"]))
  dep_secondary <- dep$secondary_bsi_rate_table
  expect_false(is.na(dep_secondary$total_n[
    as.character(dep_secondary$event_type_key) == "ssi"]))
  expect_false(is.na(dep_secondary$followup_n[
    as.character(dep_secondary$event_type_key) == "ssi"]))

  # The minimum withheld the overall row, and that mark set the cascade off:
  expect_true(neoipcr:::withheld_is_withheld(
    ref$withheld, "ssi_rate_table", keys = .ssi_overall_key))
  # Under its own full key: the query above would likewise pass on an unkeyed
  # whole-table mark, and the minimum withholds one row, not the table.
  idx <- ref$withheld
  expect_true(any(idx$table == "ssi_rate_table" &
                    idx$key_column == "row_kind" &
                    idx$key_value == "overall"))
  cascade_targets <- list(
    list(table = "infectious_agent_detection_rate_per_inf_type_table",
         keys = c(inf = "ssi")),
    list(table = "secondary_bsi_rate_table", keys = c(event_type_key = "ssi")),
    list(table = "n_infections", keys = c(inf_type = "ssi")),
    list(table = "n_infections", keys = c(inf_type = "overall")))
  for (target in cascade_targets)
    expect_true(
      neoipcr:::withheld_is_withheld(ref$withheld, target$table,
                                     keys = target$keys),
      label = paste0("the index marks `", target$table,
                     "` over the withheld overall row"))

  # The figures the cascade covers stand blank in the stored dataset. Each
  # table's row set is pinned before its kept rows are read, so no standing
  # check below rests on an empty selection. The two editions print the
  # standing figures their own way (the reference tables carry the quartile
  # columns the dataset edition lacks), so they are read from the stored
  # dataset itself, never across editions.
  counts <- ref$n_infections
  gone <- counts$inf_type %in% c("ssi", "overall")
  expect_identical(as.character(counts$inf_type),
                   c("overall", "bsi", "nec", "hap", "ssi"))
  expect_true(all(is.na(unlist(counts[gone, setdiff(names(counts), "inf_type")]))))
  expect_identical(counts$total[!gone], rep(0L, 3L))
  expect_false(any(is.na(unlist(counts[!gone, setdiff(names(counts), "inf_type")]))))

  per_inf_type <- ref$infectious_agent_detection_rate_per_inf_type_table
  pt_ssi <- as.character(per_inf_type$inf) == "ssi"
  expect_identical(as.character(per_inf_type$inf)[!pt_ssi], c("bsi", "hap"))
  expect_true(all(is.na(unlist(
    per_inf_type[pt_ssi, setdiff(names(per_inf_type), "inf")]))))
  expect_false(any(is.na(per_inf_type$n[!pt_ssi])))
  expect_false(any(is.na(per_inf_type$total[!pt_ssi])))

  secondary <- ref$secondary_bsi_rate_table
  sec_ssi <- as.character(secondary$event_type_key) == "ssi"
  expect_identical(as.character(secondary$event_type_key)[!sec_ssi],
                   c("nec", "hap"))
  expect_true(all(is.na(unlist(secondary[
    sec_ssi, setdiff(names(secondary), "event_type_key")]))))
  expect_false(any(is.na(secondary$total_n[!sec_ssi])))
  expect_false(any(is.na(secondary$followup_n[!sec_ssi])))

  # The marks stay within the cascade's own slots: the four SSI-row
  # coordinates come with the marks of the tables that count detections of
  # every infection type, the six whole-table removals go with the overall
  # cell, no mark of a resistance category stands beside them, every
  # contributors entry of the detection table that stays is marked with
  # it, and the set of marked tables is exactly the SSI rate table, the ten
  # slots the cascade reaches, the contributors frame, and the operations of the
  # 1 department with their 3 totals, which are withheld by a rule of their own
  # (§13.9.3) — nothing else in the dataset carries a coordinate.
  expect_identical(sum(idx$table == "n_infections"), 2L)
  expect_identical(sum(idx$table == "secondary_bsi_rate_table"), 1L)
  expect_false(any(idx$key_column %in% "abr" & idx$key_value %in%
                     c("3gcr", "car", "cor", "mrsa", "vre")))
  expect_identical(sum(idx$table ==
                          "infectious_agent_detection_rate_per_inf_type_table"),
                   1L)
  expect_setequal(unique(idx$table), c(
    "ssi_rate_table", "n_infections", "secondary_bsi_rate_table",
    "infectious_agent_detection_rate_per_inf_type_table",
    .groups_slot, .whole_slots, "table_contributors",
    "surgery_rate_table", "n_surgical_departments", "n_surgical_patients",
    "n_surgical_procedures"))
  # The surgery counts carry no SSI: in 3 departments with too few procedures for
  # the SSI rate, they print entire beside its withheld overall row.
  few <- calculate_reference_data(
    make_ssi_min_ds(code = rep("PAK.FC.AA", 5L), department = c(1:3, 1:2),
                    ssi_cases = c(1L, 2L)), use_cache = FALSE)
  expect_true(neoipcr:::withheld_is_withheld(
    few$withheld, "ssi_rate_table", keys = .ssi_overall_key))
  overall <- few$surgery_rate_table
  overall <- overall[overall$pro_cat == "overall", ]
  expect_identical(overall$n_operations, 5L)
  expect_false(any(is.na(unlist(
    overall[c("n_patients", "n_patients_operated", "n_operations")]))))
})

# The build orders the detection tables' rows by the rate over every infection
# type; that order survives the blanking, so a row keeps the place a rate won
# before the marks took the rate. Where the marks leave every all-types rate of
# a table blank, nothing printed tells one order from another, and the two
# editions may not print these tables differently. The tables' order must
# follow what stands printed — the standing figures after the marks, the label
# where none stands — and the benchmark's rows, which follow the reference's
# stored order, with them.
# The measures that carry the swapped counts, with the flags qualifying them,
# which the marks withhold column-wide: the all-types block and the BSI block;
# only the unmarked editions print the exchange. What stands besides the
# withheld figures must equal between the two editions row by row, so any
# tables' difference below is the row order alone.
.swapped_marked_columns <- c(.ssi_alltypes_columns, "design_effect",
                             "n_bsi", "total_bsi", "pooled_bsi",
                             "ci_lower_bsi", "ci_upper_bsi",
                             "no_interval_bsi", "few_departments_bsi",
                             "sparse_data_bsi",
                             "df_low_bsi", "few_patients_bsi",
                             "n_contributing_patients_bsi")

test_that("marks blanking every rate of the detection tables leave no edition's own order on them", {
  # Two editions whose BSI detections differ — the first sepsis grows
  # Escherichia coli where the other grows Klebsiella pneumoniae, and the
  # third grows Staphylococcus aureus where the other grows Escherichia coli —
  # with the measures that carry the exchange withheld column-wide. Their
  # tables stand in the order their all-types rates won at the build; the
  # marks leave those rates blank everywhere, and every figure that stands
  # then reads alike between the two editions. What may still differ is the
  # row order alone: the blanked tables keep the places the blanked rates won,
  # so the two editions print the same figures in different orders. With the
  # order following what stands, both editions re-read the same order, because
  # nothing printed tells the two apart.
  base <- calculate_reference_data(make_ssi_cascade_calc_ds(),
                                   use_cache = FALSE)
  swap <- calculate_reference_data(make_ssi_cascade_bsi_swap_calc_ds(),
                                   use_cache = FALSE)
  slots <- c("infectious_agent_detection_rate_per_agent_table",
             "infectious_agent_detection_rate_per_agent_ontology_table")
  # The unwithheld editions really differ, order included, where the
  # exchange reaches.
  onto_slot <- "infectious_agent_detection_rate_per_agent_ontology_table"
  kp <- function(tbl) as.character(tbl$group) == "Klebsiella pneumoniae"
  ec <- function(tbl) as.character(tbl$group) == "Escherichia coli"
  expect_false(isTRUE(all.equal(as.data.frame(base[[onto_slot]]),
                                as.data.frame(swap[[onto_slot]]))),
               label = "the unwithheld editions differ in the ontology table")
  expect_true(sum(kp(base[[onto_slot]])) > 0L && sum(ec(base[[onto_slot]])) > 0L,
              label = "the ontology table holds a row for each sibling")
  # In the base edition the two siblings tie at two detections over every
  # type; in the swapped one the exchange lifts Klebsiella pneumoniae above
  # the tie — the order the build read from a figure the marks will blank.
  expect_identical(base[[onto_slot]]$pooled[kp(base[[onto_slot]])],
                   base[[onto_slot]]$pooled[ec(base[[onto_slot]])],
                   label = "the base edition prints the siblings tied")
  expect_gt(swap[[onto_slot]]$pooled[kp(swap[[onto_slot]])],
            swap[[onto_slot]]$pooled[ec(swap[[onto_slot]])],
            label = "the swapped edition prints Klebsiella pneumoniae ahead")

  mark <- function(ds) {
    for (slot in slots)
      for (column in .swapped_marked_columns)
        if (column %in% names(ds[[slot]]))
          ds <- withhold_cells(ds, slot, part = column)
    ds
  }
  a <- mark(base)
  b <- mark(swap)
  expect_error(neoipcr:::check_neoipcr_rep_ds(a), NA)
  expect_error(neoipcr:::check_neoipcr_rep_ds(b), NA)
  # The marks took the same coordinates in both editions, so the equal-index
  # comparison below reads the tables' shape, not a difference in what was
  # withheld.
  expect_identical(a$withheld, b$withheld)
  for (slot in slots) {
    ta <- a[[slot]]
    tb <- b[[slot]]
    # Same rows, so a realigned read of every column is equal: what may still
    # differ below is the order.
    expect_identical(nrow(ta), nrow(tb))
    expect_equal(as.data.frame(.by_row_key(ta)),
                 as.data.frame(.by_row_key(tb)))
    # Every all-types rate of the table stands blanked, so the rows must
    # re-read the same order in both editions: the tables read identical,
    # order included.
    expect_identical(ta, tb,
                     label = paste0("`", slot, "` reads identical, order ",
                                    "included, between the two marked editions"))
  }
})

test_that("two editions whose withheld SSIs grew different sibling agents print identical detection tables and benchmarks", {
  # Two reference editions alike but for the agents their SSIs grew —
  # *S. aureus* in both SSIs of the one, and in the other *K. pneumoniae* and
  # *E. coli* — each with the overall SSI cell withheld. The cascade blanks the
  # all-types figures of every row and withholds the SSI detections of these
  # agents apart, so what stands prints alike; the detection tables, and the
  # benchmark joined against them, must read identical, order included. The
  # benchmark orders the joined rows as the reference stores them, so its rows
  # follow whatever order the reference tables carry.
  own <- calculate_department_data(make_ssi_cascade_calc_ds(),
                                   use_cache = FALSE)
  raw_a <- calculate_reference_data(
    make_ssi_cascade_ssi_swap_calc_ds(ssi_agents = c(934L, 934L)),
    use_cache = FALSE)
  raw_b <- .ssi_cascade_reference("make_ssi_cascade_ssi_swap_calc_ds")
  a <- withhold_cells(raw_a, "ssi_rate_table", keys = .ssi_overall_key)
  b <- withhold_cells(raw_b, "ssi_rate_table", keys = .ssi_overall_key)
  slots <- c(.groups_slot, .species_slot)

  # The unwithheld editions really differ where the claim says they do: the
  # group whose agents grew the withheld SSIs leads by its all-types rate.
  siblings <- function(raw) {
    nodes <- raw[[.groups_slot]]$node_id
    nodes[nodes %in% c("enterobacterales", "gram-positive-cocci")]
  }
  expect_identical(siblings(raw_a), c("gram-positive-cocci", "enterobacterales"))
  expect_identical(siblings(raw_b), c("enterobacterales", "gram-positive-cocci"))

  # The cascade took the same coordinates in both editions: the tables below
  # differ, if at all, only in the order their rows stand in.
  expect_identical(a$withheld, b$withheld)
  for (slot in slots) {
    ta <- a[[slot]]
    tb <- b[[slot]]
    expect_identical(nrow(ta), nrow(tb))
    expect_equal(as.data.frame(.by_row_key(ta)),
                 as.data.frame(.by_row_key(tb)))
    expect_identical(ta, tb,
                     label = paste0("`", slot, "` reads identical, order ",
                                    "included, between the two withheld editions"))
  }

  # The benchmark joined against the two withheld references: the joined rows
  # of the detection tables follow the reference's stored order, so the same
  # tables must read identical, order included, against the same department.
  merged_a <- get_benchmark_data(own = own, ref = a)
  merged_b <- get_benchmark_data(own = own, ref = b)
  for (slot in slots) {
    ma <- merged_a[[slot]]
    mb <- merged_b[[slot]]
    expect_identical(nrow(ma), nrow(mb),
                     label = paste0("the benchmark joins `", slot,
                                    "` with the same rows from both references"))
    expect_identical(as.character(ma$node_id), as.character(mb$node_id),
                     label = paste0("the benchmark's rows of `", slot,
                                    "` stand in the same order against both ",
                                    "references: the join reads the reference's ",
                                    "stored order"))
    expect_identical(as.data.frame(ma), as.data.frame(mb))
  }
})

test_that("withholding the overall SSI cell withholds every contributors entry", {
  # Two editions alike but for the third department's superficial SSI, which
  # grows Pseudomonas aeruginosa in the second alone and grows nothing in the
  # first. The take removes the grown agent's row and its clade of SSI-only
  # ancestors, so every printed table reads alike between the withheld
  # editions, order included. What could still tell the editions apart was the
  # contributors entries over both detection tables: they count the
  # departments and patients of the confirmed infections — the withheld SSI's
  # among them — and the take and the column marks reached none of them by
  # row. The cascade therefore withholds every entry of the two detection
  # tables with the overall cell (§13.1.6): an entry of a standing detection
  # row leaves with the table's withheld denominator, not because its row is
  # withheld; the whole-table entries of the per-infection-type and
  # secondary-BSI tables, which count over every infection type, go with them.
  base_raw <- calculate_reference_data(make_ssi_cascade_contrib_calc_ds(),
                                       use_cache = FALSE)
  grown_raw <- calculate_reference_data(make_ssi_cascade_contrib_grown_calc_ds(),
                                        use_cache = FALSE)
  a <- withhold_cells(base_raw, "ssi_rate_table", keys = .ssi_overall_key)
  b <- withhold_cells(grown_raw, "ssi_rate_table", keys = .ssi_overall_key)
  entry <- function(ds, tbl, row = NA_character_) {
    tc <- ds$table_contributors
    hit <- tc$table == tbl & is.na(tc$abr) &
      (if (is.na(row)) is.na(tc$row) else !is.na(tc$row) & tc$row == row)
    expect_identical(sum(hit), 1L,
                     label = paste0("the contributors slot holds one entry of `",
                                    tbl, "` standing alone"))
    c(n_departments = tc$n_departments[hit],
      n_patients = tc$n_patients[hit])
  }
  # The unwithheld editions really differ where the claim says: the grown
  # edition's third department counts among the confirmed infections here.
  expect_identical(entry(base_raw, "infectious_agent_detection_rate_per_agent_table"),
                   c(n_departments = 6L, n_patients = 6L),
                   label = "the edition without the grown SSI counts six departments")
  expect_identical(entry(grown_raw, "infectious_agent_detection_rate_per_agent_table"),
                   c(n_departments = 9L, n_patients = 9L),
                   label = "the grown edition counts the SSI's departments")
  # What the take leaves prints alike between the withheld editions: the only
  # difference below the entries is one the cascade could leave standing.
  for (slot in c("infectious_agent_detection_rate_per_agent_table",
                 "infectious_agent_detection_rate_per_agent_ontology_table",
                 "infectious_agent_detection_rate_per_inf_type_table",
                 "secondary_bsi_rate_table"))
    expect_identical(a[[slot]], b[[slot]],
                     label = paste0("`", slot,
                                    "` reads identical between the two ",
                                    "withheld editions"))
  # The whole contributors frame: every entry the withheld SSI's department
  # could tell apart is gone — the entries of the two detection tables blank
  # with the withheld denominator, the entries of the taken rows removed with
  # their rows. The frame's row order follows the order the calculation built
  # it in, which the taken clade still tells apart between the two editions
  # before the marks; compared entry for entry, the withheld frames are
  # identical, and every entry of the two detection tables stands blank.
  norm_frame <- function(tc) {
    r <- tc[order(tc$table, tc$abr, tc$row, na.last = TRUE), ]
    rownames(r) <- NULL
    r
  }
  expect_identical(norm_frame(a$table_contributors),
                   norm_frame(b$table_contributors),
                   label = paste("the contributors frames read identical,",
                                 "entry for entry, between the withheld editions"))
  det_slots <- c("infectious_agent_detection_rate_per_agent_table",
                 "infectious_agent_detection_rate_per_agent_ontology_table")
  for (ds in list(a, b)) {
    tc <- ds$table_contributors
    det <- tc[!is.na(tc$table) & tc$table %in% det_slots, ]
    expect_true(nrow(det) > 0L && all(is.na(det$n_departments)) &&
                  all(is.na(det$n_patients)),
                label = "no entry of the detection tables keeps a figure here")
  }
  expect_error(neoipcr:::check_neoipcr_rep_ds(a), NA)
  expect_error(neoipcr:::check_neoipcr_rep_ds(b), NA)
})

test_that("the overall cell withholds the whole-table entries of the per-infection-type and secondary-BSI tables", {
  # Two editions whose only difference is a superficial SSI of a third
  # department that grew an infectious agent, beside a BSI of department 1 and
  # a tested HAP of department 2. The whole-table entries of the
  # per-infection-type and secondary-BSI tables count over every infection
  # type, this SSI among them, and the editions differ in them while nothing
  # withholds: six departments against nine, and three against six. With the
  # overall SSI cell withheld these entries read alike between any two
  # editions of their own making, yet each states how many departments stand
  # behind the blanked tables — the give-back the cascade owes the cell — and
  # it withholds them as marks beside it, while the keyed entries of those two
  # tables read per row and stand.
  base_raw <- calculate_reference_data(make_ssi_cascade_type_pair_calc_ds(),
                                       use_cache = FALSE)
  ssi_raw <- calculate_reference_data(make_ssi_cascade_type_pair_ssi_calc_ds(),
                                      use_cache = FALSE)
  a <- withhold_cells(base_raw, "ssi_rate_table", keys = .ssi_overall_key)
  b <- withhold_cells(ssi_raw, "ssi_rate_table", keys = .ssi_overall_key)
  entry <- function(ds, tbl, row = NULL) {
    tc <- ds$table_contributors
    hit <- tc$table == tbl & is.na(tc$abr) &
      (if (is.null(row)) is.na(tc$row) else !is.na(tc$row) & tc$row == row)
    expect_identical(sum(hit), 1L,
                     label = paste0("the contributors slot holds one entry of `",
                                    tbl,
                                    if (is.null(row)) "` standing alone"
                                    else paste0("` for row `", row, "`")))
    c(n_departments = tc$n_departments[hit],
      n_patients = tc$n_patients[hit])
  }
  per_inf_type <- "infectious_agent_detection_rate_per_inf_type_table"
  sec_bsi <- "secondary_bsi_rate_table"
  # The unwithheld editions differ where the withheld cell would hide it.
  expect_identical(entry(base_raw, per_inf_type),
                   c(n_departments = 6L, n_patients = 6L),
                   label = paste("without the SSI the per-infection-type",
                                 "table's whole entry counts six departments"))
  expect_identical(entry(ssi_raw, per_inf_type),
                   c(n_departments = 9L, n_patients = 9L),
                   label = paste("the SSI's departments stand in the",
                                 "per-infection-type table's whole entry"))
  expect_identical(entry(base_raw, sec_bsi),
                   c(n_departments = 3L, n_patients = 3L),
                   label = paste("without the SSI the secondary-BSI table's",
                                 "whole entry counts three departments"))
  expect_identical(entry(ssi_raw, sec_bsi),
                   c(n_departments = 6L, n_patients = 6L),
                   label = paste("the SSI's departments stand in the",
                                 "secondary-BSI table's whole entry"))
  # Withheld, both whole entries stand blank in both editions.
  for (ds in list(a, b)) {
    tc <- ds$table_contributors
    held <- tc$table %in% c(per_inf_type, sec_bsi) &
      is.na(tc$abr) & is.na(tc$row)
    expect_identical(sum(held), 2L,
                     label = "both whole-table entries stand in the frame")
    expect_true(all(is.na(tc$n_departments[held])) &&
                  all(is.na(tc$n_patients[held])),
                label = paste("no whole-table entry of the two tables keeps",
                              "a figure once the overall cell stands withheld"))
  }
  # The keyed entries of those two tables read per row: the withheld SSI
  # stands in no row of theirs, and these entries keep their figures.
  for (ds in list(a, b))
    for (row in c("bsi", "hap"))
      expect_identical(entry(ds, per_inf_type, row = row),
                       c(n_departments = 3L, n_patients = 3L),
                       label = paste0("the keyed `", row,
                                      "` entry stands beside the withheld cell"))
  expect_error(neoipcr:::check_neoipcr_rep_ds(a), NA)
  expect_error(neoipcr:::check_neoipcr_rep_ds(b), NA)
})

test_that("a table whose rates are withheld re-reads the tree whole, parent before child, residual last", {
  # The edition where a NEC grows the genus-level *Shigella* code and an HAP
  # grows *Shigella sonnei*: the full-ontology table prints the genus row, the
  # species row, and the genus' residual row, which counts the detections
  # recorded at the genus itself. With its rates withheld, by a mark of the
  # column or, over the reporting groups, by the withheld overall SSI cell, every
  # row of the catalogue trees re-reads its place by label. A re-read that sorted the table flat would scatter a moved genus
  # from its two rows and lose the residual row's place behind its rated
  # siblings; the order pinned here is the tree's: parents behind, subtrees in
  # one piece, siblings by label, and the residual row last among its
  # siblings, as the build's comparator lays it out.
  ref <- .ssi_cascade_residual_ds()
  onto <- ref[["infectious_agent_detection_rate_per_agent_ontology_table"]]
  nid <- as.character(onto$node_id)
  shig <- "LPSN|genus/shigella"
  residual <- "LPSN|genus/shigella~n.o.s."
  expect_identical(sum(nid == shig, na.rm = TRUE), 1L)
  expect_identical(sum(nid == residual, na.rm = TRUE), 1L,
                   label = "the genus' residual row prints beside its species")
  expect_false(is.na(onto$pooled[match(residual, nid)]),
               label = "the residual row holds a rate before the mark")
  w <- withhold_cells(ref, "ssi_rate_table", keys = .ssi_overall_key)
  .expect_agent_tree_order(w[[.groups_slot]], .groups_slot)
  onto_w <- withhold_cells(ref, .species_slot, part = "pooled")[[.species_slot]]
  .expect_agent_tree_order(onto_w, .species_slot)
  expect_true(is.na(onto_w$pooled[match(shig, as.character(onto_w$node_id))]),
              label = "the genus row reads no rate under the mark")
  kids <- onto_w[which(as.character(onto_w$parent_id) == shig), ]
  expect_identical(as.character(kids$node_id),
                   c("LPSN|species/shigella-sonnei", residual),
                   label = "the species row stands first and the residual row last")
  expect_identical(as.character(kids$group[[2]]), "Shigella n.o.s.")
  genera <- c("LPSN|genus/escherichia", "LPSN|genus/klebsiella", shig)
  gpos <- match(genera, as.character(onto_w$node_id))
  expect_true(all(diff(gpos) > 0L),
              label = "with every rate blanked, the genera stand by label")
})

test_that("a withheld pooled rate sinks its row behind its rated siblings", {
  # The cascade is not the only mark that blanks a rate: a part-mark of the
  # `pooled` figure does it to one row, and the rows re-read. The withheld row
  # must not keep the place its rate won, and the comparator must not read the
  # missing rate as an extreme value that floats the row above the rated ones:
  # it stands after every sibling that prints a rate. The enterobacteria's two
  # genera stand rated alike before the mark; the mark then blanks the pooled
  # rate of the one that stands first and removes it from the comparison, so
  # what the run pins is the sinking: the row comes behind the sibling left
  # rated, and its subtree follows it.
  ref <- .ssi_cascade_ds()
  slot <- "infectious_agent_detection_rate_per_agent_ontology_table"
  genera <- c("LPSN|genus/escherichia", "LPSN|genus/klebsiella")
  raw <- ref[[slot]]
  raw_ids <- as.character(raw$node_id)
  expect_false(any(is.na(raw$pooled[match(genera, raw_ids)])),
               label = "both genus rows hold a rate before the mark")
  first <- genera[[which.min(match(genera, raw_ids))]]
  second <- genera[[which.max(match(genera, raw_ids))]]
  first_group <- as.character(raw$group[match(first, raw_ids)])
  w <- withhold_cells(ref, slot, part = "pooled",
                      keys = c(node_id = first, group = first_group))
  tbl <- w[[slot]]
  ids <- as.character(tbl$node_id)
  pos_first <- match(first, ids)
  pos_second <- match(second, ids)
  expect_true(is.na(tbl$pooled[pos_first]))
  expect_false(is.na(tbl$pooled[pos_second]))
  sib_idx <- which(as.character(tbl$parent_id) ==
                     as.character(raw$parent_id[match(first, raw_ids)]))
  expect_gt(length(sib_idx), 1L,
            label = "the two genera are siblings in the fixture's tree")
  rated_sibs <- sib_idx[!is.na(tbl$pooled[sib_idx])]
  expect_true(all(rated_sibs < pos_first),
              label = "every rated sibling stands before the withheld row")
  expect_true(pos_second < pos_first,
              label = "the withheld genus now stands behind the other genus")
  expect_true(match("LPSN|genus/escherichia", ids) <
                match("LPSN|species/escherichia-coli", ids),
              label = "every genus still stands before its species")
})

test_that("the contributors entries of the taken rows leave with them", {
  # The take removes SSI-only rows from the detection table over the reporting
  # groups, and every row from the one over the full ontology. The cascade
  # withholds every entry of the table that stays with the overall cell, but the
  # taken rows' entries leave differently from the standing ones: those come
  # down blank and stay printed, these leave as rows (§13.1.6) — an entry
  # printed for a row that no longer prints would count a contribution no
  # figure rests on, and the index would name an entry no table still holds.
  # The assertion below pins the absence, which the blanking of the rest does
  # not give.
  ref <- .ssi_cascade_ssi_agent_ds()
  w <- withhold_cells(ref, "ssi_rate_table", keys = .ssi_overall_key)
  for (slot in c(.groups_slot, .species_slot)) {
    taken <- setdiff(stats::na.omit(as.character(ref[[slot]]$node_id)),
                     as.character(w[[slot]]$node_id))
    expect_gt(length(taken), 0L,
              label = paste0(slot, ": the take removes rows"))
    tc_raw <- ref$table_contributors
    tc_new <- w$table_contributors
    standing <- tc_raw$row[tc_raw$table == slot & !is.na(tc_raw$row)]
    expect_true(all(taken %in% standing),
                label = paste0("the unwithheld contributors hold an entry ",
                               "keyed by every taken row of `", slot, "`"))
    gone <- tc_new$row[tc_new$table == slot & tc_new$row %in% taken]
    expect_identical(length(gone), 0L,
                     label = paste0("no entry of `", slot,
                                    "` is keyed by a taken row under the ",
                                    "withheld overall cell"))
  }
})

test_that("the cascade records its removed rows under no keys", {
  # The index travels with the dataset through `write_json()` and
  # `get_benchmark_data()`: a removed-row cell keyed by the row's node names
  # which infectious agent the edition's SSIs alone grew, the very disclosure
  # §13.10.4 exists to prevent. The record of a table the take touched
  # therefore carries no keys — it states that rows left, not which — and a
  # standing row beneath it reads by §13.10.4's own condition, below.
  ref <- .ssi_cascade_ssi_agent_ds()
  w <- withhold_cells(ref, "ssi_rate_table", keys = .ssi_overall_key)
  taken <- .ssi_taken_nodes(ref)$node_id
  expect_gt(length(taken), 0L, label = "the fixture's take removes rows")
  removed <- w$withheld[!is.na(w$withheld$part) &
                          w$withheld$part ==
                            neoipcr:::.withheld_removed_row_part, ]
  expect_false(any(!is.na(removed$key_value) &
                     removed$key_value %in% taken),
               label = "no removed-row cell names a taken node")
  expect_true(all(is.na(removed$key_column)),
              label = "every removed-row record carries no keys")
  expect_setequal(unique(removed$table), c(.groups_slot, .whole_slots))
  # Nor does the index say of a resistance category that few departments found
  # an infectious agent of it, whose detections count the SSIs: the marks that
  # the calculation placed leave with their tables, without a gap in the cells.
  expect_true(any(ref$withheld$key_column == "abr"))
  expect_false(any(w$withheld$key_column %in% "abr" &
                     w$withheld$table %in% .whole_slots))
  expect_identical(unique(w$withheld$cell), seq_len(max(w$withheld$cell)))
  for (slot in c(.groups_slot, .species_slot))
    expect_identical(sum(removed$table == slot), 1L,
                     label = paste0("`", slot,
                                    "`: the take records its removal once"))
})

test_that("two editions whose takes removed different nodes record one index", {
  # Two editions alike but for the agent their second SSI grew: the base
  # edition grew Staphylococcus epidermidis, which stands nowhere else and
  # leaves with the take; the other edition grew Klebsiella pneumoniae, which
  # stands beside its HAP count, so that edition's take never saw an
  # epidermidis row — it had none. The marked tables print identically either
  # way; a keyed index names the epidermidis node in the one edition and not
  # in the other, which is the leak. Under the take's keyless record the two
  # editions' indexes are one.
  raw_a <- .ssi_cascade_ssi_agent_ds()
  raw_b <- .ssi_cascade_ssi_agent_alt_ds()
  a <- withhold_cells(raw_a, "ssi_rate_table", keys = .ssi_overall_key)
  b <- withhold_cells(raw_b, "ssi_rate_table", keys = .ssi_overall_key)
  # The unwithheld editions differ by the nodes of the second SSI's agent:
  # the base edition's coagulase-negative staphylococci and epidermidis rows
  # stand nowhere but in the SSIs, so its take removes them; the other
  # edition never grew that agent and never held those rows.
  missing_in_b <- setdiff(
    as.character(raw_a[["infectious_agent_detection_rate_per_agent_ontology_table"]]$node_id),
    as.character(raw_b[["infectious_agent_detection_rate_per_agent_ontology_table"]]$node_id))
  expect_true(setequal(missing_in_b,
                       c("NeoIPC|63", "LPSN|species/staphylococcus-epidermidis")),
              label = paste0("the unwithheld editions differ by the nodes ",
                             "of the second SSI's agent, which the one ",
                             "take removes and the other never had"))
  for (slot in c("infectious_agent_detection_rate_per_agent_table",
                 "infectious_agent_detection_rate_per_agent_ontology_table"))
    expect_identical(as.data.frame(a[[slot]]), as.data.frame(b[[slot]]),
                     label = paste0("the marked `", slot,
                                    "` print identically, so the index equal ",
                                    "below is not vacuous"))
  expect_identical(a$withheld, b$withheld)
})

test_that("a touched detection table with standing rows passes the check under the keyless record", {
  # The check before serializing read the take's keys against the standing
  # table; the keys are gone, and the standing rows — every node the edition
  # keeps — must now pass under the keyless record. They do, and a row put
  # back with its SSI columns blanked, as the cascade would leave them, is
  # still refused: its counts of the other types stand recorded at 0, which
  # states an SSI by standing at all.
  ref <- .ssi_cascade_ssi_agent_ds()
  w <- withhold_cells(ref, "ssi_rate_table", keys = .ssi_overall_key)
  removed <- w$withheld[!is.na(w$withheld$part) &
                          w$withheld$part ==
                            neoipcr:::.withheld_removed_row_part, ]
  expect_true(all(is.na(removed$key_column)),
              label = "the records the check must read carry no keys")
  expect_error(neoipcr:::check_neoipcr_rep_ds(w), NA)
  slot <- .groups_slot
  taken <- .ssi_taken_nodes(ref)
  row <- which(as.character(ref[[slot]]$node_id) == taken$node_id[1])
  back <- ref[[slot]][row, ]
  for (column in c("n_ssi", "total_ssi", "pooled_ssi", "ci_lower_ssi",
                   "ci_upper_ssi"))
    back[[column]] <- NA
  broken <- w
  broken[[slot]] <- dplyr::bind_rows(broken[[slot]], back)
  expect_error(neoipcr:::check_neoipcr_rep_ds(broken),
               class = "neoipcr_withheld_value")
})

test_that("the check reads the take from the standing rows of a touched table", {
  # §13.10.4's own condition, re-read from the table as it stands: no row of
  # a touched table may hold its other types' counts all recorded at 0,
  # whatever its SSI count reads. A row put back with invented counts of the
  # other types passes: the check guards against a mistake of the package's
  # own code, not against somebody who forges a file, which is said at the
  # check. An unrecorded count is not a recorded zero, so a row with a count
  # missing or nonzero stands.
  slot <- "infectious_agent_detection_rate_per_agent_table"
  index <- withheld_mark(table = slot,
                        part = neoipcr:::.withheld_removed_row_part)
  touched <- function(n_ssi, n_bsi, n_hap, n_nec, node_id = "n1", needed = NULL)
    list(
      metadata = list(infectious_agent_minimum_departments = needed),
      withheld = index,
      infectious_agent_detection_rate_per_agent_table = tibble::tibble(
        node_id = node_id, group = "g1", n_ssi = n_ssi, n_bsi = n_bsi,
        n_hap = n_hap, n_nec = n_nec))
  expect_error(neoipcr:::.assert_withheld_cells_blank(touched(2, 0, 0, 0)),
               class = "neoipcr_withheld_value")
  expect_error(neoipcr:::.assert_withheld_cells_blank(touched(NA, 0, 0, 0)),
               class = "neoipcr_withheld_value")
  expect_error(neoipcr:::.assert_withheld_cells_blank(touched(2, 1, 0, 0)),
               NA)
  expect_error(neoipcr:::.assert_withheld_cells_blank(touched(2, 0, NA, 0)),
               NA)
  expect_error(neoipcr:::.assert_withheld_cells_blank(touched(2, 0, 5, 0)),
               NA)
  # Where the metadata say that a row needs 3 departments, so many detections of
  # the other types; and never a row that stands for those not shown.
  expect_error(neoipcr:::.assert_withheld_cells_blank(
    touched(NA, 1, 1, 0, needed = 3L)), class = "neoipcr_withheld_value")
  expect_error(neoipcr:::.assert_withheld_cells_blank(
    touched(NA, 1, 1, 1, needed = 3L)), NA)
  expect_error(neoipcr:::.assert_withheld_cells_blank(
    touched(NA, NA, NA, NA, node_id = "bacteria~not_shown", needed = 3L)),
    class = "neoipcr_withheld_value")
})

test_that("a benchmark reads a node the take removed and one the reference never had alike", {
  # The reference side of a row that the reference lacks stays empty, whether
  # the take removed the row or the reference never had it. The withheld index
  # records no difference either: its keyless removal stands on every cascade,
  # whether or not a row left. The staphylococci are the agents of one SSI in
  # the first edition and of no infection in the second.
  own <- calculate_department_data(make_ssi_cascade_ssi_agent_calc_ds(),
                                   use_cache = FALSE)
  raw <- list(taken = .ssi_cascade_ssi_agent_alt_ds(),
              never = .ssi_cascade_reference(
                "make_ssi_cascade_shared_agent_calc_ds"))
  nodes <- c("gram_reaction|positive", "gram-positive-cocci")
  expect_setequal(.ssi_taken_nodes(raw$taken)$node_id, nodes)
  expect_false(any(nodes %in% raw$never[[.groups_slot]]$node_id))
  merged <- lapply(raw, \(ref) get_benchmark_data(
    own = own,
    ref = withhold_cells(ref, "ssi_rate_table",
                         keys = .ssi_overall_key))[[.groups_slot]])
  for (tbl in merged) {
    ref_columns <- names(tbl)[endsWith(names(tbl), "_ref")]
    expect_gt(length(ref_columns), 0L)
    lacking <- tbl[tbl$node_id %in% nodes, ]
    expect_identical(nrow(lacking), 2L)
    expect_true(all(is.na(lacking[ref_columns])),
                label = "the reference side of a row that the reference lacks")
    expect_false(any(is.na(lacking$n_own)),
                 label = "a missing figure of the department")
    # The reference's figures of the other rows stand. A merge that blanked
    # every one would fail here.
    expect_false(any(is.na(tbl$n_bsi_ref[!tbl$node_id %in% nodes])),
                 label = "a missing count of the reference in another row")
  }
  expect_equal(merged$taken, merged$never)
})

test_that("editions whose withheld SSIs grew own agents, shared agents, or none read alike", {
  # Three editions of the same eight other infections, the overall SSI cell
  # withheld in each: the SSIs grew agents of their own, agents the other
  # infections grew as well, or no agent at all. Their published figures,
  # their withheld indices, and the benchmark each answers for the same
  # department must then be the same in every slot but the time of
  # calculation: the removal record of a touched table is the same record
  # whether or not a row left, and the reference side of a row the take removed
  # stays as empty as that of a row the reference never printed. An index
  # carrying the record only where a row left, or the marks of the resistance
  # categories that few departments found, tells the own-agent edition from the
  # others and states what the withheld cell takes away: that some SSI grew an
  # agent no other infection grew.
  own <- calculate_department_data(make_ssi_cascade_ssi_agent_calc_ds(),
                                   use_cache = FALSE)
  withheld_of <- function(fixture) {
    withhold_cells(calculate_reference_data(fixture(), use_cache = FALSE),
                   "ssi_rate_table", keys = .ssi_overall_key)
  }
  editions <- list(
    own = withheld_of(make_ssi_cascade_ssi_agent_calc_ds),
    shared = withheld_of(make_ssi_cascade_shared_agent_calc_ds),
    none = withheld_of(make_ssi_cascade_no_ssi_calc_ds))
  expect_gt(nrow(editions$own$withheld), 0L,
            label = "the own-agent edition withheld its overall SSI cell")
  # Every edition must carry the cascade's own record, the SSI edition's and
  # the no-SSI edition's alike: were the cascade not to run in one of them,
  # its slot equality below would compare editions the cascade never touched
  # and stay green while the rule the test pins goes unexercised.
  removed_records <- vapply(editions, function(ed) {
    idx <- ed$withheld
    sum(idx$table == "infectious_agent_detection_rate_per_agent_table" &
        idx$part == neoipcr:::.withheld_removed_row_part &
        is.na(idx$key_column))
  }, numeric(1))
  expect_true(all(removed_records >= 1),
              label = paste0("every edition carries the cascade's record on the ",
                             "detection table, so the comparison reads cascaded ",
                             "editions, not ones the cascade never touched"))
  for (pair in list(c("own", "shared"), c("own", "none"),
                    c("shared", "none"))) {
    a <- editions[[pair[1]]]
    b <- editions[[pair[2]]]
    slots <- names(a)[names(a) != "metadata"]
    expect_setequal(names(b)[names(b) != "metadata"], slots)
    for (slot in slots)
      expect_equal(a[[slot]], b[[slot]],
                   label = paste0("`", slot, "` of the editions whose SSIs grew ",
                                  pair[1], " and ", pair[2], " agents read alike"))
    # The metadata too, with only the time of calculation taken out: a field
    # of it beside that time that differs between the editions would say the
    # three are not the same surveillance read three ways.
    meta_a <- a$metadata
    meta_b <- b$metadata
    meta_a$calculated <- NULL
    meta_b$calculated <- NULL
    expect_equal(meta_a, meta_b,
                 label = paste0("the metadata of the editions whose SSIs grew ",
                                pair[1], " and ", pair[2],
                                " agents read alike but for the time"))
    # The same department benchmarked against each edition: the department's
    # own figures stand in both merges, and every reference figure — of the
    # rows the take removed, of those the reference never printed, and of
    # those neither describes — reads the same in the two.
    merged_a <- get_benchmark_data(own = own, ref = a)
    merged_b <- get_benchmark_data(own = own, ref = b)
    bench_meta_a <- lapply(merged_a$metadata, function(m) {
      m$calculated <- NULL
      m
    })
    bench_meta_b <- lapply(merged_b$metadata, function(m) {
      m$calculated <- NULL
      m
    })
    expect_equal(bench_meta_a, bench_meta_b,
                 label = paste0("the benchmark metadata of the editions whose ",
                                "SSIs grew ", pair[1], " and ", pair[2],
                                " agents read alike but for the time"))
    bench_slots <- names(merged_a)[names(merged_a) != "metadata"]
    expect_setequal(names(merged_b)[names(merged_b) != "metadata"],
                    bench_slots)
    for (slot in bench_slots)
      expect_equal(merged_a[[slot]], merged_b[[slot]],
                   label = paste0("the benchmark's `", slot, "` reads alike for ",
                                  "the editions whose SSIs grew ", pair[1],
                                  " and ", pair[2], " agents"))
  }
})

test_that("the recorded take absorbs a mark of a row absent from a touched table, and the answer tells absent rows no more apart", {
  # The index no longer tells a row the take removed from one that never
  # stood in the table, and neither can the answer: a whole-row mark of
  # either reads as covered by the table's recorded take, records nothing,
  # and is refused nowhere — the absorption a keyed mark of an absent row
  # already has, carried to the keyless record. It warns with the class
  # every coordinate naming no row carries, worded alike for both rows, so
  # the warning cannot tell a mistyped key from a taken row either.
  raw_b <- .ssi_cascade_ssi_agent_alt_ds()
  ref_b <- withhold_cells(raw_b, "ssi_rate_table", keys = .ssi_overall_key)
  slot <- .groups_slot
  never_keys <- c(node_id = "yeasts", group = "Yeasts")
  expect_false("yeasts" %in% as.character(raw_b[[slot]]$node_id),
               label = "the edition grew a yeast")
  taken_row <- .ssi_taken_nodes(raw_b)
  taken_keys <- c(node_id = taken_row$node_id[1], group = taken_row$group[1])
  before <- ref_b$withheld
  same <- NULL
  expect_warning(same <- withhold_cells(ref_b, slot, keys = never_keys),
                 class = "neoipcr_withheld_no_row")
  expect_identical(same$withheld, before,
                   label = "the absorbed mark records no new cell")
  expect_equal(neoipcr:::withheld_is_withheld(
                 before, slot, part = "", keys = never_keys),
               TRUE,
               label = paste0("the table's recorded take answers a mark of ",
                              "the row it never had as withheld"))
  expect_equal(neoipcr:::withheld_is_withheld(
                 before, slot, part = "", keys = taken_keys),
               TRUE,
               label = "the table's recorded take answers the taken row's mark alike")
})

test_that("a whole-table mark of a touched detection table records beside the take and blanks the standing rows", {
  # The recorded take covers the whole table for every query, yet names no
  # row. A keyless whole-table mark of a table whose rows still stand must
  # not rest on it: absorbed, the mark would drop the blanking of those rows
  # unseen. It records its own cell and blanks the table; only where the take
  # emptied the table does a keyless mark rest on the record instead.
  raw_b <- .ssi_cascade_ssi_agent_alt_ds()
  ref_b <- withhold_cells(raw_b, "ssi_rate_table", keys = .ssi_overall_key)
  slot <- "infectious_agent_detection_rate_per_agent_table"
  expect_gt(nrow(ref_b[[slot]]), 0L,
            label = "the take left rows standing in the detection table")
  measures <- setdiff(names(ref_b[[slot]]),
                      c(neoipcr:::.withheld_row_layout_columns,
                        neoipcr:::.withheld_slot_keys(slot)))
  expect_false(all(is.na(unlist(ref_b[[slot]][measures]))),
               label = "the standing rows hold figures before the mark")
  before <- ref_b$withheld
  marked <- withhold_cells(ref_b, slot, part = "", keys = character())
  expect_identical(nrow(marked$withheld), nrow(before) + 1L,
                   label = "the mark records its own cell beside the take")
  expect_true(any(vapply(neoipcr:::.withheld_index_cells(marked$withheld),
                         function(cell) cell$table == slot &&
                           identical(cell$part, "") &&
                           length(cell$keys) == 0L,
                         logical(1))),
              label = "the new cell is the table's keyless whole-row mark")
  expect_true(all(vapply(measures,
                         function(column) all(is.na(marked[[slot]][[column]])),
                         logical(1))),
                label = "the mark blanks every measure of the standing rows")
  expect_error(neoipcr:::.assert_withheld_cells_blank(marked), NA)
  again <- withhold_cells(marked, slot, part = "", keys = character())
  expect_identical(again$withheld, marked$withheld,
                   label = "the second mark rests on the table's own whole-row mark")
})

test_that("a mistyped key of a touched detection table warns and records nothing", {
  # A species' node_id with one letter missing names no standing row after
  # the cascade, and its coordinate meets the table's keyless removal: the
  # mark is absorbed and records nothing, and the call says so with the
  # class every coordinate naming no row carries, in those coordinates' own
  # words — so the warning tells a mistyped key no more apart from a taken
  # row than the index does, and says nothing of the take. The row the
  # misspelling aimed at keeps its figures: the mark hit nothing.
  raw_b <- .ssi_cascade_ssi_agent_alt_ds()
  ref_b <- withhold_cells(raw_b, "ssi_rate_table", keys = .ssi_overall_key)
  slot <- "infectious_agent_detection_rate_per_agent_table"
  standing <- ref_b[[slot]]
  k <- which(!is.na(standing$node_id) & !is.na(standing$n_bsi))[1]
  expect_gt(k, 0L, label = "a detection row of the fixture stands with a figure")
  node <- as.character(standing$node_id[k])
  keys <- c(node_id = substr(node, 1L, nchar(node) - 1L),
            group = as.character(standing$group[k]))
  before <- ref_b$withheld
  warned <- NULL
  expect_warning(warned <- withhold_cells(ref_b, slot, keys = keys),
                 class = "neoipcr_withheld_no_row")
  expect_identical(warned$withheld, before,
                   label = "the mistyped key records no coordinate")
  j <- which(as.character(warned[[slot]]$node_id) == node)
  expect_identical(length(j), 1L)
  expect_identical(warned[[slot]]$n_bsi[j], standing$n_bsi[k],
                   label = "the row the misspelling aimed at keeps its figure")
})
