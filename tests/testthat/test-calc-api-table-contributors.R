# Tests for R/calc-api.R: the reference dataset's table_contributors slot, the
# departments and patients contributing to each pooled table's figures
# (API design §13.1.6), and the withholding marks that index accepts.

# The pooled tables the SSI cascade (§13.10.4) removes whole: the family the
# cascade itself names, intersected with the removals this edition's index
# records. A keyless removal stands for the two detection tables on every
# cascade too — it says nothing about the take — so reading the whole-removed
# set off the index alone would take the detection tables out of the loops
# that drive on their standing rows.
.whole_removed_tables <- function(calculated) {
  marks <- calculated$withheld
  if (is.null(marks) || nrow(marks) == 0L)
    return(character())
  marks <- marks[!is.na(marks$part) &
                   marks$part == neoipcr:::.withheld_removed_row_part &
                   is.na(marks$key_column), ]
  intersect(unique(marks$table), neoipcr:::.withheld_whole_removed_slots)
}

# The frame positions of the contributors entries the dataset's own index
# marks blanked directly on contributors coordinates: a mark cell names its
# entries by its `table` key plus any of `abr` and `row` it gives — a key
# column named with an `NA` value stands for the blank key column, and one the
# cell omits does not constrain, so a table-keyed mark covers every entry of
# that table. A mark naming no `table` key would blank the whole frame, the
# tests' set equality reports such a position as a difference, and no pass
# names one. The §13.10.4 cascade marks each detection table's entries with
# one table-keyed mark and names the whole-table entry of the
# per-infection-type and secondary-BSI tables by its full key; blanking that
# reaches an entry through a mark on the entry's own table — the overall SSI
# row's carry — is not a contributors coordinate and stays out here.
.contrib_blank_positions <- function(calculated, frame) {
  marks <- calculated$withheld
  if (is.null(marks) || nrow(marks) == 0L)
    return(integer(0))
  marks <- marks[!is.na(marks$table) & marks$table == "table_contributors" &
                   (is.na(marks$part) | marks$part == ""), ]
  pos <- integer(0)
  for (cell in unique(marks$cell)) {
    m <- marks[marks$cell == cell, ]
    tbl_rows <- !is.na(m$key_column) & m$key_column == "table"
    if (!any(tbl_rows))
      next
    tbl <- as.character(m$key_value[tbl_rows][[1]])
    cover <- function(col) {
      col_rows <- !is.na(m$key_column) & m$key_column == col
      if (!any(col_rows))
        return(rep(TRUE, nrow(frame)))
      v <- as.character(m$key_value[col_rows][[1]])
      if (is.na(v)) is.na(frame[[col]]) else !is.na(frame[[col]]) & frame[[col]] == v
    }
    pos <- c(pos, which(!is.na(frame$table) & frame$table == tbl &
                          cover("abr") & cover("row")))
  }
  sort(unique(pos))
}

test_that("a reference dataset carries the contributors of its pooled tables", {
  ref <- calculate_reference_data(make_calc_test_ds(), use_cache = FALSE)
  expect_true("table_contributors" %in% names(ref))
  contrib <- ref$table_contributors
  expect_s3_class(contrib, "data.frame")
  expect_named(contrib, c("table", "abr", "row", "n_departments", "n_patients"))
  expect_identical(contrib$n_departments, as.integer(contrib$n_departments))
  expect_identical(contrib$n_patients, as.integer(contrib$n_patients))
  # The pool is the dataset's own `*_table` slots: a pooled slot added later
  # under another name lands outside this test by design, as do the figures
  # and counts, which no pooled rate divides.
  pooled <- names(ref)[grepl("_table$", names(ref))]
  # §13.1.6 as the take applies it: the cascade removes a whole table's
  # contributors entries with it, so a removed table stands with none. The
  # entries below are asserted for every pooled table the edition keeps; a
  # table the cascade removed whole carries nothing at all, checked at the end
  # of the loop.
  whole_removed <- .whole_removed_tables(ref)
  level <- contrib[is.na(contrib$abr) & is.na(contrib$row), ]
  expect_setequal(level$table, setdiff(pooled, whole_removed))
  # Every pooled table also carries one keyed entry per data row it has
  # (§13.1.6): the keyed rows partition the table, and their count equals the
  # table's rows. The exposed-patients table is keyed by its factor, whose two
  # measures share one contributing frame.
  keyed <- function(slot) contrib[contrib$table == slot & !is.na(contrib$row), ]
  rows <- function(slot) {
    tbl <- ref[[slot]]
    if (identical(slot, "patients_exposed_table"))
      length(unique(tbl$factor)) else nrow(tbl)
  }
  # The keys the table prints, in the vocabulary the slot keys its rows in: a
  # single row-id column for most tables, an `abr` beside it for the density,
  # resistance-rate and completeness tables, a blank row id standing for its
  # display token (`"no_atc_group"` for the utilization table's codeless row,
  # `"Total"` for the per-agent and density tables' total row), and the
  # exposure table's one key per factor it prints twice. A keyed entry that
  # drifts to a wrong suffix or drops one of these tokens goes red here.
  printed_keys <- function(slot) {
    tbl <- ref[[slot]]
    row <- switch(slot,
      usage_density_rate_table = as.character(tbl$factor),
      dev_ass_incidence_density_rate_table = as.character(tbl$dev),
      incidence_density_rate_table = as.character(tbl$inf),
      infectious_agent_detection_rate_per_inf_type_table = as.character(tbl$inf),
      secondary_bsi_rate_table = as.character(tbl$event_type_key),
      surgery_rate_table = as.character(tbl$pro_cat),
      ssi_rate_table = as.character(tbl$row_id),
      patients_exposed_table = as.character(unique(tbl$factor)),
      antibiotic_utilization_table = as.character(tbl$row_id),
      resistance_test_rate_table = as.character(tbl$cond),
      infectious_agent_detection_rate_per_agent_table = as.character(tbl$node_id),
      infectious_agent_detection_rate_per_agent_ontology_table = as.character(tbl$node_id),
      infectious_agent_resistance_rate_table = as.character(tbl$node_id),
      infectious_agent_resistance_rate_ontology_table = as.character(tbl$node_id),
      abr_infection_rate_table = as.character(tbl$node_id),
      abr_infection_rate_ontology_table = as.character(tbl$node_id),
      rlang::abort(paste0("printed_keys: no key column mapped for ", slot),
                   .internal = TRUE))
    row <- if (identical(slot, "antibiotic_utilization_table"))
      ifelse(is.na(row), "no_atc_group", row) else ifelse(is.na(row), "Total", row)
    abr <- if (slot %in% c("infectious_agent_resistance_rate_table",
                           "infectious_agent_resistance_rate_ontology_table",
                           "abr_infection_rate_table",
                           "abr_infection_rate_ontology_table",
                           "resistance_test_rate_table"))
      as.character(tbl$abr) else NA_character_
    paste(abr, row, sep = "\t")
  }
  for (slot in pooled) {
    # A table the cascade removed whole leaves no entry, keyed or whole: the
    # keyed set would state a contribution of a row no figure prints, and the
    # whole entry a denominator no row divides. Asserted here, not skipped, so
    # the take's carry is pinned rather than merely assumed.
    if (slot %in% whole_removed) {
      expect_identical(nrow(contrib[contrib$table == slot, ]), 0L, info = slot)
      next
    }
    expect_identical(nrow(keyed(slot)), rows(slot) |> as.integer(), info = slot)
    # The whole-table coordinate (`row` `NA`) stands exactly once per slot, so
    # no keyed entry reuses it and none is missing: a keyed entry that leaked an
    # `NA` row, or a slot that dropped its whole-table entry, goes red here.
    expect_identical(
      sum(is.na(contrib$row[contrib$table == slot])), 1L, info = slot)
    # The keyed set is exactly the table's own printed keys.
    k <- keyed(slot)
    expect_setequal(printed_keys(slot), paste(k$abr, k$row, sep = "\t"))
  }
})

test_that("the per-row entries of the shared-frame tables carry the counted numbers", {
  # The incidence-density, exposed-patients, and surgery tables divide one
  # table-wide denominator (patient-days, the population, and total operations), so
  # every row counts the whole table's contributors — hand-counted here on
  # `make_calc_test_ds()` (two departments, three patients), and for the surgery
  # table, whose overall row a reference of two departments withholds, on three
  # departments that operate on a patient each. The resistance-rate
  # node rows divide a category's own detections, so a node among a strict subset
  # counts fewer than the whole table. A row entry carrying the wrong count — the
  # table's copied whole, or a padded value — goes red here, which the keys alone
  # did not catch. The resistance half runs on `make_resistance_quartile_test_ds()`:
  # `make_calc_test_ds()` withholds its overall SSI cell, so §13.10.4 removes the
  # resistance-rate tables whole and no node row stands to compare; this fixture
  # keeps that cell standing over eight departments, where those tables arrive
  # populated with a node spread beneath the whole.
  contrib <- calculate_reference_data(make_calc_test_ds(), use_cache = FALSE)$table_contributors
  res_contrib <- calculate_reference_data(make_resistance_quartile_test_ds(),
                                          use_cache = FALSE)$table_contributors
  operating <- calculate_reference_data(
    make_ssi_min_ds(rep("PAM.MK.AA", 3L), 1:3),
    use_cache = FALSE)$table_contributors
  every_row_counts <- function(contrib, slot, n_departments, n_patients) {
    entries <- contrib[contrib$table == slot, ]
    whole <- entries[is.na(entries$row), ]
    expect_identical(c(whole$n_departments, whole$n_patients),
                     c(n_departments, n_patients), info = slot)
    keyed_rows <- entries[!is.na(entries$row), ]
    expect_true(nrow(keyed_rows) > 0L, info = slot)
    expect_true(all(keyed_rows$n_departments == n_departments), info = slot)
    expect_true(all(keyed_rows$n_patients == n_patients), info = slot)
  }
  every_row_counts(contrib, "incidence_density_rate_table", 2L, 3L)
  every_row_counts(contrib, "patients_exposed_table", 2L, 3L)
  every_row_counts(operating, "surgery_rate_table", 3L, 3L)
  for (slot in c("infectious_agent_resistance_rate_table",
                 "infectious_agent_resistance_rate_ontology_table")) {
    res <- res_contrib[res_contrib$table == slot, ]
    whole_patients <- res$n_patients[is.na(res$row)]
    whole_departments <- res$n_departments[is.na(res$row)]
    node <- res[!is.na(res$row), ]
    expect_true(nrow(node) > 0L, info = slot)
    # No node pools over more than the whole table it divides, so a node row may
    # not exceed the whole in either count; the `<=` checks reject an over-counting
    # node row, and the `any(<)` below keeps at least one node strictly below it.
    expect_true(all(node$n_patients <= whole_patients), info = slot)
    expect_true(all(node$n_departments <= whole_departments), info = slot)
    expect_true(any(node$n_patients < whole_patients), info = slot)
  }
})

test_that("the shared-frame tables key their rows by their own denominator's frame", {
  # `make_calc_test_ds()` cannot tell these tables' frames apart: its day and
  # population contributors are the same two departments and three patients, so
  # a row entry built over either frame reads the same. The contributor-families
  # fixture separates them — seven patients over the population, five of them
  # over the day frame with the two zero-day stays left out — so the incidence
  # density table's rows must carry the day frame and the exposed-patients and
  # surgery tables' rows the population, each table its own. A row entry built
  # over another table's frame goes red here whatever the counts happen to be.
  contrib <- calculate_reference_data(make_contributor_families_test_ds(),
                                      use_cache = FALSE)$table_contributors
  keyed <- function(slot) contrib[contrib$table == slot & !is.na(contrib$row), ]
  density <- keyed("incidence_density_rate_table")
  exposed <- keyed("patients_exposed_table")
  surgery <- keyed("surgery_rate_table")
  expect_true(nrow(density) > 0L)
  expect_true(nrow(exposed) > 0L)
  expect_true(nrow(surgery) > 0L)
  expect_true(all(density$n_departments == 3L) &&
                all(density$n_patients == 5L))
  expect_true(all(exposed$n_departments == 3L) &&
                all(exposed$n_patients == 7L))
  expect_true(all(surgery$n_departments == 3L) &&
                all(surgery$n_patients == 7L))
  # The frames stand apart on this fixture: five day-frame patients beside
  # seven population-frame ones. Compared over the tables' distinct counts,
  # so the unequal row counts of the two tables cannot recycle.
  expect_false(any(unique(density$n_patients) %in% unique(exposed$n_patients)))
})

# The rows of the SSI rate table that a calculated dataset withholds, read from
# the dataset's own `withheld` index: every whole-row mark names its row frame
# entry through its key columns, matched as `.withheld_blank_cell` matches them,
# and a whole-table mark names every entry. Part marks carry nothing (§13.1.6),
# so only empty-`part` cells decide this.
ssi_withheld_rows <- function(ds, calculated) {
  marks <- calculated$withheld
  marks <- marks[marks$table == "ssi_rate_table" & marks$part == "", ]
  frame <- neoipcr:::.ssi_rate_row_frame(ds, use_cache = FALSE)
  keyed <- character()
  whole <- FALSE
  for (cell in unique(marks$cell)) {
    m <- marks[marks$cell == cell, ]
    if (all(is.na(m$key_column))) {
      whole <- TRUE
      keyed <- c(keyed, frame$row_id)
    } else {
      keyed <- c(keyed, frame$row_id[neoipcr:::.withheld_row_matches(
        frame, stats::setNames(m$key_value, m$key_column))])
    }
  }
  list(keyed = unique(keyed), whole_table = whole)
}

test_that("the SSI rate table's slot entries carry its per-scope counts", {
  # The contributors wired into `.table_contributors()` for the SSI rate table
  # reach the slot through `entry()` and the per-row helper, a different path from
  # the raw `.ssi_rate_contributors()` the counts derive from. Comparing the slot's
  # entries to that helper catches a keyed entry that reused another row's counts or
  # mis-indexed its `row`, which the keyed set alone leaves green (§13.1.6). The
  # reference pipeline withholds the cells below the minimum on its own (§13.10.4)
  # and the carry of §13.1.6 blanks the contributors of every row a mark reaches:
  # the slot equals the helper wherever no mark reaches, counted rows included, and
  # holds `NA` wherever one does. The table's own entry states the overall row's
  # counts, the table's widest denominator, so a mark reaching that row takes it
  # down too (§13.11.2). On the shared fixture every row with procedures
  # is withheld; the second fixture keeps the overall row and its depths open over
  # 22 procedures while the two groups with procedures stay below the minimum, so
  # the equality branch meets standing counts and the blanked rows stand in one
  # dataset.
  check_ssi_slot <- function(ds) {
    res <- calculate_reference_data(ds, use_cache = FALSE)
    truth <- neoipcr:::.ssi_rate_contributors(ds, use_cache = FALSE)
    marks <- ssi_withheld_rows(ds, res)
    ssi <- res$table_contributors[
      res$table_contributors$table == "ssi_rate_table", ]
    whole <- ssi[is.na(ssi$row), ]
    overall <- truth[truth$row_id == "overall", ]
    # The reference pipeline records every withheld SSI cell with all three
    # key columns, so no whole-table mark reaches these datasets.
    expect_false(marks$whole_table)
    # The table's own entry states the overall row's counts, its widest
    # denominator, so §13.11.2 withholds it with that row: blank where a mark
    # reaches the overall row, standing on the row's counts where none does.
    overall_marked <- "overall" %in% marks$keyed
    expect_identical(
      c(whole$n_departments, whole$n_patients),
      if (overall_marked) c(NA_integer_, NA_integer_) else
        c(overall$n_departments, overall$n_patients))
    keyed <- ssi[!is.na(ssi$row), ]
    # Same rows in the same order, each carrying its scope's two counts where
    # no withheld coordinate reaches it, blanked where one does.
    expect_identical(keyed$row, truth$row_id)
    hit <- keyed$row %in% marks$keyed
    # Both fixtures mix withheld and standing rows, so the blanking and the
    # equality against standing counts stand exercised in each.
    expect_true(any(hit))
    expect_true(any(!hit))
    expect_identical(keyed$n_departments,
                     ifelse(hit, NA_integer_, truth$n_departments))
    expect_identical(keyed$n_patients,
                     ifelse(hit, NA_integer_, truth$n_patients))
  }
  # Its departments stand three times over, since the table has no row beside the
  # overall one where fewer than 3 operate.
  check_ssi_slot(repeat_departments(make_calc_test_ds()))
  check_ssi_slot(make_ssi_min_ds(
    code = c(rep("PAK.FC.AA", 9L), rep("PAM.MK.AA", 13L)),
    department = c(rep(1L, 6L), rep(2L, 3L), rep(1L, 3L), rep(2L, 6L),
                   rep(3L, 4L)),
    ssi_cases = c(1L, 2L, 13L)))
})

test_that("a withheld SSI overall row takes the table's own entry down with it", {
  # The whole-table entry of the SSI rate table states the overall row's counts
  # (§13.1.6), so §13.11.2 carries a whole-row mark of that row to the table's
  # own entry beside the keyed one. The fixture keeps the overall row and its
  # depths open, so only the coordinate here reaches them; a mark of a depth
  # row leaves the table's own entry standing, which keeps the carry bound to
  # the overall row instead of blanking the entry on every withheld SSI row.
  open_ssi_ds <- function() make_ssi_min_ds(
    code = c(rep("PAK.FC.AA", 9L), rep("PAM.MK.AA", 13L)),
    department = c(rep(1L, 6L), rep(2L, 3L), rep(1L, 3L), rep(2L, 6L),
                   rep(3L, 4L)),
    ssi_cases = c(1L, 2L, 13L))
  res <- calculate_reference_data(open_ssi_ds(), use_cache = FALSE)
  slot_of <- function(ds, rows)
    ds$table_contributors[
      ds$table_contributors$table == "ssi_rate_table" &
        ds$table_contributors$row %in% rows, ]
  open <- slot_of(res, c(NA, "overall"))
  expect_identical(nrow(open), 2L)
  expect_false(any(is.na(open$n_departments)))
  expect_false(any(is.na(open$n_patients)))

  marked <- withhold_cells(res, "ssi_rate_table", keys = c(row_kind = "overall"))
  hit <- slot_of(marked, c(NA, "overall"))
  expect_identical(hit$n_departments, c(NA_integer_, NA_integer_))
  expect_identical(hit$n_patients, c(NA_integer_, NA_integer_))
  # The withheld overall row keeps its own figures blanked, so the mark took
  # the entry down beside the row, not the row to the entry.
  overall_row <- marked$ssi_rate_table[marked$ssi_rate_table$row_kind == "overall", ]
  expect_true(all(is.na(overall_row[c("n_ssi", "ci_lower", "ci_upper")])))

  depth_marked <- withhold_cells(res, "ssi_rate_table", keys = c(row_kind = "depth"))
  depth_rows <- depth_marked$ssi_rate_table$row_id[
    depth_marked$ssi_rate_table$row_kind == "depth"]
  expect_gt(length(depth_rows), 0L)
  depth_hit <- depth_marked$table_contributors[
    depth_marked$table_contributors$table == "ssi_rate_table" &
      depth_marked$table_contributors$row %in% depth_rows, ]
  expect_gt(nrow(depth_hit), 0L)
  expect_true(all(is.na(depth_hit$n_departments)))
  stand <- slot_of(depth_marked, c(NA, "overall"))
  expect_false(any(is.na(stand$n_departments)))
  expect_false(any(is.na(stand$n_patients)))
})

test_that("a withheld Total row takes a per-agent table's own entry down with it", {
  # §13.1.6: the whole-table entry goes with a withheld row where it counts the
  # same units that row divides. The per-agent tables' whole-table entry counts
  # the departments and patients of every microbiologically confirmed infection
  # (`n_confirmed_departments` and `n_confirmed_patients` in
  # `.table_contributors()`), the very infections the Total row divides, so a
  # mark of that Total row — the table's one blank `node_id` — takes the whole-
  # table entry down beside the keyed "Total" one. A withheld node row leaves
  # it standing (test 2 below): the node rows divide the in-tree infections
  # only, fewer units than the entry counts. `make_sec_bsi_departments_test_ds`
  # holds both per-agent tables with the Total row standing before the mark.
  cols <- c("n_departments", "n_patients")
  for (slot in c("infectious_agent_detection_rate_per_agent_table",
                 "infectious_agent_detection_rate_per_agent_ontology_table")) {
    ref <- calculate_reference_data(
      repeat_departments(make_sec_bsi_departments_test_ds()), use_cache = FALSE)
    tbl <- ref[[slot]]
    total_i <- which(is.na(tbl$node_id))
    expect_length(total_i, 1L)
    keys_cols <- neoipcr:::.withheld_slot_keys(slot)
    keys <- vapply(keys_cols,
                   function(cn) as.character(tbl[[cn]][total_i]), character(1))
    before <- ref$table_contributors
    whole_before <- before[before$table == slot & is.na(before$row), ]
    keyed_before <- before[before$table == slot & !is.na(before$row), ]
    # The whole-table entry and every keyed entry, the Total row included, must
    # hold numbers before the mark, or a blank below proves nothing.
    expect_true(nrow(whole_before) == 1L && !any(is.na(unlist(whole_before[cols]))))
    expect_false(any(is.na(unlist(keyed_before[cols]))))
    # The whole-table entry must state the Total row's counts before the mark —
    # the same departments and patients the Total row divides — or the carry
    # below would be a blanking without a shared scope to justify it.
    expect_identical(
      unname(unlist(whole_before[cols])),
      unname(unlist(keyed_before[keyed_before$row == "Total", cols])))
    after <- withhold_cells(ref, slot, keys = keys)$table_contributors
    keyed <- after[after$table == slot & !is.na(after$row), ]
    # The Total row's own keyed entry blanks: the mark reached that row, not a
    # whole-table mark. Every other keyed entry stands, so the blanking is
    # bounded by the mark.
    total_hit <- keyed[keyed$row == "Total", ]
    expect_true(nrow(total_hit) == 1L && all(is.na(unlist(total_hit[cols]))))
    others <- keyed[keyed$row != "Total", ]
    expect_gt(nrow(others), 0L)
    expect_false(any(is.na(unlist(others[cols]))))
    # The table's own entry goes with it.
    whole <- after[after$table == slot & is.na(after$row), ]
    expect_true(nrow(whole) == 1L && all(is.na(unlist(whole[cols]))))
  }
})

test_that("a withheld node row leaves a per-agent table's own entry standing", {
  # Test 1 of §13.1.6's per-agent case is the carry; this is its bound. The
  # node rows divide the in-tree infections, which the whole-table entry does
  # not count, so a node row's mark reaches its own keyed entry only: the
  # table's own entry and the keyed "Total" one stand.
  cols <- c("n_departments", "n_patients")
  for (slot in c("infectious_agent_detection_rate_per_agent_table",
                 "infectious_agent_detection_rate_per_agent_ontology_table")) {
    ref <- calculate_reference_data(
      repeat_departments(make_sec_bsi_departments_test_ds()), use_cache = FALSE)
    tbl <- ref[[slot]]
    keyed <- ref$table_contributors[
      ref$table_contributors$table == slot &
        !is.na(ref$table_contributors$row) &
        ref$table_contributors$row != "Total", ]
    expect_gt(nrow(keyed), 0L)
    node_id <- keyed$row[[1]]
    node_i <- which(!is.na(tbl$node_id) & as.character(tbl$node_id) == node_id)
    expect_true(length(node_i) >= 1L)
    keys_cols <- neoipcr:::.withheld_slot_keys(slot)
    keys <- vapply(keys_cols,
                   function(cn) as.character(tbl[[cn]][node_i[[1]]]), character(1))
    after <- withhold_cells(ref, slot, keys = keys)$table_contributors
    node_hit <- after[after$table == slot & !is.na(after$row) &
                        after$row == node_id, ]
    expect_identical(nrow(node_hit), 1L)
    expect_true(all(is.na(unlist(node_hit[cols]))))
    stand <- after[after$table == slot &
                     (is.na(after$row) | after$row == "Total"), ]
    expect_gt(nrow(stand), 0L)
    expect_false(any(is.na(unlist(stand[cols]))))
  }
})

test_that("a coordinate naming part of a row's key blanks every row it matches", {
  # The completeness table is keyed `cond` and `abr`, so a coordinate naming
  # only the condition names part of a row's key and reaches every resistance
  # category's row under that condition. Each matched row's own contributors
  # entry (its `abr` beside the condition) blanks; a row of another condition,
  # and the table's own entry, stand. `make_resistance_calc_test_ds()` answers
  # several resistance categories under one condition, so one condition spans
  # more than one entry.
  tbl <- "resistance_test_rate_table"
  cols <- c("n_departments", "n_patients")
  # The fixture's findings hold a code the list lacks.
  expect_warning(
    ref <- calculate_reference_data(
      repeat_departments(make_resistance_calc_test_ds()), use_cache = FALSE),
    class = "neoipcr_unknown_infectious_agent_code")
  keyed_of <- function(x) {
    e <- x$table_contributors
    e[e$table == tbl & !is.na(e$row), ]
  }
  keyed <- keyed_of(ref)
  shared <- names(which(table(keyed$row) > 1L))
  expect_gte(length(shared), 1L)
  cond <- shared[[1]]
  expect_gte(sum(keyed$row == cond), 2L)
  other <- keyed$row != cond
  expect_gte(sum(other), 1L)
  expect_false(any(is.na(unlist(keyed[keyed$row == cond, cols]))))
  ref <- withhold_cells(ref, tbl, keys = c(cond = cond))
  keyed <- keyed_of(ref)
  expect_true(all(is.na(unlist(keyed[keyed$row == cond, cols]))))
  expect_false(any(is.na(unlist(keyed[keyed$row != cond, cols]))))
  # A whole-table entry the row mark does not reach stands.
  whole <- ref$table_contributors[ref$table_contributors$table == tbl &
                                    is.na(ref$table_contributors$row), ]
  expect_false(any(is.na(unlist(whole[cols]))))
})

test_that("withholding one exposed measure withholds the shared contributors entry", {
  # The exposed-patients table keys its contributors entries by the factor
  # alone, one entry serving the share row and the mean-days row alike
  # (§13.1.6). A whole-row mark of one measure withholds that row and carries
  # its mark to the entry the two measures share, so the count the other
  # measure would state beneath it goes too — the mark errs towards withholding.
  # A second factor's entry and the table's own entry stand.
  slot <- "patients_exposed_table"
  cols <- c("n_departments", "n_patients")
  ref <- calculate_reference_data(make_calc_test_ds(), use_cache = FALSE)
  factors <- as.character(unique(ref[[slot]]$factor))
  fac <- factors[[1]]
  other <- factors[factors != fac][[1]]
  keyed_of <- function(x) {
    e <- x$table_contributors
    e[e$table == slot & !is.na(e$row), ]
  }
  keyed <- keyed_of(ref)
  before <- keyed[keyed$row == fac, ]
  expect_length(before$n_patients, 1L)
  expect_false(any(is.na(unlist(before[cols]))))
  own <- withhold_cells(
    ref, slot, keys = c(factor = fac, measure = "patients_exposed"))
  after <- keyed_of(own)
  hit <- after[after$row == fac, ]
  expect_length(hit$n_patients, 1L)
  expect_true(all(is.na(hit[[cols[1]]])) && all(is.na(hit[[cols[2]]])))
  kept <- after[after$row == other, ]
  expect_false(any(is.na(unlist(kept[cols]))))
  whole <- own$table_contributors[own$table_contributors$table == slot &
                                    is.na(own$table_contributors$row), ]
  expect_false(any(is.na(unlist(whole[cols]))))
})

test_that("a table's whole contributors are the departments and patients its pooled figure sums over", {
  # Hand-counted sweep of the four whole-contributor frames a pooled table can
  # divide, on a fixture built so each takes a DIFFERENT count (§13.1.6): the
  # day frame of positive patient-days, the device-days frame, the
  # day-or-receiving utilization frame, and the population frame of a completed
  # stay. A table wired to the wrong frame reads another's number and goes red.
  # The infectious-agent and secondary-BSI frames, which the day and population
  # frames here cannot separate, are hand-counted on
  # `make_sec_bsi_departments_test_ds()` below.
  ds <- make_contributor_families_test_ds()
  ref <- calculate_reference_data(ds, use_cache = FALSE)
  contrib <- ref$table_contributors
  level <- function(slot)
    contrib[contrib$table == slot & is.na(contrib$row), ]
  # The day frame: patients 1 to 5 carry patient-days over the three
  # departments; patients 6 and 7 end at zero days and stand in no day count.
  for (slot in c("incidence_density_rate_table",
                 "abr_infection_rate_table",
                 "abr_infection_rate_ontology_table")) {
    e <- level(slot)
    expect_identical(nrow(e), 1L, info = slot)
    expect_identical(e$n_departments, 3L, info = slot)
    expect_identical(e$n_patients, 5L, info = slot)
  }
  # The device frame: device-days stand only on patients 1 to 4, in departments
  # 1 and 2 — a strict subset of the day frame on both counts.
  e <- level("dev_ass_incidence_density_rate_table")
  expect_identical(e$n_departments, 2L)
  expect_identical(e$n_patients, 4L)
  # The usage and utilization frames join a counted day with a substance or
  # receiving day: the six patients 1 to 6 over three departments, patient 6
  # holding a substance day and no counted day.
  for (slot in c("usage_density_rate_table", "antibiotic_utilization_table")) {
    e <- level(slot)
    expect_identical(nrow(e), 1L, info = slot)
    expect_identical(e$n_departments, 3L, info = slot)
    expect_identical(e$n_patients, 6L, info = slot)
  }
  # The population frame: every patient with a completed stay, all seven over
  # the three departments — patients 6 and 7 among them, who enter no day count.
  for (slot in c("patients_exposed_table", "surgery_rate_table")) {
    e <- level(slot)
    expect_identical(nrow(e), 1L, info = slot)
    expect_identical(e$n_departments, 3L, info = slot)
    expect_identical(e$n_patients, 7L, info = slot)
  }
  # The four patient counts are pairwise distinct, so no two of these tables can
  # quietly share a frame: one would then print another's number.
  expect_identical(
    sort(unique(c(
      level("incidence_density_rate_table")$n_patients,
      level("dev_ass_incidence_density_rate_table")$n_patients,
      level("antibiotic_utilization_table")$n_patients,
      level("patients_exposed_table")$n_patients))),
    c(4L, 5L, 6L, 7L))
})

test_that("a patient record enrolled in two departments counts once, its two departments twice", {
  ref <- calculate_reference_data(make_two_department_patient_ds(),
                                  use_cache = FALSE)
  contrib <- ref$table_contributors
  level <- function(slot) contrib[contrib$table == slot & is.na(contrib$row), ]
  # The fixture's three stays separate the families: patient days over two
  # departments and one patient, device-days over one of each, receiving
  # patients over both patients.
  for (slot in c("usage_density_rate_table", "incidence_density_rate_table")) {
    e <- level(slot)
    expect_identical(e$n_departments, 2L, info = slot)
    expect_identical(e$n_patients, 1L, info = slot)
  }
  e <- level("dev_ass_incidence_density_rate_table")
  expect_identical(e$n_departments, 1L)
  expect_identical(e$n_patients, 1L)
  e <- level("antibiotic_utilization_table")
  expect_identical(e$n_departments, 2L)
  expect_identical(e$n_patients, 2L)
  # The population tables count every department holding a patient and every
  # patient record, however short its stay.
  for (slot in c("patients_exposed_table", "surgery_rate_table")) {
    e <- level(slot)
    expect_identical(e$n_departments, 2L, info = slot)
    expect_identical(e$n_patients, 2L, info = slot)
  }
})

test_that("the writer emits the contributors with the reference dataset", {
  ref <- calculate_reference_data(make_calc_test_ds(), use_cache = FALSE)
  contrib <- ref$table_contributors
  records <- jsonlite::parse_json(write_json(contrib))
  expect_identical(length(records), nrow(contrib))
  # The first record keeps the first row's values, not merely its columns.
  expect_identical(records[[1L]]$table, contrib$table[1L])
  expect_identical(as.integer(records[[1L]]$n_departments),
                   contrib$n_departments[1L])
  expect_identical(as.integer(records[[1L]]$n_patients),
                   contrib$n_patients[1L])
  dataset <- jsonlite::fromJSON(write_json(ref))
  expect_true("table_contributors" %in% names(dataset))
  expect_equal(nrow(dataset$table_contributors), nrow(contrib))
})

test_that("the resistant-agent density counts its contributors per row, leave-out included", {
  # The quartile fixture holds departments whose applicable detections of a
  # category carry no result: exactly the leave-out of §13.8.5. Its golden
  # counts are hand-derived from the fixture: 8 departments of positive
  # patient-days, 8 patients, one to a department. 3GCR, carbapenem and
  # colistin apply to the E. coli of departments 1 to 7 and not to
  # department 8's S. aureus, MRSA applies to that S. aureus alone, and VRE
  # to no detection here; of these detections the fixture records 3GCR for
  # departments 1 to 6 only, and leaves carbapenem, colistin, and MRSA
  # blank throughout. A Total therefore keeps the departments its category
  # does not exclude: 3GCR loses only department 7, whose E. coli stand
  # unanswered; carbapenem and colistin lose all seven E. coli departments,
  # whose detections are unanswered throughout, and keep only the S. aureus
  # department, which their leave-out never reaches; MRSA loses the
  # department whose S. aureus stands unanswered; VRE's category applies to
  # none, so the reference withholds its Total with the entry (§13.8.2). Each
  # department stands three times over, so every number is three times the one
  # of these 8. A category's node
  # rows exclude the same departments as its Total, because each twin's
  # block of a category holds only the rows at or above a detection the
  # category applies to, here that category's one species of the fixture.
  # The fixture keeps one patient to a department, so a row's patient
  # number equals its department number.
  ds <- repeat_departments(make_resistance_quartile_test_ds())
  ref <- calculate_reference_data(ds, use_cache = FALSE)
  contrib <- ref$table_contributors
  keep_by_abr <- c("3gcr" = 21L, car = 3L, cor = 3L, mrsa = 21L, vre = NA)
  for (slot in c("abr_infection_rate_table",
                 "abr_infection_rate_ontology_table")) {
    tbl <- ref[[slot]]
    e <- contrib[contrib$table == slot, ]
    # `==` reads NA on the table-level entry's key columns and an `NA` index
    # would fetch a phantom row, so a hit must first be a keyed entry.
    keyed <- function(abr, row)
      e[!is.na(e$abr) & e$abr == abr & !is.na(e$row) & e$row == row, ]
    # One entry per table row: a Total per category, one per node per
    # category, and the table's own entry over every department with days.
    totals <- tbl[is.na(tbl$node_id), ]
    nodes <- tbl[!is.na(tbl$node_id), ]
    expect_gt(nrow(nodes), 0L)
    level_entry <- e[is.na(e$row), ]
    expect_identical(nrow(level_entry), 1L)
    expect_identical(level_entry$n_departments, 24L)
    expect_identical(level_entry$n_patients, 24L)
    # The golden map covers the table's categories exactly, so every row
    # below has its number and a new category cannot pass unnoticed.
    expect_setequal(as.character(unique(totals$abr)), names(keep_by_abr))
    for (row in seq_len(nrow(totals))) {
      abr <- as.character(totals$abr[row])
      hit <- keyed(abr, "Total")
      expect_identical(nrow(hit), 1L, info = paste(slot, abr, "Total"))
      expect_identical(hit$n_departments, keep_by_abr[[abr]],
                       info = paste(slot, abr, "Total"))
      expect_identical(hit$n_patients, keep_by_abr[[abr]],
                       info = paste(slot, abr, "Total"))
    }
    for (row in seq_len(nrow(nodes))) {
      abr <- as.character(nodes$abr[row])
      hit <- keyed(abr, as.character(nodes$node_id[row]))
      expect_identical(nrow(hit), 1L,
                       info = paste(slot, abr, nodes$node_id[row]))
      expect_identical(hit$n_departments, keep_by_abr[[abr]],
                       info = paste(slot, abr, nodes$node_id[row]))
      expect_identical(hit$n_patients, keep_by_abr[[abr]],
                        info = paste(slot, abr, nodes$node_id[row]))
    }
  }
})

test_that("a node's leave-out differs from its Total's where a category spans reporting-group nodes", {
  # The two fixtures above cannot reach this case: each category there holds
  # one species of the fixture, so every one of its node blocks spans only
  # that species and a node leaves out exactly the departments its Total does.
  # The per-node leave-out has an effect of its own only where a category
  # applies to species at different reporting-group nodes and a department
  # answers it at one node and not another. The per-node fixture gives each of
  # two departments an Escherichia coli at the enterobacterales node and a
  # Pseudomonas aeruginosa at the non-fermenting node, both applicable to
  # 3GCR, leaves department 1's E. coli blank, and answers both departments'
  # P. aeruginosa. Department 1 answers 3GCR on its P. aeruginosa, so it is no
  # routine-untested department and the Total keeps it; but the unanswered
  # E. coli is its only applicable detection at enterobacterales and at the
  # facultative-anaerobic node, so both those nodes leave it out. The hand-
  # counted map, one patient to a department: enterobacterales and the
  # facultative-anaerobic node hold 1 department and 1 patient; the Total, the
  # aerobic and non-fermenting nodes, and the broad bacteria,
  # gram-negative-bacilli and gram_reaction|negative nodes hold 2 and 2, since
  # each department answers 3GCR on its P. aeruginosa at those nodes. Answering
  # department 1's E. coli leaves 2 and 2 at every 3GCR row, so a leave-out read
  # per category instead of per node turns the two one-of-two nodes red. Each
  # department stands three times over, which gives 3 and 6 for these 1 and 2.
  # Only
  # the day-family table of the reporting groups is asserted by name: its
  # ontology twin pools the same leave-out lines over its own node vocabulary.
  ds <- repeat_departments(make_per_node_leave_out_test_ds())
  contrib <-
    calculate_reference_data(ds, use_cache = FALSE)$table_contributors
  e <- contrib[contrib$table == "abr_infection_rate_table" &
                 !is.na(contrib$abr) & contrib$abr == "3gcr", ]
  keyed <- function(row) e[!is.na(e$row) & e$row == row, ]
  below_total <- c("enterobacterales" = 3L,
                   "oxygen_requirement|facultative-anaerobic" = 3L)
  at_total <- c("Total", "oxygen_requirement|aerobic",
                "non-fermenting-gram-negative-bacilli", "bacteria",
                "gram-negative-bacilli", "gram_reaction|negative")
  for (row in names(below_total)) {
    hit <- keyed(row)
    expect_identical(nrow(hit), 1L, info = row)
    expect_identical(hit$n_departments, below_total[[row]], info = row)
    expect_identical(hit$n_patients, below_total[[row]], info = row)
  }
  for (row in at_total) {
    hit <- keyed(row)
    expect_identical(nrow(hit), 1L, info = row)
    expect_identical(hit$n_departments, 6L, info = row)
    expect_identical(hit$n_patients, 6L, info = row)
  }
  expect_lt(keyed("enterobacterales")$n_departments,
            keyed("Total")$n_departments)
  expect_lt(keyed("enterobacterales")$n_patients,
            keyed("Total")$n_patients)
})

test_that("the per-row counts tell patients from departments", {
  # Several patients to a department, so a row's patient number differs from
  # its department number wherever the leave-out is neither all nor none:
  # the fixture's hand-derived golden map below holds 2 departments and 3
  # patients for 3GCR and no contributor for carbapenem and colistin. MRSA and
  # VRE apply to no infectious agent of the fixture, so the reference withholds
  # their Totals with the entries (§13.8.2). Replacing the patients' count with
  # the kept departments' would turn every 3GCR row red.
  ds <- make_resistance_multipatient_test_ds()
  ref <- calculate_reference_data(ds, use_cache = FALSE)
  contrib <- ref$table_contributors
  departments_by_abr <- c("3gcr" = 2L, car = 0L, cor = 0L, mrsa = NA, vre = NA)
  patients_by_abr <- c("3gcr" = 3L, car = 0L, cor = 0L, mrsa = NA, vre = NA)
  for (slot in c("abr_infection_rate_table",
                 "abr_infection_rate_ontology_table")) {
    tbl <- ref[[slot]]
    e <- contrib[contrib$table == slot, ]
    keyed <- function(abr, row)
      e[!is.na(e$abr) & e$abr == abr & !is.na(e$row) & e$row == row, ]
    totals <- tbl[is.na(tbl$node_id), ]
    nodes <- tbl[!is.na(tbl$node_id), ]
    level_entry <- e[is.na(e$row), ]
    expect_identical(nrow(level_entry), 1L)
    expect_identical(level_entry$n_departments, 3L)
    expect_identical(level_entry$n_patients, 5L)
    expect_setequal(as.character(unique(totals$abr)),
                    names(departments_by_abr))
    expect_identical(names(departments_by_abr), names(patients_by_abr))
    for (row in seq_len(nrow(totals))) {
      abr <- as.character(totals$abr[row])
      hit <- keyed(abr, "Total")
      expect_identical(nrow(hit), 1L, info = paste(slot, abr, "Total"))
      expect_identical(hit$n_departments, departments_by_abr[[abr]],
                       info = paste(slot, abr, "Total"))
      expect_identical(hit$n_patients, patients_by_abr[[abr]],
                       info = paste(slot, abr, "Total"))
    }
    for (row in seq_len(nrow(nodes))) {
      abr <- as.character(nodes$abr[row])
      hit <- keyed(abr, as.character(nodes$node_id[row]))
      expect_identical(nrow(hit), 1L,
                       info = paste(slot, abr, nodes$node_id[row]))
      expect_identical(hit$n_departments, departments_by_abr[[abr]],
                       info = paste(slot, abr, nodes$node_id[row]))
      expect_identical(hit$n_patients, patients_by_abr[[abr]],
                       info = paste(slot, abr, nodes$node_id[row]))
    }
  }
  # No substance entry: the antibiotic-utilization table has no row, and a
  # table without rows divides nothing and states no contributor, whatever
  # days the dataset holds.
  e <- contrib[contrib$table == "antibiotic_utilization_table" &
                 is.na(contrib$row), ]
  expect_identical(e$n_departments, 0L)
  expect_identical(e$n_patients, 0L)
})

test_that("the resistant-agent density's contributors leave out the departments its rows leave out where a stay's days are unknown", {
  # Department 3's one 3GCR result stands on a stay of unknown patient-days,
  # which leaves the density with its detection (§13.1.4 item 5); over its other
  # stay it tested none of its E. coli, so the row leaves the department out
  # (§13.8.5), and so does the number of the row's contributors. Each department
  # stands three times over, so that the resistance is no rare one (§13.8.2).
  ds <- make_clustered_calc_test_ds(
    tibble::tibble(patient_key = 1:4, department_key = c(1L, 2L, 3L, 3L),
                   patient_days = c(100L, 100L, NA, 100L)),
    forms = tibble::tibble(event_type_key = "bsi", stay = 1:4),
    findings = tibble::tibble(form = 1:4, pathogen_key = 1807L,
                              `3gcr` = c("yes", "no", "yes", NA)))
  ref <- calculate_reference_data(repeat_departments(ds), use_cache = FALSE)
  tbl <- ref$abr_infection_rate_table
  total <- tbl[tbl$abr == "3gcr" & tbl$group == "Total", ]
  expect_equal(c(total$n, total$total), c(3L, 600L))
  entry <- ref$table_contributors
  entry <- entry[entry$table == "abr_infection_rate_table" &
                   entry$abr %in% "3gcr" & entry$row %in% "Total", ]
  expect_equal(c(entry$n_departments, entry$n_patients), c(6L, 6L))
})

test_that("the resistance tables count their contributors over the block members, per twin", {
  # An in-tree detection tested for 3GCR but standing beneath no node of
  # the category's block reaches no row's denominator: the department and
  # patient of that detection join no count, although a mask of the applies
  # and tested slots would carry them. Department 1's E. coli (1807) is a
  # block member, department 2's in-tree concept 17 is not.
  ds <- make_sepsis_findings_test_ds(
    findings = tibble::tibble(
      form = 1:2, pathogen_key = c(1807L, 17L), `3gcr` = c("no", "no")),
    department_key = c(1L, 2L))
  ref <- calculate_reference_data(ds, use_cache = FALSE)
  for (slot in c("infectious_agent_resistance_rate_table",
                 "infectious_agent_resistance_rate_ontology_table")) {
    e <- ref$table_contributors[ref$table_contributors$table == slot &
                                  is.na(ref$table_contributors$row), ]
    expect_identical(e$n_departments, 1L, info = slot)
    expect_identical(e$n_patients, 1L, info = slot)
  }
  # With only the outside-block detection, neither table divides anything:
  # the entries state no contributor, where the mask counted one each.
  ds1b <- make_sepsis_findings_test_ds(
    findings = tibble::tibble(form = 1L, pathogen_key = 17L, `3gcr` = "no"))
  ref1b <- calculate_reference_data(ds1b, use_cache = FALSE)
  for (slot in c("infectious_agent_resistance_rate_table",
                 "infectious_agent_resistance_rate_ontology_table")) {
    e <- ref1b$table_contributors[ref1b$table_contributors$table == slot &
                                    is.na(ref1b$table_contributors$row), ]
    expect_identical(e$n_departments, 0L, info = slot)
    expect_identical(e$n_patients, 0L, info = slot)
  }
  # The quartile fixture's detections all sit within their categories'
  # blocks, so there the members span all eight departments of days. On the
  # bundled list the two twins' layouts hold the same members of every
  # category, so the two counts coincide on every bundled fixture and no
  # test there can tell them apart; each twin reads its own layout, and
  # these fixtures pin the shared count.
  refq <- calculate_reference_data(make_resistance_quartile_test_ds(),
                                   use_cache = FALSE)
  for (slot in c("infectious_agent_resistance_rate_table",
                 "infectious_agent_resistance_rate_ontology_table")) {
    e <- refq$table_contributors[refq$table_contributors$table == slot &
                                   is.na(refq$table_contributors$row), ]
    expect_identical(e$n_departments, 8L, info = slot)
    expect_identical(e$n_patients, 8L, info = slot)
  }
})

test_that("a blank day count contributes to no table", {
  # A blank day count leaves its stay out of that factor's row (§13.1.6).
  # The level columns of the risk time hold no blanks — the comment on them
  # in `.table_contributors()` says why — so a blank never hides a substance
  # level there; the device columns keep their blanks, and the stay blanked
  # here is department 2's only answer to the ventilator counts, so
  # department 2 leaves those rows with it. The stay blanked here holds no
  # other device-days, so its device presence leaves either way. An import
  # computes the ventilator days from the entered invasive and non-invasive
  # ventilation days; what a blank form item leaves in the dataset is the
  # blank entered days and an NA computed from them, which is what the
  # fixture blanks here. A published reference withholds the entries of the
  # usage rows that the 1 stay leaves (§13.1.6), so the counts are read before
  # the withholding.
  ds <- make_two_department_patient_ds()
  ds$surveillanceEndData$niv_days[2] <- NA_integer_
  ds$surveillanceEndData$vs_days[2] <- NA_integer_
  ref <- calculate_unwithheld_reference_data(ds, use_cache = FALSE)
  e <- ref$table_contributors[ref$table_contributors$table ==
                                "dev_ass_incidence_density_rate_table" &
                                is.na(ref$table_contributors$row), ]
  expect_identical(e$n_departments, 1L)
  expect_identical(e$n_patients, 1L)
  # The blank stay's twelve patient-days leave the niv and vs usage rows
  # with its unknown days: the rows divide the one answering stay's fourteen
  # patient-days in department 1, whose department and patient are the only
  # contributors — patient-days stand and the other day rows keep the day
  # family (§13.1.6).
  u <- ref$table_contributors[ref$table_contributors$table ==
                                "usage_density_rate_table", ]
  u <- u[!is.na(u$row), ]
  for (blanked in c("niv", "vs")) {
    hit <- u[u$row == blanked, ]
    expect_length(hit$n_patients, 1L)
    expect_identical(c(hit$n_departments, hit$n_patients), c(1L, 1L),
                     info = blanked)
  }
  whole <- ref$table_contributors[ref$table_contributors$table ==
                                    "usage_density_rate_table" &
                                    is.na(ref$table_contributors$row), ]
  expect_length(whole$n_patients, 1L)
  # The day family patient-days stand here, so the whole entry the day rows are
  # pinned to must hold numbers, or the equality below could pass with both sides
  # blank.
  expect_false(any(is.na(unlist(whole[c("n_departments", "n_patients")]))))
  other_day <- u[!(u$row %in% c("niv", "vs", "access_share", "watch_share",
                                "reserve_share")), ]
  expect_gt(nrow(other_day), 0L)
  for (i in seq_len(nrow(other_day))) {
    expect_identical(c(other_day$n_departments[i], other_day$n_patients[i]),
                     c(whole$n_departments, whole$n_patients),
                     info = other_day$row[i])
  }
  # Patient 2's stay records no patient-days, and the totals sum only the
  # days of the stays that record them (§13.2), so department 2 stands on
  # patient 1's twelve and
  # patient 3's six recorded days — 18 — beside department 1's fourteen. The
  # counts below read that state: both departments and the patients with
  # recorded days, patient 1 and patient 3, enter every day-family count;
  # patient 2, whose only stay records none, enters none of them. The
  # utilization table joins its receiving frame to these days, patient 2's
  # entry with no days of its own among them (§13.7).
  # Patient 3 of the extended fixture holds six known days and nothing else:
  # they feed the figures printed over department 2 and stand in the day
  # counts with the rest.
  ds <- make_blank_department_days_patient_ds()
  ds$surveillanceEndData$patient_days[3] <- NA_integer_
  contrib <- neoipcr:::.table_contributors(ds, use_cache = FALSE)
  level <- function(slot)
    contrib[contrib$table == slot & is.na(contrib$row), ]
  # The department totals: 14 in department 1 (stay 1) and 12 + 6 = 18 in
  # department 2, stay 3's blank days left out (§13.2); both positive, so
  # 2 departments. The patients with positive day groups are patient 1
  # (14 + 12) and patient 3 (6): 2.
  for (slot in c("usage_density_rate_table", "incidence_density_rate_table",
                 "abr_infection_rate_table",
                 "abr_infection_rate_ontology_table")) {
    expect_identical(level(slot)$n_departments, 2L, info = slot)
    expect_identical(level(slot)$n_patients, 2L, info = slot)
  }
  e <- level("antibiotic_utilization_table")
  expect_identical(e$n_departments, 2L)
  # The day frame's patients patient 1 and patient 3, joined with the
  # receiving patients patient 1 and patient 2: three over two departments.
  expect_identical(e$n_patients, 3L)
  e <- level("dev_ass_incidence_density_rate_table")
  expect_identical(e$n_departments, 1L)
  expect_identical(e$n_patients, 1L)
  # The usage table's patient-day rows stand: their denominator pools the
  # known department totals, 14 + 18 = 32, so every day row prints a figure
  # and counts the day family, the 2 and 2 derived above.
  urows <- contrib[contrib$table == "usage_density_rate_table" & !is.na(contrib$row), ]
  day_rows <- !urows$row %in% c("access_share", "watch_share", "reserve_share")
  expect_gt(sum(day_rows), 0L)
  expect_true(all(urows$n_departments[day_rows] == 2L))
  expect_true(all(urows$n_patients[day_rows] == 2L))
  # The rows of the Access, the Watch, and the Reserve share divide
  # substance-days, a denominator the blank leaves untouched: the fixture's five
  # substance-days stand on patient 1's first stay in department 1, so these rows
  # count that one department and that one patient.
  expect_identical(urows$n_departments[!day_rows], rep(1L, 3L))
  expect_identical(urows$n_patients[!day_rows], rep(1L, 3L))
  # The day tables read this dataset whole. With both department totals
  # known, no row is left without its denominator: the utilization table's
  # rate rows pool the one substance's 5 days over the 32 recorded
  # patient-days and print 5 / 32 * 1000 on the 1000-day scale.
  expect_no_error(get_usage_density_rate_table(ds, use_cache = FALSE))
  util <- get_antibiotic_utilization_table(ds, use_cache = FALSE)
  expect_gt(nrow(util), 0L)
  expect_false(any(is.na(util$pooled)))
  expect_equal(unique(util$pooled), 5 / 32 * 1000)
  # Through the department entry point, which carries no quartile of its own:
  # the dataset's 32 recorded days stand, so its Kish effective number weighs
  # the patients whose stays record days — patient 1's 14 + 12 = 26 and
  # patient 3's 6 — and drops patient 2, whose stay records none, from the
  # weights (§13.1.3, API design §13.1.4 item 3): (26 + 6)^2 / (26^2 + 6^2)
  # = 1024 / 712.
  own <- calculate_department_data(ds, use_cache = FALSE)
  expect_equal(own$metadata$kish_effective_patients, 1024 / 712)
})

test_that("a department that records no days leaves the usage day rows on the days that remain", {
  # Department 2's every stay now records no patient-days, so its total is
  # the missing one §13.2 keeps missing and it leaves the day counts — while
  # the usage table's day rows print their figures over department 1's
  # recorded fourteen days: the denominator is those days pooled table-wide,
  # skipping the stays that record none, and the keyed day rows count the
  # days that remain, not 0 and 0. A plain sum over the department totals
  # would blank the pooled denominator with department 2's `NA` and leave
  # the keyed rows without contributors where the table prints.
  ds <- make_blank_department_days_patient_ds()
  ds$surveillanceEndData$patient_days[c(2L, 3L, 4L)] <- NA_integer_
  contrib <- neoipcr:::.table_contributors(ds, use_cache = FALSE)
  level <- function(slot)
    contrib[contrib$table == slot & is.na(contrib$row), ]
  for (slot in c("usage_density_rate_table", "incidence_density_rate_table",
                 "abr_infection_rate_table",
                 "abr_infection_rate_ontology_table")) {
    expect_identical(level(slot)$n_departments, 1L, info = slot)
    expect_identical(level(slot)$n_patients, 1L, info = slot)
  }
  urows <- contrib[contrib$table == "usage_density_rate_table" & !is.na(contrib$row), ]
  day_rows <- !urows$row %in% c("access_share", "watch_share", "reserve_share")
  expect_gt(sum(day_rows), 0L)
  expect_true(all(urows$n_departments[day_rows] == 1L))
  expect_true(all(urows$n_patients[day_rows] == 1L))
})

test_that("a blank device count keeps the stay's days of the other devices", {
  # The builder pools each device on its own column: stay 3's blank
  # non-invasive ventilation count (and the ventilator total computed from
  # it) leaves department 2's `niv` and `vs` rows without a figure, yet its
  # seven invasive days stand in the `inv` row's denominator. The stay
  # therefore stands in the table's contributors beside department 1's CVC
  # days; a sum over all five columns at once would drop the whole stay on
  # the one blank and state one department and one patient where the rows
  # divide the days of two of each.
  ds <- make_two_department_patient_ds()
  ds$surveillanceEndData$patient_days[3] <- 9L
  ds$surveillanceEndData$inv_days[3] <- 7L
  ds$surveillanceEndData$niv_days[3] <- NA_integer_
  ds$surveillanceEndData$vs_days[3] <- NA_integer_
  ref <- calculate_reference_data(ds, use_cache = FALSE)
  e <- ref$table_contributors[ref$table_contributors$table ==
                                "dev_ass_incidence_density_rate_table" &
                                is.na(ref$table_contributors$row), ]
  expect_identical(e$n_departments, 2L)
  expect_identical(e$n_patients, 2L)
})

test_that("a device without a pooled figure leaves the count with its days", {
  # The stay blanking non-invasive ventilation and the ventilator total the
  # import computes from it leaves those devices' rows with its days, and
  # department 2 stays with the four days its other stay answered: the
  # ventilatory-support and non-invasive rows divide those four device-days,
  # and every stay with a known positive day of some device stands in the
  # count (§13.1.6). PVC and invasive ventilation hold no device-day
  # anywhere, so their rows divide no denominator and stand in no count.
  ds <- make_blank_department_days_patient_ds()
  ds$surveillanceEndData$niv_days[3] <- NA_integer_
  ds$surveillanceEndData$vs_days[3] <- NA_integer_
  ds$surveillanceEndData$niv_days[4] <- 4L
  ds$surveillanceEndData$vs_days[4] <- 4L
  ref <- calculate_reference_data(ds, use_cache = FALSE)
  e <- ref$table_contributors[ref$table_contributors$table ==
                                "dev_ass_incidence_density_rate_table" &
                                is.na(ref$table_contributors$row), ]
  expect_identical(e$n_departments, 2L)
  expect_identical(e$n_patients, 2L)
  t <- ref$dev_ass_incidence_density_rate_table
  expect_false(is.na(t$pooled[t$dev == "cvc"]))
  expect_equal(t$pooled[t$dev %in% c("vs", "niv")], c(0, 0))
  expect_true(all(is.na(t$pooled[t$dev %in% c("pvc", "inv")])))
})

test_that("the utilization entry leaves a department with no day total and no receiving entry", {
  # The utilization departments leave by department, not by patient: when
  # department 2's every stay records no days its total goes missing (§13.2)
  # and, with no substance entry standing there either — patient 1's
  # department-1 entry of the stay ending on event 2 is the receiving frame's
  # only row — department 2 and its patients, patient 3's six days among them,
  # stand in the entry nowhere. A count taken at the patients would still name
  # patient 3, whose only days leave with the department.
  ds <- make_blank_department_days_patient_ds()
  ds$surveillanceEndData$patient_days[c(2L, 3L, 4L)] <- NA_integer_
  ds$substanceDays <- ds$substanceDays[
    ds$substanceDays$event_key == 2L, , drop = FALSE]
  contrib <- neoipcr:::.table_contributors(ds, use_cache = FALSE)
  e <- contrib[contrib$table == "antibiotic_utilization_table" &
                 is.na(contrib$row), ]
  expect_identical(e$n_departments, 1L)
  expect_identical(e$n_patients, 1L)
})

test_that("an entry outliving its stay chain keeps the rate rows' contributors", {
  # The table's rows come from the entries joined with the substance
  # metadata and read no patient-days: hang the only entry on an event key
  # no stay carries and the table stands with its rows over the dataset's
  # patient-days while no patient is reached. The entry then states the
  # departments and patients whose counted day totals those rows divide,
  # not 0 and 0 — the 0-and-0 entry is for the table without a row.
  ds <- make_risk_time_test_ds(
    n_dep = 2L, patient_days = c(100L, 100L),
    entry_departments = 1:2, entry_days = 3L)
  ds$substanceDays <- make_test_substance_days(
    999L, index = 1L, substance_code = "J01CA04", days = 3L)
  expect_gt(nrow(get_antibiotic_utilization_table(ds, use_cache = FALSE)), 0L)
  contrib <- neoipcr:::.table_contributors(ds, use_cache = FALSE)
  e <- contrib[contrib$table == "antibiotic_utilization_table" &
                 is.na(contrib$row), ]
  expect_identical(e$n_departments, 2L)
  expect_identical(e$n_patients, 2L)
})

test_that("a stay without patient-day but with antibiotic days stands in the usage table", {
  # The Access share divides Access substance-days by all substance-days
  # (§13.6.1), so department 2's stay of no patient-day but five antibiotic
  # days stands in that row's denominator and joins the table's
  # contributors; the incidence table, whose rows all divide patient-days,
  # keeps the plain day rule.
  ds <- make_patient_entry_test_ds(
    n_dep = 2L, patients_per_department = 1L, stay_days = c(10L, 0L),
    entries = tibble::tibble(patient_key = 2L, substance_code = "J01CA04",
                             days = 5L))
  ref <- calculate_reference_data(ds, use_cache = FALSE)
  level <- function(slot)
    ref$table_contributors[ref$table_contributors$table == slot &
                             is.na(ref$table_contributors$row), ]
  e <- level("usage_density_rate_table")
  expect_identical(e$n_departments, 2L)
  expect_identical(e$n_patients, 2L)
  e <- level("incidence_density_rate_table")
  expect_identical(e$n_departments, 1L)
  expect_identical(e$n_patients, 1L)
  e <- level("antibiotic_utilization_table")
  expect_identical(e$n_departments, 2L)
  expect_identical(e$n_patients, 2L)
})

test_that("the infectious-agent tables count fewer than the whole dataset where a department has no infection", {
  # Three departments of 50 patient-days each, infections only in the
  # first two: a whole-dataset count — of its days or of its patients —
  # passes none of the infectious-agent assertions below.
  ds <- make_sec_bsi_departments_test_ds()
  ref <- calculate_reference_data(ds, use_cache = FALSE)
  level <- function(slot)
    ref$table_contributors[ref$table_contributors$table == slot &
                             is.na(ref$table_contributors$row), ]
  for (slot in c("usage_density_rate_table", "incidence_density_rate_table",
                 "dev_ass_incidence_density_rate_table",
                 "abr_infection_rate_table",
                 "abr_infection_rate_ontology_table")) {
    expect_identical(level(slot)$n_departments, 3L, info = slot)
    expect_identical(level(slot)$n_patients, 3L, info = slot)
  }
  for (slot in c("infectious_agent_detection_rate_per_agent_table",
                 "infectious_agent_detection_rate_per_agent_ontology_table",
                 "infectious_agent_detection_rate_per_inf_type_table",
                 "resistance_test_rate_table",
                 "infectious_agent_resistance_rate_table",
                 "infectious_agent_resistance_rate_ontology_table",
                 "secondary_bsi_rate_table")) {
    expect_identical(level(slot)$n_departments, 2L, info = slot)
    expect_identical(level(slot)$n_patients, 2L, info = slot)
  }
  for (slot in c("patients_exposed_table", "surgery_rate_table")) {
    expect_identical(level(slot)$n_departments, 3L, info = slot)
    expect_identical(level(slot)$n_patients, 3L, info = slot)
  }
})

test_that("the contributors' marks blank the patients, whole rows included, and keep the departments", {
  ref <- calculate_reference_data(make_calc_test_ds(), use_cache = FALSE)
  slot <- "table_contributors"
  partial <- withhold_cells(
    ref, slot, part = "n_patients",
    keys = c(table = "usage_density_rate_table"))
  i <- which(partial[[slot]]$table == "usage_density_rate_table")
  expect_gt(length(i), 0L)
  expect_true(all(is.na(partial[[slot]]$n_patients[i])))
  expect_false(any(is.na(partial[[slot]]$n_departments[i])))
  whole <- withhold_cells(
    ref, slot, keys = c(table = "usage_density_rate_table"))
  j <- which(whole[[slot]]$table == "usage_density_rate_table")
  expect_true(all(is.na(whole[[slot]]$n_patients[j])))
  expect_true(all(is.na(whole[[slot]]$n_departments[j])))
  # A subset key on the §13.8.5 table names its whole set of entries — the
  # table-level one and every per-row one — as the machinery's roxygen
  # documents; only the full key reaches a single entry. This drives the
  # ABR-infection table on `make_resistance_calc_test_ds()`: `make_calc_test_ds()`
  # withholds its overall SSI cell, so §13.10.4 removes the ABR-infection table
  # whole and there is no entry left to mark, while this fixture holds that cell
  # standing and the table arrives with its resistance-category entries. The
  # usage-table marks above stay on `make_calc_test_ds()`, which keeps that table.
  ref_res <- calculate_reference_data(
    repeat_departments(make_resistance_calc_test_ds()), use_cache = FALSE)
  abr <- "abr_infection_rate_table"
  multi <- withhold_cells(ref_res, slot, part = "n_patients", keys = c(table = abr))
  m <- which(multi[[slot]]$table == abr)
  expect_gt(length(m), 1L)
  expect_true(all(is.na(multi[[slot]]$n_patients[m])))
  expect_false(any(is.na(multi[[slot]]$n_departments[m])))
  one <- withhold_cells(
    ref_res, slot, part = "n_patients",
    keys = c(table = abr, abr = "3gcr", row = "Total"))
  s <- which(one[[slot]]$table == abr & !is.na(one[[slot]]$abr) &
               one[[slot]]$abr == "3gcr" & one[[slot]]$row == "Total")
  expect_identical(length(s), 1L)
  expect_true(is.na(one[[slot]]$n_patients[s]))
  kept <- setdiff(which(one[[slot]]$table == abr), s)
  expect_false(any(is.na(one[[slot]]$n_patients[kept])))
  # A mark on the contributors touches the slot it names and nothing else:
  # the remaining slots, classed dataset though it is, stand unchanged.
  expect_s3_class(whole, "neoipcr_ref_ds")
  others <- setdiff(names(ref), c(slot, "withheld"))
  for (name in others)
    expect_identical(whole[[name]], ref[[name]], info = name)
})

test_that("the contributors stay out of the rate-definition stamps and join no benchmark table", {
  # The stamp list names the tables get_benchmark_data() joins and the report
  # lists under §13.1.7; contributors are neither. The benchmark carries the
  # reference's frame unjoined under its name, so the Partner Report can
  # state contributors beside the figures it compares (§13.11.2), withheld
  # marks included; a department dataset has none, and their presence lists
  # nothing as incomparable.
  ref_ds <- make_calc_test_ds()
  own <- calculate_department_data(make_calc_test_ds(), use_cache = FALSE)
  ref <- calculate_reference_data(ref_ds, use_cache = FALSE)
  expect_false("table_contributors" %in%
                 as.character(ref$metadata$rate_definitions$table))
  merged <- suppressWarnings(get_benchmark_data(own = own, ref = ref))
  # The slot is the benchmark's own, keyed by dataset name; it joins none of
  # the compared tables, which is what the join loop below the slot shows.
  expect_true("table_contributors" %in% names(merged))
  expect_null(merged$table_contributors[["own"]])
  carried <- merged$table_contributors[["ref"]]
  expect_identical(nrow(carried), nrow(ref$table_contributors))
  expect_identical(carried, ref$table_contributors)
  expect_identical(nrow(merged$not_comparable), 0L)
  # A mark on the reference's contributors rides into the benchmark: a
  # coordinate naming a table alone reaches every entry of that table
  # (§13.1.6), so its whole-table entry and each of its rows arrive with their
  # patients blanked, the departments kept.
  marked <- withhold_cells(
    ref, "table_contributors", part = "n_patients",
    keys = c(table = "usage_density_rate_table"))
  merged <- suppressWarnings(get_benchmark_data(own = own, ref = marked))
  carried <- merged$table_contributors[["ref"]]
  usage <- which(carried$table == "usage_density_rate_table")
  expect_gt(length(usage), 1L)
  expect_true(all(is.na(carried$n_patients[usage])))
  # The reference's own disclosure-control marks blank the keyed SSI entries
  # through the carry of §13.1.6, and the table's whole entry beside them once
  # the overall row is among the withheld rows — the whole entry states that
  # row's scope. Outside the usage table the blanked patients are exactly the
  # withheld SSI rows and the whole entry, and those rows hold the carried
  # frame's only blanked departments — the carry blanks both columns, nothing
  # else.
  ssi_marks <- ssi_withheld_rows(ref_ds, ref)
  expect_false(ssi_marks$whole_table)
  expect_true("overall" %in% ssi_marks$keyed)
  ssi_keyed <- which(carried$table == "ssi_rate_table" & !is.na(carried$row) &
                      carried$row %in% ssi_marks$keyed)
  ssi_whole <- which(carried$table == "ssi_rate_table" & is.na(carried$row))
  # §13.10.4 withholds the SSI overall row, and the §13.1.6 carry reaches the
  # SSI's entry in every pooled table that keys a row by infection type, not
  # the SSI rate table alone: the secondary-BSI table's `ssi` row and the
  # per-infection-type detection table's `ssi` row arrive blanked beside the SSI
  # table's own keyed rows and its whole entry. Read by key, not copied off the
  # output, so the set stays pinned exactly.
  inf_ssi <- which(carried$table %in%
                     c("secondary_bsi_rate_table",
                       "infectious_agent_detection_rate_per_inf_type_table") &
                     !is.na(carried$row) & carried$row == "ssi")
  # Beside these carries the §13.10.4 cascade itself marks contributors
  # coordinates: every entry of both infectious-agent detection tables, whose
  # figures state the confirmed infections the withheld overall cell hides, and
  # the whole-table entry of each type-wide table. Read those marks off the
  # dataset's own index and locate them in the carried frame, so the expected
  # set names the cascade's marks as the edition recorded them and not as a
  # guess at the blanked output.
  cascade_blank <- .contrib_blank_positions(ref, carried)
  expect_gt(length(cascade_blank), 0L)
  expect_gt(length(ssi_keyed), 0L)
  # The overall row of the operations is withheld for its 2 departments, and its
  # entry with it. The table's own entry counts all patients and stands.
  operations <- which(carried$table == "surgery_rate_table" &
                        carried$row %in% "overall")
  expect_length(operations, 1L)
  expect_identical(which(is.na(carried$n_patients)),
                   sort(unique(c(usage, ssi_keyed, ssi_whole, inf_ssi,
                                 operations, cascade_blank))))
  expect_identical(which(is.na(carried$n_departments)),
                   sort(unique(c(ssi_keyed, ssi_whole, inf_ssi, operations,
                                 cascade_blank))))
  # A stale mark: the frame the dataset carries was computed again after the
  # mark was set and still holds its numbers, the way a dataset serialized
  # around a mark can. The benchmark blanks it all the same on its way out,
  # patients blanked and departments kept; the check guarding that blanking
  # over the carried frames never fires here, where the blanking pass runs
  # first — a test of its own drives it below.
  stale <- marked
  stale$table_contributors <- ref$table_contributors
  merged <- suppressWarnings(get_benchmark_data(own = own, ref = stale))
  carried <- merged$table_contributors[["ref"]]
  usage <- which(carried$table == "usage_density_rate_table")
  expect_gt(length(usage), 1L)
  expect_true(all(is.na(carried$n_patients[usage])))
  # The re-blanking of the stale frame leaves the control's own blanked rows
  # untouched: the same rows stand blanked as above, located again in this
  # pass's own frame — the overall row's carry to the whole-table entry rides
  # in the re-blanking as it did in the original mark.
  ssi_keyed <- which(carried$table == "ssi_rate_table" & !is.na(carried$row) &
                      carried$row %in% ssi_marks$keyed)
  ssi_whole <- which(carried$table == "ssi_rate_table" & is.na(carried$row))
  inf_ssi <- which(carried$table %in%
                     c("secondary_bsi_rate_table",
                       "infectious_agent_detection_rate_per_inf_type_table") &
                     !is.na(carried$row) & carried$row == "ssi")
  # The cascade's own blanking rides into the re-blanking of this pass too,
  # read again from the index against this pass's frame.
  stale_blank <- .contrib_blank_positions(ref, carried)
  expect_identical(which(is.na(carried$n_patients)),
                   sort(unique(c(usage, ssi_keyed, ssi_whole, inf_ssi,
                                 operations, stale_blank))))
  expect_identical(which(is.na(carried$n_departments)),
                   sort(unique(c(ssi_keyed, ssi_whole, inf_ssi, operations,
                                 stale_blank))))
})

test_that("a dataset saved before the carry is refused where its entry still stands", {
  # The carried check is the backstop for datasets this build did not blank: a
  # dataset as a build before the carry saved it — the overall row withheld, its
  # keyed entry blank, and the table's own entry left holding the numbers the
  # old build left there — is refused by the public check with both ways out
  # named, so the withheld row's figures cannot leave the package serialized.
  # No compatibility marker reads the old shape differently: the refusal is the
  # behaviour, and the dataset is recalculated.
  res <- calculate_reference_data(make_ssi_min_ds(
    code = c(rep("PAK.FC.AA", 9L), rep("PAM.MK.AA", 13L)),
    department = c(rep(1L, 6L), rep(2L, 3L), rep(1L, 3L), rep(2L, 6L),
                   rep(3L, 4L)),
    ssi_cases = c(1L, 2L, 13L)), use_cache = FALSE)
  old_before <- res$table_contributors[
    res$table_contributors$table == "ssi_rate_table" &
      is.na(res$table_contributors$row), ]
  expect_gt(nrow(old_before), 0L)
  expect_false(any(is.na(unlist(
    old_before[c("n_departments", "n_patients")]))))
  marked <- withhold_cells(res, "ssi_rate_table", keys = c(row_kind = "overall"))
  contrib <- marked$table_contributors
  wi <- which(contrib$table == "ssi_rate_table" & is.na(contrib$row))
  expect_length(wi, 1L)
  # Stand the entry back up as the earlier build saved it: the mark reaches only
  # its own blanked keyed entry, not this one.
  contrib$n_departments[wi] <- old_before$n_departments[[1]]
  contrib$n_patients[wi] <- old_before$n_patients[[1]]
  marked$table_contributors <- contrib
  cnd <- expect_error(check_neoipcr_rep_ds(marked),
                      class = "neoipcr_withheld_value")
  expect_match(conditionMessage(cnd), "contributors entry", fixed = TRUE)
})

test_that("the backstop refuses a row mark whose table cannot name its entries", {
  # A table stored before it carried the column naming its per-row entries cannot
  # say which contributors a mark reaches; the mark is refused where the slot
  # holds entries of the table, whose numbers the check could not find. The
  # figures stand blanked, so only the missing column refuses. With the column
  # present the same mark finds no entry holding a number and passes: the
  # refusal is the missing column, not the mark.
  ds <- list(
    withheld = neoipcr:::withheld_mark(NULL, "ssi_rate_table",
                                       keys = c(row_kind = "overall")),
    ssi_rate_table = tibble::tibble(
      row_kind = "overall", level = NA_character_, parent_group = NA_character_,
      n_procedures = NA_integer_, n_ssi = NA_integer_),
    table_contributors = tibble::tibble(
      table = "ssi_rate_table", abr = NA_character_, row = "overall",
      n_departments = NA_integer_, n_patients = NA_integer_))
  expect_error(neoipcr:::.assert_withheld_cells_blank(ds),
               class = "neoipcr_withheld_value")
  ds$ssi_rate_table$row_id <- "overall"
  expect_no_error(neoipcr:::.assert_withheld_cells_blank(ds))
})

test_that("the backstop passes a dataset that holds no entry of the marked table", {
  # A dataset saved before the slot existed carries the marks and no
  # `table_contributors` slot, and its table names no row: no entry can state a
  # withheld number, so nothing stands and the mark passes — with 1 the slot
  # absent, 2 with it holding no entry at all, and 3 with it holding entries of
  # other tables only; shape 3 is what separates this from any slot with rows.
  # NEOIPC-PERMANENT(dataset-format): see `.assert_withheld_cells_blank()`.
  # The refusal of the missing column reaches only the datasets whose entries
  # of the marked table the mark could leave holding a number.
  ds <- list(
    withheld = neoipcr:::withheld_mark(NULL, "ssi_rate_table",
                                       keys = c(row_kind = "overall")),
    ssi_rate_table = tibble::tibble(
      row_kind = "overall", level = NA_character_, parent_group = NA_character_,
      n_procedures = NA_integer_, n_ssi = NA_integer_))
  expect_no_error(neoipcr:::.assert_withheld_cells_blank(ds))
  ds$table_contributors <- tibble::tibble(
    table = character(), abr = character(), row = character(),
    n_departments = integer(), n_patients = integer())
  expect_no_error(neoipcr:::.assert_withheld_cells_blank(ds))
  ds$table_contributors <- tibble::tibble(
    table = "usage_density_rate_table", abr = NA_character_, row = "total",
    n_departments = NA_integer_, n_patients = NA_integer_)
  expect_no_error(neoipcr:::.assert_withheld_cells_blank(ds))
})

test_that(".assert_benchmark_cells_blank refuses a benchmark whose carried contributors frame shows a marked figure", {
  # The masking pass runs first, so the check never fires in the pipeline; it
  # is the backstop for a blanking regression over the carried frames, driven
  # directly: the frame under the dataset's name still shows counts a
  # whole-table mark covers, which must abort — as the merged-table backstop
  # is driven on its own figures in test-calc-api-withheld.R.
  ds <- list(
    withheld = neoipcr:::withheld_mark(NULL, "table_contributors"),
    table_contributors = tibble::tibble(
      table = "usage_density_rate_table", abr = NA_character_,
      row = NA_character_, n_departments = 1L, n_patients = 1L))
  benchmark <- list(
    table_contributors = list(
      ref = tibble::tibble(
        table = "usage_density_rate_table", abr = NA_character_,
        row = NA_character_, n_departments = 1L, n_patients = 3L)))
  expect_error(
    neoipcr:::.assert_benchmark_cells_blank(benchmark, ds, "_ref", "ref"),
    class = "neoipcr_withheld_value")
  # Keyed marks, the coordinate §13.11.2 takes when it withholds one entry's
  # patients: a mark whose key matches a standing figure aborts — the
  # keyed-row branch reaching that row — and a mark whose key matches no row
  # holds nothing to keep missing, as the merged-table path's unmatched key
  # does.
  keyed <- list(
    withheld = neoipcr:::withheld_mark(
      NULL, "table_contributors", part = "n_patients",
      keys = c(table = "usage_density_rate_table")),
    table_contributors = ds$table_contributors)
  expect_error(
    neoipcr:::.assert_benchmark_cells_blank(benchmark, keyed, "_ref", "ref"),
    class = "neoipcr_withheld_value")
  unmatched <- list(
    withheld = neoipcr:::withheld_mark(
      NULL, "table_contributors", part = "n_patients",
      keys = c(table = "resistance_test_rate_table")),
    table_contributors = ds$table_contributors)
  expect_no_error(
    neoipcr:::.assert_benchmark_cells_blank(benchmark, unmatched, "_ref", "ref"))
})

test_that("the mask blanks the carried frame at a keyed part and only there", {
  # The blanking at the carry reads the dataset's slot, so the mask's branch
  # over the carried frame runs where that blanking missed — the guard's own
  # ground, driven on an unblanked frame of several entries: the keyed part
  # mark blanks its entry's `n_patients`, keeps that entry's
  # `n_departments`, and touches no other entry.
  entry <- function(table, d, p)
    tibble::tibble(table = table, abr = NA_character_, row = NA_character_,
                   n_departments = d, n_patients = p)
  carried <- dplyr::bind_rows(
    entry("usage_density_rate_table", 3L, 9L),
    entry("incidence_density_rate_table", 2L, 5L),
    entry("antibiotic_utilization_table", 1L, 4L))
  ds <- list(
    withheld = neoipcr:::withheld_mark(
      NULL, "table_contributors", part = "n_patients",
      keys = c(table = "usage_density_rate_table")),
    table_contributors = carried)
  benchmark <- list(table_contributors = list(ref = carried))
  masked <- neoipcr:::.withheld_mask_benchmark(benchmark, ds, "", "ref")
  frame <- masked$table_contributors$ref
  i <- which(frame$table == "usage_density_rate_table")
  expect_identical(length(i), 1L)
  expect_true(is.na(frame$n_patients[i]))
  expect_identical(frame$n_departments[i], 3L)
  expect_false(any(is.na(frame$n_patients[-i])))
  expect_false(any(is.na(frame$n_departments[-i])))
})

test_that("the benchmark refuses an unnamed dataset that carries contributors", {
  # An unnamed dataset is filed under the empty name, which `[[""]]` reads
  # back as nothing: the masking and the check could not reach its frame and
  # a report could not retrieve it. The call refuses it; an unnamed dataset
  # carrying neither contributors nor marks stays allowed, its columns
  # taking no suffix.
  own <- calculate_department_data(make_calc_test_ds(), use_cache = FALSE)
  ref <- calculate_reference_data(make_calc_test_ds(), use_cache = FALSE)
  expect_error(
    suppressWarnings(get_benchmark_data(own = own, ref)),
    class = "neoipcr_unnamed_benchmark_dataset")
  plain <- calculate_department_data(make_calc_test_ds(), use_cache = FALSE)
  expect_no_error(suppressWarnings(get_benchmark_data(own = own, plain)))
})

test_that("the carried contributors path skips a part it holds no column for", {
  # A stored index outlives the columns it was written against — its marks
  # are live input, not a fresh refusal — and a part the carried frame holds
  # no column of must pass as the merged-table path's own no-match `next`
  # does. Indexing the frame with such a part would append it as a column of
  # `NA`s, and the check, reading what the mask had just added, would find
  # only blanks: a corrupted frame ships while both passes report success.
  ds <- list(
    withheld = neoipcr:::withheld_mark(
      NULL, "table_contributors", part = "n_liquidations"),
    table_contributors = tibble::tibble(
      table = "usage_density_rate_table", abr = NA_character_,
      row = NA_character_, n_departments = 1L, n_patients = 1L))
  benchmark <- list(
    table_contributors = list(
      ref = tibble::tibble(
        table = "usage_density_rate_table", abr = NA_character_,
        row = NA_character_, n_departments = 1L, n_patients = 3L)))
  masked <- neoipcr:::.withheld_mask_benchmark(benchmark, ds, "", "ref")
  expect_false("n_liquidations" %in% names(masked$table_contributors$ref))
  expect_identical(masked$table_contributors$ref$n_patients, 3L)
  expect_no_error(
    neoipcr:::.assert_benchmark_cells_blank(masked, ds, "", "ref"))
})

test_that("the antibiotic-utilization rows count the day-or-receiving frame, not the day frame alone", {
  # Each utilization row prints a rate over the dataset's patient-days and a
  # share over the patients receiving any antibiotic, so its widest
  # denominator is the table's whole-contributor frame (§13.1.6). On
  # `make_contributor_families_test_ds()` that frame is three departments and
  # six patients — patient 6 holds a substance day and no counted day — which
  # the whole-table entry states and every row therefore states too; a row
  # taken at the day frame alone would name five patients and drop patient 6.
  ds <- make_contributor_families_test_ds()
  ref <- calculate_reference_data(ds, use_cache = FALSE)
  c <- ref$table_contributors
  rows <- c[c$table == "antibiotic_utilization_table" & !is.na(c$row), ]
  expect_gt(nrow(rows), 0L)
  expect_identical(unique(rows$n_departments), 3L)
  expect_identical(unique(rows$n_patients), 6L)
})

test_that("the secondary-BSI rows count every infection of their type", {
  # Each secondary-BSI row prints its follow-up rate over the followed-up
  # infections of its type and its follow-up share over every infection of the
  # type, so the row's widest denominator is the infections of the type. On
  # `make_sec_bsi_departments_test_ds()` the surgical-site infection in
  # department 2 has its follow-up left "Not asked": the ssi row counts
  # department 2 and its patient once, where the followed-up infections alone
  # would leave it at nothing.
  ds <- make_sec_bsi_departments_test_ds()
  ref <- calculate_reference_data(ds, use_cache = FALSE)
  c <- ref$table_contributors
  rows <- c[c$table == "secondary_bsi_rate_table" & !is.na(c$row), ]
  ssi <- rows[rows$row == "ssi", ]
  expect_identical(nrow(ssi), 1L)
  expect_identical(c(ssi$n_departments, ssi$n_patients), c(1L, 1L))
})

test_that("the per-infection-type rows count every infection of their type", {
  # Each per-infection-type row prints its detection rate over the tested
  # infections of its type and its tested share over every infection of the
  # type, so the row's widest denominator is the infections of the type, tested
  # or not. On `make_per_inf_type_untested_test_ds()` department 2's pneumonia
  # is recorded without a test result: the pneumonia row counts both departments
  # and both patients, where the tested infections alone would name one of each.
  ds <- make_per_inf_type_untested_test_ds()
  ref <- calculate_reference_data(ds, use_cache = FALSE)
  c <- ref$table_contributors
  rows <- c[c$table == "infectious_agent_detection_rate_per_inf_type_table" &
              !is.na(c$row), ]
  hap <- rows[rows$row == "hap", ]
  expect_identical(nrow(hap), 1L)
  expect_identical(c(hap$n_departments, hap$n_patients), c(2L, 2L))
})

test_that("the per-agent node rows divide the in-tree infections, the Total every confirmed one", {
  # A node row's widest denominator is its own: the infections with an in-tree
  # infectious agent, since the row's figures all divide that frame. The Total
  # divides every confirmed infection. On `make_out_of_tree_agent_test_ds()`,
  # where department 1's sepsis names Escherichia coli and department 2's a
  # code the list lacks and no node holds, every node row counts department 1
  # and its patient once, while the whole-table entry and the Total count both:
  # 3 and 6 with each department three times over.
  ds <- repeat_departments(make_out_of_tree_agent_test_ds())
  expect_warning(ref <- calculate_reference_data(ds, use_cache = FALSE),
                 class = "neoipcr_unknown_infectious_agent_code")
  c <- ref$table_contributors
  for (slot in c("infectious_agent_detection_rate_per_agent_table",
                 "infectious_agent_detection_rate_per_agent_ontology_table")) {
    level <- c[c$table == slot & is.na(c$row), ]
    expect_identical(c(level$n_departments, level$n_patients), c(6L, 6L),
                     info = slot)
    keyed <- c[c$table == slot & !is.na(c$row), ]
    total <- keyed[keyed$row == "Total", ]
    expect_identical(c(total$n_departments, total$n_patients), c(6L, 6L),
                     info = slot)
    nodes <- keyed[keyed$row != "Total", ]
    expect_gt(nrow(nodes), 0L)
    expect_identical(unique(nodes$n_departments), 3L, info = slot)
    expect_identical(unique(nodes$n_patients), 3L, info = slot)
  }
})

test_that("the completeness row's mask and the completeness counts name the same number of departments", {
  # The completeness row's contributor mask mirrors `get_resistance_test_counts()`'s
  # `holds()`, written again only for the patient grain those counts drop. On
  # `make_resistance_quartile_test_ds()` the categories split the eight
  # departments row by row — the 3GCR rows leave out the *Staphylococcus*
  # department of the eighth, the `if_3gcr` rows keep only the departments with
  # a resistant 3GCR — so each row's department count equals the counts frame's
  # department count for its category and condition. The contributors slot
  # carries counts, not department keys, so this pins the count a predicate
  # change alters; it cannot see a change that swaps membership at the same
  # per-row count. The departments stand three times over; the row of VRE, which
  # applies to none of their infectious agents, is withheld with its entry.
  ds <- repeat_departments(make_resistance_quartile_test_ds())
  ref <- calculate_reference_data(ds, use_cache = FALSE)
  c <- ref$table_contributors
  tc <- get_resistance_test_counts(ds, use_cache = FALSE)
  rows <- c[c$table == "resistance_test_rate_table" & !is.na(c$row), ]
  expect_identical(unique(rows$abr[is.na(rows$n_departments)]), "vre")
  rows <- rows[rows$abr != "vre", ]
  expect_gt(nrow(rows), 0L)
  for (i in seq_len(nrow(rows))) {
    depts <- unique(tc$department_key[
      tc$abr == rows$abr[i] & tc$cond == rows$row[i] & tc$total > 0L])
    expect_identical(rows$n_departments[i], length(depts),
                     info = paste(rows$abr[i], rows$row[i]))
  }
})

test_that("the usage table's rows of the AWaRe shares divide substance-days, not patient-days", {
  # The rows of the Access, the Watch, and the Reserve share divide
  # substance-days, so their contributors are the departments and patients
  # holding any substance-days: neither the day family the table's device and
  # milk rows divide, nor the day-or-receiving frame the whole entry pools. On
  # `make_contributor_families_test_ds()` patient 6 alone holds a substance day
  # and no counted day, so these rows count one department and one patient, the
  # device rows count three departments and five patients, and the whole entry six
  # patients. A row given the day family's counts would name five patients where
  # the substance frame holds one.
  ds <- make_contributor_families_test_ds()
  ref <- calculate_reference_data(ds, use_cache = FALSE)
  c <- ref$table_contributors
  row_entry <- function(row)
    c[c$table == "usage_density_rate_table" & !is.na(c$row) & c$row == row, ]
  for (row in c("access_share", "watch_share", "reserve_share")) {
    share <- row_entry(row)
    expect_identical(nrow(share), 1L, label = row)
    expect_identical(c(share$n_departments, share$n_patients), c(1L, 1L),
                     label = row)
  }
  day <- row_entry("cvc")
  expect_identical(c(day$n_departments, day$n_patients), c(3L, 5L))
})

test_that("each device row counts its own device's days, not the table's whole", {
  # A device row divides the days of its own device, so a device standing in one
  # department and patient counts one of each although the table's whole entry
  # pools every device. On `make_multipatient_contributors_test_ds()` patient 1
  # of department 1 holds five CVC days and patient 3 of department 2 four PVC
  # days, so the CVC and PVC rows each count one department and one patient while
  # the whole entry counts two of each. A device row given the table's whole
  # device counts would name two patients where its own device's days hold one.
  ds <- make_multipatient_contributors_test_ds()
  ref <- calculate_reference_data(ds, use_cache = FALSE)
  c <- ref$table_contributors
  slot <- "dev_ass_incidence_density_rate_table"
  row_entry <- function(row)
    c[c$table == slot & !is.na(c$row) & c$row == row, ]
  whole <- c[c$table == slot & is.na(c$row), ]
  expect_identical(c(whole$n_departments, whole$n_patients), c(2L, 2L))
  for (d in c("cvc", "pvc"))
    expect_identical(c(row_entry(d)$n_departments, row_entry(d)$n_patients),
                     c(1L, 1L), info = d)
  expect_lt(row_entry("cvc")$n_patients, whole$n_patients)
})

test_that("the completeness and per-infection-type rows count their patients, not their departments", {
  # A completeness row's patients are those holding a detection its row divides,
  # and a per-infection-type row's those of its type; where one department holds
  # several infected patients each number exceeds the departments. On
  # `make_multipatient_contributors_test_ds()` department 1's two patients and
  # department 2's one each carry a bloodstream infection of Escherichia coli
  # answered for 3GCR, so the 3GCR completeness row and the bloodstream-infection
  # row each count two departments and three patients, three times over here. A
  # row's patients replaced
  # by its departments would name six where nine patients hold it.
  ds <- repeat_departments(make_multipatient_contributors_test_ds())
  ref <- calculate_reference_data(ds, use_cache = FALSE)
  c <- ref$table_contributors
  compl <- c[c$table == "resistance_test_rate_table" & !is.na(c$row) &
               c$abr == "3gcr" & c$row == "routine", ]
  expect_identical(nrow(compl), 1L)
  expect_identical(c(compl$n_departments, compl$n_patients), c(6L, 9L))
  inf <- c[c$table == "infectious_agent_detection_rate_per_inf_type_table" &
             !is.na(c$row) & c$row == "bsi", ]
  expect_identical(nrow(inf), 1L)
  expect_identical(c(inf$n_departments, inf$n_patients), c(6L, 9L))
  expect_gt(compl$n_patients, compl$n_departments)
  expect_gt(inf$n_patients, inf$n_departments)
})

# The entry a row of pooled table `slot` names in `table_contributors`, read off
# §13.1.6's own key vocabulary: the row-id column, the token a blank row id takes,
# and whether the resistance category rides beside it. Stated here apart from
# `.contributors_row_of`, so a withheld row whose map reads the wrong column or
# drops a token cannot agree with this and leave its entry standing unnoticed.
.contrib_key_of_test <- function(slot, r) {
  row_col <- switch(slot,
    incidence_density_rate_table = "inf",
    infectious_agent_detection_rate_per_inf_type_table = "inf",
    usage_density_rate_table = "factor",
    patients_exposed_table = "factor",
    surgery_rate_table = "pro_cat",
    ssi_rate_table = "row_id",
    dev_ass_incidence_density_rate_table = "dev",
    secondary_bsi_rate_table = "event_type_key",
    resistance_test_rate_table = "cond",
    infectious_agent_detection_rate_per_agent_table = "node_id",
    infectious_agent_detection_rate_per_agent_ontology_table = "node_id",
    abr_infection_rate_table = "node_id",
    abr_infection_rate_ontology_table = "node_id",
    infectious_agent_resistance_rate_table = "node_id",
    infectious_agent_resistance_rate_ontology_table = "node_id",
    antibiotic_utilization_table = "row_id",
    rlang::abort(paste0(".contrib_key_of_test: no row column stated for ", slot),
                 .internal = TRUE))
  na_row <- switch(slot,
    infectious_agent_detection_rate_per_agent_table = "Total",
    infectious_agent_detection_rate_per_agent_ontology_table = "Total",
    abr_infection_rate_table = "Total",
    abr_infection_rate_ontology_table = "Total",
    antibiotic_utilization_table = "no_atc_group",
    NA_character_)
  carries_abr <- slot %in% c(
    "resistance_test_rate_table",
    "abr_infection_rate_table", "abr_infection_rate_ontology_table",
    "infectious_agent_resistance_rate_table",
    "infectious_agent_resistance_rate_ontology_table")
  v <- r[[row_col]]
  row <- if (is.na(v)) na_row else as.character(v)
  abr <- if (carries_abr) as.character(r[["abr"]]) else NA_character_
  list(row = row, abr = abr, blank = is.na(v))
}

test_that("a withheld row carries to the entry its own row names, in every pooled table", {
  # `.contributors_rows_marked()` resolves the entry through the same helper the
  # backstop check uses, so a table the map omits or maps to the wrong column is
  # left standing by both and no benchmark mask catches it. This pins each table
  # of `.contributors_row_of` against the key vocabulary §13.1.6 states, deriving
  # the expected entry independently of the map (`.contrib_key_of_test`). For each
  # table it withholds one ordinary data row — whose own entry blanks while its
  # siblings and the whole-table entry stand — pinning the row-id column and, for
  # the `abr` tables, the resistance category paired beside it; and where the table
  # has a blank row id standing for a token, it withholds that row too, pinning
  # the token substitution (the antibiotic codeless row and the density
  # tables' Total row; the per-agent Total row goes through the carry branch
  # below). A
  # map that reads `cond` without `abr`, or the antibiotic codeless row without its
  # `no_atc_group` token, matches no keyed entry and leaves the target standing.
  ref <- calculate_reference_data(repeat_departments(make_calc_test_ds()),
                                  use_cache = FALSE)
  # The §13.10.4 cascade reaches every entry of both infectious-agent
  # detection tables and the whole-table entry of the per-infection-type and
  # secondary-BSI tables on this fixture, whose overall SSI row is suppressed
  # at calculation. Read those marks from the edition's own index: an entry
  # the cascade blanked arrives blank, as the SSI rate table's own entry does
  # under its suppression, and is pinned as arriving blank below. Where the
  # marks cover every entry of a table, no per-row carry runs on it here: the
  # carry of the two detection tables drives, in full, on the edition at the
  # foot of the test, which the cascade does not reach.
  cc_marked <- .contrib_blank_positions(ref, ref$table_contributors)
  cc_here <- ref$table_contributors
  whole_blank_slots <- unique(cc_here$table[cc_marked[
    is.na(cc_here$row[cc_marked]) & is.na(cc_here$abr[cc_marked])]])
  cols <- c("n_departments", "n_patients")
  # The header's carry checks on the edition `base`, over `slots`.
  # `whole_arrived_blank` names the tables whose whole-table entry the
  # cascade blanked on this edition; their entries arrive blank and are
  # pinned as arriving blank, and a table whose every keyed entry arrives
  # blank carries nothing further here.
  run_carry_checks <- function(base, slots, whole_arrived_blank) {
    cc <- base$table_contributors
    # A table the §13.10.4 cascade removed whole carries no contributors entry
    # at all (pinned by the test above), and its slot holds no row to
    # withhold, so this per-row carry loop has nothing to drive on it. Read
    # the removals from the index the same way, and assert the emptiness that
    # stands for them here.
    whole_removed <- .whole_removed_tables(base)
    held <- function(e) !any(is.na(unlist(e[cols])))
    key_str <- function(e) paste(e$table, e$abr, e$row, sep = "\t")
    entry_of <- function(tbl, key) {
      hit_row <- if (is.na(key$row)) is.na(cc$row) else !is.na(cc$row) & cc$row == key$row
      hit_abr <- if (is.na(key$abr)) is.na(cc$abr) else !is.na(cc$abr) & cc$abr == key$abr
      cc[cc$table == tbl & hit_row & hit_abr, ]
    }
    # Withhold the data row `target` of `slot` whole: its own entry blanks, every
    # keyed entry that held numbers before still does (the target apart), and the
    # whole-table entry keeps the state it arrived in — except where
    # §13.1.6's carry reaches it, which the caller names by `whole_goes`: the
    # target is then a row whose scope the whole-table entry states, and both the
    # entry and the row's own entry blank.
    check_target <- function(slot, tbl, target, whole_goes = FALSE) {
      keys_cols <- neoipcr:::.withheld_slot_keys(slot)
      key <- .contrib_key_of_test(slot, tbl[target, , drop = FALSE])
      tgt_str <- key_str(list(table = slot, abr = key$abr, row = key$row))
      keyed_before <- cc[cc$table == slot & !is.na(cc$row), ]
      held_str <- key_str(keyed_before[vapply(seq_len(nrow(keyed_before)),
        function(j) held(keyed_before[j, ]), logical(1)), ])
      # A sibling that held numbers must survive, or a whole-table blanking would
      # pass for a per-row carry. The target is itself not a survivor to keep
      # standing for any target: its entry may be the one that comes down with the
      # whole-table entry, and its blanking is pinned below.
      survivors0 <- setdiff(held_str, tgt_str)
      expect_true(length(survivors0) > 0L, info = slot)
      keys <- vapply(keys_cols,
        function(cn) as.character(tbl[[cn]][target]), character(1))
      after <- withhold_cells(base, slot, keys = keys)$table_contributors
      keyed_after <- after[after$table == slot & !is.na(after$row), ]
      tgt <- keyed_after[key_str(keyed_after) == tgt_str, ]
      expect_true(nrow(tgt) == 1L && all(is.na(unlist(tgt[cols]))), info = slot)
      survivors <- setdiff(survivors0, tgt_str)
      survivor_rows <- keyed_after[key_str(keyed_after) %in% survivors, ]
      # Each survivor is a distinct keyed entry, so a missing or blanked one fails:
      # the row count pins that none were dropped, and `held` that none were blanked.
      expect_true(nrow(survivor_rows) == length(survivors) &&
                    all(vapply(seq_len(nrow(survivor_rows)),
                      function(j) held(survivor_rows[j, ]), logical(1))), info = slot)
      whole <- after[after$table == slot & is.na(after$row), ]
      expect_true(nrow(whole) == 1L, info = slot)
      # The entry keeps whatever it arrived with and comes down only under the
      # carry: this fixture's SSI rate table entry arrives blank, because the
      # calculation already carries its suppressed overall row.
      whole_arrived <- held(cc[cc$table == slot & is.na(cc$row), ])
      expect_identical(held(whole), whole_arrived && !whole_goes, info = slot)
    }
    for (slot in slots) {
      tbl <- base[[slot]]
      # A cascade-removed table has no row and no entry: nothing carries, and the
      # emptiness stands for that. Its removal is pinned as a whole elsewhere.
      if (slot %in% whole_removed) {
        expect_identical(nrow(cc[cc$table == slot, ]), 0L, info = slot)
        next
      }
      # The whole-table entry and the target rows must hold numbers before the
      # mark, or a blank below proves nothing — except in the SSI rate table,
      # where this fixture suppresses the overall row at calculation, and in the
      # tables the cascade's entry marks reach, where the marks blank the
      # whole-table entry: there it arrives blank (the carries themselves are
      # each pinned by a test of its own).
      whole_before <- entry_of(slot, list(row = NA, abr = NA))
      if (identical(slot, "ssi_rate_table") || slot %in% whole_arrived_blank)
        expect_true(nrow(whole_before) == 1L && !held(whole_before), info = slot)
      else
        expect_true(nrow(whole_before) == 1L && held(whole_before), info = slot)
      blank_i_raw <- vapply(seq_len(nrow(tbl)),
        function(i) .contrib_key_of_test(slot, tbl[i, , drop = FALSE])$blank, logical(1))
      held_row <- vapply(seq_len(nrow(tbl)), function(i) {
        e <- entry_of(slot, .contrib_key_of_test(slot, tbl[i, , drop = FALSE]))
        nrow(e) == 1L && held(e)
      }, logical(1))
      data_i <- which(!blank_i_raw & held_row)
      # A withheld Total row of a per-agent table takes the table's own entry
      # down with it (§13.1.6: the entry counts the patients of the infections
      # the Total row divides), so the Total row is withheld as a `whole_goes`
      # target here and every other keyed entry must stand; a withheld node row
      # keeps the entry (its own test above). The SSI overall row is excluded
      # from the targets here: its mark carries to the entry whose scope it is,
      # the fixture suppresses that row at calculation, and both its carry and
      # its bound are the tests above. The density tables' Total rows keep the
      # entry standing: their entry counts every patient-day contributor, while
      # their Total row divides only what the §13.8.5 leave-out of that
      # resistance category lets stand.
      if (identical(slot, "ssi_rate_table")) {
        data_i <- data_i[tbl$row_id[data_i] != "overall"]
      }
      if (length(data_i) == 0L) {
        # A standing table without a single held keyed entry is only this
        # sweep's business when the cascade's entry marks cover it whole: any
        # other blanking of every keyed entry is a defect the sweep refuses
        # here, the same way it refused an empty held set before the marks.
        # The covered slot's entries all arrive blank with the withheld
        # denominator, which stands pinned here; the table's own row carry,
        # with its Total and token rows, runs on the edition the cascade does
        # not reach at the foot of the test.
        expect_true(slot %in% whole_arrived_blank, info = slot)
        keyed_all <- cc[cc$table == slot & !is.na(cc$row), ]
        expect_true(nrow(keyed_all) > 0L &&
                      all(vapply(seq_len(nrow(keyed_all)),
                        function(j) !held(keyed_all[j, ]), logical(1))),
                    info = slot)
        next
      }
      check_target(slot, tbl, data_i[[1]])
      if (slot %in% c("infectious_agent_detection_rate_per_agent_table",
                      "infectious_agent_detection_rate_per_agent_ontology_table")) {
        total_i <- intersect(which(is.na(tbl$node_id)), which(held_row))
        expect_true(length(total_i) == 1L, info = slot)
        check_target(slot, tbl, total_i, whole_goes = TRUE)
      }
      token_i <- which(blank_i_raw & held_row)
      if (slot %in% c("infectious_agent_detection_rate_per_agent_table",
                      "infectious_agent_detection_rate_per_agent_ontology_table"))
        token_i <- setdiff(token_i, which(is.na(tbl$node_id)))
      if (length(token_i) > 0L)
        check_target(slot, tbl, token_i[[1]])
      # A token a table's map declares must stand for a real blank row id the
      # table holds, keyed by the token and carrying an entry; a table that
      # declares a token but holds no such row never runs the token branch, so
      # map and helper would agree on a substitution nothing exercises. The
      # per-agent tables' token row is the Total, withheld as the `whole_goes`
      # target above. The map's declaration is read here for its presence
      # alone; the token's value stays the helper's, so this pins coverage
      # without re-deriving the key.
      token_rows <- which(blank_i_raw & held_row)
      if (slot %in% c("infectious_agent_detection_rate_per_agent_table",
                      "infectious_agent_detection_rate_per_agent_ontology_table"))
        token_rows <- intersect(token_rows, which(is.na(tbl$node_id)))
      if (!is.null(neoipcr:::.contributors_row_of[[slot]]$na_row))
        expect_true(length(token_rows) > 0L,
                    info = paste(slot, "declares a token but holds no blank row keyed by it"))
    }
  }
  run_carry_checks(
    ref, setdiff(names(neoipcr:::.contributors_row_of), "surgery_rate_table"),
    whole_blank_slots)
  # The operations in 3 departments, since those of 2 leave the overall row alone,
  # which is withheld.
  run_carry_checks(
    calculate_reference_data(make_ssi_min_ds(rep("PAM.MK.AA", 3L), 1:3),
                             use_cache = FALSE),
    "surgery_rate_table", character())
  # The per-row carry of the two detection tables on an edition the cascade
  # does not reach: its overall SSI cell stands, so every entry arrives
  # holding numbers and the checks the cascade's entry marks spare on the
  # suppressed edition run here in full — an ordinary row's carry, the
  # `whole_goes` Total row and the token row, for both tables. The index of
  # this edition carries no contributors mark, which the line below pins, so
  # nothing in the run arrives blank and the carry it drives is the plain one.
  ref_standing <- calculate_reference_data(
    repeat_departments(make_resistance_calc_test_ds()), use_cache = FALSE)
  expect_length(.contrib_blank_positions(ref_standing,
                                         ref_standing$table_contributors), 0L)
  run_carry_checks(
    ref_standing,
    c("infectious_agent_detection_rate_per_agent_table",
      "infectious_agent_detection_rate_per_agent_ontology_table"),
    character())
})

test_that("every pooled table the contributors slot keys by row has a row mapping", {
  # A new pooled table that gains per-row contributors entries must also gain a
  # `.contributors_row_of` entry, or a withheld row of it carries nothing and the
  # shared-helper backstop agrees with the omission. Every table the slot keys by
  # a row is named in the map, read off two fixtures so a table one of them lacks
  # (the antibiotic table appears in neither resistance-only set) cannot slip past.
  # `make_calc_test_ds` is warning-free, so this test wraps its call in
  # `expect_no_warning`, which fails the test if that call emits a warning;
  # `make_resistance_calc_test_ds` holds a code the list lacks and is wrapped in
  # that expectation. Neither call hides a warning behind `suppressWarnings`.
  ref_calc <- expect_no_warning(
    calculate_reference_data(make_calc_test_ds(), use_cache = FALSE))
  expect_warning(
    ref_res <- calculate_reference_data(make_resistance_calc_test_ds(),
                                        use_cache = FALSE),
    class = "neoipcr_unknown_infectious_agent_code")
  keyed_of <- function(ref)
    unique(ref$table_contributors$table[!is.na(ref$table_contributors$row)])
  keyed_tables <- union(keyed_of(ref_calc), keyed_of(ref_res))
  expect_gt(length(keyed_tables), 0L)
  expect_true(all(keyed_tables %in% names(neoipcr:::.contributors_row_of)))
})

# Five departments, each with 2 patients at 700 g who have 20 CVC-days each. At
# 1200 g, each has 3 more, or, for `few_exposed`, 6 patients of department 1 have
# 5 CVC-days, 1 of department 2 has 20, and 1 of each other has none, beside 1
# patient at 2000 g with 20 in each of departments 3 to 5. For `antibiotic`, the
# days are those of amoxicillin instead.
two_class_ds <- function(few_exposed = FALSE, antibiotic = FALSE) {
  of <- function(birth_weight, department_key, cvc_days)
    tibble::tibble(birth_weight = birth_weight, department_key = department_key,
                   patient_days = 40L, cvc_days = cvc_days)
  stays <- dplyr::bind_rows(
    of(700L, rep(1:5, 2L), 20L),
    if (few_exposed)
      dplyr::bind_rows(of(1200L, rep(1L, 6L), 5L), of(1200L, 2L, 20L),
                       of(1200L, 3:5, 0L), of(2000L, 3:5, 20L))
    else
      of(1200L, rep(1:5, 3L), 20L))
  stays$patient_key <- seq_len(nrow(stays))
  ds <- if (antibiotic) {
    names(stays)[names(stays) == "cvc_days"] <- "ab_days"
    treated <- which(stays$ab_days > 0L)
    make_clustered_calc_test_ds(
      stays[-1L], substances = tibble::tibble(
        stay = treated, substance_code = "J01CA04",
        days = stays$ab_days[treated]))
  } else {
    make_clustered_calc_test_ds(stays[-1L])
  }
  ds$patients$birth_weight <- stays$birth_weight[ds$patients$patient_key]
  ds
}

test_that("a class report that withholds its number of patients states it beneath no table", {
  # Without a patient outside the two classes, the smaller one withholds its
  # counts, since the overall report's less the other's would give them
  # (§13.11.2). Its CVC-days come alike from 5 departments and give the device
  # its rate.
  ds <- two_class_ds()
  calculate <- function(route)
    route(ds, edition = "500–999 g", use_cache = FALSE)
  ref <- calculate(calculate_reference_data)
  expect_true(is.na(ref$n_patients$total))
  devices <- ref$dev_ass_incidence_density_rate_table
  expect_false(is.na(devices$pooled[devices$dev %in% "cvc"]))

  entries <- ref$table_contributors
  expect_gt(nrow(entries), 0L)
  expect_true(all(is.na(entries$n_patients)))
  for (table in unique(entries$table))
    expect_true(neoipcr:::withheld_is_withheld(
      ref$withheld, "table_contributors", part = "n_patients",
      keys = c(table = table)), label = table)
  # The departments stand beneath the tables that the report keeps.
  of_device <- function(ref)
    ref$table_contributors[
      ref$table_contributors$table == "dev_ass_incidence_density_rate_table" &
        ref$table_contributors$row %in% "cvc", ]
  expect_identical(of_device(ref)$n_departments, 5L)
  expect_no_error(neoipcr:::check_neoipcr_rep_ds(ref))
  # The calculation without the withholding shows the number they would state.
  bare <- calculate(calculate_unwithheld_reference_data)
  expect_identical(of_device(bare)$n_patients, 10L)

  # Neither a file nor a benchmark holds a number either.
  written <- jsonlite::fromJSON(write_json(ref))$table_contributors
  expect_true(all(is.na(written$n_patients)))
  own <- calculate_department_data(ds, use_cache = FALSE)
  joined <- get_benchmark_data(own = own, ref = ref)
  expect_identical(joined$table_contributors$ref, entries)
})

test_that("a class report that withholds a device's exposed patients states them beneath no rate of the device", {
  # The other class withholds everything on the catheter, since 2 departments
  # have it there. Outside the 700 g infants, department 1 then has 6 of the 10
  # exposed patients and 30 of the 110 days: the exposed patients' row of this
  # class has to leave as well (§13.11.2), and the device's rate stands, whose
  # contributors these patients are.
  ref <- calculate_reference_data(two_class_ds(few_exposed = TRUE),
                                  edition = "500–999 g", use_cache = FALSE)
  expect_equal(ref$n_patients$total, 10L)
  exposed <- ref$patients_exposed_table
  expect_true(all(is.na(exposed$n[exposed$factor %in% "cvc"])))
  devices <- ref$dev_ass_incidence_density_rate_table
  expect_false(is.na(devices$pooled[devices$dev %in% "cvc"]))
  entries <- ref$table_contributors
  of_devices <- entries$table == "dev_ass_incidence_density_rate_table"
  expect_true(all(is.na(entries$n_patients[of_devices])))
  expect_identical(entries$n_departments[of_devices & entries$row %in% "cvc"],
                   5L)
  # The other tables' numbers stand.
  expect_identical(
    entries$n_patients[entries$table == "incidence_density_rate_table"],
    rep(10L, sum(entries$table == "incidence_density_rate_table")))
})

test_that("a class report that withholds the patients exposed to an antibiotic states them beneath no AWaRe share", {
  # The same network with days of amoxicillin in place of the CVC-days. The
  # patients who have any are the contributors of the Access, the Watch, and the
  # Reserve share, which the class prints.
  calculate <- function(route)
    route(two_class_ds(few_exposed = TRUE, antibiotic = TRUE),
          edition = "500–999 g", use_cache = FALSE)
  ref <- calculate(calculate_reference_data)
  exposed <- ref$patients_exposed_table
  expect_true(all(is.na(exposed$n[exposed$factor %in% "ab"])))
  usage <- ref$usage_density_rate_table
  expect_false(is.na(usage$pooled[usage$factor %in% "access_share"]))
  entry <- function(ref, row = c("access_share", "watch_share",
                                 "reserve_share"))
    ref$table_contributors[
      ref$table_contributors$table == "usage_density_rate_table" &
        ref$table_contributors$row %in% row, ]
  expect_identical(entry(ref)$n_patients, rep(NA_integer_, 3L))
  expect_identical(entry(ref)$n_departments, rep(5L, 3L))
  expect_no_error(neoipcr:::check_neoipcr_rep_ds(ref))
  # The other rows' contributors are all patients of the class.
  expect_identical(entry(ref, "cvc")$n_patients, 10L)
  # The calculation without the withholding shows the number it would state.
  bare <- calculate(calculate_unwithheld_reference_data)
  expect_identical(entry(bare)$n_patients, rep(10L, 3L))
  shares <- bare$patients_exposed_table
  expect_identical(
    unique(shares$n[shares$factor %in% "ab" &
                      shares$measure == "patients_exposed"]), 10L)
})

test_that("a class report states contributors for the tables it holds and for no other", {
  ds <- two_class_ds()
  ref <- calculate_reference_data(ds, edition = "500–999 g", use_cache = FALSE)
  expect_null(ref$secondary_bsi_rate_table)
  expect_setequal(
    ref$table_contributors$table,
    c("usage_density_rate_table", "patients_exposed_table",
      "incidence_density_rate_table", "dev_ass_incidence_density_rate_table"))
  # The overall report holds every table and loses no entry.
  whole <- calculate_reference_data(ds, use_cache = FALSE)
  keys <- c("table", "abr", "row")
  expect_identical(whole$table_contributors[keys],
                   neoipcr:::.table_contributors(ds, use_cache = FALSE)[keys])
  expect_true("secondary_bsi_rate_table" %in% whole$table_contributors$table)
})
