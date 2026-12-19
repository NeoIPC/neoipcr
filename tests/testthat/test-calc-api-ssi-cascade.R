# Tests for R/calc-api.R: the cascade that withholds the edition's other SSI
# figures where the SSI rate table withholds its overall cell. The withheld
# cell must not stay readable through the figures that count SSIs apart in
# the edition's other tables.

# The overall row of the SSI rate table, named by its full key.
.ssi_overall_key <- c(row_kind = "overall", level = NA, parent_group = NA)

# The infectious-agent tables' figures over all infection types, which hold the
# SSIs: the measure block, the quartiles with their bootstrap intervals and the
# count of departments entering them, and the agents counted in the Total only.
# Withheld with the SSI overall cell: the still-printing columns of the other
# infection types give the SSIs back through these (§13.8.3's column for all
# types with its Total).
.ssi_alltypes_columns <- c(
  "n", "total", "pooled", "ci_lower", "ci_upper",
  "q1", "q2", "q3", "q1_ci_lower", "q1_ci_upper", "q2_ci_lower",
  "q2_ci_upper", "q3_ci_lower", "q3_ci_upper",
  "quartile_departments", "n_total_only")
# The all-types columns that hold a figure on the Total in this two-department
# fixture; the all-types quartiles stand empty below the five-department floor,
# so their blanking is shown by the mark, not the value.
.ssi_alltypes_valued <- c(
  "n", "total", "pooled", "ci_lower", "ci_upper",
  "quartile_departments", "n_total_only")
# The Tested share of the resistance-rate tables (§13.8.6) and the columns of
# the table of the completeness of antimicrobial susceptibility testing
# (§13.8.7): their denominators count the infections or the detections of every
# infection type, which the still-printing columns of the other types give the
# SSIs back from. The share has no quartiles (§13.8.6).
.tested_share_columns <- c("tested_n", "tested_total", "tested_pooled",
                           "tested_ci_lower", "tested_ci_upper")
# The measures of the completeness table that hold values in the two-department
# fixture; its quartile block stands empty below the five-department floor, so
# their blanking rests on the marks alone.
.completeness_valued <- c("n", "total", "pooled", "ci_lower", "ci_upper",
                          "quartile_departments")
# The rate block of the resistance-rate tables (§13.8.6): the denominator, the
# rate, and its interval. Withheld with the SSI overall cell (§13.10.4): on a
# node whose tested detections in the category are all SSI detections, the
# still-printing counts of the other infection types give the denominator back,
# and the rate beside it with the numerator that prints is the SSI rate. The
# numerator counts, the quartiles, and the department count print.
.ssi_rate_columns <- c("total", "pooled", "ci_lower", "ci_upper")

.ssi_cascade_ds <- function() {
  calculate_reference_data(make_ssi_cascade_calc_ds(), use_cache = FALSE)
}

.ssi_cascade_ssi_agent_ds <- function() {
  calculate_reference_data(make_ssi_cascade_ssi_agent_calc_ds(),
                           use_cache = FALSE)
}

test_that("withholding the SSI overall cell withholds the figures that count SSIs apart", {
  ref <- .ssi_cascade_ds()
  per_inf_type <- ref$infectious_agent_detection_rate_per_inf_type_table
  secondary <- ref$secondary_bsi_rate_table
  counts <- ref$n_infections
  agents <- ref$infectious_agent_detection_rate_per_agent_table
  agents_ontology <- ref$infectious_agent_detection_rate_per_agent_ontology_table
  ssi_columns <- c("n_ssi", "total_ssi", "pooled_ssi",
                   "ci_lower_ssi", "ci_upper_ssi")

  # The cells the cascade must blank hold values before, or the NA below
  # proves nothing: a green run on empty fixture cells would not show blanking.
  # A row's interval columns stand empty wherever fewer than two departments
  # contribute to the row, so every column is shown to hold a value on the
  # Total, which the fixture's two departments contribute to.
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
  expect_false(any(is.na(unlist(
    counts[cnt_ssi, c("pooled_mean", "q1", "q2", "q3")]))))
  expect_true(all(ssi_columns %in% names(agents)))
  expect_true(all(ssi_columns %in% names(agents_ontology)))
  for (tbl in list(agents, agents_ontology)) {
    t <- which(tbl$level == 0L)
    expect_identical(length(t), 1L)
    for (column in ssi_columns)
      expect_false(
        is.na(tbl[[column]][t]),
        label = paste0("`", column, "` holds a value on the Total, ",
                       "so its blanking is not vacuous"))
  }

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
  for (slot in c("infectious_agent_detection_rate_per_agent_table",
                 "infectious_agent_detection_rate_per_agent_ontology_table"))
    for (column in ssi_columns)
      expect_true(
        neoipcr:::withheld_is_withheld(index, slot, part = column),
        label = paste0("the withheld index marks `", slot, "` column `",
                       column, "`"))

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

  for (slot in c("infectious_agent_detection_rate_per_agent_table",
                 "infectious_agent_detection_rate_per_agent_ontology_table")) {
    after <- withheld[[slot]]
    expect_true(all(vapply(
      after[ssi_columns], function(column) all(is.na(column)), logical(1))),
      label = paste0("`", slot, "` withholds its every SSI column"))
    kept <- setdiff(names(after), c(ssi_columns, .ssi_alltypes_columns))
    expect_equal(after[kept], ref[[slot]][kept], ignore_attr = TRUE)
  }
})

test_that("withholding the SSI overall cell withholds the figures over all infection types", {
  ref <- .ssi_cascade_ds()
  counts <- ref$n_infections
  agent_slots <- c("infectious_agent_detection_rate_per_agent_table",
                   "infectious_agent_detection_rate_per_agent_ontology_table")
  other_columns <- function(tbl)
    grep("_bsi$|_hap$|_nec$", names(tbl), value = TRUE)

  # The figures the cascade must withhold hold values before, on the Total or
  # somewhere else, or their blanking proves nothing: the all-types quartiles
  # stand empty in this fixture, whose two departments fall below the
  # five-department floor, so the mark, not the value, shows them withheld.
  cnt_overall <- which(as.character(counts$inf_type) == "overall")
  expect_identical(length(cnt_overall), 1L)
  expect_gte(counts$total[cnt_overall], 1L)
  for (slot in agent_slots) {
    tbl <- ref[[slot]]
    expect_true(all(.ssi_alltypes_columns %in% names(tbl)),
                label = paste0("`", slot, "` carries the all-types columns"))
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
  }

  withheld <- withhold_cells(ref, "ssi_rate_table", keys = .ssi_overall_key)
  index <- withheld$withheld

  expect_true(neoipcr:::withheld_is_withheld(
    index, "n_infections", keys = c(inf_type = "overall")))
  for (slot in agent_slots)
    for (column in .ssi_alltypes_columns)
      expect_true(
        neoipcr:::withheld_is_withheld(index, slot, part = column),
        label = paste0("the withheld index marks `", slot, "` column `",
                       column, "`"))

  after_counts <- withheld$n_infections
  expect_true(all(is.na(unlist(
    after_counts[cnt_overall,
                 setdiff(names(after_counts), "inf_type")]))))
  expect_equal(as.character(after_counts$inf_type),
               as.character(counts$inf_type))
  for (slot in agent_slots) {
    after <- withheld[[slot]]
    expect_true(all(vapply(
      after[.ssi_alltypes_columns], function(column) all(is.na(column)),
      logical(1))),
      label = paste0("`", slot, "` withholds its every all-types column"))
    # The other types' columns still print: no printed figure of theirs gives
    # the SSIs back.
    columns <- other_columns(after)
    expect_false(any(index$part[index$table == slot] %in% columns),
                 label = paste0("no mark of a column of one type in `",
                                slot, "`"))
    t <- which(after$level == 0L)
    expect_equal(unname(unlist(after[t, columns])),
                 unname(unlist(ref[[slot]][t, columns])))
  }
})

test_that("withholding the SSI overall cell withholds the Tested share and the testing completeness", {
  ref <- .ssi_cascade_ds()
  resistance_slots <- c("infectious_agent_resistance_rate_table",
                        "infectious_agent_resistance_rate_ontology_table")
  completeness <- ref$resistance_test_rate_table
  measures <- setdiff(names(completeness), c("abr", "cond"))

  # The figures the cascade must withhold hold values before, or their
  # blanking proves nothing; the quartile block of the completeness table and
  # the all-types quartiles of the agents tables stand empty below the
  # five-department floor, so their blanking rests on the marks alone. The
  # resistance rates' numerators print on, which the unchanged figures
  # below pin beside the prechecks of the figures that must go; their
  # denominators, rates, and intervals go with the overall cell, which the
  # resistance-rate test below pins for both slots at once.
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
  for (slot in resistance_slots)
    for (column in .tested_share_columns)
      expect_true(
        neoipcr:::withheld_is_withheld(index, slot, part = column),
        label = paste0("the withheld index marks `", slot, "` column `",
                       column, "`"))

  after_completeness <- withheld$resistance_test_rate_table
  expect_true(all(is.na(unlist(after_completeness[measures]))))
  expect_equal(as.character(after_completeness$abr),
               as.character(completeness$abr))
  expect_equal(as.character(after_completeness$cond),
               as.character(completeness$cond))
  for (slot in resistance_slots) {
    res <- withheld[[slot]]
    expect_true(all(vapply(
      res[.tested_share_columns], function(column) all(is.na(column)),
      logical(1))),
      label = paste0("`", slot, "` withholds its every Tested share figure"))
    # The numerators and quartiles still print: their denominators, rates,
    # and intervals go with the overall cell, pinned for both slots at once
    # by the resistance-rate test below.
    kept <- setdiff(names(res), c(.tested_share_columns, .ssi_rate_columns))
    expect_equal(res[kept], ref[[slot]][kept])
  }
  # So does the density of infections with resistant infectious agents:
  # nothing printed gives its SSI part back.
  for (slot in c("abr_infection_rate_table",
                 "abr_infection_rate_ontology_table")) {
    expect_false(any(index$table == slot),
                 label = paste0("no cascade coordinate for `", slot, "`"))
    expect_gt(nrow(ref[[slot]]), 0L)
    expect_equal(withheld[[slot]], ref[[slot]])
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
                       "` somewhere, so blanking the column is not vacuous"))
  }

  withheld <- withhold_cells(ref, "ssi_rate_table", keys = .ssi_overall_key)
  index <- withheld$withheld
  for (slot in resistance_slots) {
    for (column in .ssi_rate_columns)
      expect_true(
        neoipcr:::withheld_is_withheld(index, slot, part = column),
        label = paste0("the withheld index marks `", slot, "` column `",
                       column, "`"))
    after <- withheld[[slot]]
    expect_true(all(vapply(
      after[.ssi_rate_columns], function(column) all(is.na(column)),
      logical(1))),
      label = paste0("`", slot, "` withholds its every rate figure"))
    # The numerators print: each counts the infection types together, so no
    # printed figure of theirs gives the SSI part back.
    valued <- which(!is.na(ref[[slot]]$n))
    expect_gt(length(valued), 0L)
    expect_equal(unname(after$n[valued]), unname(ref[[slot]]$n[valued]))
  }
})

# The rows the fixture takes whole: the nodes of the edition's gram-positive
# agents, which stand in no infection of another type. One data frame per
# infectious-agent table slot, as the cascade names a taken row: by node_id
# and group.
.ssi_taken_nodes <- function(ref) {
  only_ssi <- function(tbl)
    !is.na(tbl$n_ssi) & tbl$n_ssi > 0L &
      !is.na(tbl$n_bsi) & tbl$n_bsi == 0L &
      !is.na(tbl$n_hap) & tbl$n_hap == 0L &
      !is.na(tbl$n_nec) & tbl$n_nec == 0L
  slots <- c("infectious_agent_detection_rate_per_agent_table",
             "infectious_agent_detection_rate_per_agent_ontology_table")
  stats::setNames(lapply(slots, function(slot) {
    tbl <- ref[[slot]]
    hits <- which(only_ssi(tbl))
    tibble::tibble(
      node_id = as.character(tbl$node_id[hits]),
      group = as.character(tbl$group[hits]))
  }), slots)
}

test_that("an infectious agent found only in SSI loses its whole row to the cascade", {
  # The fixture places the edition's gram-positive agents in SSIs alone:
  # S. aureus with its mrsa result in the first, S. epidermidis in the
  # second, while the other infections grow gram-negative agents. The gram-
  # positive rows of the group table and the whole Staphylococcus clade of
  # the ontology table therefore hold 0 for BSI, HAP, and NEC alike:
  # printed, they state that at least one SSI grew a gram-positive
  # infectious agent, the disclosure the withheld overall cell exists to
  # prevent. The cascade takes each such row out of the edition: the table
  # no longer holds the row at all, and the index records it as removed
  # (§13.10.4). The row a caller withholds with a row-wide mark stands,
  # blanked, apart from this — a following test pins the difference.
  ref <- .ssi_cascade_ssi_agent_ds()
  agent_slots <- c("infectious_agent_detection_rate_per_agent_table",
                   "infectious_agent_detection_rate_per_agent_ontology_table")
  taken <- .ssi_taken_nodes(ref)
  names(taken) <- agent_slots
  for (slot in agent_slots) {
    expect_gt(nrow(taken[[slot]]), 0L,
              label = paste0("`", slot, "` of the fixture holds rows that ",
                             "stand on SSI detections alone"))
    hits <- which(as.character(ref[[slot]]$node_id) %in% taken[[slot]]$node_id)
    expect_true(all(ref[[slot]]$n_ssi[hits] > 0L),
                label = paste0("the SSI figures of the taken rows of `", slot,
                               "` hold values, so their removal is not vacuous"))
    standing <- which((!is.na(ref[[slot]]$n_bsi) & ref[[slot]]$n_bsi > 0L) |
                      (!is.na(ref[[slot]]$n_hap) & ref[[slot]]$n_hap > 0L) |
                      (!is.na(ref[[slot]]$n_nec) & ref[[slot]]$n_nec > 0L))
    expect_gt(length(standing), 0L,
              label = paste0("`", slot, "` of the fixture holds rows that ",
                             "count another infection type"))
    expect_false(any(as.character(ref[[slot]]$node_id[standing]) %in%
                     taken[[slot]]$node_id),
                 label = paste0("no row of `", slot, "` that counts another ",
                                "infection type is taken whole"))
  }

  withheld <- withhold_cells(ref, "ssi_rate_table", keys = .ssi_overall_key)
  index <- withheld$withheld
  for (slot in agent_slots) {
    after <- withheld[[slot]]
    for (i in seq_len(nrow(taken[[slot]]))) {
      keys <- c(node_id = taken[[slot]]$node_id[i],
                group = taken[[slot]]$group[i])
      expect_false(
        any(as.character(after$node_id) == keys[["node_id"]] &
            as.character(after$group) == keys[["group"]]),
        label = paste0("the row of `", keys[["node_id"]], "` is gone from `",
                       slot, "`: a withheld row must not stand blanked"))
    }
    removed <- neoipcr:::.withheld_removed_row_part
    for (i in seq_len(nrow(taken[[slot]]))) {
      keys <- c(node_id = taken[[slot]]$node_id[i],
                group = taken[[slot]]$group[i])
      expect_true(neoipcr:::withheld_is_withheld(index, slot, keys = keys),
                  label = paste0("the row of `", keys[["node_id"]], "` in `",
                                 slot, "` is marked whole"))
      expect_true(neoipcr:::withheld_is_withheld(
        index, slot, part = removed, keys = keys),
        label = paste0("the whole-row mark of `", keys[["node_id"]], "` names ",
                       "the row removed, apart from a row-wide mark that ",
                       "leaves it standing blanked"))
    }
    # A row standing beside detections of the other types keeps its figures.
    # The comparison is by row: removal shifts the positions behind, so the
    # surviving rows are the ones the fixture holds outside the taken nodes,
    # in their order.
    rest <- which(!(as.character(ref[[slot]]$node_id) %in%
                      taken[[slot]]$node_id))
    expect_identical(nrow(after), length(rest),
                     label = paste0("exactly the taken rows are gone from `",
                                    slot, "`"))
    expect_equal(unname(unlist(after["n_bsi"])),
                 unname(unlist(ref[[slot]][rest, "n_bsi"])))
  }
  # A dataset whose table lost a taken row still passes the check that no
  # mark covers a value: the removed-row mark's invariant is the row's
  # absence, which the check enforces. A reference dataset carries the report
  # dataset's class, whose check is the one that runs the index over the
  # tables.
  expect_error(neoipcr:::check_neoipcr_rep_ds(withheld), NA)
})

test_that("a detection row that counts no SSI of its own is not taken whole", {
  # The take reads the rule's condition: a row goes out only when it counts
  # a positive SSI and 0 for the other types alike. A calculated table
  # holds no row without detections, but a stored dataset can carry one,
  # and such a row states nothing about the withheld cell: it stands.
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
  expect_true(any(as.character(withheld[[slot]]$node_id) == "zero-detection-node"),
              label = paste0("a row counting no SSI is not a row standing on ",
                             "SSI detections alone, and the cascade leaves it"))
  expect_false(any(withheld$withheld$part ==
                     neoipcr:::.withheld_removed_row_part &
                   withheld$withheld$key_value == "zero-detection-node"),
               label = "the zero row carries no removed-row mark")
})

test_that("a row put back under a removed-row mark is refused", {
  # The invariant of a removed-row mark: the table holds no row the mark
  # names. A row restored over a stored index — an older table joined to a
  # newer index — would else print a row the edition took out.
  ref <- .ssi_cascade_ssi_agent_ds()
  slot <- "infectious_agent_detection_rate_per_agent_ontology_table"
  withheld <- withhold_cells(ref, "ssi_rate_table", keys = .ssi_overall_key)
  taken <- .ssi_taken_nodes(ref)[[slot]]
  expect_true(any(withheld$withheld$table == slot &
                  withheld$withheld$part ==
                    neoipcr:::.withheld_removed_row_part &
                  withheld$withheld$key_column == "node_id" &
                  withheld$withheld$key_value == taken$node_id[1]),
              label = paste0("the index records `", taken$node_id[1], "` of `",
                             slot, "` as removed before it is put back"))
  row <- which(as.character(ref[[slot]]$node_id) == taken$node_id[1])
  broken <- withheld
  broken[[slot]] <- dplyr::bind_rows(broken[[slot]], ref[[slot]][row, ])

  expect_error(neoipcr:::check_neoipcr_rep_ds(broken),
               class = "neoipcr_withheld_value")
})

test_that("a node taken whole loses its resistance and antibiotic-resistance rows too", {
  # §13.10.4: a node taken whole out of the table of infectious agents
  # detected is taken whole out of the resistance-rate and the
  # antibiotic-resistance infection tables of the same version beside it. Its
  # rows of those tables count the very detections the withheld cell hides,
  # and blanked columns of a standing row would still state that the node
  # was tested at all. The rows of a node whose other types' counts stand
  # recorded — the clade's ancestors above a gram-negative detection — are
  # untouched.
  ref <- .ssi_cascade_ssi_agent_ds()
  pairs <- list(
    infectious_agent_detection_rate_per_agent_table =
      c("infectious_agent_resistance_rate_table", "abr_infection_rate_table"),
    infectious_agent_detection_rate_per_agent_ontology_table =
      c("infectious_agent_resistance_rate_ontology_table",
        "abr_infection_rate_ontology_table"))
  taken <- .ssi_taken_nodes(ref)
  withheld <- withhold_cells(ref, "ssi_rate_table", keys = .ssi_overall_key)
  for (j in seq_along(pairs)) {
    for (slot in pairs[[j]]) {
      before <- ref[[slot]]
      after <- withheld[[slot]]
      had <- vapply(seq_len(nrow(taken[[j]])), function(i) {
        any(as.character(before$node_id) == taken[[j]]$node_id[i] &
            as.character(before$group) == taken[[j]]$group[i])
      }, logical(1))
      expect_true(any(had),
                  label = paste0("the fixture gives `", slot,
                                 "` rows of a taken node, so the removal ",
                                 "target is not vacuous"))
      for (i in which(had)) {
        keys <- c(node_id = taken[[j]]$node_id[i],
                  group = taken[[j]]$group[i])
        expect_false(
          any(as.character(after$node_id) == keys[["node_id"]] &
              as.character(after$group) == keys[["group"]]),
          label = paste0("every row of `", keys[["node_id"]], "` is gone from ",
                         "`", slot, "`, in every block of it"))
        expect_true(neoipcr:::withheld_is_withheld(
          withheld$withheld, slot,
          part = neoipcr:::.withheld_removed_row_part, keys = keys),
          label = paste0("the mark of the removed rows of `", slot, "` names ",
                         "the node and group, not one block"))
      }
      # A node the cascade leaves standing keeps every row it had.
      kept <- unique(as.character(before$node_id[
        !(as.character(before$node_id) %in% taken[[j]]$node_id)]))
      expect_gt(length(kept), 0L,
                label = paste0("`", slot, "` holds rows of standing nodes, ",
                               "so the untouched check is not vacuous"))
      for (node in kept)
        expect_identical(sum(as.character(after$node_id) == node),
                         sum(as.character(before$node_id) == node),
                         label = paste0("the rows of the standing node `",
                                        node, "` of `", slot, "` are untouched"))
    }
  }
})

test_that("a benchmark keeps a taken node's reference figures from the join's fills", {
  # The department's benchmark row of a node the reference took whole shows
  # the department's own figures with no reference figure beside them — and
  # no zero. The reference table holds no row for the node, which the join
  # would otherwise read as a side that reported 0 events: the removed-row
  # mark is what tells it apart, on the node and group, however many blocks
  # of the resistance tables the reference's removal also covered.
  ds <- make_ssi_cascade_ssi_agent_calc_ds()
  slot <- "infectious_agent_detection_rate_per_agent_table"
  own <- calculate_department_data(ds, use_cache = FALSE)
  ref <- calculate_reference_data(ds, use_cache = FALSE)
  withheld <- withhold_cells(ref, "ssi_rate_table", keys = .ssi_overall_key)
  plain <- get_benchmark_data(own = own, ref = ref)
  merged <- get_benchmark_data(own = own, ref = withheld)

  node <- "gram-positive-cocci"
  # The withheld reference table itself carries no row for the node: the
  # reference took it whole, which is the state the join must not read as a
  # side reporting 0. This is what the pre-change cascade, which left the
  # row standing blanked, cannot produce.
  expect_equal(sum(as.character(withheld[[slot]]$node_id) == node,
                   na.rm = TRUE), 0L,
               label = "the withheld reference table lost the taken node's row")
  i <- which(as.character(merged[[slot]]$node_id) == node)
  expect_identical(length(i), 1L)
  j <- which(as.character(plain[[slot]]$node_id) == node)
  expect_identical(length(j), 1L)
  expect_false(is.na(plain[[slot]]$n_ref[j]),
               label = paste0("the plain merge gives the node `", node,
                              "` a reference figure, so its absence below ",
                              "shows the removal"))
  expect_false(is.na(merged[[slot]]$n_own[i]),
               label = "the department's own figure of the node stands")
  ref_measures <- c("n_ref", "total_ref", "pooled_ref",
                    "ci_lower_ref", "ci_upper_ref")
  for (column in ref_measures)
    expect_true(is.na(merged[[slot]][[column]][i]),
                label = paste0("the join's fills leave `", column,
                               "` missing on the taken node's row"))
  # Nothing on the merged row names the node's taking: the fill marker the
  # joins carry beside a withheld row is stripped once every join has run.
  marker <- neoipcr:::neoipcr_withheld_measure_column
  expect_false(any(c(marker, paste0(marker, "_ref")) %in% names(merged[[slot]])),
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
  # recorded, and the index entering it records no cascade mark.
  ref <- .ssi_cascade_ssi_agent_ds()
  removed <- neoipcr:::.withheld_removed_row_part
  pair_keys <- function(slot, node) {
    tbl <- ref[[slot]]
    hit <- which(as.character(tbl$node_id) == node$node_id &
                 as.character(tbl$group) == node$group)[1]
    c(abr = as.character(tbl$abr[hit]), node_id = node$node_id,
      group = node$group)
  }
  # A taken node with a row in its version's resistance-rate table, so the
  # keyed marks name rows and the refusal is not reached through a
  # no-row refusal instead.
  build_cases <- function(det_slot, res_slot, abr_slot) {
    taken <- .ssi_taken_nodes(ref)[[det_slot]]
    node <- NULL
    for (i in seq_len(nrow(taken)))
      if (any(as.character(ref[[res_slot]]$node_id) == taken$node_id[i] &
              as.character(ref[[res_slot]]$group) == taken$group[i])) {
        node <- taken[i, ]
        break
      }
    if (is.null(node))
      rlang::abort(paste0("no taken node of `", det_slot,
                          "` has a row in `", res_slot, "`"))
    abr <- ref[[abr_slot]][1, ]
    node_keys <- c(node_id = node$node_id, group = node$group)
    res_keys <- pair_keys(res_slot, node)
    list(
      list(table = det_slot, part = "", keys = node_keys),
      list(table = det_slot, part = "n_ssi", keys = node_keys),
      list(table = det_slot, part = "n_ssi", keys = character()),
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
    build_cases("infectious_agent_detection_rate_per_agent_table",
                "infectious_agent_resistance_rate_table",
                "abr_infection_rate_table"),
    build_cases("infectious_agent_detection_rate_per_agent_ontology_table",
                "infectious_agent_resistance_rate_ontology_table",
                "abr_infection_rate_ontology_table"))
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
    expect_identical(sum(marked$withheld$table == case$table),
                     nrow(marked$withheld),
                     label = paste0("the index entering the refusal over `",
                                    case$table,
                                    "` holds that table's marks only"))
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
  # The order the row-wide marks alone would miss: a whole-table mark of
  # `n_ssi` blanks the very count that version's take reads, so a take
  # allowed to run against that table afterwards would find no node to
  # take. The refusal answers the order before the take can run, over the
  # narrowing key of the overall row as over its full key.
  ref <- .ssi_cascade_ssi_agent_ds()
  detection <- "infectious_agent_detection_rate_per_agent_ontology_table"
  taken <- .ssi_taken_nodes(ref)[[detection]]
  expect_gt(nrow(taken), 0L,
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
  # further mark of the already-withheld cell, by its full key or over the
  # whole table, records its coordinate beside the caller's later mark and
  # takes nothing further.
  ref <- .ssi_cascade_ssi_agent_ds()
  detection <- "infectious_agent_detection_rate_per_agent_ontology_table"
  withheld <- withhold_cells(ref, "ssi_rate_table", keys = .ssi_overall_key)
  taken <- .ssi_taken_nodes(ref)[[detection]]
  for (slot in c(detection, "infectious_agent_resistance_rate_ontology_table",
                 "abr_infection_rate_ontology_table"))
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

  again <- withhold_cells(marked, "ssi_rate_table", keys = .ssi_overall_key)
  expect_identical(sum(again$withheld$part == neoipcr:::.withheld_removed_row_part),
                   sum(marked$withheld$part == neoipcr:::.withheld_removed_row_part),
                   label = "the repeated overall-cell mark after the caller's row-wide mark adds no removed-row mark")
  expect_identical(nrow(again[[detection]]), nrow(marked[[detection]]),
                   label = "the repeated mark after the caller's mark takes no further row")

  # The widening corner: the whole table names the withheld overall cell too,
  # and the take having run is what keeps the widened call from the refusal.
  widened <- withhold_cells(marked, "ssi_rate_table")
  expect_identical(nrow(widened$withheld), nrow(marked$withheld) + 1L,
                   label = "the whole-table mark records its own coordinate")
  expect_identical(sum(widened$withheld$part == neoipcr:::.withheld_removed_row_part),
                   sum(marked$withheld$part == neoipcr:::.withheld_removed_row_part),
                   label = "the whole-table mark widening the withheld cell adds no removed-row mark")
  expect_identical(nrow(widened[[detection]]), nrow(marked[[detection]]),
                   label = "the whole-table mark after the take takes no further row")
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
  for (slot in c("infectious_agent_detection_rate_per_inf_type_table",
                 "secondary_bsi_rate_table", "n_infections",
                 "infectious_agent_detection_rate_per_agent_table",
                 "infectious_agent_detection_rate_per_agent_ontology_table",
                 "infectious_agent_resistance_rate_table",
                 "infectious_agent_resistance_rate_ontology_table",
                 "resistance_test_rate_table",
                 "abr_infection_rate_table",
                 "abr_infection_rate_ontology_table"))
    expect_false(any(index$table == slot),
                 label = paste0("no cascade coordinate for `", slot, "`"))
  expect_equal(withheld$infectious_agent_detection_rate_per_inf_type_table,
               ref$infectious_agent_detection_rate_per_inf_type_table,
               ignore_attr = TRUE)
  after <- withheld$ssi_rate_table
  expect_true(all(is.na(unlist(
    after[d, setdiff(names(after), c("row_kind", "level", "parent_group"))]))))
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
  expect_setequal(unique(index$table), "ssi_rate_table")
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
  # nowhere, and marks the all-types columns it does hold.
  old <- .ssi_cascade_ds()
  old$infectious_agent_detection_rate_per_agent_table[
    c("q1", "n_total_only")] <- NULL
  old$infectious_agent_resistance_rate_table$tested_ci_lower <- NULL
  old <- withhold_cells(old, "ssi_rate_table", keys = .ssi_overall_key)
  marks <- old$withheld[
    old$withheld$table == "infectious_agent_detection_rate_per_agent_table", ]

  expect_false(any(c("q1", "n_total_only") %in% marks$part))
  expect_true(all(c("n", "q2", "quartile_departments") %in% marks$part))
  ontology <- old$withheld[
    old$withheld$table ==
      "infectious_agent_detection_rate_per_agent_ontology_table", ]
  expect_true("q1" %in% ontology$part)
  resistance <- old$withheld[
    old$withheld$table == "infectious_agent_resistance_rate_table", ]
  expect_false("tested_ci_lower" %in% resistance$part)
  expect_true(all(c("tested_n", "tested_pooled") %in% resistance$part))
  ontology_resistance <- old$withheld[
    old$withheld$table ==
      "infectious_agent_resistance_rate_ontology_table", ]
  expect_true("tested_ci_lower" %in% ontology_resistance$part)
})

test_that("the cascade removes no whole row of a stored table without its key column", {
  # A table stored before `node_id` joined the edition can only be named by
  # the group; without the skip the row target's key would lose its absent
  # element, collapse to the group alone, and remove every row of that
  # group, not the rows standing on SSI detections alone. The column marks
  # go through, and a row beside detections of the other types keeps its
  # figures.
  ds <- .ssi_cascade_ssi_agent_ds()
  slot_tbl <- "infectious_agent_detection_rate_per_agent_ontology_table"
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
  ref <- calculate_reference_data(fixture(), use_cache = FALSE)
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
  # every infection type, and the set of marked tables is exactly the SSI
  # rate table and the eight slots the cascade reaches — nothing else in the
  # dataset carries a coordinate.
  expect_identical(sum(idx$table == "n_infections"), 2L)
  expect_identical(sum(idx$table == "secondary_bsi_rate_table"), 1L)
  expect_identical(sum(idx$table ==
                          "infectious_agent_detection_rate_per_inf_type_table"),
                   1L)
  expect_setequal(unique(idx$table), c(
    "ssi_rate_table", "n_infections", "secondary_bsi_rate_table",
    "infectious_agent_detection_rate_per_inf_type_table",
    "infectious_agent_detection_rate_per_agent_table",
    "infectious_agent_detection_rate_per_agent_ontology_table",
    "infectious_agent_resistance_rate_table",
    "infectious_agent_resistance_rate_ontology_table",
    "resistance_test_rate_table"))
  # The surgery counts carry no SSI: they print entire beside the withheld
  # overall row.
  surgery <- ref$surgery_rate_table
  expect_identical(surgery$n_operations[surgery$pro_cat == "overall"], 5L)
  expect_false(any(is.na(unlist(
    surgery[surgery$pro_cat == "overall",
            c("n_patients", "n_patients_operated", "n_operations")]))))
})
