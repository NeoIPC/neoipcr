# The network's design effect (§13.1.4 item 4): what a reference stores of how
# strongly each row's events or days cluster in its patients, and which of it a
# department's figure takes.

# The reference of these tests, 12 units of 6 patients in 12 departments
# (`make_unequal_patients_ds()`), those of departments 7 to 12 with 3 times the
# infections in their first patient. Its tables on operations come from the same
# units of `make_unequal_operations_ds()`. Calculated once, since every test
# reads it.
network_reference <- local({
  ref <- NULL
  function() {
    if (is.null(ref)) {
      ref <<- calculate_reference_data(
        make_unequal_patients_ds(1:12, 7:12), use_cache = FALSE)
      surgical <- calculate_reference_data(
        make_unequal_operations_ds(1:12, 7:12), use_cache = FALSE)
      slots <- c("surgery_rate_table", "ssi_rate_table")
      for (slot in slots)
        ref[[slot]] <<- surgical[[slot]]
      index <- ref$withheld[!ref$withheld$table %in% slots, ]
      operations <- surgical$withheld[surgical$withheld$table %in% slots, ]
      operations$cell <- operations$cell + max(0L, index$cell)
      ref$withheld <<- rbind(index, operations)
    }
    ref
  }
})

# A department's dataset over the birth weights from `from` to `to`.
over_weights <- function(ds, from = NULL, to = NULL) {
  ds$metadata$dataset_options$birth_weight_from <- from
  ds$metadata$dataset_options$birth_weight_to <- to
  ds
}

# One figure of each table: its slot and row, the suffix and prefix of its
# columns, the design effect that the 7 steps of §13.1.4 give over the patients of
# all 12 departments (`network`), worked out in matrices on the patients' counts
# apart from the package and rounded up to 1 decimal, and what one unit has of
# the row: its events, its denominator, the rate's scale, and whether the figure
# is a share.
cocci <- \(t) t$group == "Gram-positive cocci"
figures <- tibble::tribble(
  ~slot, ~row, ~suffix, ~network, ~y, ~s, ~scale, ~share,
  "usage_density_rate_table", \(t) t$factor == "cvc", "", 1.1, 130, 260, 100, TRUE,
  "usage_density_rate_table", \(t) t$factor == "w", "", 1.9, 18, 260, 100, FALSE,
  "usage_density_rate_table", \(t) t$factor == "access_share", "", 1.2, 33, 51, 100, TRUE,
  "antibiotic_utilization_table", \(t) t$row_id == "J01CA04", "", 2.8, 33, 260, 1000, TRUE,
  "incidence_density_rate_table", \(t) t$inf == "bsi", "", 2.1, 10, 260, 1000, FALSE,
  "dev_ass_incidence_density_rate_table", \(t) t$dev == "cvc", "", 3.6, 4, 130, 1000, FALSE,
  "abr_infection_rate_table", \(t) t$abr == "mrsa" & t$group == "Total", "", 2.1, 3, 260, 1000, FALSE,
  "infectious_agent_detection_rate_per_agent_table", cocci, "", 1.2, 6, 10, 100, TRUE,
  "infectious_agent_detection_rate_per_agent_table", cocci, "_bsi", 1.9, 6, 7, 100, TRUE,
  "infectious_agent_detection_rate_per_inf_type_table", \(t) t$inf == "bsi", "", 1.2, 7, 10, 100, TRUE,
  "infectious_agent_resistance_rate_table", \(t) t$abr == "mrsa" & cocci(t), "", 1.2, 3, 5, 100, TRUE,
  "infectious_agent_resistance_rate_table", \(t) t$abr == "mrsa" & cocci(t), "tested_", 2.2, 5, 6, 100, TRUE,
  "resistance_test_rate_table", \(t) t$abr == "mrsa" & t$cond == "routine", "", 2.2, 5, 6, 100, TRUE,
  "secondary_bsi_rate_table", \(t) t$event_type_key == "nec", "", 1.2, 3, 6, 100, TRUE,
  "surgery_rate_table", \(t) t$pro_cat == "overall", "_operations", 2.6, 9, 6, 1, FALSE,
  "ssi_rate_table", \(t) t$row_kind == "overall", "", 1.1, 3, 9, 100, FALSE)

# The value of the column `name` of a figure's row in its table of `ds`.
figure_value <- function(ds, figure, name) {
  tbl <- ds[[figure$slot]]
  row <- tbl[figure$row[[1L]](tbl) %in% TRUE, ]
  expect_equal(nrow(row), 1L, label = figure$slot)
  column <- if (endsWith(figure$suffix, "_")) paste0(figure$suffix, name)
    else paste0(name, figure$suffix)
  unname(row[[column]])
}
each_figure <- function(check)
  for (i in seq_len(nrow(figures)))
    check(figures[i, ], paste(figures$slot[[i]], i))

# The 95% limits of `y` events over `s` at the design effect `d`: the beta
# quantiles of a share, the gamma quantiles of a rate, no lower limit of the
# operations per patient below 1.
limits_at <- function(figure, d, y = figure$y, s = figure$s) {
  limits <- if (figure$share)
    c(if (y > 0) stats::qbeta(0.025, y / d, (s - y) / d + 1) else 0,
      if (y < s) stats::qbeta(0.975, y / d + 1, (s - y) / d) else 1)
  else
    c(if (y > 0) stats::qgamma(0.025, y / d) else 0,
      stats::qgamma(0.975, y / d + 1)) / (s / d)
  limits <- limits * figure$scale
  if (figure$slot == "surgery_rate_table") pmax(limits, 1) else limits
}
expect_figure_limits <- function(ds, figure, d, label, ...)
  expect_equal(
    c(figure_value(ds, figure, "ci_lower"), figure_value(ds, figure, "ci_upper")),
    limits_at(figure, d, ...), label = label)

# The department's dataset of one unit, with its tables on operations.
unit_department <- function(narrow = identity, ref = NULL, ...) {
  own <- calculate_department_data(
    narrow(make_unequal_patients_ds()), use_cache = FALSE, ref = ref, ...)
  surgical <- calculate_department_data(
    narrow(make_unequal_operations_ds()), use_cache = FALSE, ref = ref, ...)
  for (slot in c("surgery_rate_table", "ssi_rate_table"))
    own[[slot]] <- surgical[[slot]]
  own
}

test_that("a reference stores each figure's effect, rounded up", {
  ref <- network_reference()
  each_figure(function(figure, label)
    expect_equal(figure_value(ref, figure, "design_effect"), figure$network,
                 label = label))
  # Every coccus found is a Staphylococcus aureus, whose row in the table of the
  # full ontology rests on the same patients. That of the infectious agents
  # detected has no columns by infection type.
  of_cocci <- figures[vapply(figures$row, \(row) identical(row, cocci), NA) |
                        figures$slot == "infectious_agent_resistance_rate_table", ]
  of_cocci <- of_cocci[of_cocci$suffix != "_bsi", ]
  expect_equal(nrow(of_cocci), 3L)
  for (i in seq_len(nrow(of_cocci))) {
    slot <- sub("_table$", "_ontology_table", of_cocci$slot[[i]])
    tbl <- ref[[slot]]
    species <- tbl$group == "Staphylococcus aureus" &
      (if ("abr" %in% names(tbl)) tbl$abr == "mrsa" else TRUE)
    figure <- of_cocci[i, ]
    figure$slot <- slot
    figure$row <- list(\(t) species)
    expect_equal(figure_value(ref, figure, "design_effect"), figure$network,
                 label = paste(slot, figure$suffix))
  }
})

test_that("a share that counts each patient once and the mean days have no stored effect", {
  ref <- network_reference()
  expect_false(any(grepl("design_effect", names(ref$patients_exposed_table))))
  expect_false(any(grepl(
    "design_effect.*_share", c(names(ref$antibiotic_utilization_table),
                               names(ref$surgery_rate_table)))))
})

test_that("a reference over a class or range stores no effect", {
  # Beside the effect over the whole network, its own would tell that of the
  # patients outside its range.
  ds <- make_unequal_patients_ds(1:10, 6:10, rep(c(700L, 2000L), each = 5L))
  edition <- calculate_reference_data(ds, edition = "500–999 g",
                                      use_cache = FALSE)
  row <- edition$incidence_density_rate_table
  expect_equal(row$n[row$inf == "bsi"], 50L)
  effects <- \(tables) unlist(lapply(tables, \(tbl)
    grep("design_effect", names(tbl), value = TRUE)))
  expect_length(effects(edition), 0L)
  expect_gt(length(effects(network_reference())), 0L)
  # An import that carries the bound itself, asked for a single table.
  expect_length(effects(list(get_incidence_density_rate_table(
    over_weights(make_unequal_patients_ds(1:5, birth_weight = 700L),
                 500L, 999L),
    use_cache = FALSE, include_quartiles = TRUE))), 0L)
})

test_that("a department's figure on few degrees of freedom takes the network's effect instead of its own", {
  ref <- network_reference()
  own <- unit_department()
  overall <- unit_department(ref = ref)
  # A dataset over a birth-weight class takes the effect over all patients too.
  of_class <- unit_department(\(ds) over_weights(ds, 500L, 999L), ref)
  each_figure(function(figure, label) {
    expect_lt(figure_value(own, figure, "ci_df"), 8, label = label)
    expect_figure_limits(overall, figure, figure$network, label)
    expect_figure_limits(of_class, figure, figure$network, label)
    # The degrees of freedom stay those of the figure's own effect, and the
    # effective value follows the effect its interval takes.
    expect_equal(figure_value(overall, figure, "ci_df"),
                 figure_value(own, figure, "ci_df"), label = label)
    expect_true(figure_value(overall, figure, "df_low"), label = label)
    of_count <- !figure$share || (figure$slot %in% c(
      "usage_density_rate_table", "antibiotic_utilization_table") &&
        figure$s == 260)
    expect_equal(figure_value(overall, figure, "effective_value"),
                 (if (of_count) figure$y else figure$s) / figure$network,
                 label = label)
  })
})

test_that("a department's figure on 8 degrees of freedom or more keeps its own effect", {
  # Five units in one department.
  ref <- network_reference()
  ds <- make_unequal_patients_ds(rep(1L, 5L))
  own <- calculate_department_data(ds, use_cache = FALSE)
  with_ref <- calculate_department_data(ds, use_cache = FALSE, ref = ref)
  kept <- c("incidence_density_rate_table", "secondary_bsi_rate_table",
            "abr_infection_rate_table", "usage_density_rate_table")
  for (slot in kept) {
    high <- own[[slot]]$ci_df >= 8 & !is.na(own[[slot]]$ci_df)
    expect_gt(sum(high), 0L, label = slot)
    expect_equal(with_ref[[slot]][high, ], own[[slot]][high, ], label = slot)
  }
})

test_that("a 0, a share of 100%, and a single patient's figure take the network's effect", {
  ref <- network_reference()
  # Twenty patients of 13 patient-days, 10 of them CVC-days, without a sepsis:
  # the interval of 0 over 260 days ends at 0 events' limit over 260 / 2.1.
  figure <- figures[figures$slot == "incidence_density_rate_table", ]
  none <- calculate_department_data(
    make_clustered_calc_test_ds(tibble::tibble(
      patient_key = 1:20, department_key = 1L, patient_days = 13L,
      cvc_days = 10L)),
    use_cache = FALSE, ref = ref)
  expect_figure_limits(none, figure, 2.1, "0 of 260 days", y = 0)
  # The same patients with the CVC on all their days.
  full <- calculate_department_data(
    make_clustered_calc_test_ds(tibble::tibble(
      patient_key = 1:20, department_key = 1L, patient_days = 13L,
      cvc_days = 13L)),
    use_cache = FALSE, ref = ref)
  expect_figure_limits(full, figures[1L, ], 1.1, "260 of 260 days", y = 260)
  # One patient of 100 days with 2 sepses.
  single <- calculate_department_data(
    make_clustered_calc_test_ds(
      tibble::tibble(patient_key = 1L, department_key = 1L,
                     patient_days = 100L),
      forms = tibble::tibble(event_type_key = "bsi", stay = c(1L, 1L))),
    use_cache = FALSE, ref = ref)
  expect_figure_limits(single, figure, 2.1, "one patient", y = 2, s = 100)
})

# `ref` with the columns `...` of the rows `is_row` of the table `slot` set to
# the given values, under the prefix and suffix that `name` gives them.
set_rows <- function(ref, slot, is_row, ..., name = identity, n = 1L) {
  found <- which(is_row(ref[[slot]]) %in% TRUE)
  expect_length(found, n)
  values <- list(...)
  for (column in names(values))
    ref[[slot]][[name(column)]][found] <- values[[column]]
  ref
}
# The states of a row without an effect, by what the reference says of it.
held_back <- list(
  "few departments" = list(few_departments = TRUE, no_interval = TRUE),
  "few of its events or a small denominator" =
    list(few_departments = FALSE, no_interval = FALSE))
in_operations <- \(column) paste0(column, "_operations")
# The figure of `figures` in the table `slot`, for another row or with other
# columns.
figure_of <- function(slot, row, columns = list()) {
  figure <- figures[figures$slot == slot, ][1L, ]
  figure$row <- list(row)
  figure[names(columns)] <- columns
  figure
}
of_category <- function(category, is_row)
  \(t) t$abr == category & is_row(t)
bacteria <- \(t) t$node_id == "bacteria"

test_that("the Total of the infectious agents detected has effects of its own, per infection type too", {
  # Each infection with an infectious agent has 1, so that the Total is 100 per
  # 100 infections: by the 7 steps of §13.1.4 an effect of 1.134 over all, 1.111
  # over the sepses, and 1.209 over the NEC.
  slot <- "infectious_agent_detection_rate_per_agent_table"
  total <- \(t) t$group == "Total"
  ref <- network_reference()
  of_type <- \(suffix) figure_of(slot, total, list(suffix = suffix))
  for (case in list(list("", 1.2), list("_bsi", 1.2), list("_nec", 1.3)))
    expect_equal(figure_value(ref, of_type(case[[1L]]), "design_effect"),
                 case[[2L]], label = paste("Total", case[[1L]]))
  # The department has 10 such infections, 7 of them sepses. No lower limit of
  # the Total lies below 100.
  own <- unit_department(ref = set_rows(ref, slot, total, design_effect = 1.4,
                                        design_effect_bsi = 1.9))
  for (case in list(list("", 10, 1.4), list("_bsi", 7, 1.9))) {
    figure <- of_type(case[[1L]])
    units <- case[[2L]] / case[[3L]]
    expect_equal(figure_value(own, figure, "ci_lower"), 100)
    expect_equal(figure_value(own, figure, "ci_upper"),
                 stats::qgamma(0.975, units + 1) / units * 100,
                 label = paste("Total", case[[1L]]))
  }
})

test_that("a row whose effect the reference holds back takes the effect of the row above it", {
  # 7 of the 10 sepses are laboratory-confirmed, 6 by a Staphylococcus aureus
  # and 1 by an Escherichia coli, all recognized pathogens.
  recognized <- \(t) t$inf == "bsi_recognized"
  total <- \(t) t$group == "Total"
  cases <- list(
    list(figure_of("incidence_density_rate_table", recognized, list(y = 7)),
         \(t) t$inf == "bsi", identity),
    list(figure_of("infectious_agent_detection_rate_per_agent_table", cocci),
         bacteria, identity),
    list(figure_of("infectious_agent_resistance_rate_table",
                   of_category("mrsa", cocci)),
         of_category("mrsa", bacteria), identity),
    list(figure_of("abr_infection_rate_table", of_category("mrsa", bacteria)),
         of_category("mrsa", total), identity),
    list(figure_of("surgery_rate_table",
                   \(t) t$pro_cat == "abdominal_surgery"),
         \(t) t$pro_cat == "overall", in_operations))
  for (reason in names(held_back)) {
    # The row above each has an effect that no other row has.
    ref <- network_reference()
    for (case in cases) {
      slot <- case[[1L]]$slot
      ref <- rlang::inject(set_rows(
        ref, slot, case[[1L]]$row[[1L]], design_effect = NA_real_,
        !!!held_back[[reason]], name = case[[3L]]))
      ref <- set_rows(ref, slot, case[[2L]], design_effect = 1.7,
                      name = case[[3L]])
    }
    own <- unit_department(ref = ref)
    for (case in cases)
      expect_figure_limits(own, case[[1L]], 1.7,
                           paste(case[[1L]]$slot, reason))
  }
})

test_that("a conditional row of the completeness takes the effect of its category's plain row", {
  # Five patients with an Escherichia coli resistant to 3GCR each, 2 of them
  # with a result for carbapenems.
  own <- function(ref = NULL)
    calculate_department_data(
      make_clustered_calc_test_ds(
        tibble::tibble(patient_key = 1:5, department_key = 1L,
                       patient_days = 50L),
        forms = tibble::tibble(event_type_key = "bsi", stay = 1:5),
        findings = tibble::tibble(
          form = 1:5, pathogen_key = 1807L, `3gcr` = "yes",
          car = c("yes", "no", NA, NA, NA))),
      use_cache = FALSE, ref = ref)
  of <- \(condition) of_category("car", \(t) t$cond == condition)
  slot <- "resistance_test_rate_table"
  ref <- network_reference() |>
    set_rows(slot, of("if_3gcr"), design_effect = NA_real_, pooled = 50,
             total = 20L, few_departments = FALSE, no_interval = FALSE) |>
    set_rows(slot, of("routine"), design_effect = 1.7)
  expect_figure_limits(
    own(ref), figure_of(slot, of("if_3gcr"), list(y = 2, s = 5)), 1.7,
    "conditional")
})

test_that("the way to the row above passes over a row of 0 or 100% and one that is withheld", {
  # Among the nodes of the full ontology, every one between the Staphylococcus
  # aureus and the Bacteria of the methicillin block stands without an effect,
  # for a different reason in turn.
  slot <- "infectious_agent_resistance_rate_ontology_table"
  ref <- network_reference()
  path <- which(ref[[slot]]$abr == "mrsa")
  expect_gt(length(path), 4L)
  above <- path[-c(1L, length(path))]
  species <- path[[length(path)]]
  tbl <- ref[[slot]]
  # Each node's parent is the row before it: one line of descent.
  expect_identical(tbl$parent_id[path[-1L]], tbl$node_id[path[-length(path)]])
  effects <- grepl("^design_effect", names(tbl))
  tbl[path, effects] <- NA_real_
  tbl[species, c("few_departments", "no_interval")] <- TRUE
  tbl$pooled[above] <- rep_len(c(0, 100, NA), length(above))
  tbl$no_interval[above] <- TRUE
  tbl$few_departments[above] <- FALSE
  tbl$design_effect[[path[[1L]]]] <- 1.7
  ref[[slot]] <- tbl
  own <- calculate_department_data(make_unequal_patients_ds(),
                                   use_cache = FALSE, ref = ref)
  figure <- figure_of("infectious_agent_resistance_rate_table",
                      \(t) t$node_id == tbl$node_id[[species]] &
                        t$abr == "mrsa")
  figure$slot <- slot
  expect_figure_limits(own, figure, 1.7, "species")
})

test_that("a 0 of the network holds nothing back from 16 units on, and below them takes the row above", {
  # The units are those of the figure's own columns: of a resistance rate, of
  # the share tested beside it, and of the detections among the sepses.
  own <- unit_department()
  cases <- list(
    list(slot = "infectious_agent_resistance_rate_table", suffix = "",
         row = of_category("mrsa", cocci), above = of_category("mrsa", bacteria)),
    list(slot = "infectious_agent_resistance_rate_table", suffix = "tested_",
         row = of_category("mrsa", cocci), above = of_category("mrsa", bacteria)),
    list(slot = "infectious_agent_detection_rate_per_agent_table",
         suffix = "_bsi", row = cocci, above = bacteria))
  for (case in cases) {
    figure <- figures[figures$slot == case$slot &
                        figures$suffix == case$suffix, ][1L, ]
    column <- \(name) if (endsWith(case$suffix, "_")) paste0(case$suffix, name)
      else paste0(name, case$suffix)
    given <- function(pooled, total) {
      ref <- network_reference() |>
        set_rows(case$slot, case$row, design_effect = NA_real_, pooled = pooled,
                 total = total, no_interval = TRUE, few_departments = FALSE,
                 name = column) |>
        set_rows(case$slot, case$above, design_effect = 1.7, name = column)
      unit_department(ref = ref)
    }
    for (pooled in c(0, 100)) {
      label <- paste(case$slot, case$suffix, pooled)
      expect_figure_limits(given(pooled, 15L), figure, 1.7, paste(label, "of 15"))
      enough <- given(pooled, 16L)
      for (name in c("ci_lower", "ci_upper", "effective_value"))
        expect_equal(figure_value(enough, figure, name),
                     figure_value(own, figure, name),
                     label = paste(label, "of 16", name))
    }
  }
})

test_that("a kind of sepsis the network never had takes what it takes without a reference", {
  # The network has no sepsis with a common commensal, in 12 departments, under
  # the sepses' effect of 2.1.
  ref <- network_reference()
  commensal <- \(t) t$inf == "bsi_commensal"
  row <- ref$incidence_density_rate_table
  row <- row[commensal(row), ]
  expect_equal(row$pooled, 0)
  expect_false(row$few_departments)
  own <- unit_department()$incidence_density_rate_table
  with_ref <- unit_department(ref = ref)$incidence_density_rate_table
  expect_equal(with_ref[commensal(with_ref), ], own[commensal(own), ])
})

test_that("a row the reference lacks takes the effect of the row above it", {
  # Nobody else found a Staphylococcus aureus: the reference has no row from the
  # phylum Bacillota down to the species. The nearest row above that it has, the
  # kingdom's, and the density's Total have effects that no other row has.
  aureus <- \(t) t$group == "Staphylococcus aureus"
  detected <- "infectious_agent_detection_rate_per_agent_ontology_table"
  density <- "abr_infection_rate_ontology_table"
  ref <- network_reference()
  nodes <- ref[[detected]]
  lacking <- character()
  node <- which(aureus(nodes))
  while (nodes$level[[node]] > 2L) {
    lacking <- c(lacking, nodes$node_id[[node]])
    node <- which(nodes$node_id %in% nodes$parent_id[[node]])
  }
  expect_length(lacking, 8L)
  ref[[detected]] <- nodes[!nodes$node_id %in% lacking, ]
  ref[[density]] <- ref[[density]][is.na(ref[[density]]$node_id), ]
  ref <- ref |>
    set_rows(detected, \(t) t$group == "Bacillati", design_effect = 1.7) |>
    set_rows(density, \(t) t$abr == "mrsa", design_effect = 2.4)
  own <- unit_department(ref = ref)
  figure <- figure_of("infectious_agent_detection_rate_per_agent_table", aureus)
  figure$slot <- detected
  expect_figure_limits(own, figure, 1.7, "detected")
  figure <- figure_of("abr_infection_rate_table", of_category("mrsa", aureus))
  figure$slot <- density
  expect_figure_limits(own, figure, 2.4, "density")

  # The grouped table, whose rows are others: without the cocci's, theirs is that
  # of the bacteria.
  slot <- "infectious_agent_detection_rate_per_agent_table"
  without_cocci <- set_rows(ref, slot, bacteria, design_effect = 1.5)
  without_cocci[[slot]] <- without_cocci[[slot]][!cocci(without_cocci[[slot]]), ]
  expect_figure_limits(unit_department(ref = without_cocci),
                       figure_of(slot, cocci), 1.5, "grouped")

  # Where the reference has none of the rows above either, the figure takes what
  # it takes without a reference.
  ref[[slot]] <- ref[[slot]][!cocci(ref[[slot]]) & !bacteria(ref[[slot]]), ]
  without <- unit_department()[[slot]]
  with_ref <- unit_department(ref = ref)[[slot]]
  expect_equal(with_ref[cocci(with_ref), ], without[cocci(without), ])
})

test_that("a held-back row of the surgical site infection table takes the overall row's effect", {
  overall <- \(t) t$row_kind == "overall"
  group <- \(t) t$row_kind == "group" & t$level == "abdominal_surgery"
  ref <- network_reference() |>
    set_rows("ssi_rate_table", overall, design_effect = 2.4) |>
    set_rows("ssi_rate_table", group, design_effect = NA_real_,
             few_departments = TRUE, no_interval = TRUE)
  own <- unit_department(ref = ref)
  for (row in list(overall, group))
    expect_figure_limits(own, figure_of("ssi_rate_table", row), 2.4, "ssi")
})

test_that("the tested share of an infection type takes its own effect, not the positive share's", {
  # Eight pneumonias of 8 patients, 5 of them tested and 2 of these positive.
  slot <- "infectious_agent_detection_rate_per_inf_type_table"
  hap <- \(t) t$inf == "hap"
  tested <- \(column) paste0("tested_", column)
  ref <- network_reference() |>
    set_rows(slot, hap, design_effect = 1.4) |>
    set_rows(slot, hap, design_effect = 1.7, name = tested)
  own <- calculate_department_data(
    make_clustered_calc_test_ds(
      tibble::tibble(patient_key = 1:8, department_key = 1L,
                     patient_days = 50L),
      forms = tibble::tibble(
        event_type_key = "hap", stay = 1:8, sec_bsi = "0",
        microbiological_test_result = rep(c("1", "0", "-1"), c(2L, 3L, 3L))),
      findings = tibble::tibble(form = 1:2, pathogen_key = 934L)),
    use_cache = FALSE, ref = ref)
  # Eight patients leave 7 degrees of freedom.
  expect_figure_limits(own, figure_of(slot, hap, list(y = 2, s = 5)), 1.4,
                       "positive")
  expect_figure_limits(
    own, figure_of(slot, hap, list(y = 5, s = 8, suffix = "tested_")), 1.7,
    "tested")
})

test_that("a withheld row stores no effect, and the department's row takes the one above", {
  ref <- withhold_cells(network_reference(), "incidence_density_rate_table",
                        keys = c(inf = "bsi_recognized"))
  held <- ref$incidence_density_rate_table
  held <- held[held$inf == "bsi_recognized", ]
  expect_true(all(is.na(held[grep("design_effect", names(held))])))
  own <- unit_department(ref = ref)
  figure <- figures[figures$slot == "incidence_density_rate_table", ]
  figure$row <- list(\(t) t$inf == "bsi_recognized")
  expect_figure_limits(own, figure, 2.1, "recognized", y = 7)
})

test_that("a usage row whose figure leaves for a stay with a blank day count hands on its effect", {
  # The figure would give the patient-days of the 1 stay without CVC-days
  # (§13.1.6), the effect does not.
  ds <- make_unequal_patients_ds(1:12, 7:12)
  ds$surveillanceEndData$cvc_days[[6L]] <- NA
  ref <- calculate_reference_data(ds, use_cache = FALSE)
  cvc <- figures[1L, ]
  expect_true(is.na(figure_value(ref, cvc, "pooled")))
  expect_equal(figure_value(ref, cvc, "design_effect"), 1.1)
  expect_figure_limits(unit_department(ref = ref), cvc, 1.1, "cvc")
})

test_that("a withheld SSI cell leaves no effect of its block standing", {
  ref <- withhold_cells(network_reference(), "ssi_rate_table",
                        keys = c(row_kind = "overall", level = NA_character_,
                                 parent_group = NA_character_))
  agents <- ref$infectious_agent_detection_rate_per_agent_table
  effects <- grep("design_effect", names(agents), value = TRUE)
  blanked <- effects[grepl("_ssi$", effects) |
                       !grepl("_(bsi|hap|nec|ssi)$", effects)]
  expect_length(blanked, 2L)
  expect_true(all(is.na(agents[blanked])))
  overall <- ref$ssi_rate_table[ref$ssi_rate_table$row_kind == "overall", ]
  expect_true(all(is.na(overall[grep("design_effect", names(overall))])))
})

test_that("a reference stored without the effects leaves a department's figures as without a reference", {
  # NEOIPC-PERMANENT(dataset-format): see .network_reference(). A file written
  # before the columns existed has none.
  ref <- network_reference()
  for (slot in setdiff(names(ref), "ssi_rate_table"))
    if (is.data.frame(ref[[slot]]))
      ref[[slot]] <- ref[[slot]][!grepl("design_effect", names(ref[[slot]]))]
  own <- unit_department()
  with_ref <- unit_department(ref = ref)
  for (slot in setdiff(unique(figures$slot), "ssi_rate_table"))
    expect_equal(with_ref[[slot]], own[[slot]], label = slot)
  # The surgical site infection table had its effect over the whole range, which
  # says nothing of the other tables' figures.
  figure <- figures[figures$slot == "ssi_rate_table", ]
  expect_figure_limits(with_ref, figure, figure$network, "ssi")
  expect_identical(with_ref$metadata$network_effects, NA_character_)
  expect_identical(own$metadata$network_effects, NA_character_)
})

test_that("a density's 0 from fewer than 16 patients takes the row above it", {
  # Departments 1 to 5 have 3 patients each, with an Escherichia coli found
  # susceptible to 3GCR in the first and 2 resistant Klebsiella pneumoniae in
  # the second. Departments 6 to 8 have 10, with the same Klebsiella pneumoniae
  # and an Escherichia coli without a result, which leaves the departments out
  # of its row: 5 departments and 15 patients over 600 patient-days, without a
  # resistant one. The Enterobacteriaceae above it have 16 infections in 8 of 45
  # patients of 40 days, by the 7 steps of §13.1.4 an effect of 1.778.
  slot <- "abr_infection_rate_ontology_table"
  sizes <- rep(c(3L, 10L), c(5L, 3L))
  first <- cumsum(c(1L, sizes))[seq_along(sizes)]
  ref <- calculate_reference_data(
    make_clustered_calc_test_ds(
      tibble::tibble(patient_key = seq_len(sum(sizes)),
                     department_key = rep(1:8, sizes), patient_days = 40L),
      forms = tibble::tibble(event_type_key = "bsi",
                             stay = c(first, rep(first + 1L, each = 2L))),
      findings = tibble::tibble(
        form = 1:24, pathogen_key = rep(c(1807L, 390L), c(8L, 16L)),
        `3gcr` = c(rep("no", 5L), rep(NA, 3L), rep("yes", 16L)))),
    use_cache = FALSE)
  coli <- of_category("3gcr", \(t) t$group == "Escherichia coli")
  ds <- make_clustered_calc_test_ds(
    tibble::tibble(patient_key = 1:8, department_key = 1L, patient_days = 50L),
    forms = tibble::tibble(event_type_key = "bsi", stay = 1L),
    findings = tibble::tibble(form = 1L, pathogen_key = 1807L, `3gcr` = "no"))
  own <- calculate_department_data(ds, use_cache = FALSE, ref = ref)
  row <- ref[[slot]][coli(ref[[slot]]) %in% TRUE, ]
  expect_equal(nrow(row), 1L)
  expect_equal(row$pooled, 0)
  expect_equal(row$total, 600)
  expect_false(row$few_departments)
  figure <- figure_of("abr_infection_rate_table", coli)
  figure$slot <- slot
  expect_figure_limits(own, figure, 1.8, "3gcr", y = 0, s = 400)

  # From 16 patients on, the 0 holds nothing back. Where the reference withholds
  # how many there are, they are not known to be enough, and a table cached with
  # the reference that gives them answers for no other.
  of_row <- ref$table_contributors$table == slot &
    ref$table_contributors$row %in% row$node_id &
    ref$table_contributors$abr %in% "3gcr"
  expect_equal(ref$table_contributors$n_patients[of_row], 15L)
  sixteen <- ref
  sixteen$table_contributors$n_patients[of_row] <- 16L
  unknown <- withhold_cells(sixteen, "table_contributors", part = "n_patients",
                            keys = c(table = slot))
  for (case in list(list(sixteen, 1), list(unknown, 1.8)))
    expect_figure_limits(
      calculate_department_data(ds, use_cache = TRUE, ref = case[[1L]]),
      figure, case[[2L]], as.character(case[[2L]]), y = 0, s = 400)
})

test_that("a damaged reference whose parents lead round in a circle ends the way up", {
  slot <- "infectious_agent_resistance_rate_table"
  ref <- network_reference()
  tbl <- ref[[slot]]
  mrsa <- tbl$abr == "mrsa"
  tbl[mrsa, grepl("design_effect", names(tbl))] <- NA_real_
  tbl$no_interval[mrsa] <- FALSE
  tbl$parent_id[mrsa & tbl$node_id == "bacteria"] <- "bacteria"
  ref[[slot]] <- tbl
  figure <- figure_of(slot, of_category("mrsa", cocci))
  expect_equal(
    figure_value(unit_department(ref = ref), figure, "effective_value"),
    figure_value(unit_department(), figure, "effective_value"))
})

test_that("a table cached with one reference answers for no other", {
  ref <- network_reference()
  other <- ref
  at <- other$incidence_density_rate_table$inf == "bsi"
  other$incidence_density_rate_table$design_effect[at] <- 2.5
  ds <- make_unequal_patients_ds()
  figure <- figures[figures$slot == "incidence_density_rate_table", ]
  for (case in list(list(ref, 2.1), list(other, 2.5), list(ref, 2.1)))
    expect_figure_limits(
      calculate_department_data(ds, use_cache = TRUE, ref = case[[1L]]),
      figure, case[[2L]], as.character(case[[2L]]))
  # Without a reference, its own effect of 2.4535 is the larger one.
  expect_equal(
    figure_value(calculate_department_data(ds, use_cache = TRUE), figure,
                 "effective_value"), 10 / 2.4535, tolerance = 1e-4)
  # The surgery table's key carries the version of its definitions behind its
  # name.
  other <- set_rows(ref, "surgery_rate_table", \(t) t$pro_cat == "overall",
                    design_effect_operations = 5)
  operations <- make_unequal_operations_ds()
  figure <- figures[figures$slot == "surgery_rate_table", ]
  for (case in list(list(ref, 2.6), list(other, 5)))
    expect_figure_limits(
      calculate_department_data(operations, use_cache = TRUE, ref = case[[1L]]),
      figure, case[[2L]], paste("operations", case[[2L]]))
})

test_that("a department's tables cached on a dataset do not answer for a reference's effects", {
  ds <- make_unequal_patients_ds(1:12, 7:12)
  calculate_department_data(ds, use_cache = TRUE)
  after <- calculate_reference_data(ds, use_cache = TRUE)
  ref <- network_reference()
  effects <- function(tables)
    lapply(tables, \(tbl) tbl[grepl("design_effect", names(tbl))])
  slots <- setdiff(names(Filter(\(slot) is.data.frame(slot) &&
                                  any(grepl("design_effect", names(slot))),
                                unclass(ref))),
                   c("surgery_rate_table", "ssi_rate_table"))
  expect_gt(length(slots), 10L)
  expect_identical(effects(after[slots]), effects(ref[slots]))
})

# The effect of `n` patients in `departments`, in turn, over `w` units each,
# with `y` events, 3 in each of the first 5 patients where it is left out.
effect_of <- function(n, departments, y = rep(c(3, 0), c(5, n - 5)), w = 2,
                      family = "poisson", over_days = FALSE)
  neoipcr:::.network_design_effect(
    y, rep_len(w, n), seq_len(n),
    list(patient = seq_len(n), department = rep_len(departments, n)),
    family = family, over_days = over_days)
expect_stored <- function(effect, stored)
  expect_identical(is.na(effect$design_effect), !stored)

test_that("an effect is estimated only where 5 departments have at least 12 events", {
  expect_stored(effect_of(20, 1:5), TRUE)
  expect_stored(effect_of(20, 1:4), FALSE)
  # Five departments contribute, 4 of them have the events: the 16 events of 4
  # patients, or as many of a single one, would show in the effect.
  expect_stored(effect_of(20, 1:5, y = rep(c(4, 0), c(4, 16))), FALSE)
  expect_stored(effect_of(20, 1:5, y = c(16, rep(0, 19))), FALSE)
  # Twelve events are enough, 11 are not.
  of <- function(...) effect_of(20, 1:5, y = c(..., rep(0, 20 - ...length())))
  expect_stored(of(3, 3, 2, 2, 2), TRUE)
  expect_stored(of(3, 2, 2, 2, 2), FALSE)
  # A patient with stays in several departments counts for none, and one without
  # the row's denominator has no event in it.
  expect_stored(effect_of(20, c(1:4, NA)), FALSE)
  expect_stored(effect_of(20, 1:5, w = c(2, 2, 2, 2, 0)), FALSE)
  # For a share, the same holds of the units without an event.
  almost_all <- function(...)
    effect_of(40, 1:5, y = 4 - c(..., rep(0, 40 - ...length())), w = 4,
              family = "binomial")
  expect_stored(almost_all(3, 3, 2, 2, 2), TRUE)
  expect_stored(almost_all(3, 2, 2, 2, 2), FALSE)
  expect_stored(almost_all(3, 3, 3, 3), FALSE)
  # An unknown count of a patient leaves nothing to estimate, and so does a 0.
  expect_stored(effect_of(20, 1:5, y = c(rep(3, 5), NA, rep(0, 14))), FALSE)
  expect_stored(effect_of(20, 1:5, y = rep(0, 20)), FALSE)

  # Beside it stands whether 1 department has more than half of the events: 6 of
  # 12 are not, 7 of 13 are, whichever of its patients have them.
  expect_false(of(6, 2, 2, 1, 1)$design_effect_uneven)
  expect_true(of(7, 2, 2, 1, 1)$design_effect_uneven)
  expect_true(of(4, 2, 2, 1, 1, 3)$design_effect_uneven)
  expect_false(of(7, 2, 2, 1, 1)$design_effect_rest_uneven)
  # And so of the units without one, where the events lie evenly.
  expect_false(almost_all(4, 2, 2, 1, 1, 2)$design_effect_rest_uneven)
  expect_true(almost_all(4, 2, 2, 1, 1, 3)$design_effect_rest_uneven)
  expect_false(almost_all(4, 2, 2, 1, 1, 3)$design_effect_uneven)
})

test_that("where nobody is told how many departments have a row's events, an effect stored or missing leaves them unknown", {
  # Every way in which `events` can fall on up to 9 departments. A reader knows
  # the events, whether the row has an effect, and its own department's number,
  # 0 for one without an event and for a reader outside the network; it finds the
  # ways possible that fit these.
  parts <- function(events, departments, most = events) {
    if (departments == 0L)
      return(if (events == 0L) list(integer()))
    unlist(lapply(seq_len(min(most, events)), \(first) lapply(
      parts(events - first, departments - 1L, first), \(rest) c(first, rest))),
      recursive = FALSE)
  }
  # Whether some reader has only 1 way left by the effect alone.
  gives_away <- function(events, stands) {
    ways <- unlist(lapply(seq_len(9L), \(n) parts(events, n)),
                   recursive = FALSE)
    any(vapply(0:events, function(own) {
      fit <- Filter(\(way) own == 0L || own %in% way, ways)
      stored <- vapply(fit, stands, NA)
      length(fit) > 1L && (sum(stored) == 1L || sum(!stored) == 1L)
    }, NA))
  }
  enough <- neoipcr:::.effect_has_events
  uneven <- neoipcr:::.effect_is_uneven
  for (events in 12:18)
    expect_false(gives_away(events, \(way) enough(way) && !uneven(way)),
                 label = events)
  # Without the condition on the department with the most of them, the rule would
  # not hold.
  expect_true(gives_away(12L, enough))
})

test_that("an effect rests on 16 units of the denominator, on 16 patients in a row over days", {
  # Eight patients of 2 procedures are 16 units, 7 are 14.
  expect_stored(effect_of(8, 1:5), TRUE)
  expect_stored(effect_of(7, 1:5), FALSE)
  expect_stored(effect_of(16, 1:5, over_days = TRUE), TRUE)
  expect_stored(effect_of(15, 1:5, over_days = TRUE), FALSE)
})

test_that("every table over days measures the minimum in patients", {
  # Five departments of `size` patients with 40 patient-days each. The first of
  # each department has 10 CVC-days, 3 CVC-associated sepses with a methicillin-
  # resistant Staphylococcus aureus, and 5 days of amoxicillin, the others 20
  # CVC-days alone.
  stored <- function(size) {
    first <- seq(1L, 5L * size, by = size)
    n <- 5L * size
    ref <- calculate_reference_data(
      make_clustered_calc_test_ds(
        tibble::tibble(
          patient_key = seq_len(n), department_key = rep(1:5, each = size),
          patient_days = 40L, cvc_days = replace(rep(20L, n), first, 10L),
          ab_days = replace(rep(0L, n), first, 5L)),
        forms = tibble::tibble(event_type_key = "bsi",
                               stay = rep(first, each = 3L), dev_ass = "1"),
        findings = tibble::tibble(form = 1:15, pathogen_key = 934L,
                                  mrsa = "yes"),
        substances = tibble::tibble(stay = first, substance_code = "J01CA04",
                                    days = 5L)),
      use_cache = FALSE)
    rows <- list(
      usage_density_rate_table = \(t) t$factor == "cvc",
      antibiotic_utilization_table = \(t) t$row_id == "J01CA04",
      incidence_density_rate_table = \(t) t$inf == "bsi",
      dev_ass_incidence_density_rate_table = \(t) t$dev == "cvc",
      abr_infection_rate_table = of_category("mrsa", \(t) t$group == "Total"))
    vapply(names(rows), \(slot) {
      row <- ref[[slot]][rows[[slot]](ref[[slot]]) %in% TRUE, ]
      expect_equal(nrow(row), 1L, label = slot)
      expect_false(row$few_departments, label = slot)
      !is.na(row$design_effect)
    }, logical(1))
  }
  fifteen <- stored(3L)
  expect_false(any(fifteen), label = toString(names(fifteen)[fifteen]))
  twenty <- stored(4L)
  expect_true(all(twenty), label = toString(names(twenty)[!twenty]))
})

test_that("a patient with stays in 2 departments names none, and one with 2 in the same names it", {
  ds <- make_clustered_calc_test_ds(tibble::tibble(
    patient_key = c(1:5, 5L, 3L), department_key = c(1:5, 5L, 3L),
    patient_days = 40L))
  # The fifth patient's second stay lies in department 4, the third's in its own.
  at <- which(ds$enrollments$patient_key == 5L)[[2L]]
  ds$enrollments$department_key[[at]] <- 4L
  estimation <- neoipcr:::.network_estimation(ds)
  expect_identical(estimation$department[match(1:5, estimation$patient)],
                   c(1:4, NA))
})

test_that("a reference's table without its quartiles leaves out the effects as well", {
  ref <- network_reference()
  with <- get_incidence_density_rate_table(ref)
  without <- get_incidence_density_rate_table(ref, include_quartiles = FALSE)
  expect_equal(sum(grepl("design_effect", names(with))), 1L)
  expect_identical(
    names(without),
    setdiff(names(with), c(neoipcr:::quartile_cols,
                           grep("design_effect", names(with), value = TRUE))))
  expect_s3_class(without, "neoipcr_tbl_idr_ref")
})

test_that("a 0 the benchmark fills in takes the network's effect where the department's figures did", {
  # The department has neither the network's Escherichia coli nor its
  # sparfloxacin: 18 patients of 50 patient-days, each with one sepsis with a
  # Staphylococcus aureus and 5 days of amoxicillin. The effects of the rows it
  # lacks are set apart, among all infections and among the sepses.
  agents <- "infectious_agent_detection_rate_per_agent_table"
  coli <- \(t) t$group == "Enterobacterales"
  drugs <- "antibiotic_utilization_table"
  watch <- \(t) t$row_id == "J01MA09"
  densities <- "abr_infection_rate_table"
  resistant <- of_category("3gcr", coli)
  ref <- network_reference() |>
    set_rows(agents, coli, design_effect = 1.3, design_effect_bsi = 1.6) |>
    set_rows(drugs, watch, design_effect = 2.5) |>
    set_rows(densities, resistant, design_effect = 1.7)
  ds <- make_clustered_calc_test_ds(
    tibble::tibble(patient_key = 1:18, department_key = 1L,
                   patient_days = 50L, ab_days = 5L),
    forms = tibble::tibble(event_type_key = "bsi", stay = 1:18),
    findings = tibble::tibble(form = 1:18, pathogen_key = 934L, mrsa = "no"),
    substances = tibble::tibble(stay = 1:18, substance_code = "J01CA04",
                                days = 5L))
  row <- function(benchmark, slot, is_row) {
    tbl <- benchmark[[slot]]
    tbl <- tbl[is_row(tbl) %in% TRUE, ]
    expect_equal(nrow(tbl), 1L, label = slot)
    expect_equal(tbl$pooled_own, 0, label = slot)
    tbl
  }
  with_ref <- calculate_department_data(ds, use_cache = FALSE, ref = ref)
  taken <- get_benchmark_data(own = with_ref, ref = ref)
  not_taken <- get_benchmark_data(
    own = calculate_department_data(ds, use_cache = FALSE), ref = ref)
  # 0 of 18 infections. Over 1.3 they are 13.8, below the 16 of the flag.
  filled <- row(taken, agents, coli)
  expect_equal(filled$ci_upper_own, stats::qbeta(0.975, 1, 18 / 1.3) * 100)
  expect_equal(filled$effective_value_own, 18 / 1.3)
  expect_true(filled$sparse_data_own)
  expect_equal(filled$ci_upper_bsi_own, stats::qbeta(0.975, 1, 18 / 1.6) * 100)
  expect_equal(filled$effective_value_bsi_own, 18 / 1.6)
  alone <- row(not_taken, agents, coli)
  expect_equal(alone$ci_upper_own, stats::qbeta(0.975, 1, 18) * 100)
  expect_false(alone$sparse_data_own)
  # 0 days of 900 patient-days; without a reference, over Kish's 18 patients.
  expect_equal(row(taken, drugs, watch)$ci_upper_own,
               stats::qbeta(0.975, 1, 900 / 2.5) * 1000)
  expect_equal(row(not_taken, drugs, watch)$ci_upper_own,
               stats::qbeta(0.975, 1, 18) * 1000)
  # 0 infections over the 900 patient-days.
  expect_equal(row(taken, densities, resistant)$ci_upper_own,
               stats::qgamma(0.975, 1) / (900 / 1.7) * 1000)
  # The benchmark carries no effect of the joined tables.
  effects <- grep("design_effect", unlist(lapply(
    taken[grepl("_table$", names(taken))], names)), value = TRUE)
  expect_identical(unname(effects), "design_effect_ref")

  # A reference over a class beside it changes nothing: the one over the whole
  # range gives the effects, as it gave them to the department.
  part <- calculate_reference_data(
    make_unequal_patients_ds(1:8, birth_weight = 700L), edition = "500–999 g",
    use_cache = FALSE)
  beside <- get_benchmark_data(own = with_ref, part = part, ref = ref)
  expect_equal(row(beside, agents, coli)$ci_upper_own, filled$ci_upper_own)
  expect_equal(row(beside, drugs, watch)$ci_upper_own,
               row(taken, drugs, watch)$ci_upper_own)

  # Of 2 references over the whole range, the one whose effects the department's
  # figures took gives them, read from a file too.
  other <- set_rows(ref, agents, coli, design_effect = 4)
  file <- withr::local_tempfile(fileext = ".rds")
  saveRDS(ref, file)
  upper <- function(...)
    row(get_benchmark_data(own = with_ref, ...), agents, coli)$ci_upper_own
  expect_equal(upper(old = other, ref = readRDS(file)), filled$ci_upper_own)
  # Another one stands in for it alone, also beside a reference over a class,
  # and none does where 2 could.
  expect_equal(upper(ref = other), stats::qbeta(0.975, 1, 18 / 4) * 100)
  expect_equal(upper(part = part, ref = other),
               stats::qbeta(0.975, 1, 18 / 4) * 100)
  another <- set_rows(ref, agents, coli, design_effect = 5)
  expect_equal(upper(old = other, ref = another), alone$ci_upper_own)
  # A department given without a name takes them as well.
  unnamed <- get_benchmark_data(with_ref, ref = ref)[[agents]]
  expect_equal(unnamed$ci_upper[coli(unnamed) %in% TRUE], filled$ci_upper_own)
  # Beside another department alone, there is no effect to take.
  expect_equal(upper(other = calculate_department_data(
    make_unequal_patients_ds(), use_cache = FALSE)), alone$ci_upper_own)
})
