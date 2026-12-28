# How many departments a reference dataset tells of (API-DESIGN.md §13.1.4 item
# 4). A reference stores a row's design effect only where at least 5 departments
# have the row's events. Where 1 department has more than half of them, it holds
# the effect back, unless the dataset tells in another way that they are at least
# 5 departments: there a missing effect would give that 1 department away. The
# functions here read a finished dataset as its readers do, so that a number it
# withholds tells nothing.

# The figures whose design effect a reference stores: the slot of the table, the
# prefix and the suffix of the figure's columns, and the columns that count its
# events and, where the denominator counts no days, its units.
.network_effect_figures <- function() {
  figures <- function(slot, events, units = NA_character_, prefix = "",
                      suffix = "")
    tibble::tibble(slot = unname(slot), prefix = prefix, suffix = suffix,
                   events = events, units = units)
  types <- c("", paste0("_", infectious_agent_infection_types))
  dplyr::bind_rows(
    figures(c("usage_density_rate_table", "antibiotic_utilization_table",
              "incidence_density_rate_table",
              "dev_ass_incidence_density_rate_table",
              unname(abr_infection_rate_table_names)), "n"),
    figures("surgery_rate_table", "n_operations", "n_patients_operated",
            suffix = "_operations"),
    figures("ssi_rate_table", "n_ssi"),
    figures(rep(infectious_agent_detection_table_names, each = length(types)),
            rep(paste0("n", types), 2L), rep(paste0("total", types), 2L),
            suffix = rep(types, 2L)),
    figures(infectious_agent_resistance_rate_table_names, "n", "total"),
    figures(infectious_agent_resistance_rate_table_names, "tested_n",
            "tested_total", prefix = "tested_"),
    figures("secondary_bsi_rate_table", "n", "followup_n"),
    figures("infectious_agent_detection_rate_per_inf_type_table", "n",
            "tested"),
    figures("infectious_agent_detection_rate_per_inf_type_table", "tested",
            "total", prefix = "tested_"),
    figures("resistance_test_rate_table", "n", "total"))
}

# The columns that name a row of the table `slot`.
.network_effect_keys <- function(slot)
  switch(
    slot,
    usage_density_rate_table = "factor",
    antibiotic_utilization_table = , ssi_rate_table = "row_id",
    surgery_rate_table = "pro_cat",
    incidence_density_rate_table = ,
    infectious_agent_detection_rate_per_inf_type_table = "inf",
    dev_ass_incidence_density_rate_table = "dev",
    secondary_bsi_rate_table = "event_type_key",
    resistance_test_rate_table = c("abr", "cond"),
    if (slot %in% infectious_agent_detection_table_names) "node_id"
    else c("abr", "node_id"))

# The rows of the table `tbl` by one string each, "Total" standing for a key
# that is missing.
.effect_rows <- function(tbl, slot)
  do.call(paste, c(
    lapply(.network_effect_keys(slot),
           \(key) dplyr::coalesce(as.character(tbl[[key]]), "Total")),
    sep = "|"))

# For each row of `tbl`, the row of the same table that counts its events among
# others, `NA` where there is none.
.rows_containing <- function(tbl, slot) {
  row <- .effect_rows(tbl, slot)
  above <- function(name, none = NA_character_)
    paste(tbl$abr, dplyr::coalesce(tbl[[name]], none), sep = "|")
  outer <- if (slot %in% infectious_agent_detection_table_names)
    tbl$parent_id
  else if (slot %in% abr_infection_rate_table_names)
    dplyr::if_else(is.na(tbl$node_id), NA, above("parent_id", "Total"))
  else if (slot %in% infectious_agent_resistance_rate_table_names)
    dplyr::if_else(is.na(tbl$parent_id), NA, above("parent_id"))
  else switch(
    slot,
    antibiotic_utilization_table = tbl$atc5_group,
    surgery_rate_table = "overall",
    incidence_density_rate_table = dplyr::if_else(
      row %in% c("bsi", "hap"), "si", sub("_.*", "", row)),
    dev_ass_incidence_density_rate_table =
      dplyr::if_else(row %in% c("inv", "niv"), "vs", NA),
    resistance_test_rate_table = paste0(tbl$abr, "|routine"),
    ssi_rate_table = dplyr::if_else(
      tbl$row_kind %in% c("stratum", "remainder"),
      paste0("group|", tbl$parent_group), "overall"),
    NA_character_)
  outer <- rep_len(as.character(outer), length(row))
  dplyr::if_else(outer == row, NA, outer)
}

# Whether the figure of each row of `tbl` is a share, as the builder of the table
# estimates it: a rate has no units without an event.
.effect_shares <- function(tbl, slot)
  rep_len(switch(
    slot,
    usage_density_rate_table = !tbl$factor %in% aware_levels,
    antibiotic_utilization_table = tbl$row_type == "substance",
    surgery_rate_table = , ssi_rate_table = ,
    incidence_density_rate_table = ,
    dev_ass_incidence_density_rate_table = FALSE,
    if (slot %in% infectious_agent_detection_table_names) !is.na(tbl$node_id)
    else !slot %in% abr_infection_rate_table_names), nrow(tbl))

# The name of a set of departments: those with an event (`of` "events"), a unit
# ("units"), or a unit without an event ("rest") of a figure in the rows `row`.
.effect_set <- function(slot, row, of = "events", prefix = "", suffix = "")
  sprintf("%s %s%s%s %s", slot, prefix, of, suffix, row)

# The least number of departments that the calculated reference `ds` tells of,
# by set (.effect_set()): what it states of a set, and what this gives for
# another one that contains it or that it contains.
#
# It states
# 1. beside a row's quartiles, how many departments enter them and how many of
#    these have no event; by a quartile of a share below its whole, that so many
#    departments have a unit without an event;
# 2. by `quartile_departments`, how many have the least number of units;
# 3. by `few_departments`, whether at least 5 have a unit;
# 4. in `table_contributors`, how many have a unit of the row's widest
#    denominator;
# 5. by a design effect that stands, that at least 5 have an event, and in a
#    share that at least 5 have a unit without one.
#
# Of 2 sets, one within the other, the outer has at least the departments of the
# inner. The inner has those of the outer but for at most as many as there are
# events or units that the outer alone counts, so that 2 rows of the same count
# tell of the same departments.
#
# A number can be too high by the department of a record that breaks what the
# protocol and the validation ask for, on which the relations between tables
# rest, and the usage rows' own numbers on the first:
# 1. a stay has patient-days, without which the tables over these leave it out;
# 2. a substance is entered with its days;
# 3. a test result stands only for a resistance that the infectious agent can
#    have;
# 4. the department that records an SSI is that of its procedure, at which the
#    surgical site infection table counts it, since an SSI of an infant operated
#    on elsewhere is not eligible.
.departments_told <- function(ds) {
  least <- reference_interval_minimum_departments
  most <- function(...) pmax(..., 0, na.rm = TRUE)
  slots <- names(purrr::keep(unclass(ds), is.data.frame))
  rows_of <- function(slot)
    if (slot %in% slots) .effect_rows(ds[[slot]], slot) else character()
  figures <- .network_effect_figures() |>
    dplyr::filter(purrr::map2_lgl(
      .data$slot, .data$events, \(slot, events) events %in% names(ds[[slot]])))

  usage <- "usage_density_rate_table"
  devices <- "dev_ass_incidence_density_rate_table"
  drugs <- "antibiotic_utilization_table"
  surgery <- "surgery_rate_table"
  density <- "incidence_density_rate_table"
  secondary <- "secondary_bsi_rate_table"
  testing <- "infectious_agent_detection_rate_per_inf_type_table"
  completeness <- "resistance_test_rate_table"
  detected <- infectious_agent_detection_table_names
  resistance <- infectious_agent_resistance_rate_table_names
  operations <- \(row) .effect_set(surgery, row, suffix = "_operations")
  infections <- \(type) sprintf("infections %s", type)
  members <- \(slot, row) sprintf("%s detections %s", slot, row)

  # What each figure's own columns state.
  stated <- purrr::pmap(figures, function(slot, prefix, suffix, events, units) {
    tbl <- ds[[slot]]
    column <- \(name) as.numeric(
      tbl[[paste0(prefix, name, suffix)]] %||% rep(NA, nrow(tbl)))
    n <- as.numeric(tbl[[events]])
    n_units <- if (is.na(units)) rep(NA_real_, nrow(tbl))
      else as.numeric(tbl[[units]])
    share <- .effect_shares(tbl, slot)
    stands <- least * !is.na(column("design_effect"))
    entering <- column("entering_departments")
    # The antibiotics' shares of the patient-days stand per 1000.
    whole <- if (slot == drugs) 1000 else 100
    below_whole <- purrr::map2(
      c("q1", "q2", "q3"), quartile_probs, \(quartile, prob)
      (column(quartile) < whole) * (floor((entering - 1) * prob) + 1))
    of <- \(of) .effect_set(slot, .effect_rows(tbl, slot), of, prefix, suffix)
    tibble::tibble(
      set = c(of("events"), of("units"), of("rest")),
      n = c(n, n_units, dplyr::if_else(share, n_units - n, NA)),
      told = c(
        most(entering - column("zero_departments"), stands),
        most(column("quartile_departments"),
             least * (!is.na(column("pooled")) &
                        column("few_departments") %in% 0)),
        share * rlang::exec(most, !!!below_whole, stands)))
  }) |>
    purrr::list_rbind(
      ptype = tibble::tibble(set = character(), n = double(), told = double()))

  # What other columns and slots state of the same sets.
  states <- function(set, told)
    tibble::tibble(set = set, told = as.numeric(told))
  exposed <- ds[["patients_exposed_table"]]
  mean_days <- exposed[exposed$measure == "mean_days", ]
  shares <- exposed[exposed$measure == "patients_exposed", ]
  entries <- ds[["table_contributors"]] %||%
    tibble::tibble(table = character(), abr = character(), row = character(),
                   n_departments = integer())
  entries <- entries[!is.na(entries$row), ]
  entry_rows <- dplyr::if_else(
    is.na(entries$abr), entries$row, paste(entries$abr, entries$row, sep = "|"))
  of_entries <- function(slot, set) {
    at <- entries$table %in% slot
    states(set(entry_rows[at]), entries$n_departments[at])
  }
  units_of <- \(slot) \(row) .effect_set(slot, row, "units")
  stated <- dplyr::bind_rows(
    stated,
    if (!is.null(exposed)) dplyr::bind_rows(
      states(.effect_set(usage, shares$factor),
             shares$entering_departments - shares$zero_departments),
      states(.effect_set(usage, mean_days$factor),
             most(mean_days$quartile_departments,
                  least * (!is.na(mean_days$pooled) &
                             mean_days$few_departments %in% FALSE)))),
    if (drugs %in% slots)
      states(.effect_set(drugs, rows_of(drugs)),
             ds[[drugs]]$entering_departments_share -
               ds[[drugs]]$zero_departments_share),
    if (surgery %in% slots) dplyr::bind_rows(
      states(operations(rows_of(surgery)),
             ds[[surgery]]$entering_departments_share -
               ds[[surgery]]$zero_departments_share),
      states(operations("overall"),
             ds[["n_surgical_departments"]] %||% NA)),
    purrr::map(c(devices, unname(detected), completeness),
               \(slot) of_entries(slot, units_of(slot))),
    dplyr::filter(
      of_entries(usage, units_of(usage)),
      .data$set %in% units_of(usage)(usage_density_aware_share_levels)),
    purrr::map(c(secondary, testing), \(slot) of_entries(slot, infections)),
    purrr::map(unname(resistance),
               \(slot) of_entries(slot, \(row) members(slot, row))),
    of_entries("ssi_rate_table", \(row) operations(sub("^group\\|", "", row))))

  # The numbers of events and units, for what an outer set counts alone.
  counts <- \(set, n) stats::setNames(as.numeric(n), set)
  n <- c(
    counts(stated$set, stated$n),
    counts(infections(rows_of(testing)), ds[[testing]]$total),
    counts(infections(rows_of(secondary)), ds[[secondary]]$total_n),
    # The infections to which the category applies, and those tested without.
    unlist(purrr::map(unname(resistance), \(slot) counts(
      members(slot, rows_of(slot)),
      ds[[slot]]$tested_total + ds[[slot]]$total - ds[[slot]]$tested_n))))
  n <- n[!is.na(n)]
  n <- n[!duplicated(names(n))]

  # The inner set lies within the outer, but for as many events as `but` counts.
  within <- function(inner, outer, but = 0)
    tibble::tibble(from = inner, to = outer, alone = but)
  nested <- function(inner, outer, but = 0)
    dplyr::bind_rows(
      within(inner, outer, but),
      tibble::tibble(from = outer, to = inner,
                     alone = pmax(unname(n[outer]) - unname(n[inner]), 0) + but))
  same <- function(one, other)
    dplyr::bind_rows(within(one, other), within(other, one))

  of_figures <- purrr::pmap(figures, function(slot, prefix, suffix, ...) {
    of <- \(of, row = rows_of(slot)) .effect_set(slot, row, of, prefix, suffix)
    outer <- .rows_containing(ds[[slot]], slot)
    dplyr::bind_rows(
      nested(of("events"), of("units")),
      nested(of("rest"), of("units")),
      nested(of("events")[!is.na(outer)],
             of("events", outer[!is.na(outer)])))
  })
  aware_shares <- purrr::imap(
    usage_density_aware_share_levels, function(share, category) {
      others <- setdiff(usage_density_aware_share_levels, share)
      dplyr::bind_rows(
        nested(.effect_set(usage, category), .effect_set(usage, share)),
        within(.effect_set(usage, c(setdiff(aware_levels, category), others)),
               .effect_set(usage, share, "rest")),
        within(units_of(usage)(others), units_of(usage)(share)))
    }) |>
    purrr::list_rbind()
  of_tables <- dplyr::bind_rows(
    # The days of a device are the denominator of its infections.
    same(.effect_set(usage, rows_of(devices)),
         units_of(devices)(rows_of(devices))),
    # The days of an AWaRe category are the numerator of its share and none of
    # another category's, and all substance-days the denominator of each share.
    aware_shares,
    # The infections of a type: in the density, among those associated with a
    # device, followed up, and tested.
    nested(.effect_set(density, c("bsi", "hap", "nec")),
           infections(c("bsi", "hap", "nec"))),
    nested(.effect_set(devices, c("cvc", "pvc", "vs")),
           .effect_set(density, c("bsi", "bsi", "hap"))),
    nested(units_of(secondary)(rows_of(secondary)),
           infections(rows_of(secondary))),
    same(.effect_set(testing, rows_of(testing), "units", prefix = "tested_"),
         infections(rows_of(testing))),
    same(.effect_set(testing, rows_of(testing), prefix = "tested_"),
         units_of(testing)(rows_of(testing))),
    nested(.effect_set("ssi_rate_table", "overall"), infections("ssi")),
    # A sepsis by a recognized pathogen can name none, if it is among those whose
    # infectious agent the list cannot classify, which the sepses' row counts.
    nested(.effect_set(density, "bsi_recognized"), .effect_set(testing, "bsi"),
           but = ds[[density]]$n_agent_unclassified[
             match("bsi", ds[[density]]$inf)] %||% NA),
    nested(.effect_set(density, "bsi_commensal"), .effect_set(testing, "bsi")),
    nested(.effect_set(density, "bsi_clinical"),
           .effect_set(testing, "bsi", "rest")),
    purrr::pmap(
      tidyr::expand_grid(slot = unname(detected),
                         type = infectious_agent_infection_types),
      function(slot, type) {
        suffix <- paste0("_", type)
        confirmed <- .effect_set(slot, "Total", "units", suffix = suffix)
        dplyr::bind_rows(
          nested(confirmed, units_of(slot)("Total")),
          nested(confirmed, infections(type)),
          nested(.effect_set(testing, type), confirmed),
          nested(.effect_set(secondary, type), confirmed),
          nested(.effect_set(slot, rows_of(slot), suffix = suffix),
                 .effect_set(slot, rows_of(slot))))
      }),
    # The infections in which a row's infectious agent was not found: those of the
    # row above are among them, and those of each row beside it, but for as many
    # as have more than 1 infectious agent.
    purrr::pmap(figures[figures$slot %in% detected, ],
                function(slot, suffix, events, units, ...) {
      tbl <- ds[[slot]]
      row <- .effect_rows(tbl, slot)
      of <- \(of, row) .effect_set(slot, row, of, suffix = suffix)
      outer <- .rows_containing(tbl, slot)
      inner <- which(!is.na(outer))
      total <- which(row == "Total")
      # The summary rows of an attribute's values stand beside each other alone.
      attribute <- sub("\\|.*", "", row)
      beside <- dplyr::if_else(
        attribute %in% names(infectious_agent_attribute_columns),
        attribute, outer)
      pairs <- dplyr::inner_join(
        tibble::tibble(one = row[-total], beside = beside[-total]),
        tibble::tibble(other = row[-total], beside = beside[-total]),
        by = "beside", relationship = "many-to-many", na_matches = "na")
      pairs <- pairs[pairs$one != pairs$other, ]
      dplyr::bind_rows(
        nested(of("rest", outer[inner]), of("rest", row[inner])),
        dplyr::mutate(
          within(of("events", pairs$other), of("rest", pairs$one)),
          alone = pmax(tbl[[events]][total] - tbl[[units]][total], 0)))
    }),
    # The infections with an infectious agent: found, tested for a resistance,
    # and resistant.
    purrr::map(names(resistance), function(rows) {
      slot <- resistance[[rows]]
      row <- rows_of(slot)
      category <- sub("\\|.*", "", row)
      node <- sub("^[^|]*\\|", "", row)
      tested <- .effect_set(slot, row, prefix = "tested_")
      dplyr::bind_rows(
        nested(members(slot, row), .effect_set(detected[[rows]], node)),
        nested(units_of(slot)(row), members(slot, row)),
        nested(.effect_set(slot, row, "units", prefix = "tested_"),
               members(slot, row)),
        nested(tested, units_of(slot)(row)),
        nested(.effect_set(abr_infection_rate_table_names[[rows]], row),
               .effect_set(slot, row)),
        nested(tested,
               .effect_set(completeness, paste0(category, "|routine"))),
        nested(.effect_set(slot, row, "units", prefix = "tested_"),
               units_of(completeness)(paste0(category, "|routine"))),
        # The detections of a conditional row are resistant ones.
        within(units_of(completeness)(c("car|if_3gcr", "cor|if_3gcr&car")),
               .effect_set(abr_infection_rate_table_names[[rows]],
                           c("3gcr|Total", "car|Total"))))
    }))
  steps <- dplyr::bind_rows(of_figures, of_tables)
  steps <- steps[!is.na(steps$alone), ]

  sets <- unique(c(stated$set, steps$from, steps$to))
  highest <- function(told, set) {
    r <- rep(0, length(sets))
    best <- tapply(told, factor(match(set, sets)), max)
    r[as.integer(names(best))] <- best
    r
  }
  told <- highest(dplyr::coalesce(stated$told, 0), stated$set)
  from <- match(steps$from, sets)
  repeat {
    more <- pmax(told, highest(told[from] - steps$alone, steps$to))
    if (identical(more, told))
      return(stats::setNames(told, sets))
    told <- more
  }
}

# The calculated reference `ds` with the design effects that it stores (§13.1.4
# item 4). Its tables hold every effect whose row has enough events in enough
# departments, and beside it `design_effect_uneven`, whether 1 department has
# more than half of the row's events, and `design_effect_rest_uneven`, whether 1
# has more than half of a share's units without an event
# (.network_design_effect()). An uneven one stays only where the dataset tells
# that at least 5 departments have these events or units (.departments_told()).
# One that stands tells so itself, and may thereby let that of another row stand,
# so that the rows are gone through until none is added. The 2 columns, which
# would tell what an effect is held back for, leave, and with them their
# coordinates in the index of withheld cells: where the reference withholds the
# overall surgical site infection rate, it marks each column of the SSIs by name.
.settle_network_effects <- function(ds) {
  least <- reference_interval_minimum_departments
  figures <- .network_effect_figures()
  name <- \(i, column) paste0(figures$prefix[[i]], column, figures$suffix[[i]])
  held <- Filter(
    \(i) name(i, "design_effect_uneven") %in% names(ds[[figures$slot[[i]]]]),
    seq_len(nrow(figures)))
  if (length(held) == 0L)
    return(ds)

  column <- \(i, name_of) ds[[figures$slot[[i]]]][[name(i, name_of)]]
  # Which effects stand, by what the dataset tells: nothing yet at first.
  standing <- function(told) {
    enough <- function(i, of)
      told[.effect_set(
        figures$slot[[i]],
        .effect_rows(ds[[figures$slot[[i]]]], figures$slot[[i]]),
        of, figures$prefix[[i]], figures$suffix[[i]])] >= least
    lapply(held, \(i) unname(
      !is.na(column(i, "design_effect")) &
        (column(i, "design_effect_uneven") %in% FALSE |
           (length(told) > 0L & enough(i, "events") %in% TRUE)) &
        (column(i, "design_effect_rest_uneven") %in% FALSE |
           (length(told) > 0L & enough(i, "rest") %in% TRUE))))
  }
  with_effects <- function(stands) {
    for (j in seq_along(held)) {
      i <- held[[j]]
      ds[[figures$slot[[i]]]][[name(i, "design_effect")]][!stands[[j]]] <-
        NA_real_
    }
    ds
  }
  stands <- standing(numeric())
  repeat {
    settled <- with_effects(stands)
    more <- standing(.departments_told(settled))
    if (identical(more, stands))
      break
    stands <- more
  }
  is_working <- \(names) grepl("(^|_)design_effect(_rest)?_uneven(_|$)", names)
  for (slot in unique(figures$slot[held]))
    settled[[slot]] <- settled[[slot]][!is_working(names(settled[[slot]]))]
  index <- settled[["withheld"]]
  if (!is.null(index)) {
    index <- index[!is_working(index$part), ]
    index$cell <- match(index$cell, unique(index$cell))
    settled[["withheld"]] <- index
  }
  settled
}
