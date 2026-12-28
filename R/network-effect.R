# The network's design effect (API-DESIGN.md §13.1.4 item 4): how strongly a
# row's events or days cluster within patients over a whole reference. The
# reference stores it beside each figure, and a department's figure that is too
# small to estimate its own takes it. The functions here estimate and store it,
# and read it back for a department's row.
#
# Both directions run through the table builders. A calculation sets what they
# need as `metadata$network` on its own copy of the dataset, as it sets the
# sparse-data threshold, and each builder hands [.wired_rate_figure()] what
# [.table_network()] gives for the row:
# 1. an estimation (`kind` "estimation") makes the builder's own edition, whose
#    clusters are the patients, compute the effects of every row it builds;
# 2. a reference (`kind` "reference") gives each row the effect that its
#    department's dataset takes.

# The columns of `tbl` that hold a network effect of any of its figures.
.is_network_effect_column <- function(names)
  grepl("(^|_)design_effect(_|$)", names)

# The least denominator a stored effect rests on: 16 infections, detections, or
# patients operated on, and 16 patients in a row over days (§13.1.4 item 4).
.network_effect_minimum <- 16L

# What a builder needs to estimate the effects over the dataset `x`: each
# patient's department. A patient with stays in more than one department names
# none, so that the departments counted for a row never exceed those that have
# one of its events.
.network_estimation <- function(x) {
  stays <- .enrollment_hierarchy_cols(x$enrollments) |>
    dplyr::distinct(.data$patient_key, .data$enrollment_department_key) |>
    dplyr::mutate(only = dplyr::n() == 1L, .by = "patient_key")
  patients <- unique(stays$patient_key)
  single <- stays[stays$only, ]
  list(
    kind = "estimation",
    id = "estimation",
    patient = patients,
    department = single$enrollment_department_key[
      match(patients, single$patient_key)])
}

# The effect of one row of a table: `y` and `w` hold the events and the
# denominator of each patient of `patient`, `family` the figure's own, and
# `over_days` whether the denominator counts days. It is `NA` where the
# denominator stays below the minimum, where the events, or, for a share, the
# units without one, are too few or lie in too few departments
# (.effect_has_events()), and where nothing can be estimated, as from a 0 or a
# share of 100%. The conditions are on the events and not on the denominator, so
# that a row of few events stays protected however many patients have none
# (§13.1.4 item 4). Beside it stand
# the 2 columns by which .settle_network_effects() decides whether the reference
# stores it: whether 1 department has more than half of the events, and of a
# share's units without one.
.network_design_effect <- function(y, w, patient, estimation, family,
                                   over_days) {
  none <- tibble::tibble(design_effect = NA_real_, design_effect_uneven = NA,
                         design_effect_rest_uneven = NA)
  entered <- !is.na(w) & w > 0
  y <- y[entered]
  w <- w[entered]
  if (anyNA(y) ||
      (if (over_days) length(w) else sum(w)) < .network_effect_minimum)
    return(none)
  department <- estimation$department[
    match(patient[entered], estimation$patient)]
  by_department <- function(v) as.numeric(tapply(v, department, sum))
  events <- by_department(y)
  rest <- if (family == "binomial") by_department(w - y)
  if (!.effect_has_events(events) ||
      (!is.null(rest) && !.effect_has_events(rest)))
    return(none)
  estimate <- .design_effect(y, w, family = family)
  if (!identical(estimate$status, "ok"))
    return(none)
  tibble::tibble(
    design_effect = .stored_design_effect(estimate$effect),
    design_effect_uneven = .effect_is_uneven(events),
    design_effect_rest_uneven = !is.null(rest) && .effect_is_uneven(rest))
}

# The reference tables `tables` of the dataset `x`, a named list, with the
# columns of .network_design_effect() for each of their figures, read from the
# edition that each table's builder gives of the same dataset over its patients.
# The surgical site infection table brings its own (.ssi_rate_ci()). A dataset
# over a class or range has no effect at all: no department takes one from it
# (assert_whole_range_reference()), and beside the effect of the whole network it
# would tell that of the patients outside it.
.with_network_effects <- function(tables, x) {
  if (.import_has_range_bound(x))
    return(tables)
  x$metadata$network <- .network_estimation(x)
  of_agents <- function(build, slots)
    purrr::imap(as.list(stats::setNames(names(slots), slots)), \(rows, slot)
                \() build(x, include_quartiles = FALSE, rows = rows))
  estimates <- c(
    list(
      usage_density_rate_table = \()
        get_usage_density_rate_table(x, include_quartiles = FALSE),
      antibiotic_utilization_table = \()
        get_antibiotic_utilization_table(x, include_quartiles = FALSE),
      surgery_rate_table = \() get_surgery_rate_table(x),
      incidence_density_rate_table = \()
        get_incidence_density_rate_table(x, include_quartiles = FALSE),
      dev_ass_incidence_density_rate_table = \()
        get_dev_ass_incidence_density_rate_table(x, include_quartiles = FALSE),
      secondary_bsi_rate_table = \()
        get_secondary_bsi_rate_table(x, include_quartiles = FALSE),
      infectious_agent_detection_rate_per_inf_type_table = \()
        get_infectious_agent_detection_rate_per_inf_type_table(
          x, include_quartiles = FALSE),
      resistance_test_rate_table = \()
        get_resistance_test_rate_table(x, include_quartiles = FALSE)),
    of_agents(get_infectious_agent_detection_rate_per_agent_table,
              infectious_agent_detection_table_names),
    of_agents(get_abr_infection_rate_table, abr_infection_rate_table_names),
    of_agents(get_infectious_agent_resistance_rate_table,
              infectious_agent_resistance_rate_table_names))
  for (slot in names(estimates)) {
    estimated <- estimates[[slot]]()
    columns <- names(estimated)[.is_network_effect_column(names(estimated))]
    at <- match(.effect_rows(tables[[slot]], slot),
                .effect_rows(estimated, slot))
    tables[[slot]][columns] <- estimated[at, columns]
  }
  tables
}

# What a department's figures take from the reference dataset `ref`: its tables
# with a stored effect, whose rows .network_row_effect() reads. A density of
# resistant infections, whose denominator counts days, takes each row's
# patients along. `id` names all that is read, the patients included, so that a
# table built against one reference answers for no other, and the benchmark knows
# the reference again by it (.network_of_benchmark()).
# NEOIPC-PERMANENT(dataset-format): never require the columns. A reference file
# written before a table held them outlives the code that wrote it; without the
# filter, its rows would read as ones whose effect the reference holds back.
.network_reference <- function(ref) {
  tables <- Filter(
    \(slot) is.data.frame(slot) && any(.is_network_effect_column(names(slot))),
    unclass(ref))
  for (slot in intersect(abr_infection_rate_table_names, names(tables)))
    tables[[slot]] <- tables[[slot]] |>
      dplyr::mutate(row = dplyr::coalesce(.data$node_id, "Total")) |>
      dplyr::left_join(
        ref$table_contributors |>
          dplyr::filter(.data$table == slot) |>
          dplyr::select("abr", "row", "n_patients"),
        by = c("abr", "row"))
  list(kind = "reference", id = rlang::hash(tables), tables = tables)
}

# What a 0 that the benchmark fills in for the dataset `ds` takes from the
# benchmark's `references`, the reference datasets over the whole range: the
# effects of the one that offered the dataset's own figures theirs, or of the
# only one, or `NULL`, for what a 0 takes without a reference, where none offered
# any or several references leave open which one stands in.
# NEOIPC-PERMANENT(dataset-format): a dataset serialized before the member
# existed says nothing, and its zeros take what they take without a reference.
.network_of_benchmark <- function(ds, references) {
  taken <- ds$metadata$network_effects
  if (is.null(taken) || is.na(taken))
    return(NULL)
  networks <- lapply(unname(references), .network_reference)
  same <- purrr::detect(networks, \(network) network$id == taken)
  if (is.null(same) && length(networks) == 1L)
    networks[[1L]]
  else
    same
}

# How the table of the dataset `x` whose slot is `slot` hands each row's figure
# the network's part: a function of the row's `key`, a named list of its key
# columns' values, and of the `prefix` and `suffix` that name the figure's
# columns. It returns `NULL` without a network, the estimation in one, and
# otherwise the effect the row takes from the reference, as
# .network_row_effect() gives it.
.table_network <- function(x, slot) {
  network <- x$metadata$network
  if (is.null(network))
    \(key, prefix = "", suffix = "") NULL
  else if (identical(network$kind, "estimation"))
    \(key, prefix = "", suffix = "") network
  else
    .network_row_effect(network, slot)
}

# The key of the row above a row of the reference table `slot`, whose effect
# stands in for one the reference holds back, from the row's `key` and the
# reference's own `row`, or `NULL` where the table has no row that counts the
# same thing over more: a kind's infection type, a node's parent, a procedure
# group's overall row, and the plain row of a resistance category. Over the
# node of the density of resistant infections stands the category's Total, a
# density too, while the Total of the agents detected counts agents per
# infection. The surgical site infection table has its own rule
# (`.ssi_ref_fallback()`).
.network_row_above <- function(slot, key, row) {
  if (slot %in% abr_infection_rate_table_names)
    return(if (!is.na(key$node_id))
      list(abr = key$abr, node_id = row$parent_id))
  if (slot %in% c(infectious_agent_detection_table_names,
                  infectious_agent_resistance_rate_table_names))
    return(if (!is.na(row$parent_id)) {
      key$node_id <- row$parent_id
      key
    })
  switch(
    slot,
    incidence_density_rate_table = {
      type <- sub("_.*", "", key$inf)
      if (type != key$inf) list(inf = type)
    },
    surgery_rate_table =
      if (key$pro_cat != "overall") list(pro_cat = "overall"),
    resistance_test_rate_table =
      if (key$cond != "routine") list(abr = key$abr, cond = "routine"))
}

# The effects that the rows of the table `slot` take from `network`, a
# reference by .network_reference() (§13.1.4 item 4), as a function of a row's
# key and its figure's `prefix` and `suffix`:
# 1. the row's own effect;
# 2. where the reference holds it back or lacks the row, that of the nearest row
#    above it that stores one (.network_row_above()), whatever leaves the rows
#    between without;
# 3. `NA` where nothing stands, for what the figure takes without a reference.
# The reference holds a row's effect back where too few departments contribute to
# it or have its events, where these are too few or lie mostly in 1, where the
# denominator stays below the minimum, and where it withholds the row. A 0 or a
# share of 100% from enough departments over
# a sufficient denominator has no effect to hold back: the reference gives it
# without an interval, though not for its few departments, and a figure over
# surgical site infections below the minimum of its interval tells it by its
# value alone. The denominator is
# `total`, which counts infections or detections, and in a density of resistant
# infections the row's patients. The rows of the other table over days that has
# rows above each other, the incidence densities, share one denominator, so that
# where a 0's is too small no row above stores an effect either.
# Only the tables of infectious agents can lack a row that a department has: that
# of an infectious agent which too few departments found (§13.8.2), whose parent
# the bundled list gives. The walk ends where it comes back to a row, as on a damaged file whose
# parents lead round in a circle.
.network_row_effect <- function(network, slot) {
  tbl <- network$tables[[slot]]
  function(key, prefix = "", suffix = "") {
    value <- function(row, name) row[[paste0(prefix, name, suffix)]]
    # The incidence densities store no denominator to look at. An unknown number,
    # such as that of patients the reference withholds, does not count as enough.
    enough_units <- function(row) {
      units <- if (slot %in% abr_infection_rate_table_names) row$n_patients
        else value(row, "total")
      is.null(units) || isTRUE(units >= .network_effect_minimum)
    }
    not_estimable <- function(row)
      !is.na(value(row, "pooled")) &&
        isTRUE(value(row, "no_interval")) &&
        !isTRUE(value(row, "few_departments")) &&
        (!isTRUE(value(row, "below_interval_minimum")) ||
           value(row, "pooled") %in% c(0, 100)) &&
        enough_units(row)
    # A block without a row asks with a key that names none, for the columns
    # alone.
    names_row <- function(key) length(key) > 0L && all(lengths(key) == 1L)
    visited <- character()
    while (NROW(tbl) > 0L && names_row(key) &&
           !(id <- paste(unlist(key), collapse = "\r")) %in% visited) {
      of_key <- Reduce(`&`, lapply(
        names(key),
        \(name) as.character(tbl[[name]]) %in% as.character(key[[name]])))
      if (any(of_key)) {
        row <- tbl[which(of_key)[[1L]], ]
        effect <- value(row, "design_effect")
        if (!is.null(effect) && !is.na(effect))
          return(effect)
        if (length(visited) == 0L && not_estimable(row))
          return(NA_real_)
      } else {
        row <- list(parent_id = .bundled_parent(key$node_id, slot))
      }
      visited <- c(visited, id)
      key <- .network_row_above(slot, key, row)
    }
    NA_real_
  }
}

# The parent of the row `node_id` in the version of the infectious-agent tables
# that `slot` holds, by the bundled list: `NA` for a top-level row, a summary
# row, a Total, and a row of another table or of a node the list lacks.
.bundled_parent <- function(node_id, slot) {
  rows <- names(which(c(infectious_agent_detection_table_names,
                        abr_infection_rate_table_names,
                        infectious_agent_resistance_rate_table_names) == slot))
  if (length(rows) == 0L || is.na(node_id))
    return(NA_character_)
  parent <- .infectious_agent_layout(
    tibble::tibble(node_id = node_id, rate = NA_real_), rows)$parent_id
  if (length(parent) == 1L) parent else NA_character_
}

# The calculated dataset `ds` without the effects its tables store, as the
# benchmark joins it: they are workings, which a department's figures have
# taken. The surgical site infection table keeps its own.
.without_network_effects <- function(ds) {
  for (slot in setdiff(names(ds), "ssi_rate_table"))
    if (is.data.frame(ds[[slot]])) {
      drop <- .is_network_effect_column(names(ds[[slot]]))
      if (any(drop))
        ds[[slot]] <- ds[[slot]][!drop]
    }
  ds
}
