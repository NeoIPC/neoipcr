# A birth-weight class or gestational-age range report runs the reference
# calculation over a whole-range import narrowed to the bounds an `edition`
# names, on a fresh cache (API-DESIGN.md §13.11.2). The functions here validate
# an edition, assert the import can carry the narrowing, report whether the
# import carries a range bound of its own, narrow to the bounds, and read the
# per-department denominators of the division the joint rule of §13.11.2
# decides over. They further count the departments contributing to an edition's
# report against the publication floor, and decide the counts, case-mix
# figures, rows, and unit figures the report withholds.

# The four range bounds `edition` may name.
.edition_range_columns <- c("birth_weight_from", "birth_weight_to",
                            "gestational_age_from", "gestational_age_to")

# The four published class and range reports of API-DESIGN.md §13.11.2, in the
# order of that table — §13.11.2 fixes that same order for choosing among
# equally small denominators. Names resolve through `edition` to their
# bounds; bounds matching one part exactly are that part's report, and bounds
# matching none of them are a range the joint rule withholds nothing on.
.reference_editions <- list(
  "500\u2013999 g" = list(birth_weight_from = 500L, birth_weight_to = 999L),
  "1000\u20131499 g" = list(birth_weight_from = 1000L, birth_weight_to = 1499L),
  "24\u201327 weeks" = list(gestational_age_from = 24L, gestational_age_to = 27L),
  "28\u201331 weeks" = list(gestational_age_from = 28L, gestational_age_to = 31L))

# Normalize `edition` to a list of integer bounds, or `NULL`. `edition` is `NULL`
# (the overall report), one of the four published edition names, or a named list
# of the four range options, each a single whole number: an integer, a whole
# double, or a numeric string. A `NULL` bound names the side that stays
# unbounded, as a stamped result and a JSON parameter file with nulls give it,
# and bounds nothing; an edition that bounds nothing is the overall report, read
# as `NULL`. A bound is zero
# or above and a `from` never stands above its `to`; equal bounds stand, bounding
# one gram of birth weight or one completed week of gestational age. Anything
# else aborts, so a caller cannot reach a half-written or empty range by mistake.
.edition_to_bounds <- function(edition, call = rlang::caller_env()) {
  if (is.null(edition))
    return(NULL)
  if (is.character(edition) && length(edition) == 1L &&
      edition %in% names(.reference_editions))
    return(.reference_editions[[edition]])
  if (!is.list(edition) || !length(edition))
    rlang::abort(
      gettextf("The edition must be NULL, a named list of the range options %s, or one of the published edition names %s.",
               .edition_columns_phrase(), .edition_names_phrase()),
      class = "neoipcr_invalid_edition", call = call)
  nms <- names(edition)
  if (is.null(nms) || !all(nms %in% .edition_range_columns) ||
      anyNA(nms) || any(nms == "") || anyDuplicated(nms))
    rlang::abort(
      gettextf("An edition bound must be named by one of the range options %s, once each.",
               .edition_columns_phrase()),
      class = "neoipcr_invalid_edition", call = call)
  bounds <- list()
  for (column in nms) {
    # A `NULL` bound leaves the side open: the bound list holds only the
    # bounded sides, which is what the narrowing reads.
    if (is.null(edition[[column]]))
      next
    bounds[[column]] <- .edition_bound_value(edition[[column]], column, call = call)
  }
  # A `from` above its `to` bounds no patient yet reads like a real range, so it
  # is refused; equal bounds stand, one gram or one completed week wide.
  for (pair in list(c("birth_weight_from", "birth_weight_to"),
                    c("gestational_age_from", "gestational_age_to"))) {
    if (!is.null(bounds[[pair[1]]]) && !is.null(bounds[[pair[2]]]) &&
        bounds[[pair[1]]] > bounds[[pair[2]]])
      rlang::abort(
        gettextf("The edition bound `%s` must not be above `%s`.", pair[1], pair[2]),
        class = "neoipcr_invalid_edition", call = call)
  }
  # An edition that bounds nothing on every side is the overall report, read
  # as `NULL`, so its empty bound list never reaches the narrowing.
  if (!length(bounds))
    return(NULL)
  bounds
}

# One whole-number bound, zero or above. A fraction or a non-number is refused,
# and so is a whole double beyond the integer range, whose `as.integer()` is `NA`.
# A negative bound is refused: no birth weight or completed week is negative,
# and one would silently select nobody while reading like a real bound.
.edition_bound_value <- function(value, column, call = rlang::caller_env()) {
  parsed <- if (is.character(value) && length(value) == 1L) {
    suppressWarnings(as.numeric(value))
  } else if (is.numeric(value) && length(value) == 1L) {
    value
  } else {
    rlang::abort(
      gettextf("The edition bound `%s` must be a single whole number.", column),
      class = "neoipcr_invalid_edition", call = call)
  }
  whole <- if (is.na(parsed) || !is.finite(parsed) || parsed != floor(parsed)) {
    NA_integer_
  } else {
    suppressWarnings(as.integer(parsed))
  }
  if (is.na(whole))
    rlang::abort(
      gettextf("The edition bound `%s` must be a whole number between 0 and 2147483647.",
               column),
      class = "neoipcr_invalid_edition", call = call)
  if (whole < 0L)
    rlang::abort(
      gettextf("The edition bound `%s` must be a single whole number, not negative.", column),
      class = "neoipcr_invalid_edition", call = call)
  whole
}

.edition_columns_phrase <- function() {
  paste0("`", paste(.edition_range_columns, collapse = "`, `"), "`")
}

# The range columns the options of `opts` carry a bound on.
.range_bound_columns <- function(opts) {
  .edition_range_columns[
    vapply(.edition_range_columns,
           function(column) !is.null(opts[[column]]), logical(1))]
}

.edition_names_phrase <- function() {
  paste0("`", paste(names(.reference_editions), collapse = "`, `"), "`")
}

# Which published report a set of bounds is: bounds standing exactly as one
# part of the table gives them, in any key order. Bounds matching no part — a
# narrower class, a lone bound, or birth weight and gestational age combined —
# are a range the joint rule of API-DESIGN.md §13.11.2 withholds nothing on;
# only the per-class reports of the table withhold as that section says.
.published_part_of_bounds <- function(bounds) {
  for (name in names(.reference_editions)) {
    part <- .reference_editions[[name]]
    if (length(bounds) == length(part) &&
        setequal(names(bounds), names(part)) &&
        identical(unlist(bounds[sort(names(bounds))]),
                  unlist(part[sort(names(part))])))
      return(name)
  }
  NULL
}

# Whether the import's own options carry any range bound. The reference dataset
# reads its range from this: a dataset narrowed to a part must describe that
# part, `calculate_reference_data()` gates what its overview stores on it, and
# the reference table accessors name a class or range edition as the reason they
# store none of the tables its report leaves out.
.import_has_range_bound <- function(x) {
  length(.range_bound_columns(x$metadata$dataset_options)) > 0L
}

# The published route takes a whole-range import whatever the edition: one that
# bounds at least one side runs the engine over the whole import and narrows
# inside, so an import that already carries a birth-weight or gestational-age
# bound would narrow twice; a run that bounds nothing marks nothing, and a
# reader cannot tell the bound the import carries from the marks an unwithheld
# edition leaves off, so it refuses one too. `calculate_unwithheld_reference_data()`
# keeps accepting the bounded import: the audit reads the range it states. Both
# refusals name the entry they were reached from, which the build hands down.
.assert_whole_range_import <- function(x, fn_name = "calculate_reference_data",
                                       edition_bounded = TRUE,
                                       call = rlang::caller_env()) {
  bound <- .range_bound_columns(x$metadata$dataset_options)
  if (!length(bound))
    return(invisible(TRUE))
  if (edition_bounded)
    rlang::abort(
      c(gettextf("%s cannot run a class or range report over an import already bound by %s.",
                  paste0("`", fn_name, "()`"),
                  paste0("`", paste(bound, collapse = "`, `"), "`")),
        "i" = gettext("Pass a whole-range import; the engine narrows it to the part the edition names.")),
      class = "neoipcr_invalid_edition", call = call)
  rlang::abort(
    c(gettextf("%s takes a whole-range import; this import carries a range bound of its own by %s.",
                paste0("`", fn_name, "()`"),
                paste0("`", paste(bound, collapse = "`, `"), "`")),
      "i" = gettext("A run that bounds nothing marks none of its edition's cells, and a reader cannot tell the bound the import carries from marks left off. Take a whole-range import and pass an `edition` bounding at least one side, or build this import's own range with `calculate_unwithheld_reference_data()`.")),
    class = "neoipcr_invalid_edition", call = call)
}

# Every reference calculation reads `birth_weight` and `total_gestation_days`
# from the patient table whatever the edition: `get_risk_time()` computes the
# birth-weight bins and the completed weeks of gestational age for every run,
# and while the eligibility filter runs — every
# import that did not set `include_ineligible_patients`, which is the default —
# `filter_patients()` reads both as well (its `gest_age` text only completes the
# stored total where it stands beside it). Both columns are
# therefore needed for every run, with an edition or without one. An import that
# left one out is refused here, naming the column and the `patient_columns`
# attribute that brings it, rather than crashing unclassed on the missing
# column inside the calculation. The patient table decides, not the attached
# options, which a dataset persisted by an earlier build can misdescribe.
.assert_reference_import_columns <- function(x,
                                             fn_name = "calculate_reference_data",
                                             call = rlang::caller_env()) {
  need <- c("birth_weight", "total_gestation_days")
  missing <- need[!need %in% names(x$patients)]
  if (length(missing)) {
    # Each missing column arrives through exactly one patient attribute,
    # `birth_weight` through `birth_weight` and `total_gestation_days` through
    # `gestational_age`: the hint names that attribute, which is what a
    # re-import must add to `patient_columns` to carry the column.
    attr_for <- c(birth_weight = "birth_weight",
                  total_gestation_days = "gestational_age")
    shown <- paste0("`", paste(unique(attr_for[missing]), collapse = "`, `"), "`")
    rlang::abort(
      c(gettextf("%s needs %s, which the import does not carry.",
                  paste0("`", fn_name, "()`"),
                  paste0("`", paste(missing, collapse = "`, `"), "`")),
        "i" = gettextf("Re-import with %s in %s.",
                       shown, "`patient_columns`")),
      class = "neoipcr_unmet_import_options", call = call)
  }
  invisible(TRUE)
}

# Narrow a whole-range import to one part's bounds on a fresh cache. The cache
# holds the whole range's risk time and denominators; `filter_dataset()` keeps
# it, so the same-named cache entries would stand for the narrowed
# range. A new cache makes the builders recompute over the part. The narrowed
# options are written back onto the dataset, which `filter_dataset()` leaves at the
# range it was handed: the result must state the part it reports, not the whole
# range it came in on.
.narrow_edition_import <- function(x, bounds) {
  opts <- x$metadata$dataset_options
  for (column in names(bounds))
    opts[[column]] <- bounds[[column]]
  .assert_edition_recount_slots(x)
  # The import applied `country_filter` when it read the countries; re-running
  # it here would filter nothing, and under the pseudonymized country tier the
  # countries table carries no `code` to filter on, so the re-run would abort.
  # The narrowing applies the options beside it.
  applied <- opts
  applied$country_filter <- NULL
  out <- new_cache(filter_dataset(x, applied))
  out$metadata$dataset_options <- opts
  # The whole-range import counted its summaries over every patient it
  # read, removed patients and repairs outside the part included. Recount
  # both from the content the import kept beside the public tables, so the
  # part states its own counts and an edition reads as an import at its
  # bounds. The gates are the import's own, so a summary its options left
  # 0×0 stays 0×0 here.
  if (.validation_pass_runs(opts))
    out$validationSummary <- .recount_validation_summary(x, opts, out)
  if (.reconciliation_runs(opts))
    out$reconciliationSummary <- .reconciliation_summary(
      x$reconciliationLog, out)
  out
}

# The validation summary of the patients the edition's bounds keep.
# Every rule judges its own record, so a patient inside the bounds carries
# the findings an import at those bounds would record, and the membership
# is the same judgment the bounded import makes at the read — it is taken
# from the class values the import kept, which hold the removed patients
# the public tables no longer show. What the pass took out of the dataset with
# each of them stands in the numbers the import kept, and what the exempted and
# warned records left in it is asked of `narrowed`, the dataset of the part.
.recount_validation_summary <- function(x, opts, narrowed) {
  kept <- filter_patients(
    x$editionClassValues,
    birth_weight_from             = opts$birth_weight_from,
    birth_weight_to               = opts$birth_weight_to,
    gestational_age_from          = opts$gestational_age_from,
    gestational_age_to            = opts$gestational_age_to,
    include_ineligible_patients   = opts$include_ineligible_patients)
  in_part <- function(rows)
    rows[rows$patient_key %in% kept$patient_key, ]
  .pass_summary(
    in_part(x$validationResults), in_part(x$validationExempted),
    in_part(x$validationRemovals), narrowed)
}

# The content an edition's recount of the summaries reads from, which an
# import predating it does not carry. Recounting without it — or from a
# slot of another shape, whose missing judge column `filter_patients()`
# would silently answer differently from the bounded import's read — would
# publish the whole range's counts as the part's, so the dataset is refused
# for an edition and the message names the re-import that replaces it;
# without an edition the same dataset reads as it always did. The recount
# runs, and the slots are asked for, only where the import's own options
# ran the pass or the reconciliation.
#
# NEOIPC-PERMANENT(dataset-format): never retire this refusal. A stored
# file outlives the code that wrote it, and no recomputation from the
# public tables restores exempted findings or removed patients.
.assert_edition_recount_slots <- function(x) {
  opts <- x$metadata$dataset_options
  kept <- function(slot, cols) {
    value <- x[[slot]]
    !is.null(value) && identical(names(value), cols)
  }
  missing <- character()
  if (.validation_pass_runs(opts))
    missing <- c(missing, c(
      "validationExempted", "validationRemovals", "editionClassValues")[
      !c(kept("validationExempted",
              c("rule_id", "patient_key", "enrollment_key", "event_key")),
         kept("validationRemovals",
              c("patient_key", "n_enrollments", "n_events")),
         kept("editionClassValues",
              c("patient_key", "birth_weight", "total_gestation_days",
                "gest_age")))])
  if (.reconciliation_runs(opts) &&
      !kept("reconciliationLog",
            c("reconciliation_id", "action", "patient_key", "enrollment_key",
              "event_key")))
    missing <- c(missing, "reconciliationLog")
  if (length(missing) == 0L)
    return(invisible(TRUE))
  rlang::abort(
    c(gettext("An edition's recount needs a dataset imported by this version of neoipcr."),
      "x" = gettextf("The dataset carries no usable %s for the recount.",
                     paste0("`", missing, "`", collapse = ", ")),
      "i" = gettext("Import the dataset again at the whole range to build editions from it.")),
    class = "neoipcr_edition_needs_kept_slots")
}

# The whole reference as its import's own options serve it. The parts of a
# division are read off the filtered import through `.narrow_edition_import()`,
# and §13.11.2 counts the withholding as the dataset it covers does, so the
# whole the rests are cut from is filtered alike: a department the post-filter
# drops stands in neither rest.
.whole_range_import <- function(x) {
  # As in `.narrow_edition_import()`: the import applied `country_filter` when
  # it read the countries, and under the pseudonymized country tier the
  # countries table carries no `code` to filter on, so re-running the filter
  # here would abort while filtering nothing.
  opts <- x$metadata$dataset_options
  opts$country_filter <- NULL
  new_cache(filter_dataset(x, opts))
}

# No Reference Report publishes from fewer than 5 actively participating
# departments (API-DESIGN.md §13.11.2), counted as those that contribute
# patient records with a stay ending in the period to what the report covers:
# over the whole reference for the overall report, over the narrowed import
# for a per-class report. A department whose records the post-filter drops
# contributes no record and stands in no count, and so does one whose stays
# all stand open at the cut-off: its records carry no stay ending in the
# period, and its figures read as none wherever the report counts days.
.publication_department_floor <- 5L

# The departments contributing patient records with a stay ending in the
# period: the enrollment's department for every surveillance end event the
# import's own options kept. An import carrying no department column holds one
# department, as the dataset's own `n_departments` counts one when
# `department_key` is `NULL`. A stay without a department counts as none.
.department_count <- function(x) {
  if (is.null(x$enrollments$department_key))
    return(1L)
  ends <- x$events |>
    dplyr::filter(.data$event_type_key == "end") |>
    dplyr::inner_join(
      x$enrollments[, c("enrollment_key", "department_key")],
      by = "enrollment_key")
  .known_department_count(ends$department_key)
}

# The two forms in which a dataset's departments are counted. A stay without a
# department stands as none in either (API-DESIGN.md §13.10.4). The import
# drops such a stay by its table of departments, so it gets here only from a
# dataset assembled otherwise.

# How many departments the keys `keys` name.
.known_department_count <- function(keys)
  length(unique(keys[!is.na(keys)]))

# Whether the counts `counts`, each named by its department and a department
# standing once for every part it has a count in, pass the department test of
# §13.10.4. A count without a department makes none, and no department's share
# is measured against it.
.departments_pass <- function(counts) {
  counts <- counts[!is.na(names(counts))]
  .passes_department_test(
    vapply(split(counts, names(counts)), sum, numeric(1)))
}

# Whether a report over `bounds` publishes from `x`; `bounds` of `NULL` is
# the whole reference, the overall report. Both branches count over the
# filtered import, so the bounds alone decide how many departments remain.
.edition_is_published <- function(x, bounds) {
  narrowed <- if (is.null(bounds))
    .whole_range_import(x)
  else
    .narrow_edition_import(x, bounds)
  .department_count(narrowed) >= .publication_department_floor
}

# Which parts of a division publish their reports, named by part. A part that
# does not upload its dataset counts among the parts printing nothing to the
# joint rule of API-DESIGN.md §13.11.2.
.division_publication <- function(x, division) {
  parts <- .division_names(division)
  vapply(parts, function(name)
    .edition_is_published(x, .reference_editions[[name]]), logical(1))
}

# The two published parts of one division, in the order of the report table.
.division_names <- function(division) {
  columns <- switch(
    division,
    birth_weight = c("birth_weight_from", "birth_weight_to"),
    gestational_age = c("gestational_age_from", "gestational_age_to"),
    rlang::abort(c(
      "There is no reference division.",
      x = sprintf("%s names no division of the reference.", division)),
      .internal = TRUE))
  names(.reference_editions)[vapply(
    .reference_editions,
    function(part) setequal(names(part), columns), logical(1))]
}

# The risk-time day counts the withholding reads as denominators: the stay
# days, the days of the eight exposure factors of the exposed-patients
# table, the days of the four AWaRe categories, which the risk time sums
# from the substance entries, R/calc-denominators.R, and the ventilatory
# support's days — the import derives them as the invasive plus the
# non-invasive days, R/dhis2-events.R.
day_denominator_columns <- c("patient_days", "vs_days",
                             exposure_factor_day_columns,
                             paste0(aware_levels, "_days"))

# The per-department denominators of a dataset as the table builders read
# them: `get_risk_population()` and `get_risk_time()` grouped by the
# enrollment's department, the same call the §13.2 overview and every
# per-department table stand on — the stay days and the days of the devices,
# the ventilatory support, and the exposure factors the exposure tables count.
# Each is read as the table that prints its rows reads it, which the
# withholding protects: a department whose every stay stands open at the
# cut-off has no risk-time row, and its stay days read as 0 as
# `get_incidence_density_rates()` joins them, while the device, support, and
# factor days are the totals of the stays that answered them: a stay whose
# form left a unit's count blank leaves that unit's total with its days
# (§13.1.6), and only a department whose stays all left stands missing. A stay
# of unknown patient-days leaves every total, as it leaves every row over days
# (§13.1.4 item 5). Only the exposed-patients table reads known days over
# blanks, and it reads them from `get_patient_exposure_days()`, not here.
.denominators_by_department <- function(x) {
  pop <- get_risk_population(x, group_cols = "enrollment_department_key")
  rt <- get_risk_time(.without_unmeasurable_stays(x),
                      group_cols = "enrollment_department_key")
  dplyr::left_join(
    pop,
    rt[, c("enrollment_department_key", day_denominator_columns)],
    by = "enrollment_department_key") |>
    dplyr::mutate(patient_days = dplyr::coalesce(.data$patient_days, 0L))
}

# The denominators the joint rule of API-DESIGN.md §13.11.2 decides a division
# over: each published part of the division and the rest, per department. A
# part is the whole-range import narrowed to the part's bounds on a fresh
# cache; the rest is, per department, the filtered whole range less its two
# parts, so unrecorded birth weights and gestational ages fall into it by
# construction and a department the dataset's own options drop stands in it
# nowhere, the filtered whole the parts are carved from no longer holding it.
# A part that holds no row for a department subtracts no day; where the
# whole shows no day of one of the unit counts, the rest shows none either,
# as on the report of the whole range. Nothing here prints — it is the
# ground the rule reads to decide what the reports of the division may print.
.division_denominators <- function(x, division) {
  parts <- .division_names(division)
  per_part <- lapply(parts, function(name)
    .denominators_by_department(.narrow_edition_import(
      x, .reference_editions[[name]])))
  names(per_part) <- parts
  measures <- c("n_patients", "n_enrollments", day_denominator_columns)
  rest <- .denominators_by_department(.whole_range_import(x))
  for (name in parts) {
    rest <- rest |>
      dplyr::left_join(
        dplyr::rename_with(
          dplyr::select(per_part[[name]], "enrollment_department_key",
                        tidyselect::all_of(measures)),
          ~ paste0(.x, "_less"),
          .cols = tidyselect::all_of(measures)),
        by = "enrollment_department_key") |>
      dplyr::mutate(dplyr::across(
        tidyselect::ends_with("_less"), ~ tidyr::replace_na(.x, 0L)))
    for (column in measures)
      rest <- dplyr::mutate(
        rest, !!column := .data[[column]] - .data[[paste0(column, "_less")]])
    rest <- dplyr::select(rest, -tidyselect::ends_with("_less"))
  }
  for (name in parts)
    per_part[[name]] <- dplyr::mutate(per_part[[name]], part = name)
  per_part[["rest"]] <- dplyr::mutate(rest, part = "rest")
  dplyr::bind_rows(per_part)[,
    c("enrollment_department_key", "part", measures)]
}

# The choice the joint rules of API-DESIGN.md §13.11.2 share: the parts that
# already withhold the quantity are given, the rest always among them, and
# `complete_of` judges whether the side of the rest and the withheld parts
# is complete — for the counts and the figures, 3 departments standing on
# the records that represent it; for a row, its denominator meeting the
# pooled rule or the side holding no day at all, and no withheld report
# being the only part not printing while another has a denominator of the
# row. Where it is not, a further per-class
# report withholds too — the one with the smallest rank among those with
# which the side would complete, or, where none would, the one with the
# smallest rank, ties going by the order of the report table — until the
# side completes or every per-class report with a denominator withholds. A
# part whose rank is 0 is no candidate: it shows no department's figures and
# forces no other part.
.joint_rule_choice <- function(parts, withheld, rank_of, complete_of) {
  meets <- function(extra)
    complete_of(c(names(withheld)[withheld], extra))
  while (!meets(character(0))) {
    candidates <- parts[!withheld &
                           vapply(parts, rank_of, numeric(1)) > 0]
    if (length(candidates) == 0L)
      break
    meeting <- candidates[vapply(candidates, meets, logical(1))]
    pool <- if (length(meeting)) meeting else candidates
    choice <- pool[order(vapply(pool, rank_of, numeric(1)))][1]
    withheld[[choice]] <- TRUE
  }
  withheld
}

# The counts' joint rule of API-DESIGN.md §13.11.2 for one division: the
# parts that print no overview counts — the rest always among them and the
# reports the floor keeps unpublished among them from the start — must
# together have 3 departments contributing patient records. The mean
# surveillance time per admission takes the decision with the counts, one
# decision per report, ranked by the report's patient records.
.counts_withheld_decisions <- function(x, division) {
  parts <- .division_names(division)
  den <- .division_denominators(x, division)
  withheld <- !.division_publication(x, division)
  departments_of <- function(part)
    den$enrollment_department_key[den$part == part & den$n_patients > 0]
  .joint_rule_choice(
    parts, withheld,
    function(part) sum(den$n_patients[den$part == part]),
    function(withheld_names)
      .known_department_count(c(
        departments_of("rest"),
        unlist(lapply(withheld_names, departments_of)))) >= 3L)
}

# The denominators one case-mix figure of a division stands on: the
# division's denominators over only the records that carry the figure's
# variable, which is what the figure reads (API-DESIGN.md §13.11.1). A
# gestational age counts as carried under the rule `filter_patients()`
# applies: the stored total, and where it is missing the text
# `.gestation_days_from_text()` computes it from.
.figure_denominators <- function(x, division, figure) {
  patients <- x$patients
  recorded <- switch(
    figure,
    birth_weight = !is.na(patients$birth_weight),
    gestational_age = if ("gest_age" %in% names(patients))
      !is.na(dplyr::coalesce(
        patients$total_gestation_days,
        .gestation_days_from_text(patients$gest_age)))
    else
      !is.na(patients$total_gestation_days),
    rlang::abort(c(
      "There is no reference figure.",
      x = sprintf("%s names no case-mix figure of the reference.", figure)),
      .internal = TRUE))
  narrowed <- x
  narrowed$patients <- patients[recorded, ]
  .division_denominators(new_cache(narrowed), division)
}

# The case-mix figure's joint rule of API-DESIGN.md §13.11.2 for one
# division: among the parts that print the figure, a published report prints
# it only where at least 3 departments contribute records that carry its
# variable; a report whose overview counts are withheld prints no figure
# either, since a figure's legend counts the report's records and a row's
# count and rate give its denominator back. The parts that print no
# figure — the rest always among them — must together have 3 departments
# contributing records to it; where they do not, the choice runs over the
# reports that still print it, the figure's records standing for the
# denominator.
.figure_withheld_decisions <- function(x, division, figure, counts_withheld) {
  parts <- .division_names(division)
  den <- .figure_denominators(x, division, figure)
  withheld <- !.division_publication(x, division) | counts_withheld[parts]
  departments_of <- function(part)
    den$enrollment_department_key[den$part == part & den$n_patients > 0]
  for (name in parts)
    if (.known_department_count(departments_of(name)) < 3L)
      withheld[[name]] <- TRUE
  .joint_rule_choice(
    parts, withheld,
    function(part) sum(den$n_patients[den$part == part]),
    function(withheld_names)
      .known_department_count(c(
        departments_of("rest"),
        unlist(lapply(withheld_names, departments_of)))) >= 3L)
}

# The surgical procedures of a division's parts and its rest by department, the
# rest being the filtered whole range less the 2 parts as in
# .division_denominators().
.surgical_denominators <- function(x, division) {
  of <- function(ds, part)
    get_surgery_counts(ds, group_cols = "enrollment_department_key") |>
      dplyr::select("enrollment_department_key", "n_operations") |>
      dplyr::mutate(part = part)
  parts <- purrr::list_rbind(lapply(.division_names(division), \(name) of(
    .narrow_edition_import(x, .reference_editions[[name]]), name)))
  rest <- dplyr::bind_rows(
    of(.whole_range_import(x), "rest"),
    dplyr::mutate(parts, n_operations = -.data$n_operations)) |>
    dplyr::summarise(n_operations = sum(.data$n_operations), part = "rest",
                     .by = "enrollment_department_key")
  dplyr::bind_rows(parts, rest)
}

# The joint rule of API-DESIGN.md §13.11.2 for the 3 surgical totals (§13.9.4) of
# one division: a report withholds them where only 1 or 2 departments operate and
# where its overview's counts are withheld. The parts that print none, the rest
# always among them, must together hold the operations of at least
# `surgery_minimum_departments` departments, or none at all; where they do not,
# the choice runs over the reports that still print theirs, the operations
# standing for the denominator.
.surgical_withheld_decisions <- function(x, division, counts_withheld) {
  parts <- .division_names(division)
  den <- .surgical_denominators(x, division)
  den <- den[den$n_operations > 0L, ]
  too_few <- function(names) {
    of <- den$part %in% names
    any(of) && .known_department_count(den$enrollment_department_key[of]) <
      surgery_minimum_departments
  }
  withheld <- !.division_publication(x, division) | counts_withheld[parts] |
    vapply(parts, too_few, NA)
  .joint_rule_choice(
    parts, withheld,
    function(part) sum(den$n_operations[den$part == part]),
    function(withheld_names) !too_few(c("rest", withheld_names)))
}

# The row rule of API-DESIGN.md §13.11.2 for one division and the
# patient-days denominator: a part prints a row only where its departments
# meet the pooled rule of §13.10.4 over the row's denominator — at least 3
# departments, none holding more than half of it, and those beyond the two
# largest together at least 10% of the largest one's — and a report whose
# overview counts are withheld prints no row over patient-days either, since
# a row's count and rate give that denominator back. The parts that print no
# row, the rest always among them, must meet the same rule over their share
# of the denominator together, and a report that withholds a row is never
# the only part not printing it while another part has a denominator of it;
# where either fails, the choice runs over the reports that still print it,
# the row's own denominator standing for the rank. A part without a single
# day of the row is neither a non-printer nor a candidate: it shows no
# department's figures and forces no other part, the report that alone has a
# denominator of a row withholds it alone, and a side whose parts all hold no
# day completes of itself.
.row_withheld_decisions <- function(x, division, quantity, counts_withheld) {
  if (!identical(quantity, "patient_days"))
    rlang::abort(c(
      "There is no row denominator.",
      x = sprintf("`%s` is not the denominator the row rule decides over.",
                  quantity)),
      .internal = TRUE)
  parts <- .division_names(division)
  den <- .division_denominators(x, division)
  withheld <- !.division_publication(x, division) | counts_withheld[parts]
  departments_of <- function(part) {
    rows <- den$part == part & den[[quantity]] > 0
    stats::setNames(as.numeric(den[[quantity]][rows]),
                    den$enrollment_department_key[rows])
  }
  for (name in parts) {
    own <- departments_of(name)
    if (length(own) > 0L && !.departments_pass(own))
      withheld[[name]] <- TRUE
  }
  with_days <- parts[vapply(parts, function(part)
    sum(den[[quantity]][den$part == part]) > 0, numeric(1)) > 0]
  .joint_rule_choice(
    parts, withheld,
    function(part) sum(den[[quantity]][den$part == part]),
    function(withheld_names) {
      side <- unlist(c(lapply(c("rest", withheld_names), departments_of)))
      # A side with no day of the row shows no department's figures, which
      # §13.11.2's zero-denominator sentence holds of a part's row alike: it
      # protects itself, and each part prints on its own test.
      if (length(side) == 0L)
        return(TRUE)
      if (!.departments_pass(side))
        return(FALSE)
      !(length(intersect(with_days, withheld_names)) == 1L &&
          length(with_days) > 1L &&
          length(departments_of("rest")) == 0L)
    })
}

# The exposed-patients table's reading of the eight factors, per department
# and the division's parts: the patients with days of a factor and their
# known days. `get_patient_exposure_days()` sums the days of every stay with
# the blanks dropped, so a blank field adds no day, a stay whose day field
# stands blank counts its patient unexposed, and the other parts carve the
# departments by subtraction over them, as the division denominators do.
.exposure_by_department <- function(x, division) {
  per_patient <- function(y) {
    get_patient_exposure_days(y, use_cache = TRUE) |>
      dplyr::summarise(
        dplyr::across(tidyselect::all_of(exposure_factor_day_columns),
                      ~ sum(.x > 0), .names = "exposed_{.col}"),
        dplyr::across(tidyselect::all_of(exposure_factor_day_columns),
                      ~ sum(.x), .names = "known_days_{.col}"),
        .by = "enrollment_department_key") |>
      dplyr::rename_with(~ sub("_days$", "", .x),
                        -"enrollment_department_key")
  }
  parts <- .division_names(division)
  per_part <- lapply(parts, function(name)
    per_patient(.narrow_edition_import(x, .reference_editions[[name]])))
  names(per_part) <- parts
  measures <- as.vector(outer(
    c("exposed_", "known_days_"),
    sub("_days$", "", exposure_factor_day_columns), paste0))
  rest <- per_patient(.whole_range_import(x))
  for (name in parts) {
    rest <- rest |>
      dplyr::left_join(
        dplyr::rename_with(
          dplyr::select(per_part[[name]], "enrollment_department_key",
                        tidyselect::all_of(measures)),
          ~ paste0(.x, "_less"),
          .cols = tidyselect::all_of(measures)),
        by = "enrollment_department_key") |>
      dplyr::mutate(dplyr::across(
        tidyselect::ends_with("_less"), ~ tidyr::replace_na(.x, 0L)))
    for (measure in measures)
      rest <- dplyr::mutate(
        rest, !!measure := .data[[measure]] - .data[[paste0(measure, "_less")]])
    rest <- dplyr::select(rest, -tidyselect::ends_with("_less"))
  }
  for (name in parts)
    per_part[[name]] <- dplyr::mutate(per_part[[name]], part = name)
  per_part[["rest"]] <- dplyr::mutate(rest, part = "rest")
  dplyr::bind_rows(per_part)[,
    c("enrollment_department_key", "part", measures)]
}

# The rule of API-DESIGN.md §13.11.2 for one device, the ventilatory support,
# an exposure factor, or an AWaRe category, over one division: a report
# withholds every figure of the unit where its departments with days of it,
# or its departments with patients exposed to it, fall short of the pooled
# rule — the days as the usage-density and device-associated tables read
# them, over the stays whose form states them, and the exposed patients as the
# exposed-patients table reads them, over known days. Two answers come of it.
# `whole` covers the unit's figures beside its §13.6 rows, its own test among
# the seeds. `exposure` covers the §13.6 block of the unit as one — the
# exposure rates over patient-days and the exposed-patients rows, which give
# one another back: the reports whose whole unit or overview counts stand
# withheld are among the seeds from the start, since a withheld counts report
# prints no row over patient-days or patients, and the joint rule chooses the
# further reports for the whole block once — by the known days where the
# exposed-patients table reads them, else by the unit's days. §13.6.2 holds no
# rows of the support and none of a category, whose block is the §13.6.1 rows
# alone. A part neither of whose populations stands shows no figure of the
# unit, so it is no withheld part and no candidate.
.unit_withheld_core <- function(x, division, unit, counts_withheld) {
  column <- paste0(unit, "_days")
  parts <- .division_names(division)
  den <- .division_denominators(x, division)
  exposed <- if (unit %in% sub("_days$", "", exposure_factor_day_columns))
    .exposure_by_department(x, division)
  days_of <- function(part) {
    rows <- den$part == part & !is.na(den[[column]]) & den[[column]] > 0L
    stats::setNames(as.numeric(den[[column]][rows]),
                    den$enrollment_department_key[rows])
  }
  exposed_col <- paste0("exposed_", unit)
  days_col <- paste0("known_days_", unit)
  exposed_of <- function(part) {
    if (is.null(exposed))
      return(NULL)
    rows <- exposed$part == part & exposed[[exposed_col]] > 0L
    stats::setNames(as.numeric(exposed[[exposed_col]][rows]),
                    exposed$enrollment_department_key[rows])
  }
  known_days_of <- function(part) {
    if (is.null(exposed))
      return(0)
    sum(exposed[[days_col]][exposed$part == part])
  }
  withheld <- !.division_publication(x, division)
  for (name in parts) {
    own <- days_of(name)
    if (length(own) > 0L && !.departments_pass(own)) {
      withheld[[name]] <- TRUE
      next
    }
    pool <- exposed_of(name)
    if (!is.null(pool) && length(pool) > 0L && !.departments_pass(pool))
      withheld[[name]] <- TRUE
  }
  with_days <- parts[vapply(parts, function(part)
    sum(days_of(part)) > 0, numeric(1)) > 0]
  whole <- .joint_rule_choice(
    parts, withheld,
    function(part) sum(days_of(part)),
    function(withheld_names) {
      side <- unlist(c(lapply(c("rest", withheld_names), days_of)))
      if (length(side) == 0L)
        return(TRUE)
      .departments_pass(side) &&
        !(length(intersect(with_days, withheld_names)) == 1L &&
            length(with_days) > 1L && length(days_of("rest")) == 0L)
    })
  with_exposed <- if (is.null(exposed))
    character()
  else
    parts[vapply(parts, function(part)
      length(exposed_of(part)) > 0L, logical(1))]
  exposure <- .joint_rule_choice(
    parts, whole | counts_withheld[parts],
    function(part) if (is.null(exposed)) sum(days_of(part)) else known_days_of(part),
    function(withheld_names) {
      # The side must stand on both populations the block prints: its days
      # carry the §13.6.1 rates and the exposed patients the §13.6.2 rows.
      side <- unlist(c(lapply(c("rest", withheld_names), days_of)))
      if (length(side) > 0L) {
        if (!.departments_pass(side))
          return(FALSE)
        if (length(intersect(with_days, withheld_names)) == 1L &&
            length(with_days) > 1L && length(days_of("rest")) == 0L)
          return(FALSE)
      }
      if (!is.null(exposed)) {
        side <- unlist(c(lapply(c("rest", withheld_names), exposed_of)))
        if (length(side) > 0L) {
          if (!.departments_pass(side))
            return(FALSE)
          if (length(intersect(with_exposed, withheld_names)) == 1L &&
              length(with_exposed) > 1L && length(exposed_of("rest")) == 0L)
            return(FALSE)
        }
      }
      TRUE
    })
  list(whole = whole, exposure = exposure)
}

# The rows of the ventilatory-support family, in the order of the table: the
# import derives the support's days as the invasive plus the non-invasive
# days, R/dhis2-events.R, so two of the three rows of a report give the third
# back as their sum or difference. API-DESIGN.md §13.11.2 therefore withholds,
# of the further rows that would give it back, the one with the fewest days —
# here, while a report withholds one member of the family and still prints
# two of it, the printed member with the fewest days of those holding a day
# in it is withheld too, ties going by the order of the table, until the
# report prints at most one member while it withholds any. A member shown as
# none counts among the printed although it holds no day of the report: it
# gives nothing back from beside a none, so it is never the further row
# itself. A member the joint rule withholds as a whole takes the same further
# row in every report: one report's row of it comes from the overall report's
# less the others', so §13.11.2 gives each report withholding it "the same
# further rows, so that no report prints part of it." That rule holds a
# family's further rows across the reports too — the cascade and the joint
# rule run on from what either drew in until neither changes a decision,
# since a row comes back from the rows printed beside it wherever those
# print.
.vs_support_family <- c("vs", "inv", "niv")

# The further row §13.11.2 shares among the reports of a family member every
# per-class report of the division withholds: of the other members holding a
# day in every one of those reports, the one with the fewest days over the
# whole the parts and the rest partition, since the reports share no
# per-report fewest, ties going by the order of the table. A member with no
# day in one of the reports protects nothing there — it prints no figures to
# carry the withheld member's back — and so is no shared further row. A member
# already withheld in every report needs no further choice: its absent row is
# the further row each report already holds.
.shared_family_row <- function(mat, family, den, u) {
  candidates <- setdiff(
    family,
    c(u, family[vapply(family, function(v) all(mat[, v]), logical(1))]))
  days_in <- function(v, part)
    sum(den[[paste0(v, "_days")]][den$part == part], na.rm = TRUE)
  candidates <- candidates[vapply(candidates, function(v)
    all(vapply(rownames(mat), days_in, numeric(1), v = v) > 0), logical(1))]
  if (length(candidates) == 0L)
    return(NULL)
  whole_days <- vapply(candidates, function(v)
    sum(den[[paste0(v, "_days")]], na.rm = TRUE), numeric(1))
  candidates[which.min(whole_days[candidates])]
}

# Which of the family members withheld as a whole a part's further row answers
# for, among those printed in the part: a shared row stands wherever the report
# still prints the member it protects.
.shared_row_for <- function(shared, mat, family, part) {
  for (u in family)
    if (all(mat[, u]) && mat[part, u] && !is.null(shared[[match(u, family)]]) &&
        shared[[match(u, family)]] %in% colnames(mat)[!mat[part, ]])
      return(shared[[match(u, family)]])
  NULL
}

# The joint rule of API-DESIGN.md §13.11.2 over a family member's withheld
# reports, the same the row rule holds a unit's own rows to: the side of the
# rest and the withheld reports is complete where its days pass the pooled
# test, or it holds no day at all, and never while one withheld report stands
# the only one not printing the row, another part holds a denominator of it,
# and the rest holds none of the row's days. The choice draws further reports
# in until the side completes or reports with a denominator run out; a report
# with no day of the member forces none and is no candidate. The exposure
# answer stands on both populations it prints, the days and — for an exposure
# factor — the exposed patients, alike in the unit rule.
.family_joint_rule <- function(den, exposed, parts, withheld, u, answer) {
  column <- paste0(u, "_days")
  days_of <- function(part) {
    rows <- den$part == part & !is.na(den[[column]]) & den[[column]] > 0L
    stats::setNames(as.numeric(den[[column]][rows]),
                    den$enrollment_department_key[rows])
  }
  with_days <- parts[vapply(parts, function(part)
    sum(days_of(part)) > 0, numeric(1)) > 0]
  exposed_col <- paste0("exposed_", u)
  known_col <- paste0("known_days_", u)
  exposed_of <- function(part) {
    if (is.null(exposed))
      return(NULL)
    rows <- exposed$part == part & exposed[[exposed_col]] > 0L
    stats::setNames(as.numeric(exposed[[exposed_col]][rows]),
                    exposed$enrollment_department_key[rows])
  }
  with_exposed <- if (is.null(exposed))
    character()
  else
    parts[vapply(parts, function(part)
      length(exposed_of(part)) > 0L, logical(1))]
  .joint_rule_choice(
    parts, withheld,
    function(part) if (answer == "whole" || is.null(exposed))
      sum(days_of(part))
    else
      sum(exposed[[known_col]][exposed$part == part]),
    function(withheld_names) {
      side <- unlist(c(lapply(c("rest", withheld_names), days_of)))
      if (length(side) > 0L) {
        if (!.departments_pass(side))
          return(FALSE)
        if (length(intersect(with_days, withheld_names)) == 1L &&
              length(with_days) > 1L && length(days_of("rest")) == 0L)
          return(FALSE)
      }
      if (answer == "exposure" && !is.null(exposed)) {
        side <- unlist(c(lapply(c("rest", withheld_names), exposed_of)))
        if (length(side) > 0L) {
          if (!.departments_pass(side))
            return(FALSE)
          if (length(intersect(with_exposed, withheld_names)) == 1L &&
                length(with_exposed) > 1L && length(exposed_of("rest")) == 0L)
            return(FALSE)
        }
      }
      TRUE
    })
}

.vs_family_withheld_decisions <- function(x, division, counts_withheld) {
  cores <- lapply(.vs_support_family,
                  function(u) .unit_withheld_core(x, division, u, counts_withheld))
  names(cores) <- .vs_support_family
  parts <- .division_names(division)
  den <- .division_denominators(x, division)
  days_in_part <- function(units, part)
    vapply(units, function(u)
      sum(den[[paste0(u, "_days")]][den$part == part], na.rm = TRUE),
      numeric(1))
  exposure <- .exposure_by_department(x, division)
  factors <- sub("_days$", "", exposure_factor_day_columns)
  # The support family's rule runs on each answer vector apart: a withheld
  # member needs its further row of the whole-unit figures and of the §13.6
  # rows alike, since the member comes back from the rows beside it wherever
  # two of the family print. The exposure answer starts from the whole one's
  # decisions too — the two answers describe one division, so a member a
  # report withholds shows no exposure figure of it there; the AWaRe
  # categories, which hold no §13.6.2 rows, decide their two answers apart
  # (API-DESIGN.md §13.11.2).
  for (answer in c("whole", "exposure")) {
    mat <- vapply(.vs_support_family, function(u) {
      decided <- as.logical(cores[[u]][[answer]])
      if (answer == "exposure")
        decided | as.logical(cores[[u]]$whole)
      else
        decided
    }, logical(length(parts)), USE.NAMES = FALSE)
    dimnames(mat) <- list(parts, .vs_support_family)
    repeat {
      shared <- lapply(.vs_support_family, function(u)
        if (all(mat[, u])) .shared_family_row(mat, .vs_support_family, den, u))
      for (part in parts) {
        withheld <- colnames(mat)[mat[part, ]]
        withheld <- withheld[days_in_part(withheld, part) > 0]
        printed <- setdiff(colnames(mat), colnames(mat)[mat[part, ]])
        printed_days <- printed[days_in_part(printed, part) > 0]
        while (length(withheld) >= 1L && length(printed) >= 2L) {
          if (length(printed_days) == 0L)
            break
          victim <- .shared_row_for(shared, mat, .vs_support_family, part)
          if (is.null(victim) || !victim %in% printed_days)
            victim <- printed_days[which.min(days_in_part(printed_days, part))]
          mat[part, victim] <- TRUE
          withheld <- c(withheld, victim)
          printed <- setdiff(printed, victim)
          printed_days <- setdiff(printed_days, victim)
        }
      }
      before <- mat
      for (u in .vs_support_family)
        mat[, u] <- .family_joint_rule(
          den,
          if (u %in% factors) exposure else NULL,
          parts, mat[, u], u, answer)
      if (identical(before, mat))
        break
    }
    for (u in .vs_support_family)
      cores[[u]][[answer]] <- mat[, u]
  }
  cores
}

# The rule of API-DESIGN.md §13.11.2 for the four AWaRe categories over one
# division: a category's figures fall to the core rule as a device's do, its
# rows of §13.6.1 go with the report's withheld counts as rates over
# patient-days, and §13.6.2 holds none of a category. An AWaRe category comes
# back as all substance-days, which the Access share gives, less the other 3
# categories, so within a report whose Access share prints, the further row of
# a withheld category is the printed category with the fewest days among those
# holding a day there, ties by the order of the table, and further ones follow
# while the withheld categories meet the rule together over their days
# combined no shorter. The share's printed count is the Access row's own
# substance-days, so a report that withholds the row withholds the share too,
# whether or not it prints patient-days; its other categories then print
# without a further row, since without the total no sum of substance-days
# gives a withheld category back. A report that withholds every category
# holding a day, and theirs together meet the rule nowhere, withholds the
# share as well: the share's count then stands on exactly those withheld days,
# and the none rows of the categories beside them protect nothing. The
# categories withheld as a whole share their further rows among the reports as
# the ventilatory-support members do, and the joint rule holds the categories
# and the share across the reports to the point no rule changes a decision,
# the share ranked by the report's denominator over all the categories' days.
# The Watch and the Reserve share give all substance-days as well, so they leave
# with the Access share, and each with the row of its category, whose days it
# counts. Each category answer further holds `access_share`, the Access share's
# decision.
.aware_family_withheld_decisions <- function(x, division, counts_withheld) {
  cores <- lapply(aware_levels,
                  function(u) .unit_withheld_core(x, division, u, counts_withheld))
  names(cores) <- aware_levels
  parts <- .division_names(division)
  den <- .division_denominators(x, division)
  days_in_part <- function(units, part)
    vapply(units, function(u)
      sum(den[[paste0(u, "_days")]][den$part == part], na.rm = TRUE),
      numeric(1))
  # The days of the withheld categories combined, per department: §13.11.2
  # withholds further categories while the withheld ones meet the rule no
  # shorter together, and a side with no day shows no figures.
  side_meets <- function(units, part) {
    side <- unlist(lapply(units, function(u) {
      column <- den[[paste0(u, "_days")]]
      rows <- den$part == part & !is.na(column) & column > 0L
      stats::setNames(as.numeric(column[rows]),
                      den$enrollment_department_key[rows])
    }))
    if (length(side) == 0L)
      return(TRUE)
    .departments_pass(side)
  }
  # The exposure vector runs first: whether the share prints in a report
  # follows the Access row's decision there, which its counts carry moves in
  # that vector alone, and both vectors' cascades stop where the share stops.
  # The share's count is the Access row's substance-days, the categories' days
  # beside it: where a report withholds every category holding a day and
  # theirs together meet the rule nowhere, its share stands on exactly those
  # withheld days and falls with them, the categories' none rows protecting
  # nothing (API-DESIGN.md §13.11.2).
  gives_back <- function(mat, part) {
    holding <- aware_levels[days_in_part(aware_levels, part) > 0]
    length(holding) > 0L && all(mat[part, holding]) &&
      !side_meets(holding, part)
  }
  all_days <- Reduce(`+`, lapply(aware_levels, function(u) {
    column <- den[[paste0(u, "_days")]]
    ifelse(is.na(column), 0, column)
  }))
  all_days_of <- function(part) {
    rows <- den$part == part & all_days > 0L
    stats::setNames(as.numeric(all_days[rows]),
                    den$enrollment_department_key[rows])
  }
  share_printed <- NULL
  for (answer in c("exposure", "whole")) {
    mat <- vapply(aware_levels, function(u)
      as.logical(cores[[u]][[answer]]), logical(length(parts)),
      USE.NAMES = FALSE)
    dimnames(mat) <- list(parts, aware_levels)
    # Whether the cascade has already taken a further row in the report.
    # §13.11.2's first further row is unconditional where the report's
    # withheld categories meet the department test on their own days there
    # — they stand withheld by the joint rule alone, and withheld as they
    # stand their figures come back through the Access share's total. A
    # category withheld by its own failing rule takes further rows only
    # while the withheld ones meet the rule together no shorter, and a
    # cascade takes the unconditional row at most once in one report.
    extended <- stats::setNames(rep(FALSE, length(parts)), parts)
    # The joint rule's never-alone clause can draw a further report in
    # mid-round; there the withheld categories then stand withheld by the
    # joint rule alone. Where every withheld day-holding category of that
    # report meets the department test on its own days there, the cascade
    # has taken no further row in it yet, and the report still prints its
    # Access row — and, on the whole report's pass, its Access share too —
    # the next round takes that report's further row, which is why the loop
    # repeats until the joint rule's pass leaves every decision unchanged.
    repeat {
      shared <- lapply(aware_levels, function(u)
        if (!identical(u, "a") && all(mat[, u]))
          .shared_family_row(mat, aware_levels, den, u))
      for (part in parts) {
        printed_here <- if (is.null(share_printed))
          !mat[part, "a"]
        else
          share_printed[part] && !mat[part, "a"]
        withheld <- colnames(mat)[mat[part, ]]
        withheld <- withheld[days_in_part(withheld, part) > 0]
        printed <- setdiff(colnames(mat), colnames(mat)[mat[part, ]])
        printed <- printed[days_in_part(printed, part) > 0]
        # Do the withheld categories all meet the department test on their
        # own days in this report? Then their withholding here comes from
        # the joint rule alone, the shape §13.11.2 gives the unconditional
        # first further row.
        own_meets <- length(withheld) > 0L &&
          all(vapply(withheld, side_meets, logical(1), part = part))
        while (printed_here && !mat[part, "a"] && length(withheld) >= 1L &&
               length(printed) >= 1L &&
               (!side_meets(withheld, part) || (own_meets && !extended[part]))) {
          victim <- .shared_row_for(shared, mat, aware_levels, part)
          if (is.null(victim) || !victim %in% printed)
            victim <- printed[which.min(days_in_part(printed, part))]
          mat[part, victim] <- TRUE
          withheld <- c(withheld, victim)
          printed <- setdiff(printed, victim)
          extended[part] <- TRUE
        }
      }
      before <- mat
      # No AWaRe row prints a patients-exposed figure, so the rule's second
      # denominator never applies to these members.
      for (u in aware_levels)
        mat[, u] <- .family_joint_rule(
          den, NULL, parts, mat[, u], u, answer)
      if (identical(before, mat))
        break
    }
    back <- vapply(parts, gives_back, logical(1), mat = mat, USE.NAMES = FALSE)
    names(back) <- parts
    if (answer == "exposure")
      share_printed <- !mat[, "a"] & !back
    else
      share_printed <- share_printed & !mat[, "a"] & !back
    for (u in aware_levels)
      cores[[u]][[answer]] <- mat[, u]
  }
  # A report withholding the share is a withheld row over the categories'
  # days as much as over the Access row's own: where the withheld reports'
  # side of all the categories' days meets the rule nowhere, or stands a
  # single report among several holding days with none in the rest, a further
  # report joins by the joint rule, ranked by the report's denominator of
  # those days, a report holding none forcing none (§13.11.2).
  with_days <- parts[vapply(parts, function(part)
    sum(all_days_of(part)) > 0, logical(1))]
  share <- .joint_rule_choice(
    parts, !share_printed,
    function(part) sum(all_days[den$part == part]),
    function(withheld_names) {
      side <- unlist(c(lapply(c("rest", withheld_names), all_days_of)))
      if (length(side) == 0L)
        return(TRUE)
      if (!.departments_pass(side))
        return(FALSE)
      length(intersect(with_days, withheld_names)) != 1L ||
        length(with_days) == 1L ||
        length(all_days_of("rest")) > 0L
    })
  for (u in aware_levels)
    cores[[u]]$access_share <- share
  cores
}

# The rule of API-DESIGN.md §13.11.2 for one device, the ventilatory support,
# an exposure factor, or an AWaRe category: the unit's own decision, carried
# by its family where one withholds a member the report could give back from
# the rows beside it. A family of three ventilatory-support rows, and of the
# four AWaRe categories with the Access share; the other units stand alone.
.unit_withheld_decisions <- function(x, division, unit, counts_withheld) {
  column <- paste0(unit, "_days")
  if (!column %in% day_denominator_columns[-1L])
    rlang::abort(c(
      "There is no unit denominator.",
      x = sprintf("`%s` names no unit the rule decides over.", unit)),
      .internal = TRUE)
  if (unit %in% .vs_support_family)
    return(.vs_family_withheld_decisions(x, division, counts_withheld)[[unit]])
  if (unit %in% aware_levels)
    return(.aware_family_withheld_decisions(x, division, counts_withheld)[[unit]])
  .unit_withheld_core(x, division, unit, counts_withheld)
}

# The division and published part a reference edition reports as, or `NULL` when
# the edition names no per-class report — the overall report, or a range no
# report is published for. Only the published per-class reports of the
# API-DESIGN.md §13.11.2 table run a joint rule; such an edition withholds
# nothing here.
.edition_withholding_target <- function(bounds) {
  part <- .published_part_of_bounds(bounds)
  if (is.null(part))
    return(NULL)
  division <- Filter(function(division) part %in% .division_names(division),
                     c("birth_weight", "gestational_age"))[[1]]
  list(division = division, part = part)
}

# The stays behind the rows of the usage table that a blank day count leaves
# out (API-DESIGN.md §13.1.6): of each stay with patient-days its key, its
# department, and its patient-days, and its days of every factor whose count a
# surveillance-end form can leave blank, a column per factor.
.usage_row_stays <- function(x) {
  stays <- .stay_day_counts(new_cache(x)) |>
    dplyr::filter(.data$patient_days > 0)
  days <- as.matrix(stays[c("vs_days", exposure_factor_day_columns)])
  colnames(days) <- stringr::str_remove(colnames(days), "_days$")
  list(stay = stays$enrollment_key, department = stays$enrollment_department_key,
       patient_days = as.numeric(stays$patient_days), days = days)
}

# The stays `of` those of .usage_row_stays().
.usage_row_stays_of <- function(stays, of)
  list(stay = stays$stay[of], department = stays$department[of],
       patient_days = stays$patient_days[of],
       days = stays$days[of, , drop = FALSE])

# The number of patient-days that a usage figure at 1 decimal has to hide, and
# that no department's stays left out of its row may reach, about 2 infants'
# stays (API-DESIGN.md §13.1.6). It is one number for every row, report, and
# department, never one of a row's or a table's own or one for all departments'
# stays together, so that several figures together tell no more than one.
.usage_row_open_days <- 100L

# The fewest patient-days of a table in which such a figure stands: the stays
# that 4 departments left out, each with fewer than `.usage_row_open_days`, are
# then at most 5 in 100 of them, by which the figure lies below the row's own.
.usage_row_least_table_days <- 8000L

# How a reference may store the usage figure of each factor, so that the
# patient-days of stays that too few departments left blank stay protected
# (API-DESIGN.md §13.1.6). Where the stays that a row leaves out come from fewer
# than 5 departments, its figure stands at 1 decimal, over all of the table's
# patient-days, if these are at least `.usage_row_least_table_days`, 1 decimal
# hides `.usage_row_open_days` of them, and each department left out fewer, and
# else not at all. It then reads the same over the row's own patient-days where 1
# department left stays out, and at most 0.4 lower where 4 did. Stays without a
# department count together as those of 1 more.
#
# The rows are taken in the order of the patient-days they leave out, each
# compared with the table and with the rows before it whose patient-days stand
# exactly. The row of any ventilatory support, which leaves out the stays that
# lack either kind of days, is judged together with the rows of the 2 kinds: the
# stays that lack 1 kind alone and those that lack both are compared with the
# other rows as well.
#
# Returns a row per factor: `figure`, "calculated", "rounded", or "withheld";
# `contributors`, whether the row's number of contributing departments and
# patients stays; and `counts`, whether its days do: those of any ventilatory
# support go where fewer than 5 departments have stays that state days of 1 kind
# beside a blank of the other.
.usage_row_storage <- function(stays) {
  of_few <- function(of)
    any(of) && length(unique(stats::na.omit(stays$department[of]))) <
      reference_interval_minimum_departments
  table_days <- sum(stays$patient_days)
  factors <- colnames(stays$days)
  out <- is.na(stays$days)
  days <- colSums(stays$days, na.rm = TRUE)
  department <- addNA(factor(stays$department))
  stands_at_1_decimal <- function(row) {
    stored <- .stored_reference_value(days[[row]] / table_days * 100)
    fewest <- max(days[[row]], days[[row]] / (stored + 0.05) * 100)
    left_out <- tapply(stays$patient_days * out[, row], department, sum,
                       default = 0)
    table_days >= .usage_row_least_table_days &&
      table_days - fewest >= .usage_row_open_days &&
      all(left_out < .usage_row_open_days)
  }
  figure <- rlang::rep_named(factors, "calculated")
  contributors <- rlang::rep_named(factors, TRUE)
  exact <- character()
  for (row in factors[order(colSums(out * stays$patient_days))]) {
    beside_table <- of_few(out[, row])
    beside_row <- any(vapply(
      exact, \(other) of_few(xor(out[, row], out[, other])), logical(1)))
    contributors[[row]] <- !beside_table && !beside_row
    if (contributors[[row]])
      # A row that leaves nothing out is the table over again.
      exact <- c(exact, if (any(out[, row])) row)
    else if (days[[row]] > 0)
      # A 0 tells nothing of the patient-days.
      figure[[row]] <-
        if (!beside_row && stands_at_1_decimal(row)) "rounded" else "withheld"
  }
  kinds <- c("inv", "niv")
  one_kind <- xor(out[, "inv"], out[, "niv"]) &
    rowSums(stays$days[, kinds, drop = FALSE], na.rm = TRUE) > 0
  counts <- rlang::rep_named(factors, TRUE)
  counts[["vs"]] <- !of_few(one_kind)
  lacking <- list(both = out[, "inv"] & out[, "niv"],
                  inv = out[, "inv"] & !out[, "niv"],
                  niv = !out[, "inv"] & out[, "niv"])
  told_beside_others <- all(contributors[c("vs", kinds)]) &&
    any(vapply(
      setdiff(exact, c("vs", kinds)),
      \(other) any(vapply(
        lacking, \(group) any(group) && of_few(xor(group, out[, other])), NA)),
      NA))
  if (!counts[["vs"]] || told_beside_others ||
      (of_few(lacking$both) && any(contributors[c("vs", kinds)]))) {
    contributors[["vs"]] <- FALSE
    if (!counts[["vs"]] || days[["vs"]] > 0)
      figure[["vs"]] <- "withheld"
  }
  tibble::tibble(factor = factors, figure = unname(figure),
                 contributors = unname(contributors), counts = unname(counts))
}

# Apply .usage_row_storage() to the reference dataset `ds` that ran over the
# import `x`: over the stays it covers and, for a published class or range, over
# those the overall report counts beside them, with the division's other part
# and without it, since a report's figures less another's give the rest's. A
# figure that would tell of these is withheld and never rounded, unless it is a
# 0, which tells nothing.
.withhold_usage_row_stays <- function(ds, x, edition) {
  bounds <- .edition_to_bounds(edition)
  covered <- .usage_row_stays(
    if (is.null(bounds)) x else .narrow_edition_import(x, bounds))
  rows <- .usage_row_storage(covered)
  target <- .edition_withholding_target(bounds)
  if (!is.null(target)) {
    whole <- .usage_row_stays(.whole_range_import(x))
    other <- .usage_row_stays(.narrow_edition_import(x, .reference_editions[[
      setdiff(.division_names(target$division), target$part)]]))
    outside <- !whole$stay %in% covered$stay
    for (of in list(outside, outside & !whole$stay %in% other$stay)) {
      beside <- .usage_row_storage(.usage_row_stays_of(whole, of))
      rows$figure[!beside$contributors &
                    colSums(covered$days, na.rm = TRUE) > 0] <- "withheld"
      rows$contributors <- rows$contributors & beside$contributors
      rows$counts <- rows$counts & beside$counts
    }
  }

  withhold <- function(ds, table, key, parts)
    purrr::reduce(
      parts, \(ds, part) withhold_cells(ds, table, part = part, keys = key),
      .init = ds)
  figure <- c("pooled", "ci_lower", "ci_upper", "no_interval",
              "few_departments", "sparse_data", "df_low")
  usage <- "usage_density_rate_table"
  devices <- "dev_ass_incidence_density_rate_table"
  for (i in seq_len(nrow(rows))) {
    row <- rows$factor[[i]]
    at <- which(ds[[usage]]$factor == row)
    if (length(at) == 0L)
      next
    if (rows$figure[[i]] == "rounded")
      ds[[usage]][at, figure] <- .rounded_usage_figure(
        covered, row, .dataset_threshold(ds))[figure]
    if (rows$figure[[i]] == "withheld" || !rows$counts[[i]])
      ds <- withhold(ds, usage, c(factor = row),
                     c(if (!rows$counts[[i]]) "n", figure))
    if (!rows$counts[[i]])
      ds <- withhold(ds, devices, c(dev = row), c("n", figure))
    without <- c(if (!rows$contributors[[i]] || !rows$counts[[i]]) usage,
                 if (!rows$counts[[i]]) devices)
    for (table in without)
      ds <- withhold_cells(ds, "table_contributors",
                           keys = c(table = table, row = row))
  }
  ds
}

# The usage figure of one factor at 1 decimal with its interval and flags, over
# all of the table's patient-days, over which it reads the same: its limits then
# tell no more of the row's own than the figure does.
.rounded_usage_figure <- function(stays, row, threshold) {
  answered <- !is.na(stays$days[, row])
  days <- stays$days[answered, row]
  by_department <- function(v)
    as.numeric(tapply(v, stays$department[answered], sum))
  .wired_rate_figure(
    by_department(days), by_department(stays$patient_days[answered]),
    multiplier = 100, role = "reference", family = "binomial", basis = "count",
    threshold = threshold, totals = c(sum(days), sum(stays$patient_days))) |>
    dplyr::mutate(pooled = .stored_reference_value(.data$pooled))
}

# Apply API-DESIGN.md §13.11.2 to a per-class reference dataset: its own
# division's joint rule, read over the whole-range import `x` the edition ran on
# before the build narrowed it, decides what the report prints — its overview's
# counts, its two case-mix figures, the rows over patient-days, and each device,
# the ventilatory support, each exposure factor, and each AWaRe category — and
# this function blanks and records in `ds` what that division withholds from
# this edition's part. A report that withholds its overview's counts withholds
# both case-mix figures, its §13.9.4 surgical totals, and every row over
# patient-days with them; a figure
# stands withheld wherever fewer than 3 departments contribute records carrying
# its variable, and the report asks its own division for both figures — a
# figure's variable need not be its division's, which is how a birth-weight
# class's gestational-age figure is judged. The device-associated rates of §13.4
# keep their own test over device-days and fall to no counts' cascade, while the
# §13.6 block of a unit is a rate over patient-days and follows the counts, and
# the AWaRe shares follow their whole family; the count of patients with a
# severe infection leaves with the §13.3 severe-infection row it counts. The
# numbers of patients in `table_contributors` leave wherever they would state a
# withheld one, and the departments stay (§13.1.6). Each
# decision marks only the rows the dataset holds, so a mark never names a row of
# a table the report does not print.
.apply_reference_withholding <- function(x, edition, ds) {
  target <- .edition_withholding_target(.edition_to_bounds(edition))
  if (is.null(target))
    return(ds)
  division <- target$division
  part <- target$part
  counts <- .counts_withheld_decisions(x, division)
  if (isTRUE(counts[[part]]))
    for (slot in c("n_patients", "n_enrollments", "n_patient_days"))
      ds <- withhold_cells(ds, slot)
  # The surgical totals head the same overview the counts do (§13.9.4): the
  # surgery paragraph quotes the counts the withheld overview leaves out, so an
  # unmarked total would publish what the report omits. They leave besides where
  # too few departments operate, which the calculation marks for the report's own.
  if (isTRUE(.surgical_withheld_decisions(x, division, counts)[[part]]))
    for (slot in c("n_surgical_patients", "n_surgical_procedures",
                   "n_surgical_departments"))
      if (!withheld_is_withheld(ds$withheld, slot))
        ds <- withhold_cells(ds, slot)
  # The contributors of most tables are all of the report's patients, those of
  # the device-associated table a device's exposed ones, and those of the Access,
  # the Watch, and the Reserve share the patients exposed to an antibiotic.
  without_patients <-
    if (isTRUE(counts[[part]])) unique(ds$table_contributors$table)
  usage <- "usage_density_rate_table"
  without_treated <- character()
  for (figure in c("birth_weight", "gestational_age"))
    if (isTRUE(.figure_withheld_decisions(x, division, figure, counts)[[part]]))
      ds <- withhold_cells(ds, paste0(figure, "_figure"))
  # §13.3's rows share the part's patient-days denominator, so the row rule
  # takes one decision for the whole incidence-density table. The count of
  # patients with a severe infection is an overview record the report prints
  # only where it prints the severe-infection row §13.3 counts, so it leaves with
  # that whole table on the same decision; an unmarked count would publish a
  # patient figure the edition's report omits.
  if (isTRUE(.row_withheld_decisions(
    x, division, "patient_days", counts)[[part]])) {
    ds <- withhold_cells(ds, "incidence_density_rate_table")
    ds <- withhold_cells(ds, "n_patients_with_severe_infection")
  }
  # Each unit's `whole` falls to its own test over device-days and withholds its
  # §13.4 figure; its `exposure` withholds the §13.6 block — the exposure rate
  # over patient-days and the exposed-patients rows — as one. A mark names a row
  # only where that table holds the unit: a non-device has no §13.4 row, and the
  # exposed-patients table holds neither the support's aggregate row nor a
  # category's.
  densities <- as.character(ds$usage_density_rate_table$factor)
  exposed_factors <- as.character(ds$patients_exposed_table$factor)
  devices <- as.character(ds$dev_ass_incidence_density_rate_table$dev)
  units <- sub("_days$", "", setdiff(day_denominator_columns, "patient_days"))
  for (u in units) {
    unit <- .unit_withheld_decisions(x, division, u, counts)
    if (isTRUE(unit$whole[[part]]) && u %in% devices)
      ds <- withhold_cells(
        ds, "dev_ass_incidence_density_rate_table", keys = c(dev = u))
    if (isTRUE(unit$exposure[[part]])) {
      if (u %in% densities)
        ds <- withhold_cells(
          ds, "usage_density_rate_table", keys = c(factor = u))
      if (u %in% exposed_factors)
        ds <- withhold_cells(
          ds, "patients_exposed_table", keys = c(factor = u))
      # The §13.4 row of a device counts as its contributors the patients
      # exposed to it, and the table's other entries bound them.
      if (u %in% devices)
        without_patients <- union(
          without_patients, "dev_ass_incidence_density_rate_table")
      # The usage table's other entries count all patients of the report and
      # say nothing of those with an antibiotic.
      if (u == "ab")
        without_treated <- intersect(usage_density_aware_share_levels, densities)
    }
    # The Access share follows the whole family, and the Watch and the Reserve
    # share follow it, since each gives all substance-days as well. A share counts
    # the days of its category's row and leaves with that row, too.
    share <- unname(usage_density_aware_share_levels[u])
    if (share %in% densities &&
        (isTRUE(unit$access_share[[part]]) || isTRUE(unit$whole[[part]]) ||
         isTRUE(unit$exposure[[part]])))
      ds <- withhold_cells(
        ds, "usage_density_rate_table", keys = c(factor = share))
  }
  for (table in without_patients)
    ds <- withhold_cells(ds, "table_contributors", part = "n_patients",
                         keys = c(table = table))
  if (!usage %in% without_patients)
    for (share in without_treated)
      ds <- withhold_cells(
        ds, "table_contributors", part = "n_patients",
        keys = c(table = usage, row = share))
  ds
}
