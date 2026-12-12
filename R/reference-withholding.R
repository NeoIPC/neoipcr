# A birth-weight class or gestational-age range report runs the reference
# calculation over a whole-range import narrowed to the bounds an `edition`
# names, on a fresh cache (API-DESIGN.md §13.11.2). The functions here validate
# an edition, assert the import can carry the narrowing, report whether the
# import carries a range bound of its own, narrow to the bounds, and read the
# per-department denominators of the division the joint rule of §13.11.2
# decides over.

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
# part, and `calculate_reference_data()` gates what its overview stores on it.
.import_has_range_bound <- function(x) {
  length(.range_bound_columns(x$metadata$dataset_options)) > 0L
}

# An edition that bounds at least one side runs the engine over a whole-range
# import and narrows inside, so an import that already carries a birth-weight
# or gestational-age bound would narrow twice; it is refused with the reason
# named. An edition that bounds nothing runs the plain calculation over the
# import as it stands, whatever bounds that import carries.
.assert_whole_range_import <- function(x, fn_name = "calculate_reference_data",
                                       call = rlang::caller_env()) {
  bound <- .range_bound_columns(x$metadata$dataset_options)
  if (length(bound))
    rlang::abort(
      c(gettextf("%s cannot run a class or range report over an import already bound by %s.",
                  paste0("`", fn_name, "()`"),
                  paste0("`", paste(bound, collapse = "`, `"), "`")),
        "i" = gettext("Pass a whole-range import; the engine narrows it to the part the edition names.")),
      class = "neoipcr_invalid_edition", call = call)
  invisible(TRUE)
}

# Every reference calculation reads `birth_weight` and `total_gestation_days`
# from the patient table whatever the edition: `get_risk_time()` computes the
# birth-weight bins and the completed weeks of gestational age for every run,
# and while the eligibility filter runs — every
# import that did not set `include_ineligible_patients`, which is the default —
# `filter_patients()` reads both as well (its `gest_age` text only completes the
# stored total where it stands beside it). Both columns are
# therefore needed for every run, with an edition or without one. An import that
# left one out is refused here, naming the column and the option and attribute
# that bring it, rather than crashing unclassed on the missing column inside the
# calculation. The patient table decides, not the attached options, which a
# dataset persisted by an earlier build can misdescribe.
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
        "i" = gettextf("Re-import with %s and %s in %s.",
                       "`include_patient = \"full\"`", shown, "`patient_columns`")),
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
  # The import applied `country_filter` when it read the countries; re-running
  # it here would filter nothing, and under the pseudonymized country tier the
  # countries table carries no `code` to filter on, so the re-run would abort.
  # The narrowing applies the options beside it.
  applied <- opts
  applied$country_filter <- NULL
  out <- new_cache(filter_dataset(x, applied))
  out$metadata$dataset_options <- opts
  out
}

# The whole reference as its import's own options serve it. The parts of a
# division are read off the filtered import through `.narrow_edition_import()`,
# and §13.11.2 counts the withholding as the dataset it covers does, so the
# whole the rests are cut from is filtered alike: a department the post-filter
# drops stands in neither rest.
.whole_range_import <- function(x) {
  new_cache(filter_dataset(x, x$metadata$dataset_options))
}

# No Reference Report publishes from fewer than 5 actively participating
# departments (API-DESIGN.md §13.11.2), counted as the dataset it covers does:
# over the whole reference for the overall report, over the narrowed import
# for a per-class report. A department whose records the post-filter drops
# contributes no record and stands in no count.
.publication_department_floor <- 5L

# An import carrying no department column holds one department, as the
# dataset's own `n_departments` counts one when `department_key` is `NULL`.
.department_count <- function(x) {
  if (is.null(x$enrollments$department_key))
    return(1L)
  x$enrollments$department_key |> unique() |> length()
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
    rlang::abort(gettextf(
      "There is no reference division named %s.", paste0("`", division, "`"))))
  names(.reference_editions)[vapply(
    .reference_editions,
    function(part) setequal(names(part), columns), logical(1))]
}

# The risk-time day counts the withholding reads as denominators: the stay
# days and the days of the eight exposure factors of the exposed-patients
# table, R/calc-denominators.R, with the ventilatory support's days added —
# the import derives them as the invasive plus the non-invasive days,
# R/dhis2-events.R.
day_denominator_columns <- c("patient_days", "vs_days",
                             exposure_factor_day_columns)

# The per-department denominators of a dataset as the table builders read
# them: `get_risk_population()` and `get_risk_time()` grouped by the
# enrollment's department, the same call the §13.2 overview and every
# per-department table stand on — the stay days and the days of the devices,
# the ventilatory support, and the exposure factors the exposure tables count.
# Each is read as the table that prints its rows reads it, which the
# withholding protects: a department whose every stay stands open at the
# cut-off has no risk-time row, and its stay days read as 0 as the rate
# tables join them (R/calc-rates.R:170-171), while the device, support, and
# factor days stand as they are — `get_dev_ass_incidence_density_rates()`
# and `get_usage_density_rate_table()` keep a missing or blank day as none,
# which prints no figure; only the exposed-patients table reads known days
# over blanks, and it reads them from `get_patient_exposure_days()`, not
# here.
.denominators_by_department <- function(x) {
  pop <- get_risk_population(x, group_cols = "enrollment_department_key")
  rt <- get_risk_time(x, group_cols = "enrollment_department_key")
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
# construction and a department the import's own options drop stands in it
# with no record.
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
      length(unique(c(departments_of("rest"),
                      unlist(lapply(withheld_names, departments_of))))) >= 3L)
}

# The denominators one case-mix figure of a division stands on: the
# division's denominators over only the records that carry the figure's
# variable, which is what the figure reads (API-DESIGN.md §13.11.1). A
# gestational age counts as carried under the rule the eligibility filter
# judges by: the stored total, and where it is missing a text the client
# computes from (R/filter.R:185-196).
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
    rlang::abort(gettextf(
      "There is no reference figure named %s.", paste0("`", figure, "`"))))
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
    if (length(unique(departments_of(name))) < 3L)
      withheld[[name]] <- TRUE
  .joint_rule_choice(
    parts, withheld,
    function(part) sum(den$n_patients[den$part == part]),
    function(withheld_names)
      length(unique(c(departments_of("rest"),
                      unlist(lapply(withheld_names, departments_of))))) >= 3L)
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
    rlang::abort(gettextf(
      "There is no row denominator named %s.", paste0("`", quantity, "`")))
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
    if (length(own) > 0L && !.passes_department_test(own))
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
      totals <- tapply(side, names(side), sum)
      if (!.passes_department_test(totals))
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
# or an exposure factor, over one division: a report withholds every figure
# of the unit where its departments with days of it, or its departments with
# patients exposed to it, fall short of the pooled rule — the days as the
# usage-density and device-associated tables read them, a blank leaving the
# department out, and the exposed patients as the exposed-patients table
# reads them, over known days. The choice runs once for the unit, by its
# days: whole, its own test among the seeds; and its exposed-patients rows
# apart, the reports with withheld counts among the seeds from the start,
# since those counts carry into these rows. A part neither of whose
# populations stands shows no figure of the unit, so it is no withheld part
# and no candidate; §13.6.2 holds no rows of the support, whose two answers
# then stand alike.
.unit_withheld_decisions <- function(x, division, unit, counts_withheld) {
  column <- paste0(unit, "_days")
  if (!column %in% day_denominator_columns[-1L])
    rlang::abort(gettextf(
      "There is no unit denominator named %s.", paste0("`", unit, "`")))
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
    if (length(own) > 0L && !.passes_department_test(own)) {
      withheld[[name]] <- TRUE
      next
    }
    pool <- exposed_of(name)
    if (!is.null(pool) && length(pool) > 0L && !.passes_department_test(pool))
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
      totals <- tapply(side, names(side), sum)
      .passes_department_test(totals) &&
        !(length(intersect(with_days, withheld_names)) == 1L &&
            length(with_days) > 1L && length(days_of("rest")) == 0L)
    })
  if (is.null(exposed))
    return(list(whole = whole, exposure = whole))
  with_exposed <- parts[vapply(parts, function(part)
    length(exposed_of(part)) > 0L, logical(1))]
  exposure <- .joint_rule_choice(
    parts, whole | counts_withheld[parts],
    known_days_of,
    function(withheld_names) {
      side <- unlist(c(lapply(c("rest", withheld_names), exposed_of)))
      if (length(side) == 0L)
        return(TRUE)
      totals <- tapply(side, names(side), sum)
      .passes_department_test(totals) &&
        !(length(intersect(with_exposed, withheld_names)) == 1L &&
            length(with_exposed) > 1L && length(exposed_of("rest")) == 0L)
    })
  list(whole = whole, exposure = exposure)
}
