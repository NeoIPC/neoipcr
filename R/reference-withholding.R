# A birth-weight class or gestational-age range report runs the reference
# calculation over a whole-range import narrowed to the bounds an `edition`
# names, on a fresh cache (API-DESIGN.md §13.11.2). The functions here validate
# an edition, assert the import can carry the narrowing, report whether the
# import carries a range bound of its own, and narrow to the bounds.

# The four range bounds `edition` may name.
.edition_range_columns <- c("birth_weight_from", "birth_weight_to",
                            "gestational_age_from", "gestational_age_to")

# Normalize `edition` to a list of integer bounds, or `NULL`. `edition` is `NULL`
# (the overall report) or a named list of the four range options, each a single
# whole number: an integer, a whole double, or a numeric string. A `NULL` bound
# names the side that stays unbounded, as a stamped result and a JSON parameter
# file with nulls give it, and bounds nothing; an edition that bounds nothing
# is the overall report, read as `NULL`. A bound is zero
# or above and a `from` never stands above its `to`; equal bounds stand, bounding
# one gram of birth weight or one completed week of gestational age. Anything
# else aborts, so a caller cannot reach a half-written or empty range by mistake.
.edition_to_bounds <- function(edition, call = rlang::caller_env()) {
  if (is.null(edition))
    return(NULL)
  if (!is.list(edition) || !length(edition))
    rlang::abort(
      gettextf("The edition must be NULL or a named list of the range options %s.",
               .edition_columns_phrase()),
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
