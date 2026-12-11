# A birth-weight class or gestational-age range report runs the reference
# calculation over a whole-range import narrowed to the bounds an `edition`
# names, on a fresh cache (API-DESIGN.md §13.11.2). The functions here validate
# an edition, assert the import can carry the narrowing, and narrow to the bounds.

# The four range bounds `edition` may name.
.edition_range_columns <- c("birth_weight_from", "birth_weight_to",
                            "gestational_age_from", "gestational_age_to")

# Normalize `edition` to a list of integer bounds, or `NULL`. `edition` is `NULL`
# (the overall report) or a named list of the four range options, each a single
# whole number: an integer, a whole double, or a numeric string. A bound is zero
# or above and a `from` never stands above its `to`; equal bounds stand, bounding
# one gram of birth weight or one completed week of gestational age. Anything
# else aborts, so a caller cannot reach a half-written or empty range by mistake.
.edition_to_bounds <- function(edition) {
  if (is.null(edition))
    return(NULL)
  if (!is.list(edition) || !length(edition))
    rlang::abort(
      gettextf("The edition must be NULL or a named list of the range options %s.",
               .edition_columns_phrase()),
      class = "neoipcr_invalid_edition")
  nms <- names(edition)
  if (is.null(nms) || !all(nms %in% .edition_range_columns) ||
      anyNA(nms) || any(nms == "") || anyDuplicated(nms))
    rlang::abort(
      gettextf("An edition bound must be named by one of the range options %s, once each.",
               .edition_columns_phrase()),
      class = "neoipcr_invalid_edition")
  bounds <- list()
  for (column in nms) {
    bounds[[column]] <- .edition_bound_value(edition[[column]], column)
  }
  # A `from` above its `to` bounds no patient yet reads like a real range, so it
  # is refused; equal bounds stand, one gram or one completed week wide.
  for (pair in list(c("birth_weight_from", "birth_weight_to"),
                    c("gestational_age_from", "gestational_age_to"))) {
    if (!is.null(bounds[[pair[1]]]) && !is.null(bounds[[pair[2]]]) &&
        bounds[[pair[1]]] > bounds[[pair[2]]])
      rlang::abort(
        gettextf("The edition bound `%s` must not be above `%s`.", pair[1], pair[2]),
        class = "neoipcr_invalid_edition")
  }
  bounds
}

# One whole-number bound, zero or above. A fraction or a non-number is refused,
# and so is a whole double beyond the integer range, whose `as.integer()` is `NA`.
# A negative bound is refused: no birth weight or completed week is negative,
# and one would silently select nobody while reading like a real bound.
.edition_bound_value <- function(value, column) {
  parsed <- if (is.character(value) && length(value) == 1L) {
    suppressWarnings(as.numeric(value))
  } else if (is.numeric(value) && length(value) == 1L) {
    value
  } else {
    rlang::abort(
      gettextf("The edition bound `%s` must be a single whole number.", column),
      class = "neoipcr_invalid_edition")
  }
  whole <- if (is.na(parsed) || !is.finite(parsed) || parsed != floor(parsed)) {
    NA_integer_
  } else {
    suppressWarnings(as.integer(parsed))
  }
  if (is.na(whole))
    rlang::abort(
      gettextf("The edition bound `%s` must be a single whole number.", column),
      class = "neoipcr_invalid_edition")
  if (whole < 0L)
    rlang::abort(
      gettextf("The edition bound `%s` must be a single whole number, not negative.", column),
      class = "neoipcr_invalid_edition")
  whole
}

.edition_columns_phrase <- function() {
  paste0("`", paste(.edition_range_columns, collapse = "`, `"), "`")
}

# Whether the import's own options carry any range bound. The reference dataset
# reads its range from this: a dataset narrowed to a part must describe that
# part, and the checks below treat a bound already present as a narrowed run.
.import_has_range_bound <- function(x) {
  opts <- x$metadata$dataset_options
  any(vapply(.edition_range_columns,
             function(column) !is.null(opts[[column]]), logical(1)))
}

# A non-NULL edition runs the engine over a whole-range import and narrows
# inside, so an import that already carries a birth-weight or gestational-age
# bound would narrow twice; it is refused with the reason named.
.assert_whole_range_import <- function(x, fn_name = "calculate_reference_data") {
  opts <- x$metadata$dataset_options
  bound <- .edition_range_columns[
    vapply(.edition_range_columns, function(column) !is.null(opts[[column]]), logical(1))]
  if (length(bound))
    rlang::abort(
      c(gettextf("%s cannot run a class or range report over an import already bound by %s.",
                  paste0("`", fn_name, "()`"),
                  paste0("`", paste(bound, collapse = "`, `"), "`")),
        "i" = gettext("Pass a whole-range import; the engine narrows to each part of the division.")),
      class = "neoipcr_invalid_edition")
  invisible(TRUE)
}

# Every reference calculation reads `birth_weight` and `total_gestation_days`
# from the patient table whatever the edition: `get_risk_time()` computes the
# birth-weight bins and the completed weeks of gestational age for every run
# (R/calc-denominators.R:126-132), and while the eligibility filter runs — every
# import that did not set `include_ineligible_patients`, which is the default —
# `filter_patients()` reads both as well (the text `gest_age` only completes the
# stored total where it stands beside it, R/filter.R:192-228). Both columns are
# therefore needed for every run, with an edition or without one. An import that
# left one out is refused here, naming the column and the option and attribute
# that bring it, rather than crashing unclassed on the missing column inside the
# calculation. The patient table decides, not the attached options, which a
# dataset persisted by an earlier build can misdescribe.
.assert_reference_import_columns <- function(x,
                                             fn_name = "calculate_reference_data") {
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
      class = "neoipcr_unmet_import_options")
  }
  invisible(TRUE)
}

# Narrow a whole-range import to one part's bounds on a fresh cache. The cache
# holds the whole range's risk time and denominators; `filter_dataset()` keeps it
# (R/filter.R:26-61), so the same-named cache entries would stand for the narrowed
# range. A new cache makes the builders recompute over the part. The narrowed
# options are written back onto the dataset, which `filter_dataset()` leaves at the
# range it was handed: the result must state the part it reports, not the whole
# range it came in on.
.narrow_edition_import <- function(x, bounds) {
  opts <- x$metadata$dataset_options
  for (column in names(bounds))
    opts[[column]] <- bounds[[column]]
  .assert_edition_recount_slots(x)
  out <- new_cache(filter_dataset(x, opts))
  out$metadata$dataset_options <- opts
  # The whole-range import counted its summaries over every patient it
  # read, removed patients and repairs outside the part included. Recount
  # both from the content the import kept beside the public tables, so the
  # part states its own counts and an edition reads as an import at its
  # bounds. The gates are the import's own, so a summary its options left
  # 0×0 stays 0×0 here.
  if (.validation_pass_runs(opts))
    out$validationSummary <- .recount_validation_summary(x, opts)
  if (.reconciliation_runs(opts))
    out$reconciliationSummary <- .reconciliation_summary(
      x$reconciliationLog, out)
  out
}

# The validation summary of the patients the edition's bounds keep.
# Every rule judges its own record, so a patient inside the bounds carries
# the findings an import at those bounds would record, and the membership
# is the same judgement the bounded import makes at the read — it is taken
# from the class values the import kept, which hold the removed patients
# the public tables no longer show.
.recount_validation_summary <- function(x, opts) {
  kept <- filter_patients(
    x$editionClassValues,
    birth_weight_from             = opts$birth_weight_from,
    birth_weight_to               = opts$birth_weight_to,
    gestational_age_from          = opts$gestational_age_from,
    gestational_age_to            = opts$gestational_age_to,
    include_ineligible_patients   = opts$include_ineligible_patients)
  in_part <- function(findings)
    findings[findings$patient_key %in% kept$patient_key, ]
  v <- in_part(x$validationResults)
  warned <- v$rule_id %in% .warning_rule_ids()
  .validation_summary(
    v[!warned, ], in_part(x$validationExempted), v[warned, ],
    patient_rules = setdiff(validation_rule_ids(), .infection_removal_rules))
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
    missing <- c(missing, c("validationExempted", "editionClassValues")[
      !c(kept("validationExempted",
              c("rule_id", "patient_key", "enrollment_key", "event_key")),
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
