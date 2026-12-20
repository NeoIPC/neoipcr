is_neoipcr_ds <- function(x) inherits(x, "neoipcr_ds")
is_scalar_neoipcr_ds <- function(x) inherits(x, "neoipcr_ds") && rlang::is_scalar_list(x)
is_neoipcr_dhis2_conopt <- function(x) inherits(x, "neoipcr_dhis2_conopt")
is_scalar_neoipcr_dhis2_conopt <- function(x) inherits(x, "neoipcr_dhis2_conopt") && rlang::is_scalar_list(x)
is_neoipcr_dhis2_dsopt <- function(x) inherits(x, "neoipcr_dhis2_dsopt")
is_scalar_neoipcr_dhis2_dsopt <- function(x) inherits(x, "neoipcr_dhis2_dsopt") && rlang::is_scalar_list(x)
is_neoipcr_rep_ds <- function(x) inherits(x, "neoipcr_rep_ds")
is_scalar_neoipcr_rep_ds <- function(x) inherits(x, "neoipcr_rep_ds") && rlang::is_scalar_list(x)
is_neoipcr_ref_ds <- function(x) inherits(x, "neoipcr_ref_ds")
is_scalar_neoipcr_ref_ds <- function(x) inherits(x, "neoipcr_ref_ds") && rlang::is_scalar_list(x)
is_neoipcr_bnch_ds <- function(x) inherits(x, "neoipcr_bnch_ds")
is_scalar_neoipcr_bnch_ds <- function(x) inherits(x, "neoipcr_bnch_ds") && rlang::is_scalar_list(x)

check_neoipcr_ds <- function(x, require_scalar = TRUE, allow_null = FALSE) {
  if (!missing(x)) {
    if (require_scalar && is_scalar_neoipcr_ds(x)) return(invisible(NULL))
    if (is_neoipcr_ds(x)) return(invisible(NULL))
    if (allow_null && is_null(x)) return(invisible(NULL))
  }
  stop_input_type(x, "a neoipcr_ds object")
}

check_neoipcr_dhis2_conopt <- function(x, require_scalar = TRUE, allow_null = FALSE) {
  if (!missing(x)) {
    if (require_scalar && is_scalar_neoipcr_dhis2_conopt(x)) return(invisible(NULL))
    if (is_neoipcr_dhis2_conopt(x)) return(invisible(NULL))
    if (allow_null && is_null(x)) return(invisible(NULL))
  }
  stop_input_type(x, "a neoipcr_dhis2_conopt object")
}

check_neoipcr_dhis2_dsopt <- function(x, require_scalar = TRUE, allow_null = FALSE) {
  if (!missing(x)) {
    if (require_scalar && is_scalar_neoipcr_dhis2_dsopt(x)) return(invisible(NULL))
    if (is_neoipcr_dhis2_dsopt(x)) return(invisible(NULL))
    if (allow_null && is_null(x)) return(invisible(NULL))
  }
  stop_input_type(x, "a neoipcr_dhis2_dsopt object")
}

check_neoipcr_rep_ds <- function(x, require_scalar = TRUE, allow_null = FALSE) {
  if (!missing(x)) {
    if (require_scalar && is_scalar_neoipcr_rep_ds(x)) {
      .assert_withheld_cells_blank(x)
      return(invisible(NULL))
    }
    if (is_neoipcr_rep_ds(x)) {
      .assert_withheld_cells_blank(x)
      return(invisible(NULL))
    }
    if (allow_null && is_null(x)) return(invisible(NULL))
  }
  stop_input_type(x, "a neoipcr_rep_ds object")
}

check_neoipcr_ds_or_rep_ds <- function(x, require_scalar = TRUE, allow_null = FALSE) {
  if (!missing(x)) {
    if (require_scalar && (is_scalar_neoipcr_ds(x) || is_scalar_neoipcr_rep_ds(x))) return(invisible(NULL))
    if (is_neoipcr_ds(x) || is_neoipcr_rep_ds(x)) return(invisible(NULL))
    if (allow_null && is_null(x)) return(invisible(NULL))
  }
  stop_input_type(x, "a neoipcr_ds or a neoipcr_rep_ds object")
}

check_neoipcr_ref_ds <- function(x, require_scalar = TRUE, allow_null = FALSE) {
  if (!missing(x)) {
    if (require_scalar && is_scalar_neoipcr_ref_ds(x)) return(invisible(NULL))
    if (is_neoipcr_ref_ds(x)) return(invisible(NULL))
    if (allow_null && is_null(x)) return(invisible(NULL))
  }
  stop_input_type(x, "a neoipcr_ref_ds object")
}

check_neoipcr_ds_or_ref_ds <- function(x, require_scalar = TRUE, allow_null = FALSE) {
  if (!missing(x)) {
    if (require_scalar && (is_scalar_neoipcr_ds(x) || is_scalar_neoipcr_ref_ds(x))) return(invisible(NULL))
    if (is_neoipcr_ds(x) || is_neoipcr_ref_ds(x)) return(invisible(NULL))
    if (allow_null && is_null(x)) return(invisible(NULL))
  }
  stop_input_type(x, "a neoipcr_ds or a neoipcr_ref_ds object")
}

check_neoipcr_bnch_ds <- function(x, require_scalar = TRUE, allow_null = FALSE) {
  if (!missing(x)) {
    if (require_scalar && is_scalar_neoipcr_bnch_ds(x)) return(invisible(NULL))
    if (is_neoipcr_bnch_ds(x)) return(invisible(NULL))
    if (allow_null && is_null(x)) return(invisible(NULL))
  }
  stop_input_type(x, "a neoipcr_bnch_ds object")
}

# Assert that the `dhis2_dataset_options` attached to a `neoipcr_ds`
# satisfies an exported function's implicit requirements.
#
# The three-valued gates (`include_patient` / `include_enrollment` /
# `include_event`, plus the pre-existing `include_country` /
# `include_hospital` / `include_department` / `include_world_bank_class`
# / `include_user`) let consumers opt out at any level of the hierarchy
# or link chain. Calc / table / benchmark functions typically need
# several of these non-`"no"` to build their denominators and joins.
# Before this helper a mis-configured import surfaced as a deep
# pipeline crash; this one aborts early with an actionable message
# that names every unmet requirement and tells the caller which option
# to change.
#
# `required` is a named list: names are option names on
# `dhis2_dataset_options()`; values are the accepted option values
# (the check is `actual %in% value`). Use `c("pseudo", "full")` for a
# non-`"no"` requirement on a three-valued gate, `TRUE` for a boolean
# opt-in flag, character vectors for `include_dhis2_ids` memberships.
# `reasons` names, for an option of `required`, why the function needs it:
# the refusal shows it beneath that option when the option is unmet. The
# refusal has the class `neoipcr_unmet_import_options`.
#
# Example usage in an exported function:
#
#   calculate_department_data <- function(x, use_cache = TRUE) {
#     check_neoipcr_ds(x)
#     assert_options_for(x, required = list(
#       include_department = c("pseudo", "full"),
#       include_patient    = c("pseudo", "full"),
#       include_enrollment = c("pseudo", "full"),
#       include_event      = "full"
#     ), reasons = calculation_option_reasons(),
#     fn_name = "calculate_department_data")
#     ...
#   }
assert_options_for <- function(x, required, fn_name, reasons = list()) {
  opts <- x$metadata$dataset_options
  if (is.null(opts))
    rlang::abort(c(
      gettextf("%s() requires a %s with import options attached.",
               fn_name, "neoipcr_ds"),
      "i" = gettextf("The dataset must have been imported via %s.",
                     "`import_dhis2()`"),
      "x" = gettextf("%s is %s.", "`x$metadata$dataset_options`", "`NULL`")))

  violations <- character()
  for (opt_name in names(required)) {
    accepted <- required[[opt_name]]
    actual   <- opts[[opt_name]]
    ok <- !is.null(actual) && all(actual %in% accepted)
    if (!ok) {
      shown_actual <- if (is.null(actual)) "NULL" else
        paste(.shown_option_values(actual), collapse = ", ")
      shown_accepted <- paste(.shown_option_values(accepted), collapse = " / ")
      violations <- c(
        violations,
        "x" = gettextf("`%s` is %s; need one of %s.",
                       opt_name, shown_actual, shown_accepted))
      if (!is.null(reasons[[opt_name]]))
        violations <- c(violations, "i" = reasons[[opt_name]])
    }
  }

  if (length(violations) == 0L) return(invisible(NULL))

  rlang::abort(
    c(
      gettextf("%s() requires specific import options.", fn_name),
      violations,
      "i" = gettextf("Re-import via %s with the required options set.",
                     "`import_dhis2(dhis2_dataset_options(...))`")),
    class = "neoipcr_unmet_import_options")
}

# Why the calculation functions need the import options they need, for the
# `reasons` of `assert_options_for()`.
calculation_option_reasons <- function()
  list(include_event = gettextf(
    "The infectious-agent figures read each finding's %s, which the findings carry under %s only: a rare infectious agent can single out a patient in a pseudonymized dataset, so the %s tier leaves it out.",
    "`pathogen_key`", "`include_event = \"full\"`", "\"pseudo\""))

# Option values as `assert_options_for()` shows them: a string in double
# quotes, any other value as code, so that the flag `TRUE` does not read as
# the string "TRUE".
.shown_option_values <- function(values)
  if (is.character(values)) paste0('"', values, '"') else paste0("`", values, "`")

# Assert that a reference dataset spans the whole clinical range, which the
# department edition of the surgical site infection rate table needs from its
# `ref` argument.
#
# §13.1.4 item 4 widens a department row's interval to the design effect the
# reference stores for that row over its whole range, and a birth-weight
# class's effect only where the reference stores it as that class's own
# fallback. A reference whose import bounds birth weight or gestational age
# stores its design effect over that bounded population alone, so its number is
# not the whole-range effect the ladder reads, and feeding it in moves the
# department's interval to the wrong effect without an error. Refuse it, naming
# each option that bounds it and the unbounded re-import that clears it. A
# `NULL` reference is the no-reference path and passes. The refusal has the
# class `neoipcr_ref_not_whole_range`.
assert_whole_range_reference <- function(ref, fn_name) {
  if (rlang::is_null(ref)) return(invisible(NULL))
  opts <- ref$metadata$dataset_options
  bounds <- c("birth_weight_from", "birth_weight_to",
              "gestational_age_from", "gestational_age_to")
  bounded <- bounds[!vapply(opts[bounds], rlang::is_null, logical(1))]
  if (length(bounded) == 0L) return(invisible(NULL))

  violations <- character()
  for (opt_name in bounded)
    violations <- c(
      violations,
      "x" = gettextf("`%s` is %s.", opt_name, .shown_option_values(opts[[opt_name]])))

  rlang::abort(
    c(
      gettextf("%s() needs a reference dataset over the whole range.", fn_name),
      violations,
      "i" = gettext("The surgical site infection table widens a department's row to the design effect the reference stores for that row over its whole range, which a reference over a birth-weight class or a gestational-age range does not store."),
      "i" = gettextf("Re-import via %s without the birth-weight or gestational-age bounds, then recalculate the reference.",
                     "`import_dhis2(dhis2_dataset_options(...))`")),
    class = "neoipcr_ref_not_whole_range")
}

# Assert that a dataset's events table carries the hierarchy pair
# wherever the current schema materializes it: `event_hierarchy_col()`
# (R/schema-events.R) keeps the `event_` and the `enrollment_` leg of
# an organisation-unit level only under `include_event = "full"` with
# the level's own tier non-"no", so the dataset's tiers are read here
# before the legs are demanded, and an options block that cannot be
# read is refused rather than taken for consent. Below the full event
# tier the legs' absence is the shape of a current import. A dataset
# stored before the pair existed otherwise dies deep in the
# calculations, or — for the tables that happen not to read the legs
# on their path — builds as-is over the pre-pair keys, so every entry
# that would recompute refuses it and names the re-import recomputation
# needs; `assert_validation_summary()` states the same remedy in the
# same sentence for its slot.
#
# NEOIPC-PERMANENT(dataset-format): never retire this refusal. A
# stored file outlives the code that wrote it, so the calculations
# cannot assume every dataset on disk carries the pair.
assert_hierarchy_pair <- function(x, fn_name) {
  opts <- x$metadata$dataset_options
  header <- gettextf("%s() needs a dataset imported by this version of neoipcr.",
                     fn_name)
  fix <- gettextf("A raw dataset stored by an older neoipcr cannot be recalculated; it must be imported again from a live instance with this version of neoipcr; see %s.",
                  "`?import_dhis2`")
  refuse <- function(...)
    rlang::abort(c(header, ..., "i" = fix),
                 class = "neoipcr_missing_hierarchy_pair")

  if (is.null(opts))
    refuse("x" = gettextf("%s is %s; its import tiers cannot be read.",
                          "`x$metadata$dataset_options`", "`NULL`"))

  read_tier <- function(name) {
    value <- opts[[name]]
    tiers <- c("no", "pseudo", "full")
    if (is.character(value) && length(value) == 1L && value %in% tiers)
      return(value)
    shown <- if (is.null(value)) "`NULL`" else
      paste0("`", as.character(value), "`")
    refuse("x" = gettextf("`%s` is %s; need one of %s.", name, shown,
                          paste0("\"", tiers, "\"", collapse = ", ")))
  }

  # Below this tier the schema leaves the legs off the events table,
  # so demanding them there would refuse a current import.
  if (!identical(read_tier("include_event"), "full"))
    return(invisible(x))

  absent <- character()
  for (key in .hierarchy_key_names) {
    if (identical(read_tier(.hierarchy_key_opts[[key]]), "no")) next
    legs <- paste0(c("event_", "enrollment_"), key)
    absent <- c(absent, legs[!legs %in% names(x$events)])
  }
  if (length(absent) == 0L) return(invisible(x))
  refuse(
    "x" = gettextf("Its events table lacks %s.",
                   paste0("`", absent, "`", collapse = ", ")),
    "i" = gettext("The plain hierarchy keys of an older neoipcr cannot supply the pair."))
}

# Assert that a dataset carries its validation summary. A calculated dataset
# documents `validationSummary` as the summary of the dataset it was built
# from; a dataset saved before the slot existed has none, and the
# calculation refuses it rather than emitting `NULL` where a summary is
# promised. `fn_name` names the caller in the message, as above.
assert_validation_summary <- function(x, fn_name) {
  if (is.null(x$validationSummary))
    rlang::abort(c(
      gettextf("%s() needs a dataset that carries its validation summary.", fn_name),
      "x" = gettextf("%s is %s.", "`x$validationSummary`", "`NULL`"),
      "i" = gettextf("A raw dataset stored by an older neoipcr cannot be recalculated; it must be imported again from a live instance with this version of neoipcr; see %s.",
                     "`?import_dhis2`")))
  invisible(x)
}

# Assert that a dataset's reconciliation summary, where it has one, is the
# slot the import writes: its schema's columns, or 0×0 where the import
# reconciled nothing. `fn_name` names the caller in the message, as above.
#
# NEOIPC-PERMANENT(dataset-format): never refuse a dataset without the slot.
# A raw dataset is kept as a backup, and one written before the slot existed
# carries none; a file on disk outlives the code that wrote it, so no
# condition retires this, and the calculation carries `NULL` for it.
assert_reconciliation_summary <- function(x, fn_name) {
  summary <- x$reconciliationSummary
  if (is.null(summary))
    return(invisible(x))
  declared <- purrr::map_chr(reconciliationSummary_cols, "name")
  if (!is.data.frame(summary) ||
      !(ncol(summary) == 0L || identical(names(summary), declared)))
    rlang::abort(c(
      gettextf("%s() needs a dataset whose reconciliation summary is the one an import writes.", fn_name),
      "x" = if (!is.data.frame(summary))
        gettextf("%s is not a data frame.", "`x$reconciliationSummary`")
      else if (ncol(summary) == 1L)
        gettextf("%s has the column %s.", "`x$reconciliationSummary`", paste0("`", names(summary), "`"))
      else
        gettextf("%s has the columns %s.", "`x$reconciliationSummary`",
                 paste0("`", names(summary), "`", collapse = ", ")),
      "i" = gettextf(
        "An import writes %s, or no column where it reconciled nothing; see %s.",
        paste0("`", declared, "`", collapse = ", "), "`?import_dhis2`")),
      class = "neoipcr_malformed_reconciliation_summary")
  invisible(x)
}

# Assert the department precondition of the reference edition of the SSI rate
# table (§13.10.4): the minimum cell judges every cell by department, so the
# build refuses a dataset with counted procedures on stays that carry no
# department rather than leave their cells undecided — it refuses where its
# decision grid first holds such rows, before the decision reads it, and
# names the mapping that closes the gap. `n_unmapped` counts the grid rows of
# stays with no department. The refusal has the class
# `neoipcr_unmapped_departments`.
assert_ssi_departments <- function(n_unmapped) {
  if (n_unmapped == 0L) return(invisible(NULL))
  rlang::abort(
    c(
      gettext("The reference SSI rate table needs every counted procedure's stay to carry a department."),
      "x" = gettext("The dataset counts procedures whose stay carries no department."),
      "i" = gettext("The stay's department comes from its organisation unit: import that unit among the imported departments or map it to a department, and recalculate the dataset.")),
    class = "neoipcr_unmapped_departments")
}
