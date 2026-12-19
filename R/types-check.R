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
#       include_event      = c("pseudo", "full")
#     ), fn_name = "calculate_department_data")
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

# Option values as `assert_options_for()` shows them: a string in double
# quotes, any other value as code, so that the flag `TRUE` does not read as
# the string "TRUE".
.shown_option_values <- function(values)
  if (is.character(values)) paste0('"', values, '"') else paste0("`", values, "`")

# Assert that a dataset carries the patient columns `get_risk_time()` needs to
# bin the newborn and preterm denominators: `birth_weight` and
# `total_gestation_days`. These are not read at the pseudonymized tier on their
# own: there they are opt-in through `patient_columns`, so a pseudonymized
# import carries them only when its `patient_columns` name them. Where they are
# absent, `get_risk_time()` refuses with the class
# `neoipcr_unmet_import_options` and names the re-import that selects them,
# rather than failing deep inside the join. `fn_name` names the caller in the
# message, as above.
assert_eligibility_columns <- function(x, fn_name) {
  needed <- c("birth_weight", "total_gestation_days")
  absent <- needed[!needed %in% names(x$patients)]
  if (length(absent) == 0L) return(invisible(x))
  rlang::abort(
    c(
      gettextf("%s() needs the patients' %s.", fn_name,
               paste0("`", needed, "`", collapse = "` and `")),
      "x" = gettextf("Its patients table lacks %s.",
                     paste0("`", absent, "`", collapse = ", ")),
      "i" = gettextf("Re-import via %s selecting these in %s (the total gestation days come from `gestational_age`).",
                     "`import_dhis2(dhis2_dataset_options(...))`",
                     "`patient_columns`")),
    class = "neoipcr_unmet_import_options")
}

# Assert that a dataset imported at the event tier carries the
# hierarchy pair wherever the schema materializes it: `event_hierarchy_col()`
# (R/schema-events.R) keeps the `event_` and the `enrollment_` leg of an
# organisation-unit level with the level's own tier non-"no", so this check
# reads the dataset's tiers before demanding the legs, and an options block
# that cannot be read is refused rather than taken for consent. It demands
# the pair wherever the events table exists — at the pseudonymized and the full
# tier alike, since the table carries both legs at either — and inspects no legs
# where the events tier is "no". A dataset
# stored before the pair existed otherwise dies deep in the
# calculations, or — for the tables that happen not to read the legs
# on their path — builds as-is over the pre-pair keys, so every
# calculation entry refuses it uniformly and names the re-import that
# replaces it, as `assert_validation_summary()` does for its slot.
#
# NEOIPC-PERMANENT(dataset-format): never retire this refusal. A
# stored file outlives the code that wrote it, so the calculations
# cannot assume every dataset on disk carries the pair.
assert_hierarchy_pair <- function(x, fn_name) {
  opts <- x$metadata$dataset_options
  header <- gettextf("%s() needs a dataset imported by this version of neoipcr.",
                     fn_name)
  fix <- gettextf("Import the dataset again with this version of neoipcr; see %s.",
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

  # Where the events tier is "no" there is no events table to inspect. At
  # both the pseudonymized and the full tier the table carries the pair
  # wherever a level's own tier is non-"no", so the legs are demanded at each;
  # a dataset written before the pair existed is refused at either tier rather
  # than crashing in the calculations.
  if (identical(read_tier("include_event"), "no"))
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
      "i" = gettextf("Import the dataset again with this version of neoipcr; see %s.",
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
