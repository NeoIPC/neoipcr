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

# Whether a dataset is the unwithheld twin's: `calculate_unwithheld_reference_data()`
# stamps `metadata$edition_withholding` "unwithheld", and the stamp survives
# serialization, so the mark tells an audit file from a published one wherever
# the dataset stands.
.is_unwithheld_reference <- function(x) {
  identical(x$metadata$edition_withholding, "unwithheld")
}

# The publishing routes refuse a dataset marked unwithheld: it holds the cells
# its published edition would withhold, so a report reading it as its reference,
# or a benchmark joining it, would print those cells. `write_json()` is not such
# a route and writes the dataset on purpose, since the audit of a published
# edition works from its file.
.assert_publishable_reference <- function(x, call = rlang::caller_env()) {
  if (!.is_unwithheld_reference(x))
    return(invisible(TRUE))
  rlang::abort(
    c(gettext("This reference dataset is unwithheld: its metadata names its edition withholding \"unwithheld\"."),
      "i" = gettext("It holds the cells a published edition withholds. Calculate the reference a report or a benchmark reads with `calculate_reference_data()`; `calculate_unwithheld_reference_data()` exists for the audit, which reads its datasets directly.")),
    class = "neoipcr_unwithheld_reference", call = call)
}

check_neoipcr_rep_ds <- function(x, require_scalar = TRUE, allow_null = FALSE) {
  if (!missing(x)) {
    if (require_scalar && is_scalar_neoipcr_rep_ds(x)) {
      .assert_publishable_reference(x)
      .assert_withheld_cells_blank(x)
      return(invisible(NULL))
    }
    if (is_neoipcr_rep_ds(x)) {
      .assert_publishable_reference(x)
      .assert_withheld_cells_blank(x)
      return(invisible(NULL))
    }
    if (allow_null && is_null(x)) return(invisible(NULL))
  }
  stop_input_type(x, "a neoipcr_rep_ds object")
}

check_neoipcr_ds_or_rep_ds <- function(x, require_scalar = TRUE, allow_null = FALSE) {
  if (!missing(x)) {
    if (require_scalar && (is_scalar_neoipcr_ds(x) || is_scalar_neoipcr_rep_ds(x))) {
      .assert_publishable_reference(x)
      return(invisible(NULL))
    }
    if (is_neoipcr_ds(x) || is_neoipcr_rep_ds(x)) {
      .assert_publishable_reference(x)
      return(invisible(NULL))
    }
    if (allow_null && is_null(x)) return(invisible(NULL))
  }
  stop_input_type(x, "a neoipcr_ds or a neoipcr_rep_ds object")
}

check_neoipcr_ref_ds <- function(x, require_scalar = TRUE, allow_null = FALSE) {
  if (!missing(x)) {
    if (require_scalar && is_scalar_neoipcr_ref_ds(x)) {
      .assert_publishable_reference(x)
      return(invisible(NULL))
    }
    if (is_neoipcr_ref_ds(x)) {
      .assert_publishable_reference(x)
      return(invisible(NULL))
    }
    if (allow_null && is_null(x)) return(invisible(NULL))
  }
  stop_input_type(x, "a neoipcr_ref_ds object")
}

check_neoipcr_ds_or_ref_ds <- function(x, require_scalar = TRUE, allow_null = FALSE) {
  if (!missing(x)) {
    if (require_scalar && (is_scalar_neoipcr_ds(x) || is_scalar_neoipcr_ref_ds(x))) {
      .assert_publishable_reference(x)
      return(invisible(NULL))
    }
    if (is_neoipcr_ds(x) || is_neoipcr_ref_ds(x)) {
      .assert_publishable_reference(x)
      return(invisible(NULL))
    }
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

# A cancelled stay and a deleted record are one defect for a calculation: each
# stands in no numerator and no denominator, and the calculations do not single
# them out — they take the dataset as they find it.
# `filter_for_calculation()` removes them and the records keyed to them,
# leaving a dataset these functions accept. So every rate calculation refuses a
# dataset that still carries a cancelled stay or a deleted record rather than
# divide a numerator that counts it by a denominator that leaves it out
# (§13.10.1). The check reads the data, not the options alone:
#   1. an enrolment table carrying a cancelled row, or a patient, enrolment, or
#      event table carrying a deleted row;
#   2. a dataset whose options call for the enrolments' `status` column (an
#      incomplete-enrolment request naming the open stays, or cancelled stays
#      kept) yet whose enrolments carry no such column, or say it kept deleted
#      records yet whose patients, enrolments, or events carry no `deleted`
#      column, in either case unable to tell the two apart. A table the import
#      left with no records is not judged: it has none whose cancellation or
#      deletion could go untold.
# The two requests that call for the `status` column — an incomplete-enrolment
# request naming the open stays, and `include_cancelled_enrollments` — are the
# same the schema uses to add it (schema-enrollments.R). A current import that
# asked for either carries the column, so this branch never falsely refuses it:
# with `include_cancelled_enrollments` unset the return-side filter has already
# dropped every cancelled stay and the column lets the check confirm it, and with
# it set the column tells a cancelled stay from a completed one directly (case 1).
# A dataset that asked for the open or cancelled stays yet carries no such column
# is one a build predating that rule serialized, and it is that dataset case 2
# refuses. A dataset that asked for neither carries no `status` column but
# can hold no cancelled stay, so it is outside case 2. Likewise a dataset that did
# not ask for deleted records is not case 2 for a deletion: the Tracker request
# sends `includeDeleted = .fold_identifier_lower(include_deleted)`, an
# explicit `false` by default, which makes DHIS2 return only live records,
# so such a dataset carries neither a deleted record nor the `deleted` column
# that would flag one.
# NEOIPC-PERMANENT(cancelled-stay-legacy-serialized-dataset): a dataset
# serialized by a build predating case 2 outlives every deployment, so this
# branch is never removed; without it that dataset would be calculated as though
# it held no cancelled stay. The remedy is a re-import, which is why the refusal
# names `filter_for_calculation()` only for the dataset that can use it.
.assert_fit_for_calculation <- function(x,
                                            fn_name = "calculate_reference_data",
                                            call = rlang::caller_env()) {
  check_neoipcr_ds(x)
  opts <- x$metadata$dataset_options
  has_cancelled <-
    "status" %in% names(x$enrollments) &&
    any(.with_status(x$enrollments, .enrollment_status_levels)$status == "CANCELLED",
        na.rm = TRUE)
  has_deleted <-
    .any_deleted(x$patients) ||
    .any_deleted(x$enrollments) ||
    .any_deleted(x$events)
  # Case 2 judges only a table that holds records. An entity the import left at
  # "no" holds none, so there is no cancellation or deletion its absent flag
  # column could tell apart, and its empty table must not refuse the dataset. A
  # table that does hold records but cannot carry the flag — the pseudonymized
  # tier, below the full one that adds the `deleted` column — is still judged.
  cannot_tell_cancelled <-
    !has_cancelled &&
    nrow(x$enrollments) > 0 &&
    ("enrollments" %in% opts$include_incomplete ||
       isTRUE(opts$include_cancelled_enrollments)) &&
    !"status" %in% names(x$enrollments)
  # The schema carries a `deleted` column only on a table whose entity stands at
  # the full tier with `include_deleted` set; when the options say the import kept
  # deleted records yet a table that holds records has no such column, that table
  # cannot tell a deleted record from a live one.
  cannot_tell_deleted <-
    !has_deleted &&
    isTRUE(opts$include_deleted) &&
    any(
      nrow(x$patients) > 0 && !"deleted" %in% names(x$patients),
      nrow(x$enrollments) > 0 && !"deleted" %in% names(x$enrollments),
      nrow(x$events) > 0 && !"deleted" %in% names(x$events))
  if (has_cancelled || has_deleted ||
      cannot_tell_cancelled || cannot_tell_deleted) {
    hints <- c(
      "i" = gettext(
        "It holds a cancelled stay or a deleted record, or cannot tell them apart."),
      if (has_cancelled || has_deleted)
        c("i" = gettextf("Drop them with %s first.",
                         "`filter_for_calculation()`")))
    # A kept cancelled stay, a deleted record, and a table that cannot tell a deleted
    # record apart are cleared by a re-import with the two keeping options unset. An
    # earlier build's status-less enrolments asked to keep incomplete or cancelled
    # stays and cannot tell a cancelled one; there the caller already left those two
    # unset, so naming them points at no option they set, and a re-import under either
    # clears the shape only because this build's enrolments carry `status`. That shape
    # therefore gets a hint of its own, naming the import and the column it now brings.
    reimport <- c(
      if (cannot_tell_cancelled)
        c("i" = gettextf(
          "Re-import via %s: a current import carries a %s column whenever it keeps incomplete or cancelled enrolments, which tells a cancelled stay from a completed one.",
          "`import_dhis2(dhis2_dataset_options(...))`", "`status`")),
      if (has_cancelled || has_deleted || cannot_tell_deleted)
        c("i" = gettextf(
          "Re-import via %s with %s and %s unset.",
          "`import_dhis2(dhis2_dataset_options(...))`",
          "`include_cancelled_enrollments`", "`include_deleted`")))
    rlang::abort(
      c(
        c(gettextf(
          "`%s()` needs an import with no cancelled stays and no deleted records.",
          fn_name), hints),
        reimport),
      class = "neoipcr_unmet_import_options", call = call)
  }
  # A patient with no stay stands in no numerator and no denominator, yet the
  # department's birth-weight and gestational-age case-mix figures count it, so
  # those figures and the stay-based ones disagree over the cohort. The import
  # keeps such a patient for the Validation Report (rule 1 flags it), not for
  # the figures; `filter_for_calculation()` drops them. The check reads the
  # data, not the options: a patient key the enrolments do not carry tells the
  # patient, and refuses it whatever the options say — a dataset the filter
  # pruned passes with the option still recorded. Where the options say the
  # import kept such patients but the tables lost the link that would tell
  # them, the dataset is refused as unable to tell, as case 2 does for a
  # missing `status` or `deleted` column; the remedy there is a re-import
  # without the option, since no drop can find what the data cannot tell. A
  # `patients` table the import left with no records is not judged; an empty
  # enrolments table that carries the link tells no stay and refuses every
  # patient with it, which `filter_for_calculation()` answers in full.
  has_unenrolled <-
    nrow(x$patients) > 0 &&
    "patient_key" %in% names(x$patients) &&
    "patient_key" %in% names(x$enrollments) &&
    any(!x$patients$patient_key %in% x$enrollments$patient_key)
  cannot_tell_unenrolled <-
    !has_unenrolled &&
    nrow(x$patients) > 0 &&
    isTRUE(opts$include_unenrolled_patients) &&
    !("patient_key" %in% names(x$patients) &&
      "patient_key" %in% names(x$enrollments))
  if (has_unenrolled || cannot_tell_unenrolled) {
    hints <- c(
      "i" = gettext(
        "It holds a patient with no stay, or cannot tell which patients have none."),
      "i" = gettext(
        "The import keeps such patients for the Validation Report, not for the figures."),
      if (has_unenrolled)
        c("i" = gettextf("Drop them with %s first.",
                         "`filter_for_calculation()`")))
    rlang::abort(
      c(
        c(gettextf(
          "`%s()` needs an import where every patient has a stay.",
          fn_name), hints),
        "i" = gettextf(
          "Re-import via %s with %s unset.",
          "`import_dhis2(dhis2_dataset_options(...))`",
          "`include_unenrolled_patients`")),
      class = "neoipcr_unmet_import_options", call = call)
  }
  invisible(NULL)
}

# Whether a table's `deleted` column flags any row. A table imported without the
# column carries no deleted record.
.any_deleted <- function(df)
  "deleted" %in% names(df) && any(df$deleted %in% TRUE)

# Option values as `assert_options_for()` shows them: a string in double
# quotes, any other value as code, so that the flag `TRUE` does not read as
# the string "TRUE".
.shown_option_values <- function(values)
  if (is.character(values)) paste0('"', values, '"') else paste0("`", values, "`")

# Assert that a reference dataset spans the whole clinical range, which the
# department calculation needs from its `ref` argument.
#
# §13.1.4 item 4 gives a department's figure the design effect the reference
# stores for the row over its whole range. A reference whose import bounds birth
# weight or gestational age stores none, so a department's figures would silently
# take what they take without a reference; one that an earlier build stored can
# hold the surgical site infection rate's over the bounded population, which
# would move an interval to the wrong effect. Refuse it, naming each option that
# bounds it and the unbounded re-import that clears it. A `NULL` reference is the
# no-reference path and passes. The refusal has the class
# `neoipcr_ref_not_whole_range`.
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
      "i" = gettext("A department's figures take the design effects that the reference stores over all its patients, which a reference over a birth-weight class or a gestational-age range does not store."),
      "i" = gettextf("Re-import via %s without the birth-weight or gestational-age bounds, then recalculate the reference.",
                     "`import_dhis2(dhis2_dataset_options(...))`")),
    class = "neoipcr_ref_not_whole_range")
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

# Case folding for identifiers: a plain table over the ASCII letters, which no
# locale changes. Base tolower() and toupper() follow the session's locale,
# whose Turkish rules fold "i" to "İ" and "I" to "ı" — observed under
# tr_TR.UTF-8 — while every identifier neoipcr compares is ASCII, so the table
# answers the same under any setting.
.fold_identifier_lower <- function(x)
  chartr("ABCDEFGHIJKLMNOPQRSTUVWXYZ", "abcdefghijklmnopqrstuvwxyz", x)

.fold_identifier_upper <- function(x)
  chartr("abcdefghijklmnopqrstuvwxyz", "ABCDEFGHIJKLMNOPQRSTUVWXYZ", x)
