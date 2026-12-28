#' Assert data-protection invariants on a neoipcr dataset.
#'
#' @description
#' Runs last in the `import_dhis2()` pipeline. Under the schema contract
#' the readers own every tibble's shape, so this function's job is to
#' **assert invariants** -- not to scrub columns.
#'
#' Scope is currently narrow: eight invariant families are asserted here
#' as a final net.
#'
#' 1. **Hierarchy keys** under `include_<level> == "no"` -- the key
#'    (`department_key`, `hospital_key`, `country_key`,
#'    `world_bank_class_key`) must be absent from every fact tibble and
#'    from adjacent metadata tibbles that pre-join it.
#' 2. **Companion columns** on metadata tibbles -- `createdBy`,
#'    `updatedBy`, `createdAt`, `updatedAt` are reserved for
#'    partner-site-entered entities and must never appear on metadata
#'    tibbles curated by NeoIPC.
#' 3. **Org-unit attribute values** -- `departmentAttributeValues` and
#'    `hospitalAttributeValues` must be empty unless the caller opted
#'    into that entity's attributes (`include_custom_attributes`) and the
#'    entity is present, and must never carry an `IsTestunit` row (that
#'    flag is folded into `isTest`).
#' 4. **Trials** -- `trials` must be empty unless the caller opted into
#'    trials (`include_trials`), and `departmentTrials` also unless
#'    departments are present.
#' 5. **Slots beside the public tables** -- `validationExempted`,
#'    `validationRemovals`, `editionClassValues`, and `reconciliationLog`, the
#'    content an edition's recount reads from, and `filteredAdmissions`, which
#'    rule 75 reads, must hold no column beyond what the import keeps there:
#'    exempted findings without the value their exception is taken on, two
#'    numbers for each patient of whom the pass took a record out, class
#'    values only as the returned patients table carries them, the log
#'    without repaired values or audit fields, and the filtered admissions
#'    as the keys of their events alone.
#' 6. **SSI attribution columns** -- `ssiAttribution` must carry no column
#'    its compiled schema lacks, since a carried row stands on no stay the
#'    dataset holds and no other table's guard reaches it.
#' 7. **What the validation pass read** -- the tables the pass reads at the
#'    full tier (`.pass_wide_tables()`) must carry no column their compiled
#'    schema lacks, and no finding's context a value in a field that holds
#'    such a column (`.withheld_context_fields()`) or an instant, which no
#'    rule compares, since the import narrows both only after the pass.
#' 8. **Test-unit marker** under `include_test_data` -- `patients`,
#'    `enrollments`, and `events` must carry `isTest`, without an `NA` in
#'    it, on every tier that keeps the entity, the pseudonymized one
#'    included: without the marker no caller can tell test-unit records
#'    apart and drop them, and test data stands among the real.
#'
#' Everything else (per-entity id / link / patient narrowing, factor
#' levels, metadata-tibble nulling) is owned by the schemas + readers
#' + `finalize_to_schema()`. A regression in any of those surfaces in
#' the per-schema tests, not here. Tightening this guardian to assert
#' the broader id / link / patient invariants as a final net (and to
#' make the metadata data-protection contract explicit around the
#' `users` PII surface) is tracked as follow-up work.
#'
#' The name change from `apply_data_removal()` (which scrubbed)
#' reflects the semantic shift: this is a guardian, not a remover.
#' Adding a new scrub here should not be necessary -- push the
#' narrowing into the relevant `R/schema-*.R` instead.
#'
#' @param x A `neoipcr_ds` object.
#' @param dataset_options A `dhis2_dataset_options` object.
#' @return `x`, unchanged.
#' @noRd
assert_data_protection <- function(x, dataset_options)
{
  # Fact-table hierarchy keys -- reader-owned via `R/schema-<entity>.R`.
  # When the user opted out of a hierarchy level, the key must be absent
  # from every fact tibble and from adjacent metadata tibbles that carry
  # it as a pre-join. A reader regression that leaks the key surfaces
  # here. Every fact tibble is watched: patients and enrollments carry
  # the plain key, while the events table and its children carry the pair.
  # A child holds a leg only where the events schema omits it, so the pair
  # travels on the events table at every tier that keeps it -- and a
  # populated child under a closed level is a reader regression too.
  fact_tables <- .hierarchy_fact_tables

  .assert_hierarchy_key_absent(x, dataset_options,
    opts_key         = "include_department",
    col_name         = "department_key",
    fact_targets     = fact_tables,
    metadata_targets = character())

  .assert_hierarchy_key_absent(x, dataset_options,
    opts_key         = "include_hospital",
    col_name         = "hospital_key",
    fact_targets     = fact_tables,
    metadata_targets = c("departments"))

  .assert_hierarchy_key_absent(x, dataset_options,
    opts_key         = "include_country",
    col_name         = "country_key",
    fact_targets     = fact_tables,
    metadata_targets = c("hospitals", "departments"))

  .assert_hierarchy_key_absent(x, dataset_options,
    opts_key         = "include_world_bank_class",
    col_name         = "world_bank_class_key",
    fact_targets     = fact_tables,
    metadata_targets = c("countries", "hospitals", "departments"))

  # There is no `eventDetails` sidecar to scrub: the tibble was merged
  # into `events`, and the `event` id on events itself is schema-gated
  # via `events_cols`.

  # Metadata tibbles are curated by the NeoIPC team, not by partner-site
  # data entry, so they must never carry per-row author/timestamp
  # companion columns. An accidental reader regression that leaks these
  # surfaces loudly here.
  .assert_metadata_companion_cols_absent(x)

  # Org-unit attribute values are an explicit opt-in per entity and can
  # carry personal data (a site's contact person), so a populated table
  # without the opt-in -- or for an entity the caller excluded -- is a
  # leak. `IsTestunit` is folded into `isTest` by the orchestrator and
  # must never surface as a value row.
  .assert_attribute_values_absent(x, dataset_options,
    entity   = "departments",
    opts_key = "include_department",
    tbl      = "departmentAttributeValues")
  .assert_attribute_values_absent(x, dataset_options,
    entity   = "hospitals",
    opts_key = "include_hospital",
    tbl      = "hospitalAttributeValues")
  .assert_no_test_unit_attribute_rows(x)

  # A department's trials narrow down which department a pseudonymized key
  # stands for, so they travel only on the caller's explicit opt-in.
  .assert_trials_absent(x, dataset_options)

  # The content an edition's recount reads from beside the public tables
  # is trimmed precisely because the trimmed-away columns are the ones
  # the public tables deliberately lose.
  .assert_kept_slots_trimmed(x)

  # The stored SSI attribution's columns.
  .assert_ssi_attribution_cols(x, dataset_options)

  # The validation pass judges on the full enrolment and event tiers whatever
  # tiers the caller asked for, so an import that failed to narrow what it
  # read would return a pseudonymized dataset with ids, users, instants, or
  # free text in it.
  .assert_pass_read_narrowed(x, dataset_options)

  # `patient_id` is the patient's DHIS2 tracked-entity id, personal data a
  # pseudonymized dataset must never return; the import drops it from the
  # returned dataset and the options refuse selecting it there, and this is
  # the final net for a reader that re-attaches it at the pseudonymized tier.
  .assert_patient_id_absent(x, dataset_options)

  # The test-unit marker, the caller's means of dropping test records at
  # any tier. A reader or schema regression that loses it would leave test
  # data standing among the real, so this is the final net for that too.
  .assert_is_test_present(x, dataset_options)

  x
}

#' Assert that a dataset-options object is fit to leave the package inside a
#' calculated dataset.
#'
#' No element may be a data frame: an exception list carries patient ids and
#' enrolment dates. And unless the caller keeps them, `department_filter` and
#' `trial_filter` may only be absent or the marker
#' `serializable_dataset_options()` writes: reference data must not name the
#' departments that fed its values, and a trial's member departments can be
#' read by every user. The
#' calculation functions run this on the copy they emit, after the markers
#' have been applied, so a new option that carries a data frame surfaces here
#' rather than in a serialized file.
#'
#' @param opts A `dhis2_dataset_options` object as a calculated dataset emits
#'  it.
#' @param allow_department_filter Whether a department or trial filter may be
#'  carried.
#' @return `opts`, invisibly.
#' @noRd
assert_serializable_dataset_options <- function(opts, allow_department_filter)
{
  frames <- names(opts)[vapply(opts, is.data.frame, logical(1))]
  if (length(frames) > 0L)
    rlang::abort(c(
      "A calculated dataset must not carry a data frame in its options.",
      "x" = paste(frames, collapse = ", "),
      "i" = "Replace it with a marker in `serializable_dataset_options()`."),
      .internal = TRUE)

  if (!allow_department_filter) {
    for (filter in c("department_filter", "trial_filter"))
      if (!is.null(opts[[filter]]) && !identical(opts[[filter]], "applied"))
        rlang::abort(c(
          sprintf("Reference data must not carry the `%s` it was built from.", filter),
          "i" = "`serializable_dataset_options()` replaces it with the marker \"applied\"."),
          .internal = TRUE)
  }

  invisible(opts)
}


#' Assert that an org-unit attribute-values table is 0×0 unless the caller
#' opted into that entity's attributes and the entity is present.
#'
#' The contract is the shape, not the row count: a closed gate yields a 0×0
#' tibble (`finalize_to_schema()`), so a table that carries the schema's
#' columns without the opt-in was emitted by a reader that ignored the gate,
#' whether or not any row happens to be in it. Passing an empty
#' schema-shaped table would let exactly that reader go unnoticed until an
#' instance with values hit it.
#'
#' @noRd
.assert_attribute_values_absent <- function(x, opts, entity, opts_key, tbl) {
  t <- x$metadata[[tbl]]
  if (is.null(t) || ncol(t) == 0L)
    return(invisible(NULL))
  if (entity %in% opts$include_custom_attributes && opts[[opts_key]] != "no")
    return(invisible(NULL))

  opted <- if (length(opts$include_custom_attributes) == 0L) "character()"
           else paste0('"', paste(opts$include_custom_attributes, collapse = '", "'), '"')
  rlang::abort(c(
    sprintf("Data-protection violation: `x$metadata$%s` carries columns without the `%s` opt-in (a closed gate yields a 0x0 tibble).",
            tbl, entity),
    "x" = sprintf("`include_custom_attributes` = %s; `%s` = \"%s\".",
                  opted, opts_key, opts[[opts_key]]),
    "i" = paste0("Custom attribute values can carry personal data. Fix the ",
                 "reader that emits them -- this guardian asserts, it does ",
                 "not scrub.")
  ), .internal = TRUE)
}


#' Assert that the trial tables are 0×0 unless their gates are open:
#' `include_trials` for both, and departments present for the link.
#'
#' As with the attribute values, the contract is the shape, not the row
#' count.
#'
#' @noRd
.assert_trials_absent <- function(x, opts) {
  open <- c(
    trials           = opts$include_trials != "no",
    departmentTrials = opts$include_trials != "no" &&
      opts$include_department != "no")
  for (tbl in names(open)) {
    t <- x$metadata[[tbl]]
    if (is.null(t) || ncol(t) == 0L || open[[tbl]])
      next
    rlang::abort(c(
      sprintf("Data-protection violation: `x$metadata$%s` carries columns without the trials opt-in (a closed gate yields a 0x0 tibble).",
              tbl),
      "x" = sprintf("`include_trials` = \"%s\"; `include_department` = \"%s\".",
                    opts$include_trials, opts$include_department),
      "i" = paste0("A department's trials can narrow down which department a ",
                   "pseudonymized key stands for. Fix the reader that emits ",
                   "them -- this guardian asserts, it does not scrub.")
    ), .internal = TRUE)
  }
}


#' Assert that the pseudonymized patient tier returns no `patient_id`.
#'
#' `patient_id` is the patient's DHIS2 tracked-entity id, personal data a
#' pseudonymized dataset must never return. The import drops it from the
#' returned dataset and the options refuse selecting it at the pseudonymized
#' tier; this is the final net so a reader regression that re-attaches it
#' cannot slip past. Only the pseudonymized tier is checked: the full tier
#' carries the id by contract, and the excluded tier's empty patients table is
#' the schema's, one of the broader id invariants this guardian defers.
#'
#' @noRd
.assert_patient_id_absent <- function(x, opts) {
  if (opts$include_patient != "pseudo")
    return(invisible(NULL))
  if (is.null(x$patients) || !("patient_id" %in% names(x$patients)))
    return(invisible(NULL))

  rlang::abort(c(
    "Data-protection violation: `x$patients` carries `patient_id` at the pseudonymized patient tier.",
    "x" = sprintf("`include_patient` = \"%s\".", opts$include_patient),
    "i" = paste0("`patient_id` is the patient's DHIS2 tracked-entity id. ",
                 "Fix the reader that emits it -- this guardian asserts, it ",
                 "does not scrub.")
  ), .internal = TRUE)
}


#' Assert that every fact table kept under `include_test_data` carries
#' `isTest` and holds no NA in it.
#'
#' The test-unit marker names no patient, so the schemas carry it on the
#' patients, enrollments, and events tables at every tier that keeps the
#' entity -- the pseudonymized one included. It is the caller's only means
#' of telling test-unit records apart and dropping them, so a reader or
#' schema regression that loses the column leaves test data standing among
#' the real. The readers derive it as membership of the record's unit in
#' the test-unit ids, which answers TRUE or FALSE for every unit and can
#' never leave an NA. The guard checks the tables that are present; an
#' absent table is a different defect and passes (its comment says why).
#' Reports every affected table in one message.
#'
#' @noRd
.assert_is_test_present <- function(x, opts) {
  if (!isTRUE(opts$include_test_data))
    return(invisible(NULL))

  tiers <- list(patients      = "include_patient",
                enrollments   = "include_enrollment",
                events        = "include_event")
  dropped <- character()
  incomplete <- character()
  for (tbl in names(tiers)) {
    if (identical(opts[[tiers[[tbl]]]], "no"))
      next
    t <- x[[tbl]]
    # An absent table passes: a table that is not there is a different
    # defect than a marker dropped from a table that is, and the marker
    # rides only a table that is there -- the guard checks the marker, not
    # the table's presence.
    if (is.null(t))
      next
    if (!("isTest" %in% names(t)))
      dropped <- c(dropped, paste0("x$", tbl))
    else if (anyNA(t$isTest))
      incomplete <- c(incomplete, paste0("x$", tbl))
  }
  if (length(dropped) == 0L && length(incomplete) == 0L)
    return(invisible(NULL))

  rlang::abort(c(
    "Data-protection violation: `include_test_data` is set but a fact table that keeps its entity lacks the `isTest` marker or holds an NA in it.",
    if (length(dropped) > 0L)
      c("x" = paste("Missing from:", paste(dropped, collapse = ", "))),
    if (length(incomplete) > 0L)
      c("x" = paste("NA in the marker of:", paste(incomplete, collapse = ", "))),
    "i" = paste0("Without the marker, test-unit records cannot be told ",
                 "apart and stand among the real ones. The readers derive ",
                 "it as membership of the record's unit in the test-unit ",
                 "ids, which can never leave an NA. Fix the schema or ",
                 "reader that drops it -- this guardian asserts, it does ",
                 "not scrub.")
  ), .internal = TRUE)
}


#' Assert that no `IsTestunit` row survives in an attribute-values table.
#'
#' @noRd
.assert_no_test_unit_attribute_rows <- function(x) {
  for (tbl in c("departmentAttributeValues", "hospitalAttributeValues")) {
    t <- x$metadata[[tbl]]
    if (is.null(t) || !("attribute_code" %in% names(t)))
      next
    if (any(t$attribute_code == "IsTestunit", na.rm = TRUE))
      rlang::abort(c(
        sprintf("`x$metadata$%s` carries `IsTestunit` rows.", tbl),
        "i" = paste0("The test-unit flag is represented by `isTest`; the ",
                     "orchestrator folds these rows in and drops them.")
      ), .internal = TRUE)
  }
}


#' Assert that a hierarchy key is absent from every relevant tibble
#' under `opts[[opts_key]] == "no"`.
#'
#' Belt-and-suspenders guardian that fires when a reader regression
#' leaks the column the user opted out of. On the events side of the
#' fact chain the level travels as a pair named for the entity that
#' reads the org unit from — `event_<key>` and `enrollment_<key>` —
#' so all three names are checked on the fact tibbles; the metadata
#' tables carry the plain key only. Reports all leak sites in one
#' message so the caller sees the full picture.
#'
#' @noRd
.assert_hierarchy_key_absent <- function(x, opts, opts_key, col_name,
                                         fact_targets,
                                         metadata_targets = character()) {
  if (opts[[opts_key]] != "no")
    return(invisible(NULL))

  fact_cols <- c(col_name, paste0("event_", col_name),
                 paste0("enrollment_", col_name))

  leaks <- character()
  for (t in fact_targets) {
    if (!is.null(x[[t]])) {
      leaked <- intersect(fact_cols, names(x[[t]]))
      if (length(leaked) > 0L)
        leaks <- c(leaks, sprintf("x$%s (`%s`)", t,
                                  paste(leaked, collapse = "`, `")))
    }
  }
  for (t in metadata_targets) {
    m <- x$metadata[[t]]
    if (!is.null(m) && col_name %in% names(m))
      leaks <- c(leaks, paste0("x$metadata$", t))
  }

  if (length(leaks) == 0L)
    return(invisible(NULL))

  rlang::abort(c(
    sprintf("Data-protection violation: `%s` leaked under `%s = \"no\"`.",
            col_name, opts_key),
    "x" = paste(leaks, collapse = ", "),
    "i" = paste0("Fix the reader that emits the opted-out hierarchy key ",
                 "on the tibble(s) above -- this guardian asserts, it ",
                 "does not scrub.")
  ), .internal = TRUE)
}


#' Assert that metadata tibbles do not carry companion columns.
#'
#' `createdBy` / `updatedBy` / `createdAt` / `updatedAt` are reserved
#' for partner-site-entered entities (patients, enrollments, events,
#' per-event-type data, findings, substance days, notes). Metadata
#' tibbles are curated by the NeoIPC team, so these columns have no
#' semantic meaning there.
#'
#' @noRd
.assert_metadata_companion_cols_absent <- function(x) {
  companion_cols  <- c("createdBy", "updatedBy", "createdAt", "updatedAt")
  metadata_tables <- c("worldBankClasses", "countries", "hospitals",
                       "departments", "users", "eventTypes",
                       "orgUnitAttributes", "departmentAttributeValues",
                       "hospitalAttributeValues", "trials",
                       "departmentTrials")
  for (tbl in metadata_tables) {
    t <- x$metadata[[tbl]]
    if (!is.null(t)) {
      leaked <- intersect(companion_cols, names(t))
      if (length(leaked) > 0L)
        rlang::abort(c(
          sprintf(paste0("Metadata tibble `%s` carries companion ",
                         "column(s) that are reserved for partner-site-",
                         "entered entities:"), tbl),
          "x" = paste(leaked, collapse = ", "),
          "i" = paste0("Metadata entities are curated by NeoIPC, not ",
                       "partner sites. Drop these columns from the reader.")
        ), .internal = TRUE)
    }
  }
}


#' Assert that the slots beside the public tables carry no column beyond what
#' the import keeps there.
#'
#' Four of the slots exist so an edition's recount can rebuild the summaries
#' from content no public table holds: findings the public findings lost,
#' the records the pass took out and the patients it removed, repairs counted
#' away. The fifth names the
#' admission events whose form the eligibility filter took out, by their key
#' alone, since the form's day of life and type left with it. Each is kept
#' trimmed — the exempted findings to rule and keys,
#' because an exempted record's context holds the malformed value its
#' exception is taken on; `validationRemovals` to the number of enrolments and
#' of events of each patient, because the keys or dates of a removed record
#' name what the dataset no longer holds; `editionClassValues` to the four judge columns —
#' patient key, birth weight, total gestation days and the gestational-age
#' text — the three attributes among them only when the returned patients
#' table carries them, because a column beyond them is a value the recount
#' never reads and an attribute the caller did not ask for; the log
#' to reconciliation, action, and keys, because a repaired value or an
#' audit field beside a pseudonymized key describes what the dataset no
#' longer states. The recount's own gate refuses a wrongly shaped slot for
#' an edition; this guardian refuses the dataset, so no run reads it first.
#'
#' @noRd
.assert_kept_slots_trimmed <- function(x) {
  allowed <- list(
    validationExempted = c("rule_id", "patient_key", "enrollment_key",
                           "event_key"),
    validationRemovals = c("patient_key", "n_enrollments", "n_events"),
    # The key sits outside the intersection so a slot is never refused for
    # carrying its own key, even a patients table that omits it.
    editionClassValues = c(
      "patient_key",
      intersect(c("birth_weight", "total_gestation_days", "gest_age"),
                names(x$patients))),
    reconciliationLog  = c("reconciliation_id", "action", "patient_key",
                           "enrollment_key", "event_key"),
    filteredAdmissions = "event_key")
  leaks <- character()
  for (slot in names(allowed)) {
    kept <- x[[slot]]
    if (is.null(kept))
      next
    extra <- setdiff(names(kept), allowed[[slot]])
    if (length(extra) > 0L)
      leaks <- c(leaks, sprintf("`x$%s` (`%s`)", slot,
                                paste(extra, collapse = "`, `")))
  }
  if (length(leaks) == 0L)
    return(invisible(NULL))
  rlang::abort(c(
    "Data-protection violation: a slot beside the public tables carries columns beyond the shape the import keeps there.",
    "x" = paste(leaks, collapse = ", "),
    "i" = paste0("Its readers need keys and judge columns only; the ",
                 "trimmed-away values are what the trimming was written to ",
                 "remove. Fix the writer that emits them -- this guardian ",
                 "asserts, it does not scrub.")
  ), .internal = TRUE)
}

#' Assert that the stored SSI attribution carries no column its schema lacks.
#'
#' A carried row of the slot stands on no stay the dataset holds: its form
#' left with the readmission's stay, and only the attribution stays. A
#' column the schema does not declare under the requested options — a
#' patient attribute the pseudonymization tiers strip everywhere else —
#' would therefore survive inside the dataset on no other table's guard. A
#' dataset persisted before the slot carries no member, and one the
#' validation pass did not run on carries 0×0 columns; both are shape, not
#' rows, and pass.
#'
#' @noRd
.assert_ssi_attribution_cols <- function(x, dataset_options)
{
  slot <- x$ssiAttribution
  if (is.null(slot) || ncol(slot) == 0L)
    return(invisible(NULL))

  undeclared <- setdiff(
    names(slot), schema_codes(ssiAttribution_cols, dataset_options))
  if (length(undeclared) == 0L)
    return(invisible(NULL))

  rlang::abort(c(
    "Data-protection violation: `ssiAttribution` carries undeclared column(s).",
    "x" = paste(undeclared, collapse = ", "),
    "i" = paste0("The slot stores what `finalize_to_schema()` selected ",
                 "under the requested options; a column beyond its schema ",
                 "was added to the rows and names no figure.")
  ), .internal = TRUE)
}

#' Assert that a dataset holds nothing the validation pass read beyond the
#' tiers the caller asked for.
#'
#' The pass reads the tables of `.pass_wide_tables()` at the full tier and
#' records values of theirs in its findings' context. Below that tier the
#' import takes the columns out of the tables and the values out of the
#' contexts once the pass has run; a column or a value that is still there was
#' left standing. The fields to look at in a context are the ones the import
#' blanks (`.withheld_context_fields()`), so a field that this list misses is
#' missed here too, but for one kind of value that the check knows by itself: an
#' instant. The rules compare dates and never instants, so an instant in a
#' context comes from a column of the audit trail, whatever the field is called
#' and whatever its rule declares. The test of every rule's context fields holds
#' the list itself.
#'
#' Only a dataset that can have been read wider than it returns is checked: one
#' of a pass, which needs both the enrolments and the events, with either of
#' them at the pseudonymized tier. The refusal names the table and the column,
#' or the rule and the field, and never a value.
#'
#' @noRd
.assert_pass_read_narrowed <- function(x, opts)
{
  tiers <- c(opts$include_enrollment, opts$include_event)
  if (!.validation_pass_runs(opts) || "no" %in% tiers || !"pseudo" %in% tiers)
    return(invisible(NULL))

  leaks <- character()
  tables <- .pass_wide_tables()
  for (slot in names(tables)) {
    extra <- setdiff(names(x[[slot]]), schema_codes(tables[[slot]], opts))
    if (length(extra) > 0L)
      leaks <- c(leaks, sprintf("`x$%s` (`%s`)", slot,
                                paste(extra, collapse = "`, `")))
  }

  withheld <- .withheld_context_fields(opts)
  rule_ids <- x$validationResults[["rule_id"]]
  for (id in unique(rule_ids)) {
    contexts <- x$validationResults[["context"]][rule_ids == id]
    beyond <- lapply(contexts, \(context) purrr::keep(names(context), \(field) {
      value <- context[[field]]
      (field %in% withheld[[as.character(id)]] || inherits(value, "POSIXct")) &&
        !all(is.na(value))
    }))
    held <- unique(unlist(beyond))
    if (length(held) > 0L)
      leaks <- c(leaks, sprintf("the context of rule %s (`%s`)", id,
                                paste(held, collapse = "`, `")))
  }

  if (length(leaks) == 0L)
    return(invisible(NULL))
  rlang::abort(c(
    "Data-protection violation: the dataset holds what the validation pass read beyond the tiers asked for.",
    "x" = paste(leaks, collapse = ", "),
    "x" = sprintf("`include_enrollment` = \"%s\"; `include_event` = \"%s\".",
                  opts$include_enrollment, opts$include_event),
    "i" = paste0("Fix the narrowing after the pass in `import_dhis2()` -- this ",
                 "guardian asserts, it does not scrub.")
  ), .internal = TRUE)
}
