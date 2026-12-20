#' Assert data-protection invariants on a neoipcr dataset.
#'
#' @description
#' Runs last in the `import_dhis2()` pipeline. Under the schema contract
#' the readers own every tibble's shape, so this function's job is to
#' **assert invariants** -- not to scrub columns.
#'
#' Scope is currently narrow: six invariant families are asserted here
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
#' 5. **Edition recount slots** -- `validationExempted`,
#'    `editionClassValues`, and `reconciliationLog`, the content beside
#'    the public tables an edition's recount reads from, must hold no
#'    column beyond what the import keeps there: exempted findings without
#'    the value their exception is taken on, class values only as the
#'    returned patients table carries them, and the log without repaired
#'    values or audit fields.
#' 6. **SSI attribution columns** -- `ssiAttribution` must carry no column
#'    its compiled schema lacks, since a carried row stands on no stay the
#'    dataset holds and no other table's guard reaches it.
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
  # the plain key, while the events table and its children carry the
  # pair -- and the pseudonymized tier populates the pair on the
  # children directly, so a child leak is a reader regression too.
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
  .assert_recount_slots_trimmed(x)

  # The stored SSI attribution's columns.
  .assert_ssi_attribution_cols(x, dataset_options)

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


#' Assert that the edition recount slots carry no column beyond what the
#' import keeps there.
#'
#' The three slots beside the public tables exist so an edition's recount
#' can rebuild the summaries from content no public table holds: findings
#' the public findings lost, patients the pass removed, repairs counted
#' away. Each is kept trimmed — the exempted findings to rule and keys,
#' because an exempted record's context holds the malformed value its
#' exception is taken on; `editionClassValues` to the four judge columns —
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
.assert_recount_slots_trimmed <- function(x) {
  allowed <- list(
    validationExempted = c("rule_id", "patient_key", "enrollment_key",
                           "event_key"),
    # The key sits outside the intersection so a slot is never refused for
    # carrying its own key, even a patients table that omits it.
    editionClassValues = c(
      "patient_key",
      intersect(c("birth_weight", "total_gestation_days", "gest_age"),
                names(x$patients))),
    reconciliationLog  = c("reconciliation_id", "action", "patient_key",
                           "enrollment_key", "event_key"))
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
    "Data-protection violation: an edition recount slot carries columns beyond the shape the import keeps there.",
    "x" = paste(leaks, collapse = ", "),
    "i" = paste0("The recount reads keys and judge columns only; the ",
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
