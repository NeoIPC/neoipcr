#' @include schema-cols-shared.R schema-orgunits.R validation-exceptions.R
NULL

# Schema declarations for patients (tracked entities).
#
# First fact-layer entity. Follows the three-mode `include_patient`
# contract:
#   "no"     — 0×0 (via the entity gate).
#   "pseudo" — `patient_key` plus every `patient_columns`-selected
#              attribute except `id` (which `dhis2_dataset_options()`
#              refuses at this tier), the `department_key` link (gated by
#              `include_department != "no"`, since it is a surrogate key of
#              an organisation unit, not personal data), `isTest` where
#              `include_test_data` is set (a unit's test status names no
#              patient), and `patient_id`
#              only while an exception list is resolved — `import_dhis2()`
#              reads that id only to match the list to record keys and
#              drops it before the dataset returns. An empty selection
#              carries no attribute. None of the entity-level
#              `trackedEntity`, user, timestamp, deletion, or inherited-
#              hierarchy atoms, and no per-TEA companion
#              column, rides on this tier.
#   "full"   — the pseudonymized tier's columns plus `trackedEntity`
#              (id-opt-in), every `patient_columns`-selected attribute +
#              its per-TEA companion columns (`_storedBy`, `_createdAt`,
#              `_updatedAt` — no `_createdBy` / `_updatedBy` per
#              DHIS2's `Attribute.java`; no attribute value is
#              attributed through its `_storedBy`, which holds what
#              DHIS2 returns — see "Per-attribute companion columns"
#              in `schema-cols-shared.R`), entity-level
#              flags (`inactive`, `potentialDuplicate` — selected via
#              `patient_columns`), entity-level `createdBy` /
#              `updatedBy` (gated by `include_user`), entity-level
#              `createdAt` / `createdAtClient` / `updatedAt` /
#              `updatedAtClient` (gated by `include_timestamps`),
#              `deleted` (gated by `include_deleted`), `department_key`
#              link FK (gated by `include_department != "no"`),
#              the hierarchy keys (`hospital_key`, `country_key`,
#              `world_bank_class_key`) via `col_inherited_from()` —
#              materialized only when `departments_cols` doesn't
#              carry them under the current opts — and the `isTest`
#              flag (gated by `include_test_data`).
#
# A patient attribute follows its selection at "pseudo" and "full", and
# `department_key` follows `include_department` at both. The entity-level
# `trackedEntity`, user, timestamp, `deleted` and inherited-hierarchy
# atoms AND against `include_patient == "full"`, while `isTest` gates on
# `include_test_data` alone and rides both tiers; the per-TEA
# companion columns of every attribute stay "full"-only. The entity gate
# closes "no" mode.

# Patient-attribute wrapper.
#
# Wraps a base schema_col with its per-TEA companion columns
# (`_storedBy`, `_createdAt`, `_updatedAt`). Every patient attribute is
# gated by both `include_patient == "full"` AND the attribute's own
# membership in `patient_columns`; companions additionally require
# `include_user != "no"` (for `_storedBy`) or `include_timestamps`
# (for the two timestamp companions) per the shared
# `tea_attribute_cols()` helper.
#
# `patient_columns_key` defaults to `name` — same key used in
# `patient_columns`. The one exception is `patient_id`, which maps to
# the `"id"` key in `patient_columns` (legacy naming). Pass
# `patient_columns_key = "id"` there.
#
# `trackable = FALSE` for entity-level flags (`inactive`,
# `potentialDuplicate`) — these are not TEAs, have no companion
# columns, and are gated only by the base predicate.
patient_attribute_cols <- function(name, type,
                                   patient_columns_key = name,
                                   factor_levels       = NULL,
                                   levels_source       = c("fixed", "data"),
                                   trackable           = TRUE,
                                   also_when           = \(opts) FALSE)
{
  levels_source <- match.arg(levels_source)
  # `also_when` is an escape hatch for attributes that must be present
  # for reasons other than `patient_columns` membership — today used
  # only by `patient_id`, which `resolve_validation_exceptions()` needs
  # when `include_invalid_patients` is an exception list. Defaults to
  # always-FALSE so unused attributes retain the
  # pure `patient_columns`-gating behaviour. The predicate is forced only
  # when a schema is compiled, so it may name a function defined in a
  # file collated later; the Collate order keeps it earlier regardless.
  base_when <- \(opts) {
    tier <- opts$include_patient
    if (tier == "full") {
      patient_columns_key %in% .selected_patient_columns(opts) ||
        isTRUE(also_when(opts))
    } else if (tier == "pseudo") {
      # The pseudonymized tier admits an explicitly selected patient
      # attribute, and `patient_id` when an exception list needs it (its
      # `also_when` is `has_exception_list`); `import_dhis2()` reads the id
      # only to resolve that list to record keys and drops it before the
      # dataset returns, so no returned pseudonymized dataset holds it. An
      # empty selection carries no attribute, and `dhis2_dataset_options()`
      # refuses the explicit `"id"` token at "pseudo", so the exception-list
      # resolution is the only route an id takes into a pseudonymized
      # patient table; the `patient_columns_key != "id"` test is the second
      # net behind that refusal.
      isTRUE(also_when(opts)) ||
        (patient_columns_key %in% opts$patient_columns &&
         patient_columns_key != "id")
    } else {
      FALSE
    }
  }
  # The per-TEA companion columns stay gated to "full" whatever the
  # selection, so they carry the full-tier predicate: membership in the selected
  # columns or the `also_when` escape hatch. They never ride on the
  # pseudonymized attribute they accompany.
  companion_when <- \(opts)
    opts$include_patient == "full" &&
    (patient_columns_key %in% .selected_patient_columns(opts) ||
     isTRUE(also_when(opts)))
  base_col <- schema_col(
    name, type, base_when,
    factor_levels = factor_levels,
    levels_source = levels_source)
  if (trackable) tea_attribute_cols(base_col, base_when, companion_when)
  else list(base_col)
}

# Inherited hierarchy key on patients — carried directly only when the
# parent (`departments_cols`) doesn't carry it under the current opts.
# Matches `col_inherited_from()` in schema-cols-shared.R but adds the
# `include_patient == "full"` prefix so a pseudonymized patient table
# carries no inherited hierarchy key regardless of upstream hierarchy
# state (its `patient_columns`-selected attributes, gated separately,
# are unaffected — see the file header).
patient_inherited_from <- function(col_name, opts_key, type = integer())
{
  schema_col(
    col_name, type,
    include_when = \(opts)
      opts$include_patient == "full" &&
      opts[[opts_key]] != "no" &&
      !(col_name %in% names(compile_schema(departments_cols, opts)))
  )
}

patients_cols <- with_entity_gate(
  c(
    list(col_patient_key),

    # Raw DHIS2 tracked-entity id — orthogonal id-opt-in axis, same
    # pattern as hospitals' / departments' `orgUnit` and users' `user`.
    list(schema_col(
      "trackedEntity", character(),
      include_when = \(opts) opts$include_patient == "full" &&
                             "patients" %in% opts$include_dhis2_ids
    )),

    # Per-TEA attributes — each wrapped with its `_storedBy` /
    # `_createdAt` / `_updatedAt` companions via `tea_attribute_cols`.
    # Types match what `convert_value()` produces for each TEA's
    # `valueType`: option-set attrs (sex, delivery_mode) become
    # factors, INTEGER_* → integer, BOOLEAN / TRUE_ONLY → logical,
    # rest → character. Factor levels come from data (option-set
    # codes in the DHIS2 metadata), so `levels_source = "data"`.
    # `patient_id` must also survive when the caller passes an exception
    # list via `include_invalid_patients` — `resolve_validation_exceptions()`
    # in `validation-exceptions.R` matches the records a list names by
    # `patients$patient_id`. Same `also_when` escape hatch propagates to the
    # per-TEA companion columns.
    patient_attribute_cols(
      "patient_id", character(), patient_columns_key = "id",
      also_when = has_exception_list),
    patient_attribute_cols(
      "sex", factor(), factor_levels = character(),
      levels_source = "data"),
    patient_attribute_cols("birth_weight", integer()),
    patient_attribute_cols(
      "gest_age", character(), patient_columns_key = "gestational_age"),
    # `total_gestation_days` pairs with `gest_age` — both TEAs carry
    # the same datum in two shapes (text "25+4" vs integer total days),
    # kept in sync by DHIS2 program rules. Selection follows
    # `gestational_age` (the user-facing key) rather than being its own
    # `patient_columns` entry.
    patient_attribute_cols(
      "total_gestation_days", integer(), patient_columns_key = "gestational_age"),
    patient_attribute_cols(
      "delivery_mode", factor(), factor_levels = character(),
      levels_source = "data"),
    patient_attribute_cols("multiple_birth", logical()),
    patient_attribute_cols("siblings", integer()),

    # Entity-level flags — not TEAs, no companion columns.
    patient_attribute_cols("inactive", logical(), trackable = FALSE),
    patient_attribute_cols(
      "potentialDuplicate", logical(), trackable = FALSE),

    # Entity-level user fields. `createdBy` / `updatedBy` are server-
    # authenticated User objects (fetched as `createdBy[username]`);
    # `storedBy` is a String holding what DHIS2 returns, of the two
    # meanings "Per-attribute companion columns" in
    # `schema-cols-shared.R` gives. All three substituted to
    # integer `user_key` via `metadata$.users_internal_map` in the
    # reader.
    list(schema_col(
      "storedBy", integer(),
      include_when = \(opts) opts$include_patient == "full" &&
                             opts$include_user != "no"
    )),
    list(schema_col(
      "createdBy", integer(),
      include_when = \(opts) opts$include_patient == "full" &&
                             opts$include_user != "no"
    )),
    list(schema_col(
      "updatedBy", integer(),
      include_when = \(opts) opts$include_patient == "full" &&
                             opts$include_user != "no"
    )),

    # Entity-level timestamps.
    list(schema_col(
      "createdAt", as.POSIXct(character()),
      include_when = \(opts) opts$include_patient == "full" &&
                             isTRUE(opts$include_timestamps)
    )),
    list(schema_col(
      "createdAtClient", as.POSIXct(character()),
      include_when = \(opts) opts$include_patient == "full" &&
                             isTRUE(opts$include_timestamps)
    )),
    list(schema_col(
      "updatedAt", as.POSIXct(character()),
      include_when = \(opts) opts$include_patient == "full" &&
                             isTRUE(opts$include_timestamps)
    )),
    list(schema_col(
      "updatedAtClient", as.POSIXct(character()),
      include_when = \(opts) opts$include_patient == "full" &&
                             isTRUE(opts$include_timestamps)
    )),

    # NEOIPC-PERMANENT(dataset-format): see the `deleted` schema_col in
    # `R/schema-events.R` for why a persisted full-tier dataset keeps the column.
    # Deletion marker — only requested when the caller opts in.
    list(schema_col(
      "deleted", logical(),
      include_when = \(opts) opts$include_patient == "full" &&
                             isTRUE(opts$include_deleted)
    )),

    # Link FK to departments. Carried under both "pseudo" and "full"
    # whenever a department tier is present: a department key is a
    # surrogate key of an organisation unit, not personal data, so it
    # survives the pseudonymized tier and its own `include_department`
    # gate decides. The exception-list resolution matches a
    # multi-department list within its department on this key
    # (`transform_user_exceptions()`); `include_department = "no"` leaves it
    # out of every tier.
    list(schema_col(
      "department_key", integer(),
      include_when = \(opts) opts$include_patient %in% c("pseudo", "full") &&
                             opts$include_department != "no"
    )),

    # Inherited hierarchy keys — materialized on patients only when
    # `departments_cols` doesn't carry the key under the current opts.
    # Under the fat-lookup design (`include_department == "full"`),
    # departments carries them all and patients reaches them via
    # one-hop `department_key → departments`. Under "pseudo" / "no"
    # departments modes, patients materializes them directly.
    list(patient_inherited_from("hospital_key",          "include_hospital")),
    list(patient_inherited_from("country_key",           "include_country")),
    list(patient_inherited_from("world_bank_class_key",
                                "include_world_bank_class")),

    # `isTest` marks a record of a test unit under
    # `include_test_data = TRUE`. The reader answers it from the record's
    # own unit and the ids of the test units, so it is never missing. It
    # rides every tier: a unit's test status names no patient.
    list(schema_col(
      "isTest", logical(),
      include_when = \(opts) isTRUE(opts$include_test_data)
    ))
  ),
  gate = \(opts) opts$include_patient != "no"
)

get_patients_schema <- function(opts) compile_schema(patients_cols, opts)
