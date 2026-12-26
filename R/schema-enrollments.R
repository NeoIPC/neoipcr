#' @include schema-cols-shared.R schema-patients.R
NULL

# Schema declarations for enrollments.
#
# Second fact-layer entity. Follows the three-mode `include_enrollment`
# contract:
#   "no"     — 0×0 (via the entity gate).
#   "pseudo" — `enrollment_key` plus what the calculations read:
#              `patient_key` (the link to patients), `enrolledAt` (the
#              admission date), the four organisation-unit keys
#              (`department_key`, `hospital_key`, `country_key`,
#              `world_bank_class_key`), `status` where incomplete or
#              cancelled enrolments are imported, and `isTest` where
#              `include_test_data` is set.
#   "full"   — `enrollment_key`, `enrollment` (id-opt-in via
#              `"enrollments" %in% include_dhis2_ids`), `patient_key`
#              (link FK to patients, gated on `include_patient`),
#              `enrolledAt`, `followUp`, `status` (gated on
#              `"enrollments" %in% include_incomplete`), entity-level
#              user fields (`createdBy`, `updatedBy`, `completedBy`,
#              `storedBy`), entity-level timestamps (`occurredAt`,
#              `createdAt`, `createdAtClient`, `updatedAt`,
#              `updatedAtClient`, `completedAt`), `deleted`, and the
#              hierarchy keys (`department_key`, `hospital_key`,
#              `country_key`, `world_bank_class_key`, `isTest`) via
#              direct materialization — see
#              `enrollment_hierarchy_col()` below for the fat-lookup
#              rationale.
#
# Unlike patients, enrollments have no per-attribute data elements
# with independent user/timestamp attribution — every user and
# timestamp field is entity-level. So there is no
# `enrollment_attribute_cols()` wrapper; atoms are declared directly.
# DHIS2's Enrollment.java carries both `storedBy` (a string written with
# the record, of the two meanings "Per-attribute companion columns" in
# `schema-cols-shared.R` gives) and `createdBy` / `updatedBy`
# (server-authenticated User objects) at the entity level. All user
# fields are gated by `include_user != "no"`; all timestamps are gated
# by `isTRUE(include_timestamps)`.
#
# Each non-PK atom predicate carries `include_enrollment`. The columns
# the pseudonymized calculation tier reads — `patient_key`, `enrolledAt`,
# `status`, and all four organisation-unit keys — gate on
# `include_enrollment != "no"` so they survive "pseudo"; `isTest` gates
# on `include_test_data` alone and rides every tier that keeps the
# entity; DHIS2 ids, `followUp`, user fields, timestamps, and `deleted`
# keep `== "full"` and stay out. The entity gate closes "no" mode.

# Direct-materialization helper for enrollment hierarchy keys.
#
# Mirrors the "fat departments" deviation from phase-b-departments
# (direct materialization under the option's own gate, not strict
# inheritance). Rationale: `calc-api.R` and adjacent downstream
# consumers do one-hop joins from enrollments to hierarchy metadata
# tibbles via `enrollments$<hierarchy>_key` (e.g.
# `get_countries_with_wb_class()` in calc-api.R joins `enrollments`
# with `metadata$countries` on `country_key`). Strict
# inheritance via `patients_cols` would remove these keys under the
# full-chain case, silently breaking every such consumer.
#
# The key still goes away under `include_<X> = "no"` (removed from
# every tibble), and under `include_enrollment` below the tier the key
# admits. `admit_pseudo` lets an organisation-unit key survive
# `include_enrollment = "pseudo"` for the pseudonymized calculation
# tier; all four keys are declared with it, since a surrogate key of an
# organisation unit is not personal data and `get_countries_with_wb_class()`
# reads `country_key` off the enrolments.
enrollment_hierarchy_col <- function(
    col_name, opts_key, type = integer(), admit_pseudo = FALSE)
{
  schema_col(
    col_name, type,
    include_when = \(opts)
      (if (admit_pseudo) opts$include_enrollment != "no"
       else opts$include_enrollment == "full") &&
      opts[[opts_key]] != "no"
  )
}

enrollments_cols <- with_entity_gate(
  list(
    col_enrollment_key,

    # Raw DHIS2 enrollment id — id-opt-in axis.
    schema_col(
      "enrollment", character(),
      include_when = \(opts) opts$include_enrollment == "full" &&
                             "enrollments" %in% opts$include_dhis2_ids
    ),

    # Link FK to patients. Gated by both sides: enrollments exists
    # AND patients exists. The pseudonymized calculation tier joins
    # enrolments to patients, so the link survives "pseudo".
    schema_col(
      "patient_key", integer(),
      include_when = \(opts) opts$include_enrollment != "no" &&
                             opts$include_patient != "no"
    ),

    # The admission date, which the pseudonymized calculation tier
    # reads, so it survives "pseudo".
    schema_col(
      "enrolledAt", as.Date(character()),
      include_when = \(opts) opts$include_enrollment != "no"
    ),
    schema_col(
      "followUp", logical(),
      include_when = \(opts) opts$include_enrollment == "full"
    ),
    # `status` is protocol-fixed with three levels. Present when the
    # caller opted in to incomplete or cancelled enrolments, whose rows
    # carry a non-completed status; otherwise the API filter pins every
    # row to COMPLETED and the column is omitted.
    schema_col(
      "status", factor(),
      factor_levels = c("ACTIVE", "COMPLETED", "CANCELLED"),
      include_when  = \(opts) opts$include_enrollment != "no" &&
                              ("enrollments" %in% opts$include_incomplete ||
                               isTRUE(opts$include_cancelled_enrollments))
    ),

    # Entity-level user fields. All four are gated by
    # `include_user != "no"`. `completedBy` is only populated by DHIS2
    # for COMPLETED enrollments; the schema carries it unconditionally
    # under "full" + user access — rows that aren't completed just
    # have NA user_key there.
    schema_col(
      "createdBy", integer(),
      include_when = \(opts) opts$include_enrollment == "full" &&
                             opts$include_user != "no"
    ),
    schema_col(
      "updatedBy", integer(),
      include_when = \(opts) opts$include_enrollment == "full" &&
                             opts$include_user != "no"
    ),
    schema_col(
      "completedBy", integer(),
      include_when = \(opts) opts$include_enrollment == "full" &&
                             opts$include_user != "no"
    ),
    schema_col(
      "storedBy", integer(),
      include_when = \(opts) opts$include_enrollment == "full" &&
                             opts$include_user != "no"
    ),

    # Entity-level timestamps.
    schema_col(
      "occurredAt", as.POSIXct(character()),
      include_when = \(opts) opts$include_enrollment == "full" &&
                             isTRUE(opts$include_timestamps)
    ),
    schema_col(
      "createdAt", as.POSIXct(character()),
      include_when = \(opts) opts$include_enrollment == "full" &&
                             isTRUE(opts$include_timestamps)
    ),
    schema_col(
      "createdAtClient", as.POSIXct(character()),
      include_when = \(opts) opts$include_enrollment == "full" &&
                             isTRUE(opts$include_timestamps)
    ),
    schema_col(
      "updatedAt", as.POSIXct(character()),
      include_when = \(opts) opts$include_enrollment == "full" &&
                             isTRUE(opts$include_timestamps)
    ),
    schema_col(
      "updatedAtClient", as.POSIXct(character()),
      include_when = \(opts) opts$include_enrollment == "full" &&
                             isTRUE(opts$include_timestamps)
    ),
    schema_col(
      "completedAt", as.POSIXct(character()),
      include_when = \(opts) opts$include_enrollment == "full" &&
                             isTRUE(opts$include_timestamps)
    ),

    # NEOIPC-PERMANENT(dataset-format): see the `deleted` schema_col in
    # `R/schema-events.R` for why a persisted full-tier dataset keeps the column.
    # Deletion marker.
    schema_col(
      "deleted", logical(),
      include_when = \(opts) opts$include_enrollment == "full" &&
                             isTRUE(opts$include_deleted)
    ),

    # Hierarchy keys via direct materialization (see
    # `enrollment_hierarchy_col` above for the fat-lookup rationale).
    enrollment_hierarchy_col("department_key",       "include_department",
                             admit_pseudo = TRUE),
    enrollment_hierarchy_col("hospital_key",         "include_hospital",
                             admit_pseudo = TRUE),
    enrollment_hierarchy_col("country_key",          "include_country",
                             admit_pseudo = TRUE),
    enrollment_hierarchy_col("world_bank_class_key",
                             "include_world_bank_class",
                             admit_pseudo = TRUE),

    # `isTest` marks a record of a test unit under
    # `include_test_data = TRUE`. The reader answers it from the record's
    # own unit and the ids of the test units, so it is never missing. It
    # rides every tier: a unit's test status names no patient.
    schema_col(
      "isTest", logical(),
      include_when = \(opts) isTRUE(opts$include_test_data)
    )
  ),
  gate = \(opts) opts$include_enrollment != "no"
)

get_enrollments_schema <- function(opts) compile_schema(enrollments_cols, opts)
