#' @include schema-tools.R
NULL

# Shared schema_col declarations that appear in more than one entity's
# schema. Per-entity files (R/schema-orgunits.R, R/schema-patients.R,
# …) reference these atoms directly. When the "presence rule" for a
# shared column changes (new option value, new privacy semantic), it
# changes once here.
#
# Topological load note: child entity files consume these atoms via
# `col_inherited_from(..., parent_cols)`, which closes over the parent
# column list at the time it is defined. Parent schema files therefore
# load before child schema files at package load time. This file
# (`schema-cols-shared.R`) must load before every `schema-<domain>.R`.
#
# Internal — no `@export`.

# ---- Link keys ------------------------------------------------------------
#
# Every entity on the "partner-site data" side of the pipeline carries a
# primary key column, and entities further down carry the parent's primary
# key as a foreign key. These shared declarations are the "this entity
# exists / this link exists" gates.

col_patient_key    <- schema_col(
  "patient_key",    integer(),
  \(opts) opts$include_patient    != "no"
)

col_enrollment_key <- schema_col(
  "enrollment_key", integer(),
  \(opts) opts$include_enrollment != "no"
)

col_event_key      <- schema_col(
  "event_key",      integer(),
  \(opts) opts$include_event      != "no"
)

# ---- Hierarchy keys -------------------------------------------------------
#
# Present on an entity when the corresponding metadata tibble exists
# (`include_X != "no"`). The inheritance rule (`col_inherited_from`) is
# what decides whether a downstream fact tibble materializes the key
# directly or reaches it via a one-hop join through its parent.

col_department_key <- schema_col(
  "department_key",       integer(),
  \(opts) opts$include_department != "no"
)

col_hospital_key   <- schema_col(
  "hospital_key",         integer(),
  \(opts) opts$include_hospital   != "no"
)

col_country_key    <- schema_col(
  "country_key",          integer(),
  \(opts) opts$include_country    != "no"
)

col_wb_class_key   <- schema_col(
  "world_bank_class_key", integer(),
  \(opts) opts$include_world_bank_class != "no"
)

# The hierarchy levels in chain order, as the departments' internal map
# and the fact tables name their keys. Every hierarchy key is one of
# these, so the pair prefixes, the readers' key sets, the schema helper
# below, and the fixtures all build from here.
.hierarchy_key_names <- c("department_key", "hospital_key", "country_key",
                          "world_bank_class_key")

# The option that gates each hierarchy key's existence, by the key's
# name.
.hierarchy_key_opts <- c(
  department_key       = "include_department",
  hospital_key         = "include_hospital",
  country_key          = "include_country",
  world_bank_class_key = "include_world_bank_class")

# The names a hierarchy level takes on the events side of the fact
# chain: `<side>_<key>` for each key and each side. The reader
# materializes them, the schema declares them, and the tests derive
# their expectations from them.
.hierarchy_leg_names <- function(side = c("event_", "enrollment_"))
  as.vector(outer(side, .hierarchy_key_names, paste0))

# The fact tibbles that carry a hierarchy key: patients and enrollments
# carry the plain key, the events table and its children the pair. The
# data-protection guardian, the post-filter's key survival, and the
# tests share this one list of names.
.hierarchy_fact_tables <- c(
  "patients", "enrollments", "events",
  "admissionData", "surveillanceEndData", "sepsisData", "necData",
  "pneumoniaData", "surgeryData", "ssiData",
  "infectiousAgentFindings", "substanceDays",
  "eventNotes", "enrollment_notes")

# The hierarchy pair and `isTest` as a child of events declares them:
# each leg lands directly on the child only where the events's compiled
# schema does not already carry it under the given opts. Every child of
# events — the per-event-type data tables, the findings, and the event
# notes — declares the same columns, so they are declared once here.
# `events_cols` must be defined by the time this is called, which the
# child schema files' `@include` of `schema-events.R` establishes.
events_child_hierarchy_cols <- function() {
  legs <- purrr::map(.hierarchy_key_names, \(key)
    purrr::map(c("event_", "enrollment_"), \(side)
      col_inherited_from(paste0(side, key), .hierarchy_key_opts[[key]],
                         events_cols)))
  c(unlist(legs, recursive = FALSE),
    list(schema_col(
      "isTest", logical(),
      include_when = \(opts)
        isTRUE(opts$include_test_data) &&
        !("isTest" %in% names(compile_schema(events_cols, opts))))))
}

# ---- User key -------------------------------------------------------------
#
# Users sit alongside the hierarchy-metadata entities. `user_key` is the
# public pseudonymous key; the username→user_key lookup needed by fact
# readers (for `createdBy` / `updatedBy` / `storedBy` / `completedBy`
# substitution) is carried by the orchestrator-internal `.users_internal_map`
# so the public `metadata$users` can honour the strict `0 → 1 → N`
# progression without exposing `username` in pseudo mode.

col_user_key       <- schema_col(
  "user_key",             integer(),
  \(opts) opts$include_user != "no"
)

# ---- isTest flag ----------------------------------------------------------
#
# Present when the caller asked for test departments alongside real ones
# (`include_test_data = TRUE`). The `isTest` column distinguishes the two
# on the downstream fact tables that carry it. Propagation to fact tibbles
# follows the hierarchy-inheritance rule.

col_isTest <- schema_col(
  "isTest", logical(),
  \(opts) isTRUE(opts$include_test_data)
)

# ---- Inheritance helper ---------------------------------------------------
#
# Emit a schema_col that is present on the child entity only when its
# immediate parent's compiled schema does NOT already carry the column
# under the same `opts`. This is how the plan's "redundant foreign keys"
# principle is realized without exploding column counts: each tibble
# materializes a hierarchy key only where the one-hop chain to it breaks.
#
# col_name     — the column the child may or may not carry (e.g.
#                "hospital_key").
# opts_key     — the option field controlling whether the column can
#                exist at all (e.g. "include_hospital").
# parent_cols  — the parent entity's column list (e.g. `departments_cols`).
#                Must be defined before this helper is called.
# type         — the column's R type; defaults to integer() (keys).
col_inherited_from <- function(col_name, opts_key, parent_cols,
                               type = integer())
{
  schema_col(
    col_name,
    type,
    include_when = \(opts)
      opts[[opts_key]] != "no" &&
      !(col_name %in% names(compile_schema(parent_cols, opts)))
  )
}

# ---- Per-attribute companion columns --------------------------------------
#
# DHIS2 tracker entities carry two different user-attribution claims
# (`storedBy`, the value written with the record, vs server-authenticated
# `createdBy`) and a pair of server-assigned timestamps (`createdAt` /
# `updatedAt`). Each user-entered attribute on an event, enrollment, or
# event-data value picks up companion columns that mirror these claims,
# gated jointly by the attribute's own inclusion predicate and by
# `include_user` / `include_timestamps`.
#
# `storedBy` holds what DHIS2 returns, and its meaning depends on the API
# the record was written through: from DHIS2 2.41.9, and on the later
# lines from 2.42.6 and 2.43.1 (DHIS2's issue DHIS2-21537), a record
# written through the tracker API holds the authenticated user's name
# there, while the legacy APIs that Tracker Capture writes through —
# `/api/events` for events, `/api/trackedEntityInstances` for patients
# and their attribute values — still store the value the client sends.
# One dataset can therefore hold both meanings, and attribution rests on
# `createdBy` and `updatedBy`, which DHIS2 sets itself.
#
# Usage: wrap a base attribute column together with its inclusion
# predicate; the helper returns a flat list of all the columns to splice
# into the entity's `*_cols` list.

attribute_cols <- function(base_col, base_when)
{
  name <- base_col$name
  list(
    base_col,
    schema_col(
      paste0(name, "_storedBy"),  integer(),
      \(opts) base_when(opts) && opts$include_user != "no"
    ),
    schema_col(
      paste0(name, "_createdBy"), integer(),
      \(opts) base_when(opts) && opts$include_user != "no"
    ),
    schema_col(
      paste0(name, "_updatedBy"), integer(),
      \(opts) base_when(opts) && opts$include_user != "no"
    ),
    schema_col(
      paste0(name, "_createdAt"), as.POSIXct(character()),
      \(opts) base_when(opts) && isTRUE(opts$include_timestamps)
    ),
    schema_col(
      paste0(name, "_updatedAt"), as.POSIXct(character()),
      \(opts) base_when(opts) && isTRUE(opts$include_timestamps)
    )
  )
}

# Per-TEA-attribute variant — used on patients (tracked-entity attributes).
# DHIS2's `Attribute.java` carries `createdAt` / `updatedAt` timestamps but
# no per-attribute `createdBy` / `updatedBy` User objects, so `_storedBy`
# is the only companion at this level that could name a user — and no
# attribute value is attributed through it: it holds what DHIS2 returns,
# of the two meanings "Per-attribute companion columns" above gives. Who
# created and last updated the patient stands in the patient's own
# `createdBy` and `updatedBy`.
tea_attribute_cols <- function(base_col, base_when, companion_when = base_when)
{
  name <- base_col$name
  list(
    base_col,
    schema_col(
      paste0(name, "_storedBy"),  integer(),
      \(opts) companion_when(opts) && opts$include_user != "no"
    ),
    schema_col(
      paste0(name, "_createdAt"), as.POSIXct(character()),
      \(opts) companion_when(opts) && isTRUE(opts$include_timestamps)
    ),
    schema_col(
      paste0(name, "_updatedAt"), as.POSIXct(character()),
      \(opts) companion_when(opts) && isTRUE(opts$include_timestamps)
    )
  )
}

# Per-data-value companion columns, one per audit field of DHIS2's
# tracker `DataValue`: `storedBy` (String), `createdBy` and `updatedBy`
# (User, fetched as `[username]`), `createdAt` and `updatedAt`. They
# become `_storedBy`, `_createdBy`, `_updatedBy` (user keys) under
# `include_user`, and `_createdAt`, `_updatedAt` (POSIXct) under
# `include_timestamps`. Used on the seven per-event-type data tibbles
# (`admissionData`, `surveillanceEndData`, `sepsisData`, `necData`,
# `pneumoniaData`, `surgeryData`, `ssiData`) and on both values of a
# `substanceDays` slot; `resolve_data_value_audit()` in `dhis2-events.R`
# produces the matching columns.
event_data_attribute_cols <- function(base_col, base_when)
{
  name <- base_col$name
  list(
    base_col,
    schema_col(
      paste0(name, "_storedBy"), integer(),
      \(opts) base_when(opts) && opts$include_user != "no"
    ),
    schema_col(
      paste0(name, "_createdBy"), integer(),
      \(opts) base_when(opts) && opts$include_user != "no"
    ),
    schema_col(
      paste0(name, "_updatedBy"), integer(),
      \(opts) base_when(opts) && opts$include_user != "no"
    ),
    schema_col(
      paste0(name, "_createdAt"), as.POSIXct(character()),
      \(opts) base_when(opts) && isTRUE(opts$include_timestamps)
    ),
    schema_col(
      paste0(name, "_updatedAt"), as.POSIXct(character()),
      \(opts) base_when(opts) && isTRUE(opts$include_timestamps)
    )
  )
}
