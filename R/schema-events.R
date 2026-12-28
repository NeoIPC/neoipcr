#' @include schema-cols-shared.R schema-enrollments.R
NULL

# Schema declarations for events.
#
# Third fact-layer entity. Follows the three-mode `include_event`
# contract:
#   "no"     — 0×0 (via the entity gate).
#   "pseudo" — `event_key` plus what the calculations read: `occurredAt`
#              (the date), `event_type_key` (the type), `infection_rank`,
#              `status` where incomplete event forms are imported, the link
#              to the enrolment and the patient, and the two
#              organisation-unit hierarchy-key sets (both `event_*` and
#              `enrollment_*` of the four levels). Each key is gated by
#              its own `include_*` not being `"no"`. `isTest` stands here
#              where `include_test_data` is set, as it does at `"full"`.
#   "full"   — `event_key`, `event` (id-opt-in via `"events" %in%
#              include_dhis2_ids`), `occurredAt`, `infection_rank`,
#              `status` (gated on
#              `"events" %in% include_incomplete`), `event_type_key`,
#              `enrollment_key` (link FK to enrollments, gated on
#              `include_enrollment != "no"`), `patient_key` (secondary
#              link FK to patients, gated on `include_patient != "no"`),
#              and the hierarchy keys as a symmetric pair — the unit the
#              event was recorded under (`event_department_key`,
#              `event_hospital_key`, `event_country_key`,
#              `event_world_bank_class_key`) and the unit of its stay
#              (`enrollment_department_key`, `enrollment_hospital_key`,
#              `enrollment_country_key`, `enrollment_world_bank_class_key`), resolved
#              through the event's enrolment — see
#              `event_hierarchy_col()` below for the fat-lookup
#              rationale. The pair exists because DHIS2 accepts an event
#              recorded under a unit outside its enrolment's: the two
#              are separate facts, and the calculations group by the
#              stay's side.
#
# Events carries its entity-level user / timestamp / deleted / followup
# fields directly (DHIS2's Event.java puts them on the event itself —
# one per event, not per DE). Before phase-b-event-details this set
# lived on a sidecar `eventDetails` tibble (class `neoipcr_evd`); the
# split predated the schema contract and was merged in once events was
# schematized, giving events the same entity-level payload pattern as
# enrollments. No per-attribute wrapper is needed — per-DE companion
# columns appear on the per-event-type data tibbles (see
# `schema-event-data.R`), not here.
#
# Each non-PK atom predicate carries `include_event`. The columns the
# pseudonymized calculation tier reads — `occurredAt`, `event_type_key`,
# `infection_rank`, the two links, and the hierarchy keys — gate on
# `include_event != "no"` so they survive "pseudo", as does `status` when the
# caller opts in to incomplete event forms. The DHIS2 id,
# user fields, timestamps, `followup`, and `deleted`
# keep `== "full"` and stay out; `isTest` gates on `include_test_data`
# alone, so it rides "pseudo" too. The entity gate closes "no" mode.

# Direct-materialization helper for event hierarchy keys.
#
# Mirrors the "fat departments" / fat-enrollments deviation: direct
# materialization under the option's own gate, not strict inheritance
# from `enrollments_cols`. Rationale: downstream analytics read
# hierarchy keys directly off events, such as
# `get_incidence_density_rates()` and
# `get_dev_ass_incidence_density_rates()` in calc-rates.R, which group
# `x$events` by `group_cols` such as `enrollment_department_key`. Strict
# inheritance from enrollments under the full-chain case would
# silently remove these keys and break every such consumer. Same
# pattern as enrollments, same rationale. The events pair names each
# side: `event_*` is the department of the event's own organisation
# unit, `enrollment_*` that of the enrolment's — populated by two joins of
# the departments fat-lookup in `read_events()`.
event_hierarchy_col <- function(col_name, opts_key, type = integer())
{
  schema_col(
    col_name, type,
    include_when = \(opts)
      opts$include_event != "no" &&
      opts[[opts_key]] != "no"
  )
}

events_cols <- with_entity_gate(
  list(
    col_event_key,

    # Raw DHIS2 event id — id-opt-in axis.
    schema_col(
      "event", character(),
      include_when = \(opts) opts$include_event == "full" &&
                             "events" %in% opts$include_dhis2_ids
    ),

    # Event date — always present under "full" (parsed from the raw
    # `occurredAt` string to Date in the reader).
    schema_col(
      "occurredAt", as.Date(character()),
      include_when = \(opts) opts$include_event != "no"
    ),

    # The rank the import gives a patient record's infection forms by
    # `createdAt` and then by the DHIS2 event id in code-point order,
    # because two forms saved in one request can share a `createdAt` to
    # the millisecond; `NA` on every other event and on a form the import
    # could not date. Validation rule 49 breaks a tie of one date by it,
    # so the later-created form fails — not the one whose random key sorts
    # later. The rank stands whatever `include_timestamps` and
    # `include_dhis2_ids` say: those decide only whether `createdAt` and
    # the id themselves are kept.
    schema_col(
      "infection_rank", integer(),
      include_when = \(opts) opts$include_event != "no"
    ),

    # `status` is protocol-fixed with six levels (covers completed and
    # every pre-completion state). Only present when the caller opted
    # in to incomplete event forms; otherwise every row is COMPLETED by
    # construction (API filter), and the column is omitted. It survives
    # the pseudonymized tier under that opt-in: the form's state is no
    # identifier, and without it an open form kept by the opt-in could be
    # read as completed.
    schema_col(
      "status", factor(),
      factor_levels = c(
        "ACTIVE", "COMPLETED", "VISITED", "SCHEDULE", "OVERDUE", "SKIPPED"),
      include_when  = \(opts) opts$include_event != "no" &&
                              "events" %in% opts$include_incomplete
    ),

    # Event type — protocol-fixed factor. Populated by the reader via
    # the orchestrator-internal `.eventTypes_internal_map` regardless
    # of whether `"event_types"` is in `include_dhis2_ids` (the public
    # `metadata$eventTypes` may not carry `programStage`, but the
    # internal map always does).
    schema_col(
      "event_type_key", factor(),
      factor_levels = c("adm", "pro", "bsi", "nec", "ssi", "hap", "end"),
      include_when  = \(opts) opts$include_event != "no"
    ),

    # Link FK to enrollments. Gated by both sides: events exists AND
    # enrollments exists. The link survives "pseudo", which the
    # pseudonymized calculation tier joins through.
    schema_col(
      "enrollment_key", integer(),
      include_when = \(opts) opts$include_event != "no" &&
                             opts$include_enrollment != "no"
    ),

    # Secondary link FK to patients. Same compound gating — events
    # carries `patient_key` only when patients itself is non-empty.
    # Redundant with the one-hop `enrollment_key → enrollments →
    # patient_key` path, but consumers that group events by patient
    # without going through enrollments read it here.
    schema_col(
      "patient_key", integer(),
      include_when = \(opts) opts$include_event != "no" &&
                             opts$include_patient != "no"
    ),

    # Hierarchy key pairs via direct materialization (see
    # `event_hierarchy_col()` above for the fat-lookup rationale): the
    # unit the event was recorded under and the unit of its stay, each
    # level gated by its own include option.
    event_hierarchy_col("event_department_key",       "include_department"),
    event_hierarchy_col("enrollment_department_key",           "include_department"),
    event_hierarchy_col("event_hospital_key",         "include_hospital"),
    event_hierarchy_col("enrollment_hospital_key",             "include_hospital"),
    event_hierarchy_col("event_country_key",          "include_country"),
    event_hierarchy_col("enrollment_country_key",              "include_country"),
    event_hierarchy_col("event_world_bank_class_key",
                        "include_world_bank_class"),
    event_hierarchy_col("enrollment_world_bank_class_key",
                        "include_world_bank_class"),

    # `isTest` marks a record of a test unit under
    # `include_test_data = TRUE`. The reader answers it from the record's
    # own unit and the ids of the test units, so it is never missing. It
    # rides every tier: a unit's test status names no patient.
    schema_col(
      "isTest", logical(),
      include_when = \(opts) isTRUE(opts$include_test_data)
    ),

    # Entity-level user fields. All four are gated by
    # `include_user != "no"`. DHIS2's Event.java carries them as:
    #   - `storedBy`   : String, the username written with the event —
    #                    the client's on the legacy APIs Tracker Capture
    #                    writes through, the authenticated user's on the
    #                    tracker API from DHIS2 2.41.9 ("Per-attribute
    #                    companion columns" in `schema-cols-shared.R`)
    #   - `createdBy`  : User (server-authenticated, fetched as
    #                    `createdBy[username]`)
    #   - `updatedBy`  : User (same pattern)
    #   - `completedBy`: String (server-authenticated, populated when
    #                    status transitions to COMPLETED)
    # All four are substituted to `user_key` via
    # `.users_internal_map` in `read_events()`.
    schema_col(
      "storedBy", integer(),
      include_when = \(opts) opts$include_event == "full" &&
                             opts$include_user != "no"
    ),
    schema_col(
      "createdBy", integer(),
      include_when = \(opts) opts$include_event == "full" &&
                             opts$include_user != "no"
    ),
    schema_col(
      "updatedBy", integer(),
      include_when = \(opts) opts$include_event == "full" &&
                             opts$include_user != "no"
    ),
    schema_col(
      "completedBy", integer(),
      include_when = \(opts) opts$include_event == "full" &&
                             opts$include_user != "no"
    ),

    # Entity-level timestamps. All six gated by `include_timestamps`;
    # parsed to POSIXct in `read_events()` from the raw ISO-8601 Instants.
    # `createdAtClient` / `updatedAtClient` were silently dropped by the
    # legacy `read_event_details()`'s final select despite being in the
    # API request fields (`get_events_request()` in `R/dhis2-events.R`);
    # declaring them here fixes that latent drop-bug.
    schema_col(
      "scheduledAt", as.POSIXct(character()),
      include_when = \(opts) opts$include_event == "full" &&
                             isTRUE(opts$include_timestamps)
    ),
    schema_col(
      "completedAt", as.POSIXct(character()),
      include_when = \(opts) opts$include_event == "full" &&
                             isTRUE(opts$include_timestamps)
    ),
    schema_col(
      "createdAt", as.POSIXct(character()),
      include_when = \(opts) opts$include_event == "full" &&
                             isTRUE(opts$include_timestamps)
    ),
    schema_col(
      "createdAtClient", as.POSIXct(character()),
      include_when = \(opts) opts$include_event == "full" &&
                             isTRUE(opts$include_timestamps)
    ),
    schema_col(
      "updatedAt", as.POSIXct(character()),
      include_when = \(opts) opts$include_event == "full" &&
                             isTRUE(opts$include_timestamps)
    ),
    schema_col(
      "updatedAtClient", as.POSIXct(character()),
      include_when = \(opts) opts$include_event == "full" &&
                             isTRUE(opts$include_timestamps)
    ),

    # Lifecycle flags. `followup` is always present under full mode
    # (every DHIS2 line returns it, under one of two names that
    # `read_events()` brings together; mirrors enrollments' `followUp`).
    # `deleted` only when `include_deleted` opted in (request-gated).
    schema_col(
      "followup", logical(),
      include_when = \(opts) opts$include_event == "full"
    ),
    # NEOIPC-PERMANENT(dataset-format): a dataset an import wrote outlives every
    # deployment, and one read at the full tier with `include_deleted` set stores
    # a `deleted` column, so the schema keeps materializing it for that persisted
    # shape. Below the full tier a kept record cannot be told deleted, so the
    # calculations refuse such a dataset (the fit gate in `types-check.R`) rather
    # than read its deleted records as live. `dhis2_dataset_options()` refuses
    # `include_deleted` below the full tier for a new import, but a persisted
    # dataset predates that refusal, so the column stays in the schema.
    schema_col(
      "deleted", logical(),
      include_when = \(opts) opts$include_event == "full" &&
                             isTRUE(opts$include_deleted)
    )
  ),
  gate = \(opts) opts$include_event != "no"
)

get_events_schema <- function(opts) compile_schema(events_cols, opts)
