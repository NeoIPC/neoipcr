# Tests for R/data-protection.R — assert_data_protection(), the
# authoritative data-protection guardian. It removes nothing: it verifies
# that the readers removed every column the user opted out of, under the
# schema contract. The tests cover both the happy path (the assertion
# passes when the ds is schema-compliant) and the failure path (it aborts
# when a reader regression leaks a forbidden column).

# Build a fully-populated dataset once for reuse across tests.
base_ds <- make_populated_test_ds()

# Helper: run assert_data_protection with specific options.
# Defaults keep everything; overrides via ... replace specific flags.
guard_with <- function(ds = base_ds, ...) {
  defaults <- list(
    include_department       = "full",
    include_hospital         = "full",
    include_country          = "full",
    include_world_bank_class = "full",
    patient_columns          = "id",
    include_dhis2_ids        = c("patients", "enrollments", "departments",
                                 "events", "notes", "event_types", "users"))
  args <- utils::modifyList(defaults, list(...))
  opts <- do.call(dhis2_dataset_options, args)
  neoipcr:::assert_data_protection(ds, opts)
}

# Helper: strip a hierarchy key from the fact and metadata targets
# (simulating what a schema-compliant reader would produce under
# `include_X = "no"`). The events and the event-child tables carry the
# key as the `event_*` and `enrollment_*` legs, which are stripped with it.
strip_key <- function(ds, col,
                      fact_targets = neoipcr:::.hierarchy_fact_tables,
                      metadata_targets = character()) {
  cols <- c(col, paste0("event_", col), paste0("enrollment_", col))
  for (t in fact_targets)
    ds[[t]] <- ds[[t]] |> dplyr::select(!tidyselect::any_of(cols))
  for (t in metadata_targets) {
    if (!is.null(ds$metadata[[t]]))
      ds$metadata[[t]] <- ds$metadata[[t]] |>
        dplyr::select(!tidyselect::any_of(col))
  }
  ds
}

# --- Happy path: full opts + full fixture -----------------------------

test_that("assert_data_protection passes under full opts + full fixture", {
  expect_no_error(guard_with())
  # And actually returns the dataset unchanged.
  result <- guard_with()
  expect_true("department_key"       %in% names(result$patients))
  expect_true("hospital_key"         %in% names(result$metadata$departments))
  expect_true("country_key"          %in% names(result$metadata$hospitals))
  expect_true("world_bank_class_key" %in% names(result$metadata$countries))
})

# --- Happy path: narrow opts with fact tables honoring the gate -------

test_that("assert_data_protection passes under include_department = 'no' when fact tables honor the gate", {
  ds <- strip_key(base_ds, "department_key")
  expect_no_error(guard_with(ds = ds, include_department = "no"))
})

test_that("assert_data_protection passes under include_hospital = 'no' when fact + metadata honor the gate", {
  ds <- strip_key(base_ds, "hospital_key",
                  metadata_targets = c("departments"))
  expect_no_error(guard_with(ds = ds, include_hospital = "no"))
})

test_that("assert_data_protection passes under include_country = 'no' when fact + metadata honor the gate", {
  ds <- strip_key(base_ds, "country_key",
                  metadata_targets = c("hospitals", "departments"))
  expect_no_error(guard_with(ds = ds, include_country = "no"))
})

test_that("assert_data_protection passes under include_world_bank_class = 'no' when fact + metadata honor the gate", {
  ds <- strip_key(base_ds, "world_bank_class_key",
                  metadata_targets = c("countries", "hospitals", "departments"))
  expect_no_error(guard_with(ds = ds, include_world_bank_class = "no"))
})

# --- Failure path: schema regression leaks a forbidden key ------------
#
# These tests simulate a reader regression by keeping the populated
# fixture (which carries every hierarchy key) and asking the guardian
# to verify the ds against narrower opts. The guardian must abort with
# an actionable message that names the leaked column and the leaking
# tibble.

test_that("assert_data_protection aborts when department_key leaks under include_department = 'no'", {
  expect_error(
    guard_with(include_department = "no"),
    "department_key")
  expect_error(
    guard_with(include_department = "no"),
    "include_department")
  expect_error(
    guard_with(include_department = "no"),
    "x\\$patients")
})

test_that("assert_data_protection aborts when hospital_key leaks under include_hospital = 'no'", {
  expect_error(
    guard_with(include_hospital = "no"),
    "hospital_key")
  expect_error(
    guard_with(include_hospital = "no"),
    "x\\$metadata\\$departments")
})

test_that("assert_data_protection aborts when country_key leaks under include_country = 'no'", {
  expect_error(
    guard_with(include_country = "no"),
    "country_key")
  expect_error(
    guard_with(include_country = "no"),
    "x\\$metadata\\$hospitals")
})

test_that("assert_data_protection aborts when world_bank_class_key leaks under include_world_bank_class = 'no'", {
  expect_error(
    guard_with(include_world_bank_class = "no"),
    "world_bank_class_key")
  expect_error(
    guard_with(include_world_bank_class = "no"),
    "x\\$metadata\\$countries")
})

test_that("assert_data_protection aborts when the pseudonymized patient tier returns patient_id", {
  # The full fixture's patients carry `patient_id`; a reader that re-attaches it
  # at the pseudonymized tier, where the "id" column is unselected, is the
  # regression this net catches.
  expect_error(
    guard_with(include_patient = "pseudo", patient_columns = "sex"),
    "patient_id")
})

test_that("assert_data_protection passes the full patient tier carrying patient_id", {
  expect_no_error(guard_with(include_patient = "full", patient_columns = "id"))
})

test_that("assert_data_protection passes a pseudonymized tier without patient_id", {
  ds <- base_ds
  ds$patients <- ds$patients |>
    dplyr::select(!tidyselect::any_of("patient_id"))
  expect_no_error(guard_with(ds = ds, include_patient = "pseudo",
                             patient_columns = "sex"))
})

# --- pseudo / full modes must not trip the "absent" assertion ---------

test_that("assert_data_protection passes under include_department = 'pseudo' with key present", {
  expect_no_error(guard_with(include_department = "pseudo"))
})

test_that("assert_data_protection passes under include_country = 'pseudo' with key present", {
  expect_no_error(guard_with(include_country = "pseudo"))
})

test_that("assert_data_protection passes under include_world_bank_class = 'pseudo' with key present", {
  expect_no_error(guard_with(include_world_bank_class = "pseudo"))
})

# --- Cascading failures: multiple leaks in one message -----------------

test_that("assert_data_protection aborts naming multiple leak sites under include_country = 'no'", {
  # `country_key` leaks on patients, enrollments, events, hospitals, departments.
  # All five leak sites should appear in the single abort message.
  err <- tryCatch(
    guard_with(include_country = "no"),
    error = identity)
  expect_s3_class(err, "rlang_error")
  msg <- conditionMessage(err)
  expect_match(msg, "x\\$patients")
  expect_match(msg, "x\\$enrollments")
  expect_match(msg, "x\\$events")
  expect_match(msg, "x\\$metadata\\$hospitals")
  expect_match(msg, "x\\$metadata\\$departments")
})

# --- Isolated leaks: one leg on one watched table ----------------------
#
# The full-leak tests above seed every table at once, so a table dropped
# from the guardian's watch list would leave them all still aborting
# through the other tables. These hold the guardian on a lone leaked
# leg: every other copy is stripped, one pair leg stands on exactly one
# fact table, and the abort must name that table and that column.
# The expected fact tables are named here rather than read from
# `.hierarchy_fact_tables`: a watch list read back from the guardian
# would make this test blind to the entry it dropped, which is the very
# regression these isolate.

fact_tables <- c(
  "patients", "enrollments", "events",
  "admissionData", "surveillanceEndData", "sepsisData", "necData",
  "pneumoniaData", "surgeryData", "ssiData",
  "infectiousAgentFindings", "substanceDays",
  "eventNotes", "enrollment_notes")

test_that("the guardian watches every fact table", {
  expect_equal(neoipcr:::.hierarchy_fact_tables, fact_tables)
})

for (level in c("department", "hospital", "country", "world_bank_class")) {
  test_that(sprintf("a lone %s leg on a single fact table is named under its 'no' opt",
                    level), {
    meta <- switch(level,
      hospital = "departments",
      country = c("hospitals", "departments"),
      world_bank_class = c("countries", "hospitals", "departments"),
      character())
    for (tbl in fact_tables) {
      for (side in c("event_", "enrollment_")) {
        col <- paste0(side, level, "_key")
        ds <- strip_key(base_ds, paste0(level, "_key"),
                        fact_targets = fact_tables,
                        metadata_targets = meta)
        ds[[tbl]][[col]] <- 1L
        args <- list(ds = ds)
        args[[paste0("include_", level)]] <- "no"
        err <- tryCatch(do.call(guard_with, args), error = identity)
        info <- sprintf("%s carries %s", tbl, col)
        expect_true(inherits(err, "rlang_error"), info = info)
        msg <- if (inherits(err, "condition"))
          conditionMessage(err) else "<no abort>"
        expect_match(msg, paste0("x\\$", tbl), info = info)
        expect_match(msg, col, info = info)
      }
    }
  })
}

# The `event` id on events is gated by `events_cols`, and
# `test-schema-events.R` covers that gate.

# --- Full-restriction smoke -------------------------------------------

test_that("assert_data_protection passes under all-'no' opts when fact + metadata tables are honored", {
  ds <- base_ds |>
    strip_key("department_key") |>
    strip_key("hospital_key",   metadata_targets = c("departments")) |>
    strip_key("country_key",    metadata_targets = c("hospitals", "departments")) |>
    strip_key("world_bank_class_key",
              metadata_targets = c("countries", "hospitals", "departments"))

  expect_no_error(
    guard_with(
      ds                        = ds,
      patient_columns           = character(),
      include_dhis2_ids         = character(),
      include_department        = "no",
      include_hospital          = "no",
      include_country           = "no",
      include_world_bank_class  = "no"))
})

# --- Org-unit attribute values: opt-in gate + IsTestunit --------------
#
# The values tables may carry personal data, so they must be empty unless
# the caller opted into that entity's attributes and the entity is present;
# and the IsTestunit flag lives in `isTest`, never as a value row.

attrs_ds <- make_populated_test_ds(orgunit_attributes = TRUE)

test_that("assert_data_protection passes for populated attribute values when both entities are opted in", {
  expect_no_error(guard_with(
    ds = attrs_ds, include_custom_attributes = c("departments", "hospitals")))
})

test_that("assert_data_protection aborts when attribute values are populated without the opt-in", {
  expect_error(guard_with(ds = attrs_ds), "departmentAttributeValues")
  expect_error(guard_with(ds = attrs_ds), "opt-in")
  expect_error(
    guard_with(ds = attrs_ds, include_custom_attributes = "departments"),
    "hospitalAttributeValues")
})

test_that("assert_data_protection aborts when attribute values are populated for an entity the caller excluded", {
  ds <- strip_key(attrs_ds, "hospital_key", metadata_targets = "departments")
  ds$metadata$hospitals <- tibble::tibble()
  expect_error(
    guard_with(
      ds = ds, include_hospital = "no",
      include_custom_attributes = c("departments", "hospitals")),
    "hospitalAttributeValues")
})

test_that("assert_data_protection aborts when an IsTestunit row survives in a values table", {
  ds <- attrs_ds
  ds$metadata$departmentAttributeValues$attribute_code[1] <- "IsTestunit"
  expect_error(
    guard_with(
      ds = ds, include_custom_attributes = c("departments", "hospitals")),
    "IsTestunit")
})

# --- Trials -------------------------------------------------------------
#
# The trials and the department–trial link travel only on the
# `include_trials` opt-in, and the link only with departments present.

trials_ds <- base_ds
trials_ds$metadata$trials <- tibble::tibble(
  trial_key = 1L, code = "TRIAL_A", displayName = "Trial A",
  displayShortName = "TRIAL_A", displayDescription = "")
trials_ds$metadata$departmentTrials <- tibble::tibble(
  department_key = 1L, trial_key = 1L)

test_that("assert_data_protection passes for populated trials when the caller opted in", {
  expect_no_error(guard_with(ds = trials_ds, include_trials = "full"))
})

test_that("assert_data_protection aborts when the trials are populated without the opt-in", {
  expect_error(guard_with(ds = trials_ds), "x\\$metadata\\$trials")
  expect_error(guard_with(ds = trials_ds), "opt-in")
})

test_that("assert_data_protection aborts when the department–trial link is populated without departments", {
  ds <- strip_key(trials_ds, "department_key")
  ds$metadata$departments <- tibble::tibble()
  expect_error(
    guard_with(ds = ds, include_department = "no", include_trials = "full"),
    "departmentTrials")
})

test_that("assert_data_protection aborts when the department–trial link is populated without the trials opt-in", {
  # The trials themselves are empty, so the abort can only come from the link,
  # which would tell which pseudonymized departments share a trial.
  ds <- trials_ds
  ds$metadata$trials <- tibble::tibble()
  expect_error(guard_with(ds = ds), "departmentTrials")
})


# --- assert_serializable_dataset_options -----------------------------------

test_that("assert_serializable_dataset_options refuses a data frame and, for reference data, a department or trial filter", {
  plain <- dhis2_dataset_options()
  expect_invisible(neoipcr:::assert_serializable_dataset_options(
    plain, allow_department_filter = FALSE))

  listed <- dhis2_dataset_options(
    include_invalid_patients = tibble::tibble(RULE_ID = 1L))
  expect_error(
    neoipcr:::assert_serializable_dataset_options(
      listed, allow_department_filter = TRUE),
    "data frame")
  marked <- neoipcr:::serializable_dataset_options(
    listed, keep_department_filter = TRUE)
  expect_identical(marked$include_invalid_patients, "exception_list_applied")
  expect_invisible(neoipcr:::assert_serializable_dataset_options(
    marked, allow_department_filter = TRUE))

  filtered <- dhis2_dataset_options(department_filter = "DEPT_01")
  expect_error(
    neoipcr:::assert_serializable_dataset_options(
      filtered, allow_department_filter = FALSE),
    "department_filter")
  expect_invisible(neoipcr:::assert_serializable_dataset_options(
    filtered, allow_department_filter = TRUE))
  marked <- neoipcr:::serializable_dataset_options(
    filtered, keep_department_filter = FALSE)
  expect_identical(marked$department_filter, "applied")
  expect_invisible(neoipcr:::assert_serializable_dataset_options(
    marked, allow_department_filter = FALSE))

  # An empty filter applies nothing on import, so it leaves as no filter,
  # with its element in place.
  unfiltered <- dhis2_dataset_options(department_filter = character())
  marked <- neoipcr:::serializable_dataset_options(
    unfiltered, keep_department_filter = FALSE)
  expect_true("department_filter" %in% names(marked))
  expect_null(marked$department_filter)
  expect_invisible(neoipcr:::assert_serializable_dataset_options(
    marked, allow_department_filter = FALSE))

  # A trial filter selects the trial's member departments, which every user
  # can read, so reference data carries it only as the marker.
  by_trial <- dhis2_dataset_options(trial_filter = "TRIAL_A")
  expect_error(
    neoipcr:::assert_serializable_dataset_options(
      by_trial, allow_department_filter = FALSE),
    "trial_filter")
  expect_invisible(neoipcr:::assert_serializable_dataset_options(
    by_trial, allow_department_filter = TRUE))
  marked <- neoipcr:::serializable_dataset_options(
    by_trial, keep_department_filter = FALSE)
  expect_identical(marked$trial_filter, "applied")
  expect_invisible(neoipcr:::assert_serializable_dataset_options(
    marked, allow_department_filter = FALSE))
})

# --- Slots beside the public tables: the kept content stays trimmed ------

test_that("assert_data_protection aborts when a slot beside the public tables carries a column beyond its kept shape", {
  # The recount reads keys and judge columns only: the exempted findings
  # without the value their exception is taken on, the class values only as
  # the returned patients table carries them, the log without the repaired
  # value and its audit fields.
  leaked <- base_ds
  leaked$patients <- leaked$patients |>
    dplyr::select(!tidyselect::any_of(
      c("birth_weight", "total_gestation_days", "gest_age")))
  leaked$editionClassValues <- tibble::tibble(
    patient_key = 1L, birth_weight = 1200L,
    total_gestation_days = 210L, gest_age = "30+0")
  expect_error(guard_with(leaked), "editionClassValues")

  leaked <- base_ds
  leaked$validationExempted <- tibble::tibble(
    rule_id = 58L, patient_key = 1L, enrollment_key = NA_integer_,
    event_key = NA_integer_,
    context = list(tibble::tibble(gest_age = "30+7")))
  expect_error(guard_with(leaked), "validationExempted")

  # How many records of a patient the pass took out, and none of their keys.
  leaked <- base_ds
  leaked$validationRemovals <- tibble::tibble(
    patient_key = 1L, n_enrollments = 2L, n_events = 5L, enrollment_key = 1L)
  expect_error(guard_with(leaked), "validationRemovals")

  leaked <- base_ds
  leaked$reconciliationLog <- tibble::tibble(
    reconciliation_id = 3L, action = "repair", patient_key = 1L,
    enrollment_key = NA_integer_, event_key = NA_integer_,
    total_gestation_days = 210L)
  expect_error(guard_with(leaked), "reconciliationLog")

  # The admission forms the eligibility filter took out are named by their
  # events' keys, never with the day of life that took them out.
  leaked <- base_ds
  leaked$filteredAdmissions <- tibble::tibble(event_key = 1L, dol = 130L)
  expect_error(guard_with(leaked), "filteredAdmissions")

  # Slots in the shapes the import keeps pass — among them the class values
  # stripped to keys beside a patients table without the attributes.
  trimmed <- base_ds
  trimmed$patients <- trimmed$patients |>
    dplyr::select(!tidyselect::any_of(
      c("birth_weight", "total_gestation_days", "gest_age")))
  trimmed$editionClassValues <- tibble::tibble(patient_key = 1L)
  trimmed$validationExempted <- tibble::tibble(
    rule_id = 58L, patient_key = 1L, enrollment_key = NA_integer_,
    event_key = NA_integer_)
  trimmed$validationRemovals <- tibble::tibble(
    patient_key = 1L, n_enrollments = 2L, n_events = 5L)
  trimmed$reconciliationLog <- tibble::tibble(
    reconciliation_id = 3L, action = "repair", patient_key = 1L,
    enrollment_key = NA_integer_, event_key = NA_integer_)
  trimmed$filteredAdmissions <- tibble::tibble(event_key = 1L)
  expect_no_error(guard_with(trimmed))
})

test_that("an edition class slot carries only the judge columns, never an attribute the recount does not read", {
  # The recount judges by birth weight, total gestation days and the
  # gestational-age text alone. `sex` rides on the returned patients table
  # but is no judge column, so a slot that carries it re-exposes an attribute
  # the public finding tables deliberately lose. A guardian that shadows the
  # whole patients table admits this; one that keeps the four judge columns
  # the returned table also carries refuses it.
  leaked <- base_ds
  leaked$editionClassValues <- tibble::tibble(
    patient_key = 1L, birth_weight = 1500L,
    total_gestation_days = 210L, gest_age = "30+0", sex = "M")
  expect_error(guard_with(leaked), "editionClassValues")

  # The four judge columns pass in any order, since the slot's own column
  # order is what the recount's shape gate names.
  judges <- base_ds
  judges$editionClassValues <- tibble::tibble(
    gest_age = "30+0", patient_key = 1L,
    birth_weight = 1500L, total_gestation_days = 210L)
  expect_no_error(guard_with(judges))
})

# --- What the validation pass read ------------------------------------------

# A pseudonymized dataset with a finding of rule 54, whose context holds the
# two slots of a substance as `index` and, under another name, `index_other`.
pseudonymized_with_finding <- function(index = NA_integer_,
                                       index_other = NA_integer_) {
  ds <- make_pseudo_calc_test_ds()
  ds$validationResults <- tibble::tibble(
    rule_id = 54L, patient_key = 1L, enrollment_key = 1L, event_key = 2L,
    context = list(tibble::tibble(
      substance_code = "J01CA04", substance = "Amoxicillin", index = index,
      index_other = index_other, days = 2L, days_other = 3L, ab_days = 5L,
      substance_days = 5L)))
  ds
}
guard_own <- function(ds, ...)
  neoipcr:::assert_data_protection(
    ds, utils::modifyList(ds$metadata$dataset_options, list(...)))

test_that("assert_data_protection aborts when a table keeps a column the pass read beyond the returned tier", {
  expect_no_error(guard_own(make_pseudo_calc_test_ds()))
  # One column per table the pass reads at the full tier: an id, an instant, a
  # flag, a free text, and a slot.
  left <- list(
    enrollments = "enrollment", events = "createdAt",
    infectiousAgentFindings = "source", unknownPathogenNames = "name",
    substanceDays = "index")
  expect_setequal(names(left), names(neoipcr:::.pass_wide_tables()))
  for (slot in names(left)) {
    ds <- make_pseudo_calc_test_ds()
    ds[[slot]][[left[[slot]]]] <- rep("CANARY", nrow(ds[[slot]]))
    cnd <- expect_error(guard_own(ds), slot, fixed = TRUE)
    expect_match(conditionMessage(cnd), left[[slot]], fixed = TRUE)
    # The refusal names where the value stands and never the value.
    expect_no_match(conditionMessage(cnd), "CANARY", fixed = TRUE)
    # The pseudonymized tier of the table's own entity is enough.
    expect_error(
      if (slot == "enrollments") guard_own(ds, include_event = "full")
      else guard_own(ds, include_enrollment = "full"),
      slot, fixed = TRUE)
  }
})

test_that("assert_data_protection aborts when a finding's context keeps a value of such a column", {
  expect_no_error(guard_own(pseudonymized_with_finding()))
  expect_error(guard_own(pseudonymized_with_finding(index = 97L)),
               "rule 54 \\(`index`\\)")
  # Under the name the rule gives it, too.
  cnd <- expect_error(guard_own(pseudonymized_with_finding(index_other = 97L)),
                      "rule 54 \\(`index_other`\\)")
  expect_no_match(conditionMessage(cnd), "97", fixed = TRUE)
  # The slot is the event tier's to withhold, whatever the enrolments' tier.
  slot <- pseudonymized_with_finding(index = 97L)
  expect_error(guard_own(slot, include_enrollment = "full"), "rule 54 \\(`index`\\)")
  expect_no_error(guard_own(slot, include_event = "full"))

  # An instant is refused in every context, since no rule compares one: it can
  # only come from a column of the audit trail. The enrolments' `occurredAt` is
  # such an instant under the name of the event's date, which rule 3 records.
  dated <- function(value) {
    ds <- make_pseudo_calc_test_ds()
    ds$validationResults <- tibble::tibble(
      rule_id = 3L, patient_key = 1L, enrollment_key = 1L, event_key = 1L,
      context = list(tibble::tibble(
        enrolledAt = as.Date("2024-01-02"), occurredAt = value)))
    ds
  }
  expect_no_error(guard_own(dated(as.Date("2024-01-03"))))
  expect_no_error(guard_own(dated(as.POSIXct(NA))))
  cnd <- expect_error(
    guard_own(dated(as.POSIXct("2024-01-03 10:11:12", tz = "UTC"))),
    "rule 3 \\(`occurredAt`\\)")
  expect_no_match(conditionMessage(cnd), "10:11", fixed = TRUE)

  # What the full tier returns, and what a dataset without a pass holds, was
  # not read beyond it.
  slots <- pseudonymized_with_finding(index = 1L, index_other = 97L)
  expect_no_error(guard_own(slots, include_enrollment = "full",
                            include_event = "full"))
  # A dataset without a pass has no attribution slot either.
  slots$ssiAttribution <- NULL
  expect_no_error(guard_own(slots, include_invalid_patients = TRUE))
})

# --- The stored SSI attribution slot ----------------------------------------

test_that("assert_data_protection passes a dataset without the SSI attribution slot", {
  # Datasets persisted before the slot stay valid: the guardian reads the
  # slot where one is present and demands nothing where none is.
  expect_null(base_ds$ssiAttribution)
  expect_no_error(guard_with())
})

test_that("assert_data_protection passes the SSI attribution slot's declared columns", {
  # The slot's entity gate is the validation pass. Under the default
  # `include_patient = "no"` the pass does not run, the compiled schema has no
  # columns, and every stored column reads as undeclared — so a plain slot row
  # aborts on its own, whatever else is or is not added. The guardian is pinned
  # at the tier the pass runs, where the slot's declared columns stand and a
  # row carrying only them is compliant.
  ds <- base_ds
  ds$ssiAttribution <- attrib_slot_row(event_key = 91L, day = 15L,
                                       attributed_key = 1L)
  expect_no_error(guard_with(ds = ds, include_patient = "full"))
})

test_that("assert_data_protection aborts naming the undeclared SSI attribution column", {
  ds <- base_ds
  ds$ssiAttribution <- attrib_slot_row(event_key = 91L, day = 15L,
                                       attributed_key = 1L)
  ds$ssiAttribution$birth_weight <- 1200
  expect_error(guard_with(ds = ds, include_patient = "full"), "birth_weight")
})
