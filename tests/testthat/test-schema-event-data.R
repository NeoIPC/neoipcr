# Tests for R/schema-event-data.R — the seven per-event-type data
# schemas (admissionData, surveillanceEndData, sepsisData, necData,
# pneumoniaData, surgeryData, ssiData).

# ---- Three-mode shape per type -------------------------------------------

.type_cols <- list(
  adm = neoipcr:::admissionData_cols,
  end = neoipcr:::surveillanceEndData_cols,
  bsi = neoipcr:::sepsisData_cols,
  nec = neoipcr:::necData_cols,
  hap = neoipcr:::pneumoniaData_cols,
  pro = neoipcr:::surgeryData_cols,
  ssi = neoipcr:::ssiData_cols
)

test_that("every per-event-type tibble is 0x0 under include_event = 'no'", {
  opts <- dhis2_dataset_options(include_event = "no")
  for (type in names(.type_cols)) {
    schema <- neoipcr:::compile_schema(.type_cols[[type]], opts)
    expect_equal(ncol(schema), 0L, info = type)
    expect_equal(nrow(schema), 0L, info = type)
  }
})

test_that("pseudo events child inherits links/hierarchy/isTest from events (all absent direct)", {
  # events carries enrollment_key / patient_key and the hierarchy keys
  # under "pseudo", so a per-event-type child inherits them (absent
  # directly) exactly as it does under "full". It inherits isTest the
  # same way: events carries it under "pseudo" once include_test_data is
  # set, so the child reaches the marker through its parent rather than
  # materializing it.
  opts <- dhis2_dataset_options(
    include_event = "pseudo",
    include_enrollment       = "full",
    include_patient          = "full",
    include_department       = "full",
    include_hospital         = "full",
    include_country          = "full",
    include_world_bank_class = "full",
    include_test_data        = TRUE)
  schema <- neoipcr:::compile_schema(neoipcr:::admissionData_cols, opts)
  expect_true("event_key" %in% names(schema))
  expect_false("enrollment_key" %in% names(schema))
  expect_false("patient_key"    %in% names(schema))
  expect_false(any(neoipcr:::.hierarchy_leg_names() %in% names(schema)))
  expect_false("isTest" %in% names(schema))
})

test_that("full events keeps per-event-type lean (hierarchy / links reached via events)", {
  opts <- dhis2_dataset_options(
    include_event            = "full",
    include_enrollment       = "full",
    include_patient          = "full",
    include_department       = "full",
    include_hospital         = "full",
    include_country          = "full",
    include_world_bank_class = "full",
    include_test_data        = TRUE)
  for (type in names(.type_cols)) {
    schema <- neoipcr:::compile_schema(.type_cols[[type]], opts)
    # Events already materializes all links + the hierarchy pair +
    # isTest; children inherit (absent direct) per the rule. The pair
    # is what the child would declare, so it is what the rule is
    # checked on; the plain key names are not declared on any child.
    expect_false("enrollment_key" %in% names(schema), info = type)
    expect_false("patient_key"    %in% names(schema), info = type)
    expect_false(
      any(neoipcr:::.hierarchy_leg_names() %in% names(schema)),
      info = type)
    expect_false("isTest"         %in% names(schema), info = type)
    # event_key always present
    expect_true("event_key" %in% names(schema), info = type)
  }
})

test_that("pseudo events child rows reach the parent's isTest through event_key", {
  # Under "pseudo" + include_test_data the parent events table carries
  # isTest and the per-event-type child does not, so a consumer reads the
  # marker by joining the child's event_key onto events. Pin the shapes that
  # make the join carry the marker: the parent holds the marker and the key,
  # the child holds the key and no competing copy.
  opts <- dhis2_dataset_options(
    include_event      = "pseudo",
    include_enrollment = "full",
    include_patient    = "full",
    include_test_data  = TRUE)
  events_schema <- neoipcr:::compile_schema(neoipcr:::events_cols, opts)
  child_schema <- neoipcr:::compile_schema(neoipcr:::admissionData_cols, opts)
  expect_true("isTest"    %in% names(events_schema))
  expect_true("event_key" %in% names(events_schema))
  expect_true("event_key" %in% names(child_schema))
  expect_false("isTest"   %in% names(child_schema))
})

# ---- Per-type payload coverage -------------------------------------------

test_that("admissionData: payload covers type + dol", {
  opts <- dhis2_dataset_options(include_event = "full")
  schema <- neoipcr:::compile_schema(neoipcr:::admissionData_cols, opts)
  expect_true(all(c("type", "dol") %in% names(schema)))
  expect_true(is.factor(schema$type))
  expect_identical(levels(schema$type), c("1", "2", "3"))
})

test_that("surveillanceEndData: payload covers reason + day-counter set + derived vs_days", {
  opts <- dhis2_dataset_options(include_event = "full")
  schema <- neoipcr:::compile_schema(
    neoipcr:::surveillanceEndData_cols, opts)
  expect_true(all(c(
    "reason", "patient_days", "cvc_days", "pvc_days", "vs_days",
    "inv_days", "niv_days", "ab_days", "human_milk_days",
    "kangaroo_care_days", "probiotic_days") %in% names(schema)))
  expect_identical(levels(schema$reason), c("1", "2"))
})

test_that("sepsisData: payload includes dev_ass + los + dol + all symptom flags", {
  opts <- dhis2_dataset_options(include_event = "full")
  schema <- neoipcr:::compile_schema(neoipcr:::sepsisData_cols, opts)
  expect_true(all(c(
    "dev_ass", "los", "dol",
    "acidosis", "ab_treatment", "apnoea", "bradycardia", "crp",
    "feeding_intolerance", "hyperglycaemia", "it_ratio", "interleukin",
    "irritability", "no_pos_culture", "perfusion", "platelet_count",
    "procalcitonin", "temperature", "wbc") %in% names(schema)))
  expect_identical(levels(schema$dev_ass), c("0", "1", "2"))
})

test_that("necData: sec_bsi is factor (option set KfIEzWRibj7 levels)", {
  opts <- dhis2_dataset_options(include_event = "full")
  schema <- neoipcr:::compile_schema(neoipcr:::necData_cols, opts)
  expect_true(is.factor(schema$sec_bsi))
  expect_identical(levels(schema$sec_bsi), c("1", "0", "-1"))
})

test_that("pneumoniaData: dev_ass + sec_bsi + microbiological_test_result are all factors", {
  opts <- dhis2_dataset_options(include_event = "full")
  schema <- neoipcr:::compile_schema(neoipcr:::pneumoniaData_cols, opts)
  expect_true(is.factor(schema$dev_ass))
  expect_true(is.factor(schema$sec_bsi))
  expect_true(is.factor(schema$microbiological_test_result))
  expect_identical(levels(schema$microbiological_test_result),
                   c("1", "0", "-1"))
})

test_that("surgeryData: asa_score + wound_class are factors, duration is integer", {
  opts <- dhis2_dataset_options(include_event = "full")
  schema <- neoipcr:::compile_schema(neoipcr:::surgeryData_cols, opts)
  expect_true(is.factor(schema$asa_score))
  expect_identical(levels(schema$asa_score), c("1", "2", "3", "4", "5"))
  expect_true(is.factor(schema$wound_class))
  expect_identical(levels(schema$wound_class), c("1", "2", "3", "4"))
  expect_type(schema$duration, "integer")
})

test_that("ssiData: infection_type + sec_bsi + organisms_* are all factors", {
  opts <- dhis2_dataset_options(include_event = "full")
  schema <- neoipcr:::compile_schema(neoipcr:::ssiData_cols, opts)
  expect_true(is.factor(schema$infection_type))
  expect_identical(levels(schema$infection_type), c("1", "2", "3"))
  for (col in c("sec_bsi", "organisms_superf", "organisms_deep",
                "organisms_organ")) {
    expect_true(is.factor(schema[[col]]), info = col)
  }
})

# ---- Companion-column gating -------------------------------------------

test_that("event_data_attribute_cols: five companions per DE (storedBy + createdBy + updatedBy + createdAt + updatedAt)", {
  opts_bare <- dhis2_dataset_options(include_event = "full")
  opts_user <- dhis2_dataset_options(
    include_event = "full", include_user = "full")
  opts_ts   <- dhis2_dataset_options(
    include_event = "full", include_timestamps = TRUE)
  opts_full <- dhis2_dataset_options(
    include_event = "full", include_user = "full",
    include_timestamps = TRUE)

  s_bare <- neoipcr:::compile_schema(neoipcr:::admissionData_cols, opts_bare)
  s_user <- neoipcr:::compile_schema(neoipcr:::admissionData_cols, opts_user)
  s_ts   <- neoipcr:::compile_schema(neoipcr:::admissionData_cols, opts_ts)
  s_full <- neoipcr:::compile_schema(neoipcr:::admissionData_cols, opts_full)

  # Bare opts: no include_user, no include_timestamps → no companions.
  for (suffix in c("_storedBy", "_createdBy", "_updatedBy",
                   "_createdAt", "_updatedAt"))
    expect_false(paste0("dol", suffix) %in% names(s_bare), info = suffix)

  # include_user alone → three user companions, no timestamp companions.
  expect_true("dol_storedBy"   %in% names(s_user))
  expect_true("dol_createdBy"  %in% names(s_user))
  expect_true("dol_updatedBy"  %in% names(s_user))
  expect_false("dol_createdAt" %in% names(s_user))
  expect_false("dol_updatedAt" %in% names(s_user))

  # include_timestamps alone → two timestamp companions, no user
  # companions.
  expect_false("dol_storedBy"  %in% names(s_ts))
  expect_false("dol_createdBy" %in% names(s_ts))
  expect_false("dol_updatedBy" %in% names(s_ts))
  expect_true("dol_createdAt"  %in% names(s_ts))
  expect_true("dol_updatedAt"  %in% names(s_ts))

  # Full: all five companions present. DHIS2 DataValue.java carries all
  # five audit fields (storedBy, createdBy, updatedBy, createdAt,
  # updatedAt) per data value.
  for (suffix in c("_storedBy", "_createdBy", "_updatedBy",
                   "_createdAt", "_updatedAt"))
    expect_true(paste0("dol", suffix) %in% names(s_full), info = suffix)
})

# ---- Fixture round-trips -------------------------------------------------

test_that("make_test_admission_data matches admissionData_cols schema", {
  opts <- dhis2_dataset_options(include_event = "full")
  schema <- neoipcr:::compile_schema(neoipcr:::admissionData_cols, opts)
  fixture <- make_test_admission_data(event_keys = 1:3)
  expect_schema_matches(fixture, schema)
})

test_that("make_test_surveillance_end_data matches schema (vs_days present)", {
  opts <- dhis2_dataset_options(include_event = "full")
  schema <- neoipcr:::compile_schema(
    neoipcr:::surveillanceEndData_cols, opts)
  fixture <- make_test_surveillance_end_data(event_keys = 1:3)
  expect_schema_matches(fixture, schema)
  expect_true("vs_days" %in% names(fixture))
})

test_that("make_test_sepsis_data matches schema", {
  opts <- dhis2_dataset_options(include_event = "full")
  schema <- neoipcr:::compile_schema(neoipcr:::sepsisData_cols, opts)
  fixture <- make_test_sepsis_data(event_keys = 1:3)
  expect_schema_matches(fixture, schema)
})

test_that("make_test_nec_data matches schema (sec_bsi is factor)", {
  opts <- dhis2_dataset_options(include_event = "full")
  schema <- neoipcr:::compile_schema(neoipcr:::necData_cols, opts)
  fixture <- make_test_nec_data(event_keys = 1:3)
  expect_schema_matches(fixture, schema)
  expect_true(is.factor(fixture$sec_bsi))
})

test_that("make_test_pneumonia_data matches schema", {
  opts <- dhis2_dataset_options(include_event = "full")
  schema <- neoipcr:::compile_schema(neoipcr:::pneumoniaData_cols, opts)
  fixture <- make_test_pneumonia_data(event_keys = 1:3)
  expect_schema_matches(fixture, schema)
})

test_that("make_test_surgery_data matches schema (asa_score is factor)", {
  opts <- dhis2_dataset_options(include_event = "full")
  schema <- neoipcr:::compile_schema(neoipcr:::surgeryData_cols, opts)
  fixture <- make_test_surgery_data(event_keys = 1:3)
  expect_schema_matches(fixture, schema)
  expect_true(is.factor(fixture$asa_score))
})

test_that("make_test_ssi_data matches schema", {
  opts <- dhis2_dataset_options(include_event = "full")
  schema <- neoipcr:::compile_schema(neoipcr:::ssiData_cols, opts)
  fixture <- make_test_ssi_data(event_keys = 1:3)
  expect_schema_matches(fixture, schema)
})

# ---- event_data_cols_for dispatch ---------------------------------------

test_that("event_data_cols_for dispatches every valid event_type_key", {
  for (k in c("adm", "end", "bsi", "nec", "hap", "pro", "ssi")) {
    expect_identical(
      neoipcr:::event_data_cols_for(k),
      .type_cols[[k]],
      info = k)
  }
  expect_error(
    neoipcr:::event_data_cols_for("unknown"),
    "Unknown event_type_key")
})

# ---- findings / substanceDays / unknownPathogenNames three-mode shape ---

test_that("findings_cols / substanceDays_cols / unknownPathogenNames_cols are 0x0 under include_event = 'no'", {
  opts <- dhis2_dataset_options(include_event = "no")
  for (cols in list(neoipcr:::findings_cols,
                    neoipcr:::substanceDays_cols,
                    neoipcr:::unknownPathogenNames_cols)) {
    schema <- neoipcr:::compile_schema(cols, opts)
    expect_equal(ncol(schema), 0L)
    expect_equal(nrow(schema), 0L)
  }
})

test_that("findings_cols pseudo-mode keeps PK + event_key + the infectious agent + secondary-BSI", {
  opts <- dhis2_dataset_options(
    include_event      = "pseudo",
    include_enrollment = "full",
    include_patient    = "full",
    include_test_data  = TRUE)
  schema <- neoipcr:::compile_schema(neoipcr:::findings_cols, opts)
  # PK + event_key always.
  expect_true("agent_finding_key" %in% names(schema))
  expect_true("event_key"         %in% names(schema))
  # The infectious agent, the secondary-BSI flag, and the five resistance
  # markers survive "pseudo" so the seven infectious-agent tables run on a
  # pseudonymized import; the output protects them through the minimum-cell
  # and withholding rules.
  expect_true("pathogen_key"      %in% names(schema))
  expect_true("secondary_bsi"     %in% names(schema))
  for (marker in c("3gcr", "car", "cor", "mrsa", "vre"))
    expect_true(marker %in% names(schema), info = marker)
  # The link and hierarchy keys and isTest are inherited from events,
  # which carries them all under "pseudo"; the child reaches isTest
  # through its parent, so it is absent directly.
  expect_false("enrollment_key"   %in% names(schema))
  expect_false("patient_key"      %in% names(schema))
  expect_false("isTest"           %in% names(schema))
  # The rest of the payload needs "full".
  for (col in c("index", "source", "multiple")) {
    expect_false(col %in% names(schema), info = col)
  }
})

test_that("findings_cols full-mode: source + resistance markers + multiple always declared (fixes failure #6)", {
  # Historical bug: when no surviving pathogen had a `_SOURCE` DE, the
  # reader dropped the `source` column. Schema declares it unconditionally
  # under full mode so the pre-pivot factor pinning + names_expand = TRUE
  # guarantees it emerges regardless of raw data content.
  opts <- dhis2_dataset_options(include_event = "full")
  schema <- neoipcr:::compile_schema(neoipcr:::findings_cols, opts)

  expect_true("source" %in% names(schema))
  expect_true(is.factor(schema$source))
  expect_identical(
    levels(schema$source),
    c("B", "C", "B+C", "U", "L", "U+L"))

  expect_true("multiple" %in% names(schema))
  expect_true(is.logical(schema$multiple))

  for (col in c("3gcr", "car", "cor", "mrsa", "vre")) {
    expect_true(col %in% names(schema), info = col)
    expect_true(is.factor(schema[[col]]), info = col)
    expect_identical(
      levels(schema[[col]]),
      c("no", "yes", "not_tested"),
      info = col)
  }
})

test_that("findings_cols full-mode: hierarchy keys absent via inheritance (events carries them)", {
  opts <- dhis2_dataset_options(
    include_event            = "full",
    include_enrollment       = "full",
    include_patient          = "full",
    include_department       = "full",
    include_hospital         = "full",
    include_country          = "full",
    include_world_bank_class = "full",
    include_test_data        = TRUE)
  schema <- neoipcr:::compile_schema(neoipcr:::findings_cols, opts)
  # Events already materializes these; children inherit (absent
  # directly). The hierarchy check runs on the pair the child would
  # declare, not the plain names it never declares.
  expect_false("enrollment_key" %in% names(schema))
  expect_false("patient_key"    %in% names(schema))
  expect_false(
    any(neoipcr:::.hierarchy_leg_names() %in% names(schema)))
  expect_false("isTest"         %in% names(schema))
  # Direct link + payload still present.
  expect_true("event_key"      %in% names(schema))
  expect_true("source"         %in% names(schema))
})

test_that("substanceDays_cols full-mode: index + substance_code + days declared", {
  opts <- dhis2_dataset_options(include_event = "full")
  schema <- neoipcr:::compile_schema(neoipcr:::substanceDays_cols, opts)
  expect_true(all(c("event_key", "index", "substance_code", "days")
                  %in% names(schema)))
  expect_type(schema$index, "integer")
  expect_type(schema$substance_code, "character")
  expect_type(schema$days, "integer")
})

test_that("substanceDays_cols: five audit companions on each of a slot's two values, under full events only", {
  companions <- c("_storedBy", "_createdBy", "_updatedBy",
                  "_createdAt", "_updatedAt")
  expected   <- as.vector(outer(c("substance_code", "days"), companions, paste0))

  full <- neoipcr:::compile_schema(
    neoipcr:::substanceDays_cols,
    dhis2_dataset_options(
      include_event = "full", include_user = "pseudo",
      include_timestamps = TRUE))
  expect_true(all(expected %in% names(full)))
  for (col in expected[endsWith(expected, "By")])
    expect_type(full[[col]], "integer")
  for (col in expected[endsWith(expected, "At")])
    expect_s3_class(full[[col]], "POSIXct")

  # Without the audit options there are none. Under pseudo events the
  # substance code and its days survive for `get_risk_time()`, and their
  # audit companions stay out with the rest of the full-only payload.
  bare <- neoipcr:::compile_schema(
    neoipcr:::substanceDays_cols,
    dhis2_dataset_options(include_event = "full"))
  expect_false(any(expected %in% names(bare)))
  pseudo <- neoipcr:::compile_schema(
    neoipcr:::substanceDays_cols,
    dhis2_dataset_options(
      include_event = "pseudo", include_user = "pseudo",
      include_timestamps = TRUE))
  expect_true(all(c("substance_code", "days") %in% names(pseudo)))
  expect_false(any(expected %in% names(pseudo)))
})

test_that("unknownPathogenNames_cols full-mode: agent_finding_key + name only", {
  opts <- dhis2_dataset_options(include_event = "full")
  schema <- neoipcr:::compile_schema(
    neoipcr:::unknownPathogenNames_cols, opts)
  expect_identical(names(schema), c("agent_finding_key", "name"))
  expect_type(schema$agent_finding_key, "integer")
  expect_type(schema$name, "character")
})

test_that("unknownPathogenNames_cols pseudo-mode: only agent_finding_key (name absent)", {
  opts <- dhis2_dataset_options(include_event = "pseudo")
  schema <- neoipcr:::compile_schema(
    neoipcr:::unknownPathogenNames_cols, opts)
  expect_identical(names(schema), "agent_finding_key")
})

# ---- Fixture round-trips (findings family) ------------------------------

test_that("make_test_iaf output matches findings_cols schema", {
  opts <- dhis2_dataset_options(include_event = "full")
  schema <- neoipcr:::compile_schema(neoipcr:::findings_cols, opts)
  fixture <- make_test_iaf(event_keys = 1:3)
  expect_schema_matches(fixture, schema)
})

test_that("make_test_substance_days output matches substanceDays_cols schema", {
  opts <- dhis2_dataset_options(include_event = "full")
  schema <- neoipcr:::compile_schema(neoipcr:::substanceDays_cols, opts)
  fixture <- make_test_substance_days(event_keys = 1:3)
  expect_schema_matches(fixture, schema)
})

test_that("make_test_unknown_pathogen_names output matches unknownPathogenNames_cols schema", {
  opts <- dhis2_dataset_options(include_event = "full")
  schema <- neoipcr:::compile_schema(
    neoipcr:::unknownPathogenNames_cols, opts)
  fixture <- make_test_unknown_pathogen_names(agent_finding_keys = 1:2)
  expect_schema_matches(fixture, schema)
})

# ---- split_unknown_pathogen_names behaviour -----------------------------

test_that("split_unknown_pathogen_names: empty intermediate → schema-shaped 0-row tibble", {
  opts <- dhis2_dataset_options(include_event = "full")
  # Caller never reaches the split with a 0-row, no-`name` input
  # (the reader's early-return paths handle that), but the helper
  # itself must be robust to a 0-row `name`-bearing intermediate.
  intermediate <- tibble::tibble(
    agent_finding_key = integer(0),
    name              = character(0))
  result <- neoipcr:::split_unknown_pathogen_names(intermediate, opts)
  schema <- neoipcr:::compile_schema(
    neoipcr:::unknownPathogenNames_cols, opts)
  expect_schema_matches(result, schema)
  expect_equal(nrow(result), 0L)
})

test_that("split_unknown_pathogen_names: intermediate with `name` split correctly", {
  opts <- dhis2_dataset_options(include_event = "full")
  intermediate <- tibble::tibble(
    agent_finding_key = 1:4,
    name              = c(NA_character_, "", "Custom pathogen A",
                          "Custom pathogen B"))
  result <- neoipcr:::split_unknown_pathogen_names(intermediate, opts)
  # Only non-NA, non-empty names should survive.
  expect_equal(nrow(result), 2L)
  expect_equal(result$name, c("Custom pathogen A", "Custom pathogen B"))
  expect_equal(result$agent_finding_key, c(3L, 4L))
})
