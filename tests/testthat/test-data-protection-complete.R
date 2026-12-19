# Tests for R/data-protection.R — comprehensive option-matrix coverage.
# Iterates every relevant `include_*` option against every
# tibble in a neoipcr_ds to verify the guardian's invariants hold under
# every option combination the schema contract supports.
#
# The per-entity schema-shape tests in `test-schema-*.R` verify that
# `compile_schema()` produces the right column set for each entity
# under each option value. This file verifies the *dataset-level*
# constraint: when a hierarchy key or link FK is absent from a fact
# tibble (because the relevant `include_*` gate is "no"), the
# guardian's assertion must pass (belt-and-suspenders agreement with
# the reader's schema contract).

# ---- Helper: build a schema-compliant ds for a given set of opts ----

# Build a minimal neoipcr_ds where every tibble's shape matches the
# schema for the given opts. Uses the compile_schema 0-row shape for
# each tibble rather than populating rows — the guardian's assertions
# are column-presence checks, not row-count checks.
.schema_compliant_ds <- function(opts) {
  md <- read_test_metadata(dataset_options = opts)
  md$departments     <- neoipcr:::compile_schema(neoipcr:::departments_cols, opts)
  md$hospitals       <- neoipcr:::compile_schema(neoipcr:::hospitals_cols, opts)
  md$countries       <- neoipcr:::compile_schema(neoipcr:::countries_cols, opts)
  md$worldBankClasses <- neoipcr:::compile_schema(neoipcr:::worldBankClasses_cols, opts)
  md$eventTypes      <- neoipcr:::compile_schema(neoipcr:::eventTypes_cols, opts)
  md$users           <- neoipcr:::compile_schema(neoipcr:::users_cols, opts)
  md$orgUnitAttributes <- neoipcr:::compile_schema(
    neoipcr:::orgUnitAttributes_cols, opts)
  md$departmentAttributeValues <- neoipcr:::compile_schema(
    neoipcr:::departmentAttributeValues_cols, opts)
  md$hospitalAttributeValues <- neoipcr:::compile_schema(
    neoipcr:::hospitalAttributeValues_cols, opts)
  md$trials          <- neoipcr:::compile_schema(neoipcr:::trials_cols, opts)
  md$departmentTrials <- neoipcr:::compile_schema(
    neoipcr:::departmentTrials_cols, opts)
  md$dataset_options <- opts

  make_test_ds(
    metadata    = md,
    patients    = neoipcr:::compile_schema(neoipcr:::patients_cols, opts),
    enrollments = neoipcr:::compile_schema(neoipcr:::enrollments_cols, opts),
    events      = neoipcr:::compile_schema(neoipcr:::events_cols, opts))
}


# ---- Hierarchy-key assertions across the full option matrix ----------
#
# For each of the four hierarchy keys, iterate every combination of
# that key's include_* gate value (no / pseudo / full). Under "no" the
# key must be absent from every fact tibble that the guardian checks;
# under "pseudo" / "full" the guardian passes.

hierarchy_keys <- list(
  list(key = "department_key",       opt = "include_department"),
  list(key = "hospital_key",         opt = "include_hospital"),
  list(key = "country_key",          opt = "include_country"),
  list(key = "world_bank_class_key", opt = "include_world_bank_class"))

for (hk in hierarchy_keys) {
  test_that(
    sprintf("assert_data_protection passes for %s under every gate value", hk$key), {
    for (val in c("no", "pseudo", "full")) {
      args <- stats::setNames(list(val), hk$opt)
      opts <- do.call(dhis2_dataset_options, args)
      ds   <- .schema_compliant_ds(opts)
      expect_error(
        neoipcr:::assert_data_protection(ds, opts), NA,
        info = sprintf("%s = %s", hk$opt, val))
    }
  })
}


# ---- Link-privacy gates (include_patient / enrollment / event) -------
#
# Under "no", the corresponding tibble is 0x0 and the link FK is absent
# from downstream tibbles. The guardian must pass.

link_gates <- c("include_patient", "include_enrollment", "include_event")

for (gate in link_gates) {
  test_that(
    sprintf("assert_data_protection passes for %s under every gate value", gate), {
    for (val in c("no", "pseudo", "full")) {
      args <- stats::setNames(list(val), gate)
      opts <- do.call(dhis2_dataset_options, args)
      ds   <- .schema_compliant_ds(opts)
      expect_error(
        neoipcr:::assert_data_protection(ds, opts), NA,
        info = sprintf("%s = %s", gate, val))
    }
  })
}


# ---- include_user gate -----------------------------------------------
#
# Under include_user = "no", entity-level user columns (createdBy,
# updatedBy, storedBy, completedBy) are absent from fact tibbles.
# Under "pseudo" / "full" they are present. The guardian's metadata-
# companion-column assertion also applies here: metadata tibbles must
# never carry them regardless of include_user.

test_that("assert_data_protection passes under include_user = 'no' / 'pseudo' / 'full'", {
  for (val in c("no", "pseudo", "full")) {
    opts <- dhis2_dataset_options(include_user = val)
    ds   <- .schema_compliant_ds(opts)
    expect_error(
      neoipcr:::assert_data_protection(ds, opts), NA,
      info = sprintf("include_user = %s", val))
  }
})


# ---- include_timestamps gate -----------------------------------------

test_that("assert_data_protection passes under include_timestamps = FALSE / TRUE", {
  for (val in c(FALSE, TRUE)) {
    opts <- dhis2_dataset_options(include_timestamps = val)
    ds   <- .schema_compliant_ds(opts)
    expect_error(
      neoipcr:::assert_data_protection(ds, opts), NA,
      info = sprintf("include_timestamps = %s", val))
  }
})


# ---- include_deleted gate --------------------------------------------

test_that("assert_data_protection passes under include_deleted = FALSE / TRUE", {
  for (val in c(FALSE, TRUE)) {
    opts <- dhis2_dataset_options(include_deleted = val)
    ds   <- .schema_compliant_ds(opts)
    expect_error(
      neoipcr:::assert_data_protection(ds, opts), NA,
      info = sprintf("include_deleted = %s", val))
  }
})


# ---- Most-restrictive option combination -----------------------------
#
# Everything at its most restrictive: every hierarchy gate = "no",
# every link gate = "no", include_user = "no", timestamps = FALSE,
# deleted = FALSE, dhis2_ids = empty. The ds is nearly all 0x0 tibbles.
# The guardian must pass without error.

test_that("assert_data_protection passes under maximally restrictive opts", {
  opts <- dhis2_dataset_options(
    include_department       = "no",
    include_hospital         = "no",
    include_country          = "no",
    include_world_bank_class = "no",
    include_patient          = "no",
    include_enrollment       = "no",
    include_event            = "no",
    include_user             = "no",
    include_timestamps       = FALSE,
    include_deleted          = FALSE,
    include_dhis2_ids        = character())
  ds <- .schema_compliant_ds(opts)
  expect_error(neoipcr:::assert_data_protection(ds, opts), NA)
  # Every fact tibble should be 0x0 under this config.
  expect_equal(ncol(ds$patients), 0L)
  expect_equal(ncol(ds$enrollments), 0L)
  expect_equal(ncol(ds$events), 0L)
})


# ---- Org-unit attribute values: opt-in × entity gates ----------------
#
# The values tables open only where the caller opted into an entity's
# attributes AND that entity is present. A schema-compliant shape must
# pass the guardian under every combination.

test_that("assert_data_protection passes for schema-compliant attribute-value shapes under every opt-in / gate combination", {
  for (opts in iter_dataset_options(c(
    "include_custom_attributes", "include_department", "include_hospital"))) {
    ds <- .schema_compliant_ds(opts)
    expect_error(
      neoipcr:::assert_data_protection(ds, opts), NA,
      info = sprintf(
        "include_custom_attributes=[%s], include_department=%s, include_hospital=%s",
        paste(opts$include_custom_attributes, collapse = ","),
        opts$include_department, opts$include_hospital))
  }
})

test_that("assert_data_protection passes for schema-compliant trial shapes under every opt-in / gate combination", {
  for (opts in iter_dataset_options(c("include_trials", "include_department"))) {
    ds <- .schema_compliant_ds(opts)
    expect_error(
      neoipcr:::assert_data_protection(ds, opts), NA,
      info = sprintf("include_trials=%s, include_department=%s",
                     opts$include_trials, opts$include_department))
  }
})


# ---- Option combinations across the widened pseudo tier ----------------
#
# A cancelled stay stands on its own under `include_cancelled_enrollments`,
# and a surrogate org-unit key reaches the entity tables wherever its tier is
# not "no". The guardian's dataset-level invariant must hold across those
# combinations, not only under a single gate moved at a time.

test_that("assert_data_protection passes when cancelled stays are asked, under every patient / enrollment tier", {
  for (opts in iter_dataset_options(c(
    "include_cancelled_enrollments", "include_enrollment", "include_patient"))) {
    ds <- .schema_compliant_ds(opts)
    expect_error(
      neoipcr:::assert_data_protection(ds, opts), NA,
      info = sprintf("cancelled=%s, enrollment=%s, patient=%s",
                     opts$include_cancelled_enrollments,
                     opts$include_enrollment, opts$include_patient))
  }
})

# The four org-unit tiers varied together with the patient link pinned at
# "pseudo": a surrogate org-unit key reaches the entity tables wherever its
# tier is not "no", so the guardian is exercised to confirm those keys never
# read as personal data.
test_that("assert_data_protection passes at the pseudo patient tier under every org-unit tier combination", {
  tiers <- c("no", "pseudo", "full")
  grid <- expand.grid(department = tiers, hospital = tiers,
                      country = tiers, world_bank_class = tiers,
                      stringsAsFactors = FALSE)
  for (i in seq_len(nrow(grid))) {
    opts <- dhis2_dataset_options(
      include_patient          = "pseudo",
      include_department       = grid$department[i],
      include_hospital         = grid$hospital[i],
      include_country          = grid$country[i],
      include_world_bank_class = grid$world_bank_class[i])
    ds <- .schema_compliant_ds(opts)
    expect_error(
      neoipcr:::assert_data_protection(ds, opts), NA,
      info = sprintf("dept=%s hosp=%s country=%s wbc=%s",
                     grid$department[i], grid$hospital[i],
                     grid$country[i], grid$world_bank_class[i]))
  }
})

# The property the import's patient-id guard leans on: the pseudo patient
# tier never carries the raw patient id, whatever the org-unit tiers. The
# "full" control keeps the assertion from passing vacuously — the column
# exists there, so its absence at pseudo is a real gate, not a misnaming.
test_that("patients schema never carries patient_id at the pseudo tier, under every org-unit tier combination", {
  tiers <- c("no", "pseudo", "full")
  grid <- expand.grid(department = tiers, hospital = tiers,
                      country = tiers, world_bank_class = tiers,
                      stringsAsFactors = FALSE)
  for (i in seq_len(nrow(grid))) {
    base <- list(
      include_department       = grid$department[i],
      include_hospital         = grid$hospital[i],
      include_country          = grid$country[i],
      include_world_bank_class = grid$world_bank_class[i])
    info <- sprintf("dept=%s hosp=%s country=%s wbc=%s",
                    grid$department[i], grid$hospital[i],
                    grid$country[i], grid$world_bank_class[i])

    pseudo <- do.call(dhis2_dataset_options,
                      c(list(include_patient = "pseudo"), base))
    pseudo_cols <- names(
      neoipcr:::compile_schema(neoipcr:::patients_cols, pseudo))
    expect_false("patient_id" %in% pseudo_cols, info = info)

    full <- do.call(dhis2_dataset_options,
                    c(list(include_patient = "full"), base))
    full_cols <- names(
      neoipcr:::compile_schema(neoipcr:::patients_cols, full))
    expect_true("patient_id" %in% full_cols, info = info)
  }
})
