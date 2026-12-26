# Tests for R/schema-patients.R — patients_cols and patient_attribute_cols.

# ---- patient_attribute_cols wrapper ---------------------------------------

test_that("patient_attribute_cols emits 4 atoms for trackable attrs (base + _storedBy + _createdAt + _updatedAt)", {
  cols <- neoipcr:::patient_attribute_cols("sex", factor(),
    factor_levels = character(), levels_source = "data")
  expect_length(cols, 4L)
  expect_identical(
    purrr::map_chr(cols, "name"),
    c("sex", "sex_storedBy", "sex_createdAt", "sex_updatedAt"))
})

test_that("patient_attribute_cols(trackable = FALSE) emits base atom only", {
  cols <- neoipcr:::patient_attribute_cols(
    "inactive", logical(), trackable = FALSE)
  expect_length(cols, 1L)
  expect_identical(purrr::map_chr(cols, "name"), "inactive")
})

test_that("patient_attribute_cols admits a selected attribute under 'pseudo' and keeps its per-TEA companions 'full'-only", {
  cols <- neoipcr:::patient_attribute_cols("sex", factor(),
    factor_levels = character(), levels_source = "data")
  # Open every orthogonal companion-column gate so the for-loop
  # iterates under a permissive opts. The companions have *additional*
  # predicates (include_user for _storedBy, include_timestamps for the
  # two timestamps); those are tested separately below. The base atom
  # follows the widened patient tier (present at "pseudo"); the three
  # per-TEA companions stay gated to "full".
  opts_no     <- dhis2_dataset_options(include_patient    = "no",
                                       patient_columns    = "sex",
                                       include_user       = "full",
                                       include_timestamps = TRUE)
  opts_pseudo <- dhis2_dataset_options(include_patient    = "pseudo",
                                       patient_columns    = "sex",
                                       include_user       = "full",
                                       include_timestamps = TRUE)
  opts_full   <- dhis2_dataset_options(include_patient    = "full",
                                       patient_columns    = "sex",
                                       include_user       = "full",
                                       include_timestamps = TRUE)
  expect_false(cols[[1]]$include_when(opts_no))
  expect_true(cols[[1]]$include_when(opts_pseudo))
  expect_true(cols[[1]]$include_when(opts_full))
  for (c in cols[-1]) {
    expect_false(c$include_when(opts_no))
    expect_false(c$include_when(opts_pseudo))
    expect_true(c$include_when(opts_full))
  }
})

test_that("patient_attribute_cols gates each atom by patient_columns membership", {
  cols <- neoipcr:::patient_attribute_cols("sex", factor(),
    factor_levels = character(), levels_source = "data")
  opts_with    <- dhis2_dataset_options(include_patient    = "full",
                                        patient_columns    = "sex",
                                        include_user       = "full",
                                        include_timestamps = TRUE)
  opts_without <- dhis2_dataset_options(include_patient    = "full",
                                        patient_columns    = "birth_weight",
                                        include_user       = "full",
                                        include_timestamps = TRUE)
  for (c in cols) {
    expect_true(c$include_when(opts_with))
    expect_false(c$include_when(opts_without))
  }
})

test_that("patient_id maps to 'id' patient_columns key (legacy naming)", {
  cols <- neoipcr:::patient_attribute_cols(
    "patient_id", character(), patient_columns_key = "id")
  opts_with    <- dhis2_dataset_options(include_patient = "full",
                                        patient_columns = "id")
  opts_without <- dhis2_dataset_options(include_patient = "full",
                                        patient_columns = "birth_weight")
  expect_true(cols[[1]]$include_when(opts_with))
  expect_false(cols[[1]]$include_when(opts_without))
})

test_that("patient_id survives via also_when when include_invalid_patients is a list", {
  # `transform_user_exceptions()` needs `patients$patient_id` to match
  # the records of an exception list passed as `include_invalid_patients`.
  # Schema must preserve the column under that opts combination regardless
  # of `patient_columns` membership, so the selection names another column.
  opts_id_via_list <- dhis2_dataset_options(
    include_patient          = "full",
    patient_columns          = "sex",
    include_invalid_patients = tibble::tibble(
      RULE_ID           = 1L,
      NEOIPC_PATIENT_ID = "PAT_1",
      ENROLMENT_DATE    = as.Date("2024-01-01"),
      EVENT_TYPE        = "adm",
      EVENT_DATE        = as.Date("2024-01-01")))
  schema <- neoipcr:::compile_schema(neoipcr:::patients_cols, opts_id_via_list)
  expect_true("patient_id" %in% names(schema))

  # Boolean TRUE / FALSE does not trigger the escape hatch — only an
  # exception list (a data frame) does. Under boolean TRUE the validator
  # doesn't need patient IDs for matching.
  opts_id_true_bool <- dhis2_dataset_options(
    include_patient          = "full",
    patient_columns          = "sex",
    include_invalid_patients = TRUE)
  schema_bool <- neoipcr:::compile_schema(
    neoipcr:::patients_cols, opts_id_true_bool)
  expect_false("patient_id" %in% names(schema_bool))
})

test_that("total_gestation_days pairs with gest_age (same patient_columns key)", {
  cols <- neoipcr:::patient_attribute_cols(
    "total_gestation_days", integer(), patient_columns_key = "gestational_age")
  opts_ga   <- dhis2_dataset_options(include_patient = "full",
                                     patient_columns = "gestational_age")
  opts_none <- dhis2_dataset_options(include_patient = "full",
                                     patient_columns = "sex")
  expect_true(cols[[1]]$include_when(opts_ga))
  expect_false(cols[[1]]$include_when(opts_none))
})

test_that("_storedBy companion additionally requires include_user != 'no'", {
  cols <- neoipcr:::patient_attribute_cols("sex", factor(),
    factor_levels = character(), levels_source = "data")
  storedBy <- cols[[2]]
  expect_identical(storedBy$name, "sex_storedBy")

  base_open <- list(include_patient = "full", patient_columns = "sex")
  expect_false(storedBy$include_when(
    do.call(dhis2_dataset_options, c(base_open, list(include_user = "no")))))
  expect_true(storedBy$include_when(
    do.call(dhis2_dataset_options, c(base_open, list(include_user = "pseudo")))))
  expect_true(storedBy$include_when(
    do.call(dhis2_dataset_options, c(base_open, list(include_user = "full")))))
})

test_that("_createdAt / _updatedAt companions additionally require include_timestamps", {
  cols <- neoipcr:::patient_attribute_cols("sex", factor(),
    factor_levels = character(), levels_source = "data")
  createdAt <- cols[[3]]
  updatedAt <- cols[[4]]

  base_open <- list(include_patient = "full", patient_columns = "sex")
  expect_false(createdAt$include_when(
    do.call(dhis2_dataset_options, c(base_open, list(include_timestamps = FALSE)))))
  expect_true(createdAt$include_when(
    do.call(dhis2_dataset_options, c(base_open, list(include_timestamps = TRUE)))))
  expect_false(updatedAt$include_when(
    do.call(dhis2_dataset_options, c(base_open, list(include_timestamps = FALSE)))))
  expect_true(updatedAt$include_when(
    do.call(dhis2_dataset_options, c(base_open, list(include_timestamps = TRUE)))))
})

# ---- patients_cols three-mode shape ---------------------------------------

test_that("patients_cols: 'no' mode returns 0x0 via the entity gate", {
  opts <- dhis2_dataset_options(include_patient = "no")
  schema <- neoipcr:::compile_schema(neoipcr:::patients_cols, opts)
  expect_s3_class(schema, "tbl_df")
  expect_equal(ncol(schema), 0L)
  expect_equal(nrow(schema), 0L)
})

test_that("patients_cols: 'pseudo' carries the key plus every selected attribute and no companion", {
  opts <- dhis2_dataset_options(
    include_patient = "pseudo",
    # The widened pseudo tier admits every `patient_columns` token but
    # "id". Every orthogonal id / user / timestamp / hierarchy opt-in is
    # set, and only the selected attributes ride: the entity-level id,
    # user and timestamp columns, the per-TEA companions, the
    # `department_key` link and the inherited hierarchy keys all stay
    # gated to `include_patient == "full"`.
    patient_columns          = c("sex", "birth_weight"),
    include_dhis2_ids        = "patients",
    include_user             = "full",
    include_timestamps       = TRUE,
    include_department       = "full",
    include_hospital         = "full",
    include_country          = "full",
    include_world_bank_class = "full")
  schema <- neoipcr:::compile_schema(neoipcr:::patients_cols, opts)
  # `department_key` rides at "pseudo" too (a surrogate org-unit key, its own
  # `include_department` gate open here); the id, the entity-level user /
  # timestamp columns, the per-TEA companions and the inherited hierarchy
  # keys do not.
  expect_setequal(names(schema),
                  c("patient_key", "sex", "birth_weight", "department_key"))
})

test_that("patients_cols: 'pseudo' carries department_key wherever a department tier is present, never under 'no'", {
  full <- neoipcr:::compile_schema(
    neoipcr:::patients_cols,
    dhis2_dataset_options(include_patient = "pseudo",
                          include_department = "full"))
  expect_true("department_key" %in% names(full))
  # A pseudonymized department is still a department tier: the key is the
  # surrogate an exception list's records join on within their department.
  pseudo_dept <- neoipcr:::compile_schema(
    neoipcr:::patients_cols,
    dhis2_dataset_options(include_patient = "pseudo",
                          include_department = "pseudo"))
  expect_true("department_key" %in% names(pseudo_dept))
  none <- neoipcr:::compile_schema(
    neoipcr:::patients_cols,
    dhis2_dataset_options(include_patient = "pseudo",
                          include_department = "no"))
  expect_false("department_key" %in% names(none))
})

test_that("patients_cols: 'pseudo' carries patient_id only while an exception list is resolved", {
  no_list <- neoipcr:::compile_schema(
    neoipcr:::patients_cols,
    dhis2_dataset_options(include_patient = "pseudo"))
  expect_false("patient_id" %in% names(no_list))
  # The schema admits the id only for `resolve_validation_exceptions()`; the
  # import reads it for that matching and drops it before the dataset
  # returns, so a returned pseudonymized dataset never carries it.
  list_opts <- dhis2_dataset_options(
    include_patient          = "pseudo",
    include_invalid_patients = tibble::tibble(
      RULE_ID           = integer(),
      NEOIPC_PATIENT_ID = character(),
      ENROLMENT_DATE    = as.Date(character()),
      EVENT_TYPE        = character(),
      EVENT_DATE        = as.Date(character())))
  with_list <- neoipcr:::compile_schema(neoipcr:::patients_cols, list_opts)
  expect_true("patient_id" %in% names(with_list))
})

test_that("patients_cols: 'pseudo' with an empty selection carries the key alone", {
  # Empty `patient_columns` expands to every choice only at "full". At
  # "pseudo" it selects nothing, so the tibble stays key-only even with
  # the orthogonal opt-ins open.
  opts <- dhis2_dataset_options(
    include_patient    = "pseudo",
    include_user       = "full",
    include_timestamps = TRUE,
    include_dhis2_ids  = "patients")
  schema <- neoipcr:::compile_schema(neoipcr:::patients_cols, opts)
  expect_identical(names(schema), "patient_key")
})

test_that("patients_cols: 'full' + one attribute = patient_key + that attribute + department_key", {
  # One attribute in `patient_columns` → that attribute and no companion
  # columns appear. No user/timestamp opts → no entity-level companion
  # columns. Under include_department = "full" (inheritance), departments
  # carries the hierarchy keys → patients doesn't materialize them. The
  # pass is off so it does not keep the multiple-birth columns.
  opts <- dhis2_dataset_options(
    include_patient    = "full",
    patient_columns    = "sex",
    include_invalid_patients = TRUE,
    include_department = "full",
    include_hospital   = "full",
    include_country    = "full",
    include_world_bank_class = "full")
  schema <- neoipcr:::compile_schema(neoipcr:::patients_cols, opts)
  expect_setequal(names(schema), c("patient_key", "sex", "department_key"))
})

test_that("patients_cols: trackedEntity gated on include_dhis2_ids", {
  opts_no <- dhis2_dataset_options(
    include_patient   = "full",
    include_dhis2_ids = character())
  opts_yes <- dhis2_dataset_options(
    include_patient   = "full",
    include_dhis2_ids = "patients")
  expect_false("trackedEntity" %in% names(
    neoipcr:::compile_schema(neoipcr:::patients_cols, opts_no)))
  expect_true("trackedEntity" %in% names(
    neoipcr:::compile_schema(neoipcr:::patients_cols, opts_yes)))
})

test_that("patients_cols: entity-level storedBy/createdBy/updatedBy gated on include_user", {
  base <- list(include_patient = "full")
  no_user <- do.call(dhis2_dataset_options, c(base, list(include_user = "no")))
  with_user <- do.call(dhis2_dataset_options,
                       c(base, list(include_user = "full")))
  # TrackedEntity.java carries `storedBy` at entity level, as enrollments
  # and events carry theirs, beside the per-attribute `storedBy`.
  user_cols <- c("storedBy", "createdBy", "updatedBy")
  for (col in user_cols) {
    expect_false(col %in% names(
      neoipcr:::compile_schema(neoipcr:::patients_cols, no_user)), info = col)
    expect_true(col %in% names(
      neoipcr:::compile_schema(neoipcr:::patients_cols, with_user)), info = col)
  }
})

test_that("patients_cols: entity-level timestamps gated on include_timestamps", {
  base <- list(include_patient = "full")
  no_ts <- do.call(dhis2_dataset_options,
                   c(base, list(include_timestamps = FALSE)))
  with_ts <- do.call(dhis2_dataset_options,
                     c(base, list(include_timestamps = TRUE)))
  ts_cols <- c("createdAt", "createdAtClient", "updatedAt", "updatedAtClient")
  for (col in ts_cols) {
    expect_false(col %in% names(
      neoipcr:::compile_schema(neoipcr:::patients_cols, no_ts)))
    expect_true(col %in% names(
      neoipcr:::compile_schema(neoipcr:::patients_cols, with_ts)))
  }
})

test_that("patients_cols: deleted gated on include_deleted", {
  opts_off <- dhis2_dataset_options(
    include_patient = "full", include_deleted = FALSE)
  opts_on  <- dhis2_dataset_options(
    include_patient = "full", include_deleted = TRUE)
  expect_false("deleted" %in% names(
    neoipcr:::compile_schema(neoipcr:::patients_cols, opts_off)))
  expect_true("deleted" %in% names(
    neoipcr:::compile_schema(neoipcr:::patients_cols, opts_on)))
})

# ---- Hierarchy-key inheritance --------------------------------------------
#
# The inheritance rule: patients carries a hierarchy key directly only
# when the parent (`departments_cols`) doesn't carry it. Under the
# fat-lookup departments design, `include_department = "full"` puts the
# full hierarchy on departments → patients reaches them via one-hop.
# Under narrower department modes, patients materializes the keys
# directly.

test_that("inheritance: hospital_key on patients iff departments doesn't have it", {
  # include_department = "full" + include_hospital = "full" → departments
  # has hospital_key → patients does NOT.
  opts_full_full <- dhis2_dataset_options(
    include_patient    = "full",
    include_department = "full",
    include_hospital   = "full")
  schema <- neoipcr:::compile_schema(neoipcr:::patients_cols, opts_full_full)
  expect_false("hospital_key" %in% names(schema))

  # include_department = "no" + include_hospital = "full" → departments
  # is 0×0 → patients materializes hospital_key directly.
  opts_no_full <- dhis2_dataset_options(
    include_patient    = "full",
    include_department = "no",
    include_hospital   = "full")
  schema <- neoipcr:::compile_schema(neoipcr:::patients_cols, opts_no_full)
  expect_true("hospital_key" %in% names(schema))
})

test_that("inheritance: country_key / world_bank_class_key follow the same rule", {
  # Under full-department, departments carries country_key +
  # world_bank_class_key (via the fat-lookup direct-materialization
  # predicate) → patients doesn't.
  opts_full <- dhis2_dataset_options(
    include_patient          = "full",
    include_department       = "full",
    include_hospital         = "full",
    include_country          = "full",
    include_world_bank_class = "full")
  schema <- neoipcr:::compile_schema(neoipcr:::patients_cols, opts_full)
  expect_false("country_key" %in% names(schema))
  expect_false("world_bank_class_key" %in% names(schema))

  # Under pseudo-department, departments has only department_key +
  # hospital_key → patients materializes country_key and
  # world_bank_class_key directly.
  opts_pseudo_dept <- dhis2_dataset_options(
    include_patient          = "full",
    include_department       = "pseudo",
    include_hospital         = "pseudo",
    include_country          = "pseudo",
    include_world_bank_class = "pseudo")
  schema <- neoipcr:::compile_schema(neoipcr:::patients_cols, opts_pseudo_dept)
  expect_true("country_key" %in% names(schema))
  expect_true("world_bank_class_key" %in% names(schema))
})

# ---- isTest ----------------------------------------------------------------

test_that("patients_cols: isTest gated on include_test_data at every tier", {
  # Present under include_test_data = TRUE on any tier that keeps the entity,
  # as on the enrolments and the events. A unit's test status names no
  # patient, so it is not withheld from the pseudonymized tier.
  opts_on <- dhis2_dataset_options(
    include_patient   = "full",
    include_test_data = TRUE)
  expect_true("isTest" %in% names(
    neoipcr:::compile_schema(neoipcr:::patients_cols, opts_on)))

  opts_off <- dhis2_dataset_options(
    include_patient   = "full",
    include_test_data = FALSE)
  expect_false("isTest" %in% names(
    neoipcr:::compile_schema(neoipcr:::patients_cols, opts_off)))

  # The pseudonymized tier carries the marker too, once it is opted into.
  opts_pseudo <- dhis2_dataset_options(
    include_patient   = "pseudo",
    include_test_data = TRUE)
  expect_true("isTest" %in% names(
    neoipcr:::compile_schema(neoipcr:::patients_cols, opts_pseudo)))
})

# ---- Per-TEA companion columns (DHIS2 Attribute.java semantics) ------------

test_that("patients_cols emits no _createdBy / _updatedBy on TEA attributes", {
  # DHIS2's tracker `Attribute` carries `storedBy` but no per-attribute
  # `createdBy` / `updatedBy` User objects, as the per-attribute companion
  # columns comment in `R/schema-cols-shared.R` also states.
  # `tea_attribute_cols` encodes this by emitting only `_storedBy`,
  # `_createdAt`, `_updatedAt`. Regression guard.
  declared <- purrr::map_chr(neoipcr:::patients_cols, "name")
  per_tea_attrs <- c(
    "patient_id", "sex", "birth_weight", "gest_age",
    "total_gestation_days", "delivery_mode", "siblings")
  for (attr in per_tea_attrs) {
    expect_false(paste0(attr, "_createdBy") %in% declared,
      info = sprintf("%s_createdBy must not be declared", attr))
    expect_false(paste0(attr, "_updatedBy") %in% declared,
      info = sprintf("%s_updatedBy must not be declared", attr))
    expect_true(paste0(attr, "_storedBy") %in% declared,
      info = sprintf("%s_storedBy must be declared", attr))
    expect_true(paste0(attr, "_createdAt") %in% declared,
      info = sprintf("%s_createdAt must be declared", attr))
    expect_true(paste0(attr, "_updatedAt") %in% declared,
      info = sprintf("%s_updatedAt must be declared", attr))
  }
})

test_that("patients_cols: inactive / potentialDuplicate have no companion columns", {
  declared <- purrr::map_chr(neoipcr:::patients_cols, "name")
  non_tea  <- c("inactive", "potentialDuplicate")
  for (attr in non_tea) {
    expect_true(attr %in% declared)
    expect_false(paste0(attr, "_storedBy")  %in% declared)
    expect_false(paste0(attr, "_createdAt") %in% declared)
    expect_false(paste0(attr, "_updatedAt") %in% declared)
  }
})

# ---- Fixture round-trip ---------------------------------------------------

test_that("make_test_patients output matches patients_cols schema (full mode, all attrs)", {
  opts <- dhis2_dataset_options(
    include_patient    = "full",
    patient_columns    = c("id", "sex", "birth_weight", "gestational_age",
                           "delivery_mode", "siblings"),
    include_dhis2_ids  = "patients",
    include_user       = "full",
    include_timestamps = TRUE,
    include_department = "pseudo",
    include_hospital   = "pseudo",
    include_country    = "pseudo",
    include_world_bank_class = "pseudo")
  schema <- neoipcr:::compile_schema(neoipcr:::patients_cols, opts)
  fixture <- make_test_patients(
    n = 2,
    include_patient    = "full",
    patient_columns    = c("id", "sex", "birth_weight", "gestational_age",
                           "delivery_mode", "siblings"),
    include_dhis2_ids  = "patients",
    include_user       = "full",
    include_timestamps = TRUE,
    include_department = "pseudo",
    include_hospital   = "pseudo",
    include_country    = "pseudo",
    include_world_bank_class = "pseudo")
  expect_schema_matches(fixture, schema)
})

test_that("make_test_patients output matches patients_cols schema (pseudo mode)", {
  opts <- dhis2_dataset_options(include_patient = "pseudo",
                                include_department = "no")
  schema <- neoipcr:::compile_schema(neoipcr:::patients_cols, opts)
  # The same empty selection and department tier the schema compiles from:
  # at "pseudo" with no department tier, no attribute is requested, so both
  # the schema and the fixture stay key-only.
  fixture <- make_test_patients(n = 2, include_patient = "pseudo",
                                patient_columns = character(),
                                include_department = "no")
  expect_schema_matches(fixture, schema)
  expect_identical(names(fixture), "patient_key")
})

test_that("make_test_patients carries isTest under include_test_data (round-trip)", {
  # Pin every hierarchy mode to make_test_patients' defaults ("pseudo") so
  # the compiled schema and the fixture agree on the inherited keys, and the
  # test isolates the isTest addition.
  opts <- dhis2_dataset_options(
    include_patient          = "full",
    patient_columns          = "id",
    include_dhis2_ids        = "patients",
    include_test_data        = TRUE,
    include_department       = "pseudo",
    include_hospital         = "pseudo",
    include_country          = "pseudo",
    include_world_bank_class = "pseudo")
  schema <- neoipcr:::compile_schema(neoipcr:::patients_cols, opts)
  expect_true("isTest" %in% names(schema))
  fixture <- make_test_patients(
    n                        = 2,
    include_patient          = "full",
    patient_columns          = "id",
    include_dhis2_ids        = "patients",
    include_test_data        = TRUE,
    include_department       = "pseudo",
    include_hospital         = "pseudo",
    include_country          = "pseudo",
    include_world_bank_class = "pseudo")
  expect_schema_matches(fixture, schema)
})

test_that("an empty patient_columns selects every patient column", {
  # The documented default: naming none means all of them.
  schema <- neoipcr:::compile_schema(
    neoipcr:::patients_cols,
    dhis2_dataset_options(include_patient = "full", include_invalid_patients = TRUE))
  expect_true(all(c("patient_id", "sex", "birth_weight", "gest_age", "total_gestation_days",
                    "delivery_mode", "multiple_birth", "siblings", "inactive",
                    "potentialDuplicate") %in% names(schema)))
  # Naming some selects those alone.
  schema <- neoipcr:::compile_schema(
    neoipcr:::patients_cols,
    dhis2_dataset_options(include_patient = "full", patient_columns = "sex",
                          include_invalid_patients = TRUE))
  expect_true("sex" %in% names(schema))
  expect_false(any(c("patient_id", "birth_weight", "siblings") %in% names(schema)))
})

test_that("the schema declares the multiple-birth columns by selection alone", {
  # Rule 56 reads both, but the import fetches them for its pass and drops
  # them again unless selected, so the pass does not widen the schema: with
  # or without it the selection alone decides, and the pseudonymized tier
  # carries its key only.
  with_pass <- neoipcr:::compile_schema(
    neoipcr:::patients_cols,
    dhis2_dataset_options(include_patient = "full", patient_columns = "id"))
  expect_false(any(c("multiple_birth", "siblings") %in% names(with_pass)))
  expect_false("sex" %in% names(with_pass))
  selected <- neoipcr:::compile_schema(
    neoipcr:::patients_cols,
    dhis2_dataset_options(include_patient = "full",
                          patient_columns = c("id", "multiple_birth", "siblings")))
  expect_true(all(c("multiple_birth", "siblings") %in% names(selected)))
  without_pass <- neoipcr:::compile_schema(
    neoipcr:::patients_cols,
    dhis2_dataset_options(include_patient = "full", patient_columns = "id",
                          include_invalid_patients = TRUE))
  expect_false(any(c("multiple_birth", "siblings") %in% names(without_pass)))
  pseudo <- neoipcr:::compile_schema(
    neoipcr:::patients_cols,
    dhis2_dataset_options(include_patient = "pseudo"))
  expect_named(pseudo, "patient_key")
})
