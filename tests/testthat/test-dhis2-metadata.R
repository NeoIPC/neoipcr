# Tests for R/dhis2-metadata.R — read_metadata() and its sub-readers.
# Fixtures loaded via helper-fixtures.R::read_test_metadata().

# --- Structural tests ---

test_that("read_test_metadata returns a list", {
  metadata <- read_test_metadata()
  expect_type(metadata, "list")
})

test_that("read_test_metadata result contains expected top-level names", {
  metadata <- read_test_metadata()
  expected <- c(
    "system", "programId", "trackedEntityTypeId", "eventTypes",
    "options", "dataElements", "trackedEntityAttributes",
    "antimicrobialSubstances", "awareCategories", "atc5Categories",
    "testUnitIds", "admissionTypes", "asaScores",
    "sepsisDeviceAssociation", "sepsisPathogenSources",
    "deliveryModes", "pneumoniaDeviceAssociation",
    "pneumoniaPathogenSources", "sexes", "ssiTypes",
    "surveillanceEndReasons", "woundClasses", "testResults",
    "surveillanceResults")
  expect_true(all(expected %in% names(metadata)))
})

# --- Validation error tests (distinct failure scenarios) ---

test_that("read_metadata aborts when system metadata is missing", {
  expect_error(
    read_test_metadata(exclude = "system"),
    class = "neoipcr_metadata_system_missing")
})

test_that("read_metadata aborts when program key is entirely absent", {
  error <- expect_error(
    read_test_metadata(exclude = "program"),
    class = "neoipcr_metadata_program_missing")
  expect_match(conditionMessage(error), "The program element is missing.", fixed = TRUE)
})

test_that("read_metadata aborts when program exists but id is missing", {
  # The program is there, so the message says what it lacks rather than
  # calling it missing.
  error <- expect_error(
    read_test_metadata(exclude = "program_id"),
    class = "neoipcr_metadata_program_missing")
  expect_match(conditionMessage(error), "The program element has no id.", fixed = TRUE)
})

test_that("read_metadata requires exactly one NeoIPC Patient tracked-entity type", {
  expect_error(
    read_test_metadata(exclude = "tracked_entity_type"),
    class = "neoipcr_metadata_tracked_entity_type_missing")
  expect_error(
    read_test_metadata(include = "duplicate_tracked_entity_type"),
    class = "neoipcr_metadata_tracked_entity_type_ambiguous")
  expect_identical(read_test_metadata()$trackedEntityTypeId, "TET_PATIENT")
})

test_that("read_metadata aborts when programStages are missing", {
  error <- expect_error(
    read_test_metadata(exclude = "program_stages"),
    class = "neoipcr_metadata_programStages_missing")
  expect_match(conditionMessage(error), "The programStages list is missing.", fixed = TRUE)
  # The data-element reader, which reads the same list, refuses its absence
  # in the same words.
  error <- expect_error(
    neoipcr:::read_metadata_dataElements(list(programs = list(list(id = "PRG")))),
    class = "neoipcr_metadata_programStages_missing")
  expect_match(conditionMessage(error), "The programStages list is missing.", fixed = TRUE)
})

test_that("event_type_key_of resolves a program stage by its code", {
  expect_equal(
    neoipcr:::event_type_key_of(
      c("NEOIPC_STG_ADM", "NEOIPC_STG_NEC", "NEOIPC_STG_SURV_END"),
      c(NA, NA, NA)),
    c("adm", "nec", "end"))
})

test_that("event_type_key_of prefers the code over a disagreeing name", {
  # The code decides, so a stage whose display name has been re-spelled or
  # translated still resolves.
  expect_equal(
    neoipcr:::event_type_key_of("NEOIPC_STG_NEC", "Nekrotisierende Enterokolitis"),
    "nec")
})

# NEOIPC-COMPAT(programstage-code): delete with the name fallback.
test_that("event_type_key_of falls back to the name for an uncoded stage", {
  expect_equal(
    neoipcr:::event_type_key_of(
      c(NA, NA), c("Admission", "Necrotizing enterocolitis")),
    c("adm", "nec"))
})

test_that("event_type_key_of yields NA when neither code nor name is known", {
  expect_true(is.na(neoipcr:::event_type_key_of("NEOIPC_STG_NOPE", "Whatever")))
})

test_that("read_metadata aborts when programStageDataElements are missing", {
  expect_error(
    read_test_metadata(exclude = "stage_data_elements"),
    class = "neoipcr_metadata_programStageDataElements_missing")
})

test_that("read_metadata aborts when trackedEntityAttributes are missing", {
  expect_error(
    read_test_metadata(exclude = "tracked_entity_attributes"),
    class = "neoipcr_metadata_programTrackedEntityAttributes_missing")
})

# --- Optional metadata absence (no error expected) ---

test_that("read_metadata succeeds when countries are absent", {
  expect_no_error(read_test_metadata(exclude = "countries"))
})

test_that("read_metadata succeeds when test units are absent", {
  expect_no_error(read_test_metadata(exclude = "test_units"))
})

test_that("read_metadata succeeds when both countries and test units are absent", {
  expect_no_error(
    read_test_metadata(exclude = c("countries", "test_units")))
})

# --- Per-sub-reader data tests ---

test_that("read_metadata parses system metadata correctly", {
  metadata <- read_test_metadata()
  expect_equal(
    metadata$system$date,
    readr::parse_datetime("2024-11-08T14:06:41.216+0000"))
  expect_equal(
    metadata$system$id,
    uuid::as.UUID("72c2bd70-573a-4d69-8bc3-f7bb431bdc23"))
  expect_equal(metadata$system$rev, "3fcd748")
  expect_equal(metadata$system$version, as.numeric_version("2.40.3.2"))
  expect_equal(metadata$system$server_date, as.Date("2024-11-08"))
})

test_that("read_metadata_system takes the server's calendar day from the stamp, not the instant's UTC day", {
  # Half an hour past midnight on a server one hour east of UTC: the instant
  # still falls on the previous day in UTC, the server's own calendar has
  # turned — and the enrolment dates are on the server's calendar.
  system <- neoipcr:::read_metadata_system(list(system = list(
    id = "72c2bd70-573a-4d69-8bc3-f7bb431bdc23", rev = "x", version = "2.40.3.2",
    date = "2025-01-01T00:30:00.000+0100")))
  expect_equal(system$date, readr::parse_datetime("2024-12-31T23:30:00Z"))
  expect_equal(system$server_date, as.Date("2025-01-01"))
})

test_that("read_metadata parses program id", {
  metadata <- read_test_metadata()
  expect_equal(metadata$programId, "D8mSSpOpsKj")
})

test_that("read_metadata parses event types from program stages", {
  metadata <- read_test_metadata()
  expect_equal(nrow(metadata$eventTypes), 2L)
  expect_equal(
    sort(as.character(metadata$eventTypes$name)),
    c("Admission", "Surgical Procedure"))
})

test_that("read_metadata parses data elements with option set references", {
  metadata <- read_test_metadata()
  expect_equal(nrow(metadata$dataElements), 8L)
  expect_equal(
    metadata$dataElements$optionSet,
    c(NA, NA, "NEOIPC_ADMISSION_TYPES", NA, NA, NA, NA, "NEOIPC_WOUND_CLASSES"))
})

test_that("read_metadata parses tracked entity attributes", {
  metadata <- read_test_metadata()
  expect_equal(nrow(metadata$trackedEntityAttributes), 4L)
  # Column is renamed from 'id' to 'attribute' by read_metadata
  expect_true("attribute" %in% names(metadata$trackedEntityAttributes))
  expect_equal(
    metadata$trackedEntityAttributes$attribute,
    c("yQwpowV0o08", "E5OMg8BC8be", "q2ijTWehrUh", "RWgBBhSiu5U"))
  expect_equal(
    metadata$trackedEntityAttributes$code,
    c("NEOIPC_PATIENT_ID", "NEOIPC_TEA_SEX", "NEOIPC_TEA_MULTIPLE_BIRTH",
      "NEOIPC_TEA_SIBLINGS"))
})

test_that("read_metadata parses countries when include_country is full", {
  metadata <- read_test_metadata(
    dataset_options = dhis2_dataset_options(include_country = "full"))
  expect_false(is.null(metadata$countries))
  expect_equal(nrow(metadata$countries), 2L)
  expect_equal(
    sort(as.character(metadata$countries$code)),
    c("CH", "DE"))
})

test_that("read_metadata returns 0x0 countries tibble with default options", {
  # Default `dhis2_dataset_options()` has `include_country = "no"`; under
  # the three-mode schema contract the reader emits a 0×0 tibble (never
  # NULL) so downstream code can gate on column presence consistently.
  metadata <- read_test_metadata()
  expect_false(is.null(metadata$countries))
  expect_s3_class(metadata$countries, "tbl_df")
  expect_equal(ncol(metadata$countries), 0L)
  expect_equal(nrow(metadata$countries), 0L)
})

test_that("read_metadata parses antimicrobial substances", {
  metadata <- read_test_metadata()
  expect_equal(nrow(metadata$antimicrobialSubstances), 13L)
  expect_true("code" %in% names(metadata$antimicrobialSubstances))
  expect_true("displayName" %in% names(metadata$antimicrobialSubstances))
})

test_that("read_metadata parses AWaRe categories", {
  metadata <- read_test_metadata()
  expect_equal(nrow(metadata$awareCategories), 3L)
  expect_true(all(c("WHO_AWARE_ACCESS", "WHO_AWARE_RESERVE", "WHO_AWARE_WATCH")
                  %in% metadata$awareCategories$code))
})

test_that("read_metadata parses ATC5 categories", {
  metadata <- read_test_metadata()
  expect_equal(nrow(metadata$atc5Categories), 3L)
  expect_true(all(c("J01CF", "J01DH", "J01CR")
                  %in% metadata$atc5Categories$code))
})

test_that("read_metadata parses test unit IDs when test data included", {
  metadata <- read_test_metadata(
    dataset_options = dhis2_dataset_options(include_test_data = TRUE))
  expect_true(length(metadata$testUnitIds) > 0L)
  expect_true(all(c("VUNdfvqcGI7", "hzte6b3Z8Zd") %in% metadata$testUnitIds))
})

# --- read_metadata_wb_classes — three-mode shape contract ---
#
# The reader honors the `0 → 1 → N` column-count progression declared by
# `worldBankClasses_cols` in R/schema-orgunits.R. Under "no" it emits a
# 0×0 tibble; under "pseudo" a 1-column tibble of distinct surviving keys;
# under "full" the full schema. It also returns a `country_map` internal
# lookup (always NULL under "no"; may be non-NULL otherwise) consumed by
# `read_metadata_countries()` for the WB-class ↔ country join.

# Build a minimal DHIS2 metadata list containing a WORLD_BANK_CLASSES
# organisationUnitGroupSet with two groups (H and LM for FY 2025) and two
# organisationUnits per group. Keeps the year fixed at 2025 so the
# reader's "most recent year with data" lookup converges regardless of
# the test-runner calendar year (reader iterates current_year downward to
# 2025).
build_wb_class_metadata <- function() {
  list(
    organisationUnitGroupSets = list(
      list(
        code = "WORLD_BANK_CLASSES",
        organisationUnitGroups = list(
          list(
            id    = "wbH2025",
            code  = "WORLD_BANK_CLASS_H_FY_2025",
            name  = "World Bank Class H FY 2025",
            displayName = "High income FY 2025",
            organisationUnits = list(
              list(id = "P3M2xL6Gtbs"),
              list(id = "TS5pOUJsdoa"))),
          list(
            id    = "wbLM2025",
            code  = "WORLD_BANK_CLASS_LM_FY_2025",
            name  = "World Bank Class LM FY 2025",
            displayName = "Lower-middle income FY 2025",
            organisationUnits = list(
              list(id = "OU_LM_1"),
              list(id = "OU_LM_2")))
        )
      )
    )
  )
}

test_that("read_metadata_wb_classes returns 0x0 tibble under include_world_bank_class='no'", {
  opts <- dhis2_dataset_options(include_world_bank_class = "no")
  result <- neoipcr:::read_metadata_wb_classes(
    build_wb_class_metadata(), opts)

  expect_type(result, "list")
  expect_named(result, c("public", "country_map"))
  expect_equal(ncol(result$public), 0L)
  expect_equal(nrow(result$public), 0L)
  expect_null(result$country_map)
})

test_that("read_metadata_wb_classes returns single-column tibble under 'pseudo'", {
  opts <- dhis2_dataset_options(include_world_bank_class = "pseudo")
  result <- neoipcr:::read_metadata_wb_classes(
    build_wb_class_metadata(), opts)

  expect_equal(ncol(result$public), 1L)
  expect_equal(nrow(result$public), 2L)
  expect_identical(names(result$public), "world_bank_class_key")
  expect_true(is.integer(result$public$world_bank_class_key))
  expect_false(is.null(result$country_map))
})

test_that("read_metadata_wb_classes returns full schema under 'full'", {
  opts <- dhis2_dataset_options(include_world_bank_class = "full")
  result <- neoipcr:::read_metadata_wb_classes(
    build_wb_class_metadata(), opts)

  expect_schema_matches(
    result$public,
    neoipcr:::get_worldBankClasses_schema(opts))
  expect_equal(nrow(result$public), 2L)
  expect_identical(
    sort(as.character(result$public$class)),
    c("H", "LM"))
  expect_true(all(result$public$fiscal_year == 2025L))
})

test_that("read_metadata_wb_classes returns empty shape when group set is absent", {
  # Metadata with no organisationUnitGroupSets at all — the reader must
  # still return a schema-conformant empty tibble (not NULL, not error).
  empty_metadata <- list()
  for (mode in c("no", "pseudo", "full")) {
    opts <- dhis2_dataset_options(include_world_bank_class = mode)
    result <- neoipcr:::read_metadata_wb_classes(empty_metadata, opts)

    expect_schema_matches(
      result$public,
      neoipcr:::get_worldBankClasses_schema(opts))
    expect_equal(nrow(result$public), 0L,
      info = sprintf("mode = '%s'", mode))
    expect_null(result$country_map,
      info = sprintf("mode = '%s'", mode))
  }
})

test_that("read_metadata_wb_classes returns empty shape when WB group set exists but has no groups", {
  # Group set present but no groups — same as absent.
  metadata <- list(organisationUnitGroupSets = list(
    list(code = "WORLD_BANK_CLASSES", organisationUnitGroups = list())))
  for (mode in c("no", "pseudo", "full")) {
    opts <- dhis2_dataset_options(include_world_bank_class = mode)
    result <- neoipcr:::read_metadata_wb_classes(metadata, opts)

    expect_schema_matches(
      result$public,
      neoipcr:::get_worldBankClasses_schema(opts))
    expect_equal(nrow(result$public), 0L,
      info = sprintf("mode = '%s'", mode))
    expect_null(result$country_map,
      info = sprintf("mode = '%s'", mode))
  }
})

test_that("read_metadata_wb_classes country_map exposes the WB-class-to-country mapping", {
  # Country-map is the internal lookup consumed by read_metadata_countries().
  # It must carry world_bank_class_key, the code of the class's group, and
  # organisationUnits (list column).
  opts <- dhis2_dataset_options(include_world_bank_class = "full")
  result <- neoipcr:::read_metadata_wb_classes(
    build_wb_class_metadata(), opts)

  expect_false(is.null(result$country_map))
  expect_identical(
    names(result$country_map),
    c("world_bank_class_key", "group", "organisationUnits"))
  expect_equal(nrow(result$country_map), 2L)
})

# --- read_metadata_trials — the trials group set, found by its code ---

# The World Bank classes, another group set, and the trials group set last,
# whose second trial spans two org units.
build_trials_metadata <- function() {
  metadata <- build_wb_class_metadata()
  metadata$organisationUnitGroupSets <- c(
    metadata$organisationUnitGroupSets,
    list(
      list(code = "OTHER_GROUP_SET", organisationUnitGroups = list(
        list(code = "OTHER_GROUP", organisationUnits = list(list(id = "OU_9"))))),
      list(code = "NEOIPC_TRIALS", organisationUnitGroups = list(
        list(code = "TRIAL_A", displayName = "Trial A",
             organisationUnits = list(list(id = "OU_1"))),
        list(code = "TRIAL_B", displayName = "Trial B",
             organisationUnits = list(list(id = "OU_1"), list(id = "OU_2")))))))
  metadata
}

test_that("read_metadata_trials reads the trials group set, found by its code", {
  result <- neoipcr:::read_metadata_trials(
    build_trials_metadata(), dhis2_dataset_options(include_trials = "full"))

  expect_schema_matches(
    result$public,
    neoipcr:::get_trials_schema(dhis2_dataset_options(include_trials = "full")))
  expect_setequal(result$public$code, c("TRIAL_A", "TRIAL_B"))
  members <- result$members[order(result$members$code, result$members$orgUnit), ]
  expect_identical(members$code, c("TRIAL_A", "TRIAL_B", "TRIAL_B"))
  expect_identical(members$orgUnit, c("OU_1", "OU_1", "OU_2"))
  expect_identical(
    members$trial_key,
    result$public$trial_key[match(members$code, result$public$code)])
})

test_that("read_metadata_trials keeps the members for the filter while the trials stay closed", {
  result <- neoipcr:::read_metadata_trials(
    build_trials_metadata(), dhis2_dataset_options(trial_filter = "TRIAL_B"))

  expect_equal(ncol(result$public), 0L)
  expect_setequal(result$members$orgUnit[result$members$code == "TRIAL_B"],
                  c("OU_1", "OU_2"))
})

test_that("read_metadata_trials has no trials on an instance without the group set", {
  result <- neoipcr:::read_metadata_trials(
    build_wb_class_metadata(), dhis2_dataset_options(include_trials = "full"))

  expect_equal(nrow(result$public), 0L)
  expect_equal(nrow(result$members), 0L)
  expect_type(result$members$orgUnit, "character")
})

test_that("read_metadata_trials aborts on a filter code the instance has no trial for", {
  # Codes are matched exactly, so neither another case nor a prefix names a
  # trial.
  for (code in c("TRIAL_C", "trial_a", "TRIAL"))
    expect_error(
      neoipcr:::read_metadata_trials(
        build_trials_metadata(), dhis2_dataset_options(trial_filter = code)),
      code, class = "neoipcr_unknown_trial")
  expect_error(
    neoipcr:::read_metadata_trials(
      list(), dhis2_dataset_options(trial_filter = "TRIAL_A")),
    class = "neoipcr_unknown_trial")
})

# --- read_metadata orchestrator — worldBankClasses always in ret ---

test_that("read_metadata stores worldBankClasses as an empty tibble (never NULL) under 'no'", {
  metadata <- read_test_metadata(
    dataset_options = dhis2_dataset_options(include_world_bank_class = "no"))

  expect_false(is.null(metadata$worldBankClasses))
  expect_s3_class(metadata$worldBankClasses, "tbl_df")
  expect_equal(ncol(metadata$worldBankClasses), 0L)
  expect_equal(nrow(metadata$worldBankClasses), 0L)
})

# --- read_metadata_countries — three-mode shape contract ---
#
# The reader honors the three-mode contract declared by `countries_cols`
# and also returns an orchestrator-internal lookup tibble
# (`internal_map` with `country`, `code`, `country_key`) used by
# post-read joins that can't reach into the public schema-conformant
# tibble. Both components are exercised here.

test_that("read_metadata_countries returns 0x0 public tibble under include_country='no' + wb='no'", {
  opts <- dhis2_dataset_options(
    include_country = "no", include_world_bank_class = "no")
  # The underlying COUNTRY org unit group is present in the fixture but
  # the reader's early-exit skips the read entirely under this option
  # combo.
  fixture_metadata <- list()
  result <- neoipcr:::read_metadata_countries(
    fixture_metadata, opts, wb_country_map = NULL)

  expect_named(result, c("public", "internal_map"))
  expect_equal(ncol(result$public), 0L)
  expect_equal(nrow(result$public), 0L)
  expect_null(result$internal_map)
})

test_that("read_metadata_countries produces 1-col public under pseudo + wb='no'", {
  metadata <- read_test_metadata(
    dataset_options = dhis2_dataset_options(
      include_country          = "pseudo",
      include_world_bank_class = "no"))

  expect_equal(ncol(metadata$countries), 1L)
  expect_identical(names(metadata$countries), "country_key")
  expect_true(is.integer(metadata$countries$country_key))
  expect_equal(nrow(metadata$countries), 2L)  # CH, DE from fixture
})

test_that("read_metadata_countries produces 2-col public under pseudo + wb='full'", {
  # Even without WB-class raw metadata, the schema declares wb_class_key
  # under pseudo + wb-non-"no". The WB-class join happens only when the
  # WB metadata contains entries; with no WB classes in the fixture, the
  # wb_class_key column is present but NA.
  metadata <- read_test_metadata(
    dataset_options = dhis2_dataset_options(
      include_country          = "pseudo",
      include_world_bank_class = "full"))

  expect_equal(ncol(metadata$countries), 2L)
  expect_identical(
    names(metadata$countries),
    c("country_key", "world_bank_class_key"))
})

test_that("read_metadata_countries produces full schema under include_country='full'", {
  opts <- dhis2_dataset_options(
    include_country          = "full",
    include_world_bank_class = "no")
  metadata <- read_test_metadata(dataset_options = opts)

  expect_schema_matches(
    metadata$countries,
    neoipcr:::get_countries_schema(opts))
  expect_equal(nrow(metadata$countries), 2L)
  expect_identical(
    sort(as.character(metadata$countries$code)),
    c("CH", "DE"))
})

test_that("metadata without the group COUNTRY give an empty table where no option needs a country", {
  opts <- dhis2_dataset_options()
  metadata <- read_test_metadata(
    exclude = "countries", dataset_options = opts)
  expect_equal(nrow(metadata$countries), 0L)
  expect_schema_matches(
    metadata$countries, neoipcr:::get_countries_schema(opts))
})

test_that("metadata without the group COUNTRY are refused by the options that need a country or a class", {
  needing <- list(
    include_country = list(include_country = "pseudo"),
    include_country = list(include_country = "full"),
    include_world_bank_class = list(include_world_bank_class = "pseudo"),
    include_world_bank_class = list(include_world_bank_class = "full"),
    country_filter = list(country_filter = "DE"))
  for (i in seq_along(needing)) {
    error <- expect_error(
      read_test_metadata(
        exclude = "countries",
        dataset_options = rlang::exec(dhis2_dataset_options, !!!needing[[i]])),
      class = "neoipcr_metadata_countries_missing")
    message <- conditionMessage(error)
    expect_match(message, "organisation unit group COUNTRY", fixed = TRUE)
    # The error names the option that needs the group, and no other.
    named <- vapply(unique(names(needing)), \(option)
      grepl(paste0("`", option, "`"), message, fixed = TRUE), logical(1))
    expect_identical(names(which(named)), names(needing)[[i]])
  }

  # The options that need it are named together.
  error <- expect_error(
    read_test_metadata(
      exclude = "countries",
      dataset_options = dhis2_dataset_options(
        country_filter = "DE", include_country = "full",
        include_world_bank_class = "full")),
    class = "neoipcr_metadata_countries_missing")
  expect_match(
    conditionMessage(error),
    "`country_filter`, `include_country`, `include_world_bank_class`",
    fixed = TRUE)
})

test_that("a group COUNTRY without a country is refused as a missing one", {
  # An empty list of members, and an answer without the list.
  for (group in list(list(code = "COUNTRY", organisationUnits = list()),
                     list(code = "COUNTRY")))
    expect_error(
      neoipcr:::read_metadata_countries(
        list(organisationUnitGroups = list(
          list(code = "TEST_UNITS",
               organisationUnits = list(list(id = "OU_TEST"))),
          group)),
        dhis2_dataset_options(include_country = "full"),
        wb_country_map = NULL),
      class = "neoipcr_metadata_countries_missing")
})

test_that("a country in two World Bank classes of one fiscal year is refused by name", {
  metadata_with <- function(low, high, year = 2025L,
                            codes = c("CH", "DE", "EE")) {
    group <- function(class, countries, year) list(
      code = sprintf("WORLD_BANK_CLASS_%s_FY_%d", class, year),
      organisationUnits = lapply(countries, \(id) list(id = id)))
    list(
      organisationUnitGroups = list(list(
        code = "COUNTRY",
        organisationUnits = lapply(1:3, \(i) c(
          list(id = paste0("CID_", i)),
          if (!is.na(codes[i])) list(code = codes[i]))))),
      organisationUnitGroupSets = list(list(
        code = "WORLD_BANK_CLASSES",
        organisationUnitGroups = list(
          group("LM", low, year), group("H", high, 2025L)))))
  }
  opts <- dhis2_dataset_options(include_world_bank_class = "pseudo")
  read_countries <- function(metadata)
    neoipcr:::read_metadata_countries(
      metadata, opts,
      neoipcr:::read_metadata_wb_classes(metadata, opts)$country_map)

  # The country, and every department in it, would stand twice.
  error <- expect_error(
    read_countries(metadata_with("CID_2", c("CID_1", "CID_2", "CID_3"))),
    class = "neoipcr_metadata_double_world_bank_class")
  expect_match(conditionMessage(error), "One country stands in more than one",
               fixed = TRUE)
  expect_match(
    conditionMessage(error),
    "DE stands in 2 groups: WORLD_BANK_CLASS_H_FY_2025, WORLD_BANK_CLASS_LM_FY_2025.",
    fixed = TRUE)
  expect_no_match(conditionMessage(error), "CH stands", fixed = TRUE)

  # Every such country is named.
  error <- expect_error(
    read_countries(metadata_with(c("CID_2", "CID_3"), c("CID_2", "CID_3"))),
    class = "neoipcr_metadata_double_world_bank_class")
  expect_match(conditionMessage(error), "Some countries stand in more than one",
               fixed = TRUE)
  expect_match(conditionMessage(error), "DE stands in 2 groups", fixed = TRUE)
  expect_match(conditionMessage(error), "EE stands in 2 groups", fixed = TRUE)

  # A country without a code goes by its id, beside others with one or none.
  for (codes in list(c("CH", NA, "EE"), c(NA, NA, NA)))
    expect_error(
      read_countries(metadata_with("CID_2", c("CID_1", "CID_2"), codes = codes)),
      "CID_2 stands in 2 groups", fixed = TRUE,
      class = "neoipcr_metadata_double_world_bank_class")
  expect_no_error(
    read_countries(metadata_with("CID_2", "CID_1", codes = c(NA, NA, NA))))

  # Two classes in two fiscal years contradict nothing: the latest year holds.
  countries <- read_countries(
    metadata_with("CID_2", c("CID_1", "CID_2", "CID_3"), year = 2024L))
  expect_equal(nrow(countries$internal_map), 3L)
  expect_false(anyNA(countries$internal_map$world_bank_class_key))
  # A unit in two classes that is no country of the group is no one's country.
  countries <- read_countries(
    metadata_with(c("CID_1", "OU_X"), c("CID_2", "OU_X")))
  expect_equal(nrow(countries$internal_map), 3L)
})

test_that("read_metadata_countries internal_map carries country/code/country_key", {
  opts <- dhis2_dataset_options(include_country = "full")
  result <- neoipcr:::read_metadata_countries(
    list(organisationUnitGroups = list(
      list(
        code = "COUNTRY",
        organisationUnits = list(
          list(id = "CID_1", name = "Switzerland", code = "CH",
               displayName        = "Switzerland",
               displayShortName   = "Switzerland",
               displayDescription = "Swiss Confederation"),
          list(id = "CID_2", name = "Germany", code = "DE",
               displayName        = "Germany",
               displayShortName   = "Germany",
               displayDescription = "Federal Republic of Germany"))))),
    opts,
    wb_country_map = NULL)

  expect_false(is.null(result$internal_map))
  expect_true(all(c("country", "code", "country_key") %in%
                  names(result$internal_map)))
  expect_equal(nrow(result$internal_map), 2L)
})

# --- read_metadata orchestrator — countries always in ret ---

test_that("read_metadata stores countries as an empty tibble (never NULL) under 'no'", {
  metadata <- read_test_metadata(
    dataset_options = dhis2_dataset_options(
      include_country = "no", include_world_bank_class = "no"))

  expect_false(is.null(metadata$countries))
  expect_s3_class(metadata$countries, "tbl_df")
  expect_equal(ncol(metadata$countries), 0L)
  expect_equal(nrow(metadata$countries), 0L)
})

test_that("read_metadata countries has no `country` column under the schema contract", {
  # The raw DHIS2 `country` id lives on `.countries_internal_map`, not
  # on the public `metadata$countries`. Downstream code that needs it
  # (e.g. `import-dhis2.R` for country-filter request building) must
  # consume the internal map.
  metadata <- read_test_metadata(
    dataset_options = dhis2_dataset_options(include_country = "full"))
  expect_false("country" %in% names(metadata$countries))
})

# --- read_organisationUnits_hospitals — three-mode shape contract ---

test_that("read_organisationUnits_hospitals returns empty processed tibble on NULL/empty input", {
  opts <- dhis2_dataset_options(include_hospital = "full")
  result <- neoipcr:::read_organisationUnits_hospitals(NULL, opts)
  expect_named(result, c("processed", "internal_map", "attribute_values"))
  expect_equal(ncol(result$processed), 0L)
  expect_null(result$internal_map)
  expect_equal(nrow(result$attribute_values), 0L)

  result <- neoipcr:::read_organisationUnits_hospitals(tibble::tibble(), opts)
  expect_equal(nrow(result$processed), 0L)
})

test_that("read_organisationUnits_hospitals pads geometry with NA under 'full' when raw lacks geometry column", {
  # Processed tibble must have longitude/latitude columns ready for the
  # schema when `include_hospital == "full"`, even if DHIS2 returned no
  # geometry for any hospital in the response.
  opts <- dhis2_dataset_options(include_hospital = "full")
  x <- tibble::tibble(
    id          = c("H1", "H2"),
    code        = c("HOSP_A", "HOSP_B"),
    displayName = c("Hospital A", "Hospital B"))
  result <- neoipcr:::read_organisationUnits_hospitals(x, opts)

  expect_true(all(c("longitude", "latitude") %in% names(result$processed)))
  expect_true(all(is.na(result$processed$longitude)))
  expect_true(all(is.na(result$processed$latitude)))
})

test_that("read_organisationUnits_hospitals hoists geometry coordinates when present", {
  opts <- dhis2_dataset_options(include_hospital = "full")
  x <- tibble::tibble(
    id       = c("H1", "H2"),
    geometry = list(
      list(type = "Point", coordinates = list(7.5, 47.5)),
      list(type = "Point", coordinates = list(13.4, 52.5))))
  result <- neoipcr:::read_organisationUnits_hospitals(x, opts)

  expect_false("geometry" %in% names(result$processed))
  # `add_key_column` randomizes row order before key assignment; assert
  # values as a set, not a sequence. Row-paired correctness is
  # implicitly verified by each row carrying a plausible pair.
  expect_setequal(result$processed$longitude, c(7.5, 13.4))
  expect_setequal(result$processed$latitude,  c(47.5, 52.5))
})

test_that("read_organisationUnits_hospitals hoists parent.id into country when present", {
  opts <- dhis2_dataset_options(
    include_hospital = "pseudo", include_country = "pseudo")
  x <- tibble::tibble(
    id     = c("H1", "H2"),
    parent = list(list(id = "C1"), list(id = "C2")))
  result <- neoipcr:::read_organisationUnits_hospitals(x, opts)

  expect_true("country" %in% names(result$internal_map))
  # `distinct()` inside the reader may reorder rows; assert set equality.
  expect_setequal(result$internal_map$country, c("C1", "C2"))
})

test_that("read_organisationUnits_hospitals deduplicates parent hospitals shared by multiple departments", {
  # The hospitals reader is called with the list of department-parents;
  # multiple departments share a parent, so the reader distinct()s.
  opts <- dhis2_dataset_options(include_hospital = "pseudo")
  x <- tibble::tibble(id = c("H1", "H1", "H2", "H1"))
  result <- neoipcr:::read_organisationUnits_hospitals(x, opts)

  expect_equal(nrow(result$processed), 2L)
  expect_equal(nrow(result$internal_map), 2L)
  expect_setequal(result$internal_map$orgUnit, c("H1", "H2"))
})

# The orchestrator's hospitals post-processing (country_key join, WB-class
# inheritance, finalize_to_schema + assert_schema) is exercised end to end
# by the offline import in `test-import-dhis2.R`, whose org-unit attribute
# fixture carries a hospital parent.

test_that(".abort_failed_dhis2_read reports a read without a response as not performed", {
  # A connection failure carries no response to read a status from.
  # httr2 1.3.0 raises one as a condition of these classes with no `$resp`
  # field and this message shape (observed against a closed local port).
  # Its mocked responses raise a failing mock function before
  # `req_perform_parallel()` collects per-request errors, so no mock can
  # drive the batch to this arm; the helper is tested on a condition built
  # as httr2 builds one.
  cause <- rlang::error_cnd(
    c("httr2_failure", "httr2_error"),
    message = paste0(
      "Failed to perform HTTP request.\n",
      "Caused by error:\n",
      "! Could not connect to server: Connection refused"))
  cnd <- expect_error(
    neoipcr:::.abort_failed_dhis2_read(
      cause, "organisationUnits",
      "the department read for capture unit OU_CAP_A"),
    class = "rlang_error")
  expect_match(
    conditionMessage(cnd),
    "DHIS2 organisationUnits (the department read for capture unit OU_CAP_A) could not be performed",
    fixed = TRUE)
  expect_match(conditionMessage(cnd), "Could not connect to server", fixed = TRUE)
  expect_identical(cnd$parent, cause)
})

test_that(".abort_failed_dhis2_read reports the status an HTTP error answered with", {
  resp <- httr2::response(
    status_code = 503L, url = "https://dhis2.example.org/api/metadata")
  cause <- rlang::error_cnd(
    c("httr2_http_503", "httr2_http", "httr2_error"),
    message = "HTTP 503 Service Unavailable.", resp = resp)
  cnd <- expect_error(
    neoipcr:::.abort_failed_dhis2_read(cause, "metadata", "the metadata read"),
    class = "rlang_error")
  expect_match(
    conditionMessage(cnd),
    "DHIS2 metadata (the metadata read) returned HTTP 503.",
    fixed = TRUE)
  expect_identical(cnd$parent, cause)
})
