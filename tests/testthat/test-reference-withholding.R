test_that("edition normalizes to integer bounds", {
  expect_null(neoipcr:::.edition_to_bounds(NULL))

  bw <- neoipcr:::.edition_to_bounds(list(birth_weight_from = 500, birth_weight_to = 999))
  expect_identical(bw, list(birth_weight_from = 500L, birth_weight_to = 999L))

  # the forms a bound may be given in: a whole double and a numeric string both stand
  expect_identical(neoipcr:::.edition_to_bounds(list(gestational_age_from = 24))$gestational_age_from, 24L)
  expect_identical(neoipcr:::.edition_to_bounds(list(gestational_age_to = "31"))$gestational_age_to, 31L)
})

test_that("a malformed edition aborts with neoipcr_invalid_edition", {
  malformed <- list(
    "unknown name"             = "500-999 g",
    "empty list"               = list(),
    "unnamed list"             = list(500, 999),
    "unrecognized name"        = list(foo = 1),
    "duplicate name"           = list(birth_weight_from = 500, birth_weight_from = 999),
    "fraction"                 = list(birth_weight_from = 500.5),
    # The strings `as.integer()` would truncate; the options route refuses
    # them alike, so a bound enters whole through neither route or not at all.
    "fractional string"        = list(birth_weight_from = "1000.7"),
    "half string"              = list(birth_weight_from = "-0.5"),
    "out of integer range"     = list(birth_weight_from = 2^31),
    "missing value"            = list(birth_weight_from = NA),
    "non-numeric string"       = list(birth_weight_to = "abc"),
    "a vector"                 = list(birth_weight_from = c(500, 999)),
    "negative grams"           = list(birth_weight_from = -1),
    "negative weeks"           = list(gestational_age_to = -2),
    "inverted birth weight"    = list(birth_weight_from = 1499, birth_weight_to = 1000),
    "inverted gestational age" = list(gestational_age_from = 30, gestational_age_to = 25)
  )
  for (case in malformed)
    expect_error(neoipcr:::.edition_to_bounds(case), class = "neoipcr_invalid_edition")
  # The refusal of a bound beyond R's integers names that range, whatever the
  # bound is given as.
  expect_error(neoipcr:::.edition_to_bounds(list(birth_weight_to = 2^31)),
               "birth_weight_to.*must be a whole number between 0 and 2147483647",
               class = "neoipcr_invalid_edition")
  expect_error(neoipcr:::.edition_to_bounds(list(birth_weight_to = "2147483648")),
               "birth_weight_to.*must be a whole number between 0 and 2147483647",
               class = "neoipcr_invalid_edition")
})

test_that("equal bounds stand: one gram and one completed week", {
  expect_identical(
    neoipcr:::.edition_to_bounds(list(birth_weight_from = 1000, birth_weight_to = 1000)),
    list(birth_weight_from = 1000L, birth_weight_to = 1000L))
  expect_identical(
    neoipcr:::.edition_to_bounds(list(gestational_age_from = 27, gestational_age_to = 27)),
    list(gestational_age_from = 27L, gestational_age_to = 27L))
})

test_that("a NULL bound names the unbounded side", {
  # The shape a stamped result and a JSON parameter file with nulls give: the
  # unbounded sides stand NULL beside the bounded ones, and the edition reads
  # them as unbounded instead of refusing the form.
  expect_identical(
    neoipcr:::.edition_to_bounds(list(birth_weight_from = 1000, birth_weight_to = NULL,
                                      gestational_age_from = NULL, gestational_age_to = 27)),
    list(birth_weight_from = 1000L, gestational_age_to = 27L))
  expect_identical(
    neoipcr:::.edition_to_bounds(list(birth_weight_from = NULL, birth_weight_to = 999,
                                      gestational_age_from = NULL, gestational_age_to = NULL)),
    list(birth_weight_to = 999L))
  # NULL on every side bounds nothing; such an edition is the overall report.
  expect_null(
    neoipcr:::.edition_to_bounds(list(birth_weight_from = NULL, birth_weight_to = NULL,
                                      gestational_age_from = NULL, gestational_age_to = NULL)))
})

test_that("an edition with NULL bounds reports the whole import", {
  # An edition that bounds nothing on every side is the overall report, so
  # even over an import that carries bounds of its own it runs as the plain
  # calculation on that import. The bound is inclusive at the fixture's
  # heaviest recorded birth weight, so it narrows nothing that the plain
  # import keeps and the run below answers for the whole import.
  raw <- make_calc_test_ds()
  opts <- raw$metadata$dataset_options
  opts$birth_weight_to <- 2500L
  x <- neoipcr:::filter_dataset(raw, opts)
  x$metadata$dataset_options <- opts
  with_nulls <- calculate_reference_data(
    x,
    edition = list(birth_weight_from = NULL, birth_weight_to = NULL,
                   gestational_age_from = NULL, gestational_age_to = NULL),
    use_cache = FALSE)
  plain <- calculate_reference_data(x, use_cache = FALSE)
  # An edition that bounds nothing narrows nothing, so it records nothing —
  # even over an import that carries a bound of its own.
  expect_null(with_nulls$metadata$effective_analysis_period_is_whole_range_import)
  with_nulls$metadata$calculated <- NULL
  plain$metadata$calculated <- NULL
  expect_identical(with_nulls, plain)
})

test_that("a whole-range import passes and an already-bound one is refused", {
  x <- function(opts) structure(list(metadata = list(dataset_options = opts)),
                                class = "neoipcr_ds")
  whole <- function() list(birth_weight_from = NULL, birth_weight_to = NULL,
                           gestational_age_from = NULL, gestational_age_to = NULL)
  expect_invisible(neoipcr:::.assert_whole_range_import(x(whole())))

  bound <- whole(); bound$birth_weight_to <- 999L
  expect_error(neoipcr:::.assert_whole_range_import(x(bound)), class = "neoipcr_invalid_edition")
})

test_that("an edition states the whole-range import's effective analysis period", {
  # The narrowing must not shrink the surveillance period the dataset states:
  # every edition of one import states that import's period, computed before
  # the narrowing. On this fixture the edition's single infant ends its
  # surveillance on 2024-01-20, while the import's earliest end stands at
  # 2024-01-15.
  raw <- make_calc_test_ds()
  x <- neoipcr:::filter_dataset(raw, raw$metadata$dataset_options)
  ds <- calculate_reference_data(
    x,
    edition = list(birth_weight_from = 1000, birth_weight_to = 1200),
    use_cache = FALSE)
  expect_identical(ds$metadata$effective_analysis_period,
                   list(from = as.Date("2024-01-15"), to = as.Date("2024-01-20")))
  # A reader cannot tell the edition's stamped narrowing from one applied at
  # the import, so the edition records that its period is the whole-range
  # import's; a run without an edition states its own span and carries no record.
  expect_true(ds$metadata$effective_analysis_period_is_whole_range_import)
  plain <- calculate_reference_data(x, use_cache = FALSE)
  expect_identical(ds$metadata$effective_analysis_period,
                   plain$metadata$effective_analysis_period)
  expect_null(plain$metadata$effective_analysis_period_is_whole_range_import)
})

test_that("an edition bounding one side records that its period is the import's", {
  # The record stands wherever an edition bounded at least one side, not only
  # where it bounded both: 1000 g alone is a narrowing of the whole range.
  raw <- make_calc_test_ds()
  x <- neoipcr:::filter_dataset(raw, raw$metadata$dataset_options)
  ds <- calculate_reference_data(
    x, edition = list(birth_weight_from = 1000), use_cache = FALSE)
  expect_true(ds$metadata$effective_analysis_period_is_whole_range_import)
})

test_that("the record survives the metadata's serialization", {
  # The record tells the consumer of `write_json()` output whose period is the
  # whole-range import's, so it must survive the JSON round trip — as `true`
  # where an edition bounded a side, and as a key a run without an edition's
  # metadata does not hold at all.
  raw <- make_calc_test_ds()
  x <- neoipcr:::filter_dataset(raw, raw$metadata$dataset_options)
  ds <- calculate_reference_data(
    x, edition = list(birth_weight_from = 1000, birth_weight_to = 1200),
    use_cache = FALSE)
  parsed <- jsonlite::fromJSON(as.character(write_json(ds$metadata)))
  expect_identical(parsed$effective_analysis_period_is_whole_range_import, TRUE)
  plain <- calculate_reference_data(x, use_cache = FALSE)
  parsed_plain <- jsonlite::fromJSON(as.character(write_json(plain$metadata)))
  expect_null(parsed_plain$effective_analysis_period_is_whole_range_import)
})

test_that("the unknown-code warning runs on the narrowed import", {
  # A class or range edition answers for its part, so its warning names only
  # codes the part holds: this unknown code hangs off the findings of the
  # 800 g patient. A class from 1000 g excludes that patient and stays quiet,
  # exactly as the same narrowing done by hand — the options stamped,
  # `filter_dataset()` run over them — which warns just as little; and a class
  # across the 800 g keeps the patient and warns.
  raw <- make_calc_test_ds()
  raw$infectiousAgentFindings$pathogen_key[1L] <- 999999L
  x <- neoipcr:::filter_dataset(raw, raw$metadata$dataset_options)
  expect_no_warning(
    calculate_reference_data(
      x,
      edition = list(birth_weight_from = 1000, birth_weight_to = 1200),
      use_cache = FALSE),
    class = "neoipcr_unknown_infectious_agent_code")
  hand_opts <- raw$metadata$dataset_options
  hand_opts$birth_weight_from <- 1000L
  hand_opts$birth_weight_to <- 1200L
  hand_import <- neoipcr:::filter_dataset(raw, hand_opts)
  hand_import$metadata$dataset_options <- hand_opts
  expect_no_warning(
    calculate_reference_data(hand_import, use_cache = FALSE),
    class = "neoipcr_unknown_infectious_agent_code")
  expect_warning(
    calculate_reference_data(
      x,
      edition = list(birth_weight_from = 500, birth_weight_to = 900),
      use_cache = FALSE),
    class = "neoipcr_unknown_infectious_agent_code")
})

test_that("a birth-weight bound narrows a whole-range import inclusively and returns a fresh cache", {
  # Every fixture patient is 1500 g. filter_dataset also runs its post-filter,
  # which drops a patient of its own, so the raw count and a narrowed count differ
  # by the post-filter, not the bound: what proves the bound is that it is
  # inclusive, keeping every patient the un-narrowed filter keeps.
  whole <- make_populated_test_ds(n_patients = 3L)
  expect_gte(nrow(whole$patients), 1L)

  # Compute a cached denominator over the whole range, as a caller would, so its
  # entry genuinely occupies the dataset's cache before narrowing.
  neoipcr:::get_risk_time(whole)
  expect_false(is.null(neoipcr:::get_cached(whole, "risk_time")))

  baseline <- neoipcr:::.narrow_edition_import(whole, list())
  expect_gt(nrow(baseline$patients), 0L)
  inside <- neoipcr:::.narrow_edition_import(whole, list(birth_weight_from = 1500L,
                                                         birth_weight_to = 1500L))
  expect_identical(inside$patients$patient_key, baseline$patients$patient_key)

  outside <- neoipcr:::.narrow_edition_import(whole, list(birth_weight_from = 1000L,
                                                          birth_weight_to = 1499L))
  expect_identical(nrow(outside$patients), 0L)

  # filter_dataset keeps x$.cache; a fresh cache forces the builders to recompute.
  expect_null(neoipcr:::get_cached(inside, "risk_time"))
})

test_that("narrowing a whole-range import to a class equals importing at that class bound", {
  # The engine builds a class dataset by narrowing a whole-range import.
  # This proves that narrowing reads the same as importing the class directly: the
  # class 1000-1499 g keeps the 1200 g patient (PAT_1) and drops the 900 g one
  # (PAT_2), and every survivor's enrolments, events, and forms are those of the
  # kept patient on both paths. Keys are per-import pseudonyms, so the comparison
  # is on the stable public patient ids and the surviving row counts.
  conn <- dhis2_connection_options(
    session_id = "test", hostname = "dhis2.example.org")
  fx <- list(
    me                = read_fixture_text("me-nested.json"),
    metadata          = build_metadata_response("2.40.12.0",
                                                patient_eligibility = TRUE),
    organisationUnits = read_fixture_text("orgunits-departments.json"),
    trackedEntities   = read_fixture_text("tracker-trackedEntities-eligibility.json"),
    enrollments       = read_fixture_text("tracker-enrollments.json"),
    events            = read_fixture_text("tracker-events.json"))
  opts <- function(...) dhis2_dataset_options(
    include_patient             = "full",
    patient_columns             = c("id", "birth_weight"),
    include_enrollment          = "full",
    include_event               = "full",
    include_department          = "pseudo",
    include_ineligible_patients = TRUE,
    include_invalid_patients    = TRUE,
    ...)

  httr2::local_mocked_responses(new_dhis2_mock(fx)$mock)
  whole <- import_dhis2(conn, opts())
  expect_setequal(as.character(whole$patients$patient_id), c("PAT_1", "PAT_2"))

  narrowed <- neoipcr:::.narrow_edition_import(whole, list(birth_weight_from = 1000L,
                                                           birth_weight_to = 1499L))

  httr2::local_mocked_responses(new_dhis2_mock(fx)$mock)
  bounded <- import_dhis2(conn, opts(birth_weight_from = 1000, birth_weight_to = 1499))

  expect_setequal(as.character(narrowed$patients$patient_id),
                  as.character(bounded$patients$patient_id))
  expect_equal(as.character(narrowed$patients$patient_id), "PAT_1")
  expect_equal(nrow(narrowed$enrollments), nrow(bounded$enrollments))
  expect_equal(nrow(narrowed$events), nrow(bounded$events))
  expect_equal(nrow(narrowed$admissionData), nrow(bounded$admissionData))
})

test_that("calculate_reference_data accepts an edition, narrowing exactly as the manual path does", {
  # A class report runs the same reference calculation over the whole-range
  # import narrowed to the class. The result must equal the same calculation
  # over that narrowing done by hand — the options stamped, `filter_dataset()`
  # run over them, and the stamped options written back, which is what an
  # import bound by hand carries in — so `edition` is a route to the
  # narrowing, not a second computation. Its two summaries are the standing
  # exception: the edition recounts them over the part, where the hand
  # import carries the whole-range import's own, asserted on their own
  # below. A malformed edition is refused, and so is an edition with a
  # bound over an import that already carries a range bound.
  x <- make_calc_test_ds()
  # The clean fixture's validation and reconciliation summaries are all-zero
  # shapes. Counts written into them before the run tell the two paths
  # apart: the hand path carries the import's own summaries, still stating
  # the written-in 2 and 1, while the edition recounts its part's summaries,
  # which derive 0 in exactly those two cells from the kept content. The
  # paths must differ in exactly these two summaries and agree everywhere
  # else; the recount's equality with an import bounded to the part is
  # pinned by "an edition's recount equals the summaries of an import at
  # its bounds".
  recounted_validation <- x$validationSummary
  recounted_reconciliation <- x$reconciliationSummary
  x$validationSummary$n_removed[1L] <- 2L
  x$reconciliationSummary$n_repaired[1L] <- 1L
  class_bounds <- list(birth_weight_from = 1000L, birth_weight_to = 1499L)

  via_edition <- calculate_reference_data(x, edition = class_bounds, use_cache = FALSE)
  hand_opts <- x$metadata$dataset_options
  hand_opts$birth_weight_from <- class_bounds$birth_weight_from
  hand_opts$birth_weight_to <- class_bounds$birth_weight_to
  hand_import <- neoipcr:::filter_dataset(x, hand_opts)
  hand_import$metadata$dataset_options <- hand_opts
  by_hand <- calculate_reference_data(hand_import, use_cache = FALSE)
  # What the recount derives from this fixture's kept clean content is
  # exactly the all-zero summary the untouched import carried: 0 in the
  # cells where the write-ins state 2 and 1.
  expect_identical(via_edition$validationSummary, recounted_validation)
  expect_identical(via_edition$reconciliationSummary, recounted_reconciliation)
  expect_identical(by_hand$validationSummary, x$validationSummary)
  expect_identical(by_hand$reconciliationSummary, x$reconciliationSummary)
  # Each call stamps the moment it ran; the report itself is what must match.
  via_edition$metadata$calculated <- NULL
  by_hand$metadata$calculated <- NULL
  # The two paths state the surveillance run of the import each ran on, and
  # only the edition can state the whole range: the edition states the
  # whole-range import's effective analysis period, computed before the
  # narrowing, where the hand import states its own shorter one, and only the
  # edition records that its period is the import's. Those slots are asserted
  # on their own below; every other slot but the two recounted summaries
  # must match.
  expect_identical(via_edition$metadata$effective_analysis_period,
                   neoipcr:::get_effective_analysis_period(x))
  expect_identical(by_hand$metadata$effective_analysis_period,
                   neoipcr:::get_effective_analysis_period(hand_import))
  expect_true(via_edition$metadata$effective_analysis_period_is_whole_range_import)
  via_edition$metadata$effective_analysis_period <- NULL
  by_hand$metadata$effective_analysis_period <- NULL
  via_edition$metadata$effective_analysis_period_is_whole_range_import <- NULL
  # The two summaries drop out of the identity by name: they are where the
  # paths differ, asserted on their own above — the edition recounts them
  # over the part, the hand path carries the import's own.
  via_edition$validationSummary <- NULL
  via_edition$reconciliationSummary <- NULL
  by_hand$validationSummary <- NULL
  by_hand$reconciliationSummary <- NULL
  expect_identical(via_edition, by_hand)

  # A class report states its range: the result's stamped options carry the
  # class bounds the engine narrowed to, not the whole range the import came in.
  stamped <- via_edition$metadata$dataset_options
  expect_identical(stamped$birth_weight_from, 1000L)
  expect_identical(stamped$birth_weight_to, 1499L)

  default <- calculate_reference_data(x, use_cache = FALSE)
  explicit <- calculate_reference_data(x, edition = NULL, use_cache = FALSE)
  default$metadata$calculated <- NULL
  explicit$metadata$calculated <- NULL
  expect_identical(default, explicit)

  expect_error(
    calculate_reference_data(x, edition = list(birth_weight_from = "abc"),
                             use_cache = FALSE),
    class = "neoipcr_invalid_edition")
  expect_error(
    calculate_reference_data(x, edition = list(birth_weight_from = 1000.5),
                             use_cache = FALSE),
    class = "neoipcr_invalid_edition")

  bound <- x
  bound$metadata$dataset_options$birth_weight_to <- 1499L
  expect_error(
    calculate_reference_data(bound, edition = class_bounds, use_cache = FALSE),
    class = "neoipcr_invalid_edition")
})

test_that("a patient column the reference calculation reads is required of every import", {
  # The check reads the patient TABLE, never the attached options, which an
  # older persisted dataset can misdescribe. Both columns stand for every run:
  # `get_risk_time()` bins them into every table's rows and the eligibility
  # filter reads them too, so the calculation needs them with an edition or
  # without one; skipping the filter by option does not lift the requirement.
  ds <- function(patients, opts = list())
    structure(list(metadata = list(dataset_options = opts), patients = patients),
              class = "neoipcr_ds")

  only_key <- tibble::tibble(patient_key = 1:3)
  only_bw  <- tibble::tibble(patient_key = 1:3, birth_weight = c(800L, 1200L, 1500L))
  only_ga  <- tibble::tibble(patient_key = 1:3, total_gestation_days = c(200L, 300L, 400L))
  both     <- tibble::tibble(patient_key = 1:3, birth_weight = 1:3,
                             total_gestation_days = 1:3)

  for (case in list(
         list(tbl = only_bw,  lacks = "total_gestation_days"),
         list(tbl = only_ga,  lacks = "birth_weight"),
         list(tbl = only_key, lacks = "birth_weight"))) {
    err <- expect_error(
      neoipcr:::.assert_reference_import_columns(ds(case$tbl)),
      class = "neoipcr_unmet_import_options")
    expect_match(conditionMessage(err), case$lacks, fixed = TRUE)
    expect_error(
      neoipcr:::.assert_reference_import_columns(
        ds(case$tbl, opts = list(include_ineligible_patients = TRUE))),
      class = "neoipcr_unmet_import_options")
  }
  # A table missing both names both missing columns, and points at the attributes.
  both_err <- expect_error(
    neoipcr:::.assert_reference_import_columns(
      ds(only_key, opts = list(patient_columns = c("birth_weight", "gestational_age")))),
    class = "neoipcr_unmet_import_options")
  expect_match(conditionMessage(both_err), "birth_weight", fixed = TRUE)
  expect_match(conditionMessage(both_err), "total_gestation_days", fixed = TRUE)
  expect_match(conditionMessage(both_err), "gestational_age", fixed = TRUE)

  # Both columns present satisfy either configuration.
  expect_invisible(neoipcr:::.assert_reference_import_columns(ds(both)))
  expect_invisible(neoipcr:::.assert_reference_import_columns(
    ds(both, opts = list(include_ineligible_patients = TRUE))))
})

test_that("a gestational-age range narrows by completed weeks, at every edge", {
  # A coverage pin over the same narrowing the class test pins, for the
  # gestational-age side: the fixture days, week edges, equality, and the text
  # the filter coalesces when the stored total is missing.
  x <- make_calc_test_ds()
  expect_identical(x$patients$total_gestation_days, c(175L, 210L, 252L))
  keys <- x$patients$patient_key

  # `from` is inclusive at its week's first day: 25 keeps day 175, 26 drops it.
  expect_identical(
    neoipcr:::.narrow_edition_import(
      x, list(gestational_age_from = 25L, gestational_age_to = 31L))$patients$patient_key,
    keys[1:2])
  expect_identical(
    neoipcr:::.narrow_edition_import(
      x, list(gestational_age_from = 26L, gestational_age_to = 31L))$patients$patient_key,
    keys[2])
  # `to` is a completed week: 30 covers through 216, and 29 cuts at 210,
  # keeping only the 25+0 infant's 175 days.
  expect_identical(
    neoipcr:::.narrow_edition_import(
      x, list(gestational_age_from = 24L, gestational_age_to = 30L))$patients$patient_key,
    keys[1:2])
  expect_identical(
    neoipcr:::.narrow_edition_import(
      x, list(gestational_age_from = 24L, gestational_age_to = 29L))$patients$patient_key,
    keys[1])
  # Equal bounds stand, one completed week wide: 30/30 keeps exactly 210.
  expect_identical(
    neoipcr:::.narrow_edition_import(
      x, list(gestational_age_from = 30L, gestational_age_to = 30L))$patients$patient_key,
    keys[2])

  # A missing stored total beside a well-formed text narrows on the days the
  # text carries, as `filter_patients()` judges them: the same infant stands
  # or falls whatever way its gestational age was recorded.
  by_text <- x
  by_text$patients$total_gestation_days <- NA_integer_
  expect_identical(
    neoipcr:::.narrow_edition_import(
      by_text, list(gestational_age_from = 29L, gestational_age_to = 31L))$patients$patient_key,
    keys[2])

  # Eligibility reads the text too, at `filter_patients()` where the judgement
  # lives: the 2500 g infant stands on a 31+6 text and falls on a 36+0 one, as
  # a stored total of 223 or 252 days would judge it. Were the text ignored,
  # its days would be missing beside a present weight and the 31+6 infant would
  # fall. The narrowing is not the place for this: its post-filter prunes rows
  # of its own, so only the judge is asked here.
  by_elig <- by_text
  by_elig$patients$gest_age <- c("25+0", "30+0", "31+6")
  expect_identical(
    neoipcr:::filter_patients(by_elig$patients)$patient_key, keys)
  by_elig$patients$gest_age <- c("25+0", "30+0", "36+0")
  expect_identical(
    neoipcr:::filter_patients(by_elig$patients)$patient_key, keys[1:2])
})

test_that("narrowing a whole-range import to a gestational-age range equals importing at those bounds", {
  # The gestational-age twin of the class equality test. The fixture carries
  # PAT_1 at 30+0 (210 days) and PAT_2 at 27+3 (192 days), so each bound edge
  # falls on a patient's own week: `from = 27` keeps 27+3, 28 drops it; `to = 30`
  # covers 30+0, 29 ends at 29+6 and drops it. Keys are per-import pseudonyms,
  # so the comparison is on the stable public patient ids and the surviving row
  # counts. Eligibility is skipped, leaving the bound as the only filter.
  conn <- dhis2_connection_options(
    session_id = "test", hostname = "dhis2.example.org")
  fx <- list(
    me                = read_fixture_text("me-nested.json"),
    metadata          = build_metadata_response("2.40.12.0",
                                                patient_eligibility = TRUE),
    organisationUnits = read_fixture_text("orgunits-departments.json"),
    trackedEntities   = read_fixture_text("tracker-trackedEntities-eligibility.json"),
    enrollments       = read_fixture_text("tracker-enrollments.json"),
    events            = read_fixture_text("tracker-events.json"))
  opts <- function(...) dhis2_dataset_options(
    include_patient             = "full",
    patient_columns             = c("id", "gestational_age"),
    include_enrollment          = "full",
    include_event               = "full",
    include_department          = "pseudo",
    include_ineligible_patients = TRUE,
    include_invalid_patients    = TRUE,
    ...)

  httr2::local_mocked_responses(new_dhis2_mock(fx)$mock)
  whole <- import_dhis2(conn, opts())
  expect_setequal(as.character(whole$patients$patient_id), c("PAT_1", "PAT_2"))

  narrowed <- neoipcr:::.narrow_edition_import(whole, list(gestational_age_from = 28L))
  httr2::local_mocked_responses(new_dhis2_mock(fx)$mock)
  bounded <- import_dhis2(conn, opts(gestational_age_from = 28))
  expect_equal(as.character(narrowed$patients$patient_id), "PAT_1")
  expect_setequal(as.character(narrowed$patients$patient_id),
                  as.character(bounded$patients$patient_id))
  expect_equal(nrow(narrowed$enrollments), nrow(bounded$enrollments))
  expect_equal(nrow(narrowed$events), nrow(bounded$events))
  expect_equal(nrow(narrowed$admissionData), nrow(bounded$admissionData))

  narrowed <- neoipcr:::.narrow_edition_import(whole, list(gestational_age_to = 29L))
  httr2::local_mocked_responses(new_dhis2_mock(fx)$mock)
  bounded <- import_dhis2(conn, opts(gestational_age_to = 29))
  expect_equal(as.character(narrowed$patients$patient_id), "PAT_2")
  expect_setequal(as.character(narrowed$patients$patient_id),
                  as.character(bounded$patients$patient_id))
  expect_equal(nrow(narrowed$enrollments), nrow(bounded$enrollments))
  expect_equal(nrow(narrowed$events), nrow(bounded$events))
  expect_equal(nrow(narrowed$admissionData), nrow(bounded$admissionData))

  # The standing edges of the same bounds, where both patients remain: a bound
  # never drops what lies inside it, and only a pair of survivors makes the
  # row-count comparison above say more than that both sides kept one row.
  for (bound in list(list(gestational_age_from = 27L), list(gestational_age_to = 30L))) {
    narrowed <- neoipcr:::.narrow_edition_import(whole, bound)
    httr2::local_mocked_responses(new_dhis2_mock(fx)$mock)
    bounded <- import_dhis2(conn, do.call(opts, lapply(bound, as.integer)))
    expect_setequal(as.character(narrowed$patients$patient_id), c("PAT_1", "PAT_2"))
    expect_setequal(as.character(narrowed$patients$patient_id),
                    as.character(bounded$patients$patient_id))
    expect_equal(nrow(narrowed$enrollments), nrow(bounded$enrollments))
    expect_equal(nrow(narrowed$events), nrow(bounded$events))
    expect_equal(nrow(narrowed$admissionData), nrow(bounded$admissionData))
  }

  # The same pair over a patient whose stored total is absent and whose text
  # stands beside it, with reconciliation off so the import leaves it so: the
  # narrowing and the bound import both judge on the days the text carries,
  # and 29 ends before PAT_1's 30+0 — PAT_2, total 192, alone stands.
  fx_text <- fx
  fx_text$trackedEntities <-
    read_fixture_text("tracker-trackedEntities-eligibility-textonly.json")
  httr2::local_mocked_responses(new_dhis2_mock(fx_text)$mock)
  whole_text <- import_dhis2(conn, opts(reconcile = FALSE))
  expect_true(is.na(whole_text$patients$total_gestation_days[
    as.character(whole_text$patients$patient_id) == "PAT_1"]))

  narrowed <- neoipcr:::.narrow_edition_import(
    whole_text, list(gestational_age_to = 29L))
  httr2::local_mocked_responses(new_dhis2_mock(fx_text)$mock)
  bounded <- import_dhis2(conn, opts(gestational_age_to = 29, reconcile = FALSE))
  expect_equal(as.character(narrowed$patients$patient_id), "PAT_2")
  expect_setequal(as.character(narrowed$patients$patient_id),
                  as.character(bounded$patients$patient_id))

  # `from = 28` is the side that proves the text is judged: it keeps PAT_1's
  # 30+0 (210 days stand at 196). A narrowing that read the absent total alone
  # would drop the patient the bound import keeps, and the pair would fall
  # apart here rather than agree.
  narrowed <- neoipcr:::.narrow_edition_import(
    whole_text, list(gestational_age_from = 28L))
  httr2::local_mocked_responses(new_dhis2_mock(fx_text)$mock)
  bounded <- import_dhis2(conn, opts(gestational_age_from = 28, reconcile = FALSE))
  expect_equal(as.character(narrowed$patients$patient_id), "PAT_1")
  expect_setequal(as.character(narrowed$patients$patient_id),
                  as.character(bounded$patients$patient_id))
})

test_that("a joint edition bounds both sides and the result stamps both", {
  # The gestational-age side drops a patient the class keeps: the 1200 g infant
  # stands in the 500 to 1499 g class, and it is the range's 27-week bound,
  # 196 days, alone that removes its 210 days. What the joint narrowing keeps,
  # it keeps for the surviving patient on both sides: 800 g and 175 days.
  x <- make_calc_test_ds()
  joint <- list(birth_weight_from = 500L, birth_weight_to = 1499L,
                gestational_age_from = 24L, gestational_age_to = 27L)

  narrowed <- neoipcr:::.narrow_edition_import(x, joint)
  expect_identical(narrowed$patients$patient_key, x$patients$patient_key[1])
  expect_identical(narrowed$metadata$dataset_options$birth_weight_to, 1499L)
  expect_identical(narrowed$metadata$dataset_options$gestational_age_to, 27L)

  via_edition <- calculate_reference_data(x, edition = joint, use_cache = FALSE)
  hand_opts <- x$metadata$dataset_options
  for (column in names(joint))
    hand_opts[[column]] <- joint[[column]]
  hand_import <- neoipcr:::filter_dataset(x, hand_opts)
  hand_import$metadata$dataset_options <- hand_opts
  by_hand <- calculate_reference_data(hand_import, use_cache = FALSE)
  via_edition$metadata$calculated <- NULL
  by_hand$metadata$calculated <- NULL
  # The period and the record beside it are the slots the two paths state
  # differently by design: the edition's period is the whole-range import's,
  # computed before the narrowing, and only the edition records that.
  expect_identical(via_edition$metadata$effective_analysis_period,
                   neoipcr:::get_effective_analysis_period(x))
  expect_identical(by_hand$metadata$effective_analysis_period,
                   neoipcr:::get_effective_analysis_period(hand_import))
  expect_true(via_edition$metadata$effective_analysis_period_is_whole_range_import)
  via_edition$metadata$effective_analysis_period <- NULL
  by_hand$metadata$effective_analysis_period <- NULL
  via_edition$metadata$effective_analysis_period_is_whole_range_import <- NULL
  expect_identical(via_edition, by_hand)
  stamped <- via_edition$metadata$dataset_options
  expect_identical(stamped$birth_weight_from, 500L)
  expect_identical(stamped$gestational_age_to, 27L)
})

test_that("calculate_reference_data narrows a gestational-age edition exactly as the manual path does", {
  # 24 to 27, not to 30: the fixture's 210-day infant sits inside the 24-to-30
  # range, so only the 27-week bound, 196 days, makes this range drop a row —
  # eligibility has already removed the 36+0 infant, and a bound that bites no
  # patient proves nothing. The survivor, and only it, is asserted by key.
  x <- make_calc_test_ds()
  ga_range <- list(gestational_age_from = 24L, gestational_age_to = 27L)

  narrowed <- neoipcr:::.narrow_edition_import(x, ga_range)
  expect_identical(narrowed$patients$patient_key, x$patients$patient_key[1])

  via_edition <- calculate_reference_data(x, edition = ga_range, use_cache = FALSE)
  hand_opts <- x$metadata$dataset_options
  hand_opts$gestational_age_from <- ga_range$gestational_age_from
  hand_opts$gestational_age_to <- ga_range$gestational_age_to
  hand_import <- neoipcr:::filter_dataset(x, hand_opts)
  hand_import$metadata$dataset_options <- hand_opts
  by_hand <- calculate_reference_data(hand_import, use_cache = FALSE)
  via_edition$metadata$calculated <- NULL
  by_hand$metadata$calculated <- NULL
  # The period and the record beside it are the slots the two paths state
  # differently by design: the edition's period is the whole-range import's,
  # computed before the narrowing, and only the edition records that.
  expect_identical(via_edition$metadata$effective_analysis_period,
                   neoipcr:::get_effective_analysis_period(x))
  expect_identical(by_hand$metadata$effective_analysis_period,
                   neoipcr:::get_effective_analysis_period(hand_import))
  expect_true(via_edition$metadata$effective_analysis_period_is_whole_range_import)
  via_edition$metadata$effective_analysis_period <- NULL
  by_hand$metadata$effective_analysis_period <- NULL
  via_edition$metadata$effective_analysis_period_is_whole_range_import <- NULL
  expect_identical(via_edition, by_hand)

  # A range report states its range on the way out, as the class report does.
  stamped <- via_edition$metadata$dataset_options
  expect_identical(stamped$gestational_age_from, 24L)
  expect_identical(stamped$gestational_age_to, 27L)
})

test_that("the unmet-import hint names the attribute that brings each missing column", {
  # `birth_weight` arrives through the attribute `birth_weight`,
  # `total_gestation_days` through `gestational_age`. The hint names those for
  # the missing columns and nothing for the ones the import already carries:
  # naming an attribute that is already in `patient_columns` would send the
  # caller in a circle. The attribute mentions stand in backticks, which the
  # main line's column names also wear; the assertions below choose their
  # backticked words so a mention there could only come from the hint.
  ds <- function(patients, patient_columns = character())
    structure(
      list(
        metadata = list(dataset_options = list(patient_columns = patient_columns)),
        patients = patients),
      class = "neoipcr_ds")
  only_bw  <- tibble::tibble(patient_key = 1:3, birth_weight = c(800L, 1200L, 1500L))
  only_ga  <- tibble::tibble(patient_key = 1:3, total_gestation_days = c(200L, 300L, 400L))

  # Missing only `total_gestation_days`: the hint names `gestational_age`, the
  # attribute that brings it, even though the import selected no attributes.
  ga_err <- expect_error(
    neoipcr:::.assert_reference_import_columns(ds(only_bw)),
    class = "neoipcr_unmet_import_options")
  expect_match(conditionMessage(ga_err), "`gestational_age`", fixed = TRUE)
  # The same import with the `birth_weight` attribute already selected is still
  # pointed at `gestational_age` alone, not at the one it carries.
  kept_bw_err <- expect_error(
    neoipcr:::.assert_reference_import_columns(
      ds(only_bw, patient_columns = "birth_weight")),
    class = "neoipcr_unmet_import_options")
  expect_match(conditionMessage(kept_bw_err), "`gestational_age`", fixed = TRUE)
  expect_no_match(conditionMessage(kept_bw_err), "`birth_weight`", fixed = TRUE)

  # The twin, the other side: `total_gestation_days` missing beside a selected
  # `gestational_age` names `birth_weight` and not the attribute already there.
  kept_ga_err <- expect_error(
    neoipcr:::.assert_reference_import_columns(
      ds(only_ga, patient_columns = "gestational_age")),
    class = "neoipcr_unmet_import_options")
  expect_match(conditionMessage(kept_ga_err), "`birth_weight`", fixed = TRUE)
  expect_no_match(conditionMessage(kept_ga_err), "`gestational_age`", fixed = TRUE)

  # A table missing both columns is pointed at both attributes, in the order
  # the columns stand in the main line.
  key_err <- expect_error(
    neoipcr:::.assert_reference_import_columns(
      ds(tibble::tibble(patient_key = 1:3))),
    class = "neoipcr_unmet_import_options")
  expect_match(conditionMessage(key_err), "`birth_weight`, `gestational_age`",
               fixed = TRUE)
})

test_that("a patient table is refused for each column it lacks, filter on or off", {
  # A coverage pin over the refusal matrix: three one-sided tables against the
  # eligibility filter running and skipped. The check needs both columns for
  # every run, so the eligibility options decide nothing here: every table
  # missing a column is refused naming it, in both modes, and a table with
  # both columns passes in both.
  ds <- function(patients, elig_off = FALSE)
    structure(
      list(
        metadata = list(dataset_options = list(
          include_ineligible_patients = if (elig_off) TRUE else FALSE)),
        patients = patients),
      class = "neoipcr_ds")
  tabs <- list(
    only_bw  = tibble::tibble(patient_key = 1:3, birth_weight = c(800L, 1200L, 1500L)),
    only_ga  = tibble::tibble(patient_key = 1:3, total_gestation_days = c(200L, 300L, 400L)),
    only_key = tibble::tibble(patient_key = 1:3))
  both_cols <- c("birth_weight", "total_gestation_days")

  cases <- list(
    list(tbl = "only_bw",  named = "total_gestation_days"),
    list(tbl = "only_ga",  named = "birth_weight"),
    list(tbl = "only_key", named = both_cols))

  for (case in cases) {
    for (mode in c("on", "off")) {
      dsx <- ds(tabs[[case$tbl]], elig_off = (mode == "off"))
      err <- expect_error(
        neoipcr:::.assert_reference_import_columns(dsx),
        class = "neoipcr_unmet_import_options")
      for (col in case$named)
        expect_match(conditionMessage(err), paste0("`", col, "`"), fixed = TRUE)
    }
  }
  # A table with both columns passes in both modes.
  full <- tibble::tibble(patient_key = 1:3, birth_weight = 1:3,
                         total_gestation_days = 1:3)
  expect_invisible(neoipcr:::.assert_reference_import_columns(ds(full)))
  expect_invisible(neoipcr:::.assert_reference_import_columns(
    ds(full, elig_off = TRUE)))
})

test_that("calculate_reference_data refuses an import whose patient column it lacks", {
  # Removing the column stands for a patient_columns selection without the
  # attribute: the import carries only what the selection names. The refusal
  # must come before any narrowing, so an import whose other tables cannot
  # sustain the calculation still raises the import error, not a downstream
  # one. The calculation reads both columns whatever the edition — even with
  # none — so each import missing one is refused for every edition, the
  # whole-range run included.
  x <- make_calc_test_ds()
  no_bw <- x
  no_bw$patients$birth_weight <- NULL
  no_ga <- x
  no_ga$patients$total_gestation_days <- NULL
  for (edition in list(NULL,
                       list(birth_weight_from = 500L, birth_weight_to = 999L),
                       list(gestational_age_from = 24L, gestational_age_to = 27L))) {
    expect_error(
      calculate_reference_data(no_bw, edition = edition, use_cache = FALSE),
      class = "neoipcr_unmet_import_options")
    expect_error(
      calculate_reference_data(no_ga, edition = edition, use_cache = FALSE),
      class = "neoipcr_unmet_import_options")
  }
  # A table carrying only the key lacks both columns: the refusal names both
  # on the main line and both attributes on the hint, in the order they stand.
  x$patients <- tibble::tibble(patient_key = x$patients$patient_key)
  err_key <- expect_error(
    calculate_reference_data(x, use_cache = FALSE),
    class = "neoipcr_unmet_import_options")
  expect_match(conditionMessage(err_key), "`birth_weight`, `total_gestation_days`",
               fixed = TRUE)
  expect_match(conditionMessage(err_key), "`birth_weight`, `gestational_age`",
               fixed = TRUE)
})

test_that("calculate_department_data refuses an import whose patient column it lacks", {
  # The department calculation reads both columns through the same binning
  # mutate as the reference calculation, so it refuses the same imports the
  # same way: the patient table decides, not the entry point the caller chose.
  # Removing a column stands for a `patient_columns` selection without the
  # attribute, and the refusal must come before the calculation reads the
  # patient columns, so an import missing one raises the import error naming
  # it and never a "not found in `.data`". The hint names the attribute of
  # the missing column alone, so `gestational_age` in a refusal can only
  # come from the hint, as the direct assertions above match as well.
  x <- make_calc_test_ds()
  no_bw <- x
  no_bw$patients$birth_weight <- NULL
  no_ga <- x
  no_ga$patients$total_gestation_days <- NULL
  err_bw <- expect_error(
    calculate_department_data(no_bw, use_cache = FALSE),
    class = "neoipcr_unmet_import_options")
  expect_match(conditionMessage(err_bw), "calculate_department_data", fixed = TRUE)
  expect_match(conditionMessage(err_bw), "`birth_weight`", fixed = TRUE)
  expect_no_match(conditionMessage(err_bw), "`gestational_age`", fixed = TRUE)
  expect_no_match(conditionMessage(err_bw), "`total_gestation_days`", fixed = TRUE)
  err_ga <- expect_error(
    calculate_department_data(no_ga, use_cache = FALSE),
    class = "neoipcr_unmet_import_options")
  expect_match(conditionMessage(err_ga), "`total_gestation_days`", fixed = TRUE)
  expect_match(conditionMessage(err_ga), "`gestational_age`", fixed = TRUE)
  expect_no_match(conditionMessage(err_ga), "`birth_weight`", fixed = TRUE)
  # The bare key: both columns named on the main line, both attributes on
  # the hint, in the order the columns stand.
  x$patients <- tibble::tibble(patient_key = x$patients$patient_key)
  err_key <- expect_error(
    calculate_department_data(x, use_cache = FALSE),
    class = "neoipcr_unmet_import_options")
  expect_match(conditionMessage(err_key), "`birth_weight`, `total_gestation_days`",
               fixed = TRUE)
  expect_match(conditionMessage(err_key), "`birth_weight`, `gestational_age`",
               fixed = TRUE)
})

# --- The per-part recount of an edition's summaries --------------------------
# Narrowing a whole-range import drops the patients outside the bound, and
# with them the removals, exemptions, warnings, and repairs the whole range
# recorded. The summaries must therefore be recounted part by part, from
# content the import keeps beside the public tables: the findings its
# exception list exempted, the class values of every patient a finding names
# — the patients the pass removed included, whom no public table holds —
# and the reconciliation log trimmed to keys. The fixture set
# `tracker-*-edition-recount.json` holds ten infants around the bounds of a
# birth-weight class of 1000-1499 g and a gestational-age range of 24-31
# completed weeks: two patients rule 58 removes, one inside the class and
# its 161 stored days below the range, one outside the class and inside the
# range; two its exception list exempts, one inside both bounds at 1200 g
# and 210 days and one inside the same 210 days at 1600 g outside the
# class; three patients rule 73 warns about for want of a birth weight, one
# inside the range and outside the class with its 210 stored days, one inside
# the same range with no stored total at all, its 182 days standing only in
# its 26+0 text, and one whose stored 300 days reconciliation 3 lands into
# the range at 203 from its 29+0 text, so this infant's class values stand in
# the kept content only at the reconciled days; and three gestation totals
# reconciliation 3 computes from valid text, two stored totals that disagree
# with it — one landing into the range at 203 days and one staying out of it
# at 252 — and the missing one of the text-only infant.

edition_recount_fx <- function() list(
  me                = read_fixture_text("me-nested.json"),
  metadata          = build_metadata_response("2.40.12.0",
                                              patient_eligibility = TRUE,
                                              surveillance_end    = TRUE),
  organisationUnits = read_fixture_text("orgunits-departments.json"),
  trackedEntities   = read_fixture_text("tracker-trackedEntities-edition-recount.json"),
  enrollments       = read_fixture_text("tracker-enrollments-edition-recount.json"),
  events            = read_fixture_text("tracker-events-edition-recount.json"))

# The exception list stands for a partner's file: rule 58's findings on the
# two patients named here are exempted instead of removing them.
edition_recount_exceptions <- tibble::tibble(
  RULE_ID           = c(58L, 58L),
  NEOIPC_PATIENT_ID = c("PAT_EXC", "PAT_EXC_OUT"),
  ENROLMENT_DATE    = as.Date(c(NA, NA)),
  EVENT_TYPE        = c(NA_character_, NA_character_),
  EVENT_DATE        = as.Date(c(NA, NA)))

edition_recount_opts <- function(...) {
  defaults <- list(
    include_patient             = "full",
    patient_columns             = c("id", "birth_weight", "gestational_age"),
    include_enrollment          = "full",
    include_event               = "full",
    include_department          = "pseudo",
    include_ineligible_patients = TRUE,
    include_invalid_patients    = edition_recount_exceptions)
  do.call(dhis2_dataset_options, utils::modifyList(defaults, list(...)))
}

edition_recount_import <- function(...) {
  conn <- dhis2_connection_options(
    session_id = "test", hostname = "dhis2.example.org")
  httr2::local_mocked_responses(new_dhis2_mock(edition_recount_fx())$mock)
  import_dhis2(conn, edition_recount_opts(...))
}

# A dedicated fixture holding one infant the eligibility filter would drop:
# 1600 g and 252 days, both at or above the thresholds, its rule-58 finding
# exempted so the finding's patient and its class values stay for the
# recount. The ten-infant set leaves no bound that encloses such an infant,
# so it stands in its own fixture files beside that set.
edition_recount_ineligible_fx <- function() list(
  me                = read_fixture_text("me-nested.json"),
  metadata          = build_metadata_response("2.40.12.0",
                                              patient_eligibility = TRUE,
                                              surveillance_end    = TRUE),
  organisationUnits = read_fixture_text("orgunits-departments.json"),
  trackedEntities   = read_fixture_text("tracker-trackedEntities-edition-recount-ineligible.json"),
  enrollments       = read_fixture_text("tracker-enrollments-edition-recount-ineligible.json"),
  events            = read_fixture_text("tracker-events-edition-recount-ineligible.json"))

edition_recount_ineligible_exceptions <- tibble::tibble(
  RULE_ID           = 58L,
  NEOIPC_PATIENT_ID = "PAT_INEL",
  ENROLMENT_DATE    = as.Date(NA),
  EVENT_TYPE        = NA_character_,
  EVENT_DATE        = as.Date(NA))

edition_recount_ineligible_opts <- function(...) {
  defaults <- list(
    include_patient             = "full",
    patient_columns             = c("id", "birth_weight", "gestational_age"),
    include_enrollment          = "full",
    include_event               = "full",
    include_department          = "pseudo",
    include_ineligible_patients = TRUE,
    include_invalid_patients    = edition_recount_ineligible_exceptions)
  do.call(dhis2_dataset_options, utils::modifyList(defaults, list(...)))
}

edition_recount_ineligible_import <- function(...) {
  conn <- dhis2_connection_options(
    session_id = "test", hostname = "dhis2.example.org")
  httr2::local_mocked_responses(new_dhis2_mock(edition_recount_ineligible_fx())$mock)
  import_dhis2(conn, edition_recount_ineligible_opts(...))
}

test_that("an import keeps what an edition's recount of its summaries reads from", {
  whole <- edition_recount_import()
  # The whole-range summaries the parts recount down: rule 58 removes two
  # patients and the exception list exempts two, rule 73 warns about three,
  # and reconciliation 3 computes three gestation totals from the texts.
  # `which()`, not the mask: the totals rows' `rule_id` is `NA`, and a
  # logical `NA` in a row mask selects a row of `NA`s.
  vs <- whole$validationSummary
  rule_58 <- vs[which(vs$rule_id == 58L), ]
  expect_equal(rule_58$n_removed, 2L)
  expect_equal(rule_58$n_exempted, 2L)
  expect_equal(vs$n_warned[which(vs$rule_id == 73L)], 3L)
  rs <- whole$reconciliationSummary
  expect_equal(rs$n_repaired[which(rs$reconciliation_id == 3L)], 3L)

  # The exempted findings, in the finding's shape without its context: the
  # context of an exempted record would carry the malformed value the
  # exception is taken on, which is why the import dropped these findings.
  expect_false(is.null(whole$validationExempted))
  expect_named(whole$validationExempted,
               c("rule_id", "patient_key", "enrollment_key", "event_key"))
  expect_equal(nrow(whole$validationExempted), 2L)
  expect_true(all(whole$validationExempted$rule_id == 58L))

  # The class values of every patient a finding names, and nothing else of
  # them: the bound's own columns as the import judged the patient by them.
  expect_false(is.null(whole$editionClassValues))
  expect_named(whole$editionClassValues,
               c("patient_key", "birth_weight", "total_gestation_days", "gest_age"))
  named <- unique(c(whole$validationResults$patient_key,
                    whole$validationExempted$patient_key))
  expect_length(named, 7L)
  expect_setequal(whole$editionClassValues$patient_key, named)
  # The two patients the pass removed stand in it though no public table
  # holds them, judged by the 1200 g and the 1600 g the class reads and by
  # the days the import judged them by.
  removed <- dplyr::filter(whole$editionClassValues,
                           !.data$patient_key %in% whole$patients$patient_key)
  expect_equal(nrow(removed), 2L)
  expect_equal(sort(removed$birth_weight), c(1200L, 1600L))
  expect_equal(sort(removed$total_gestation_days), c(161L, 210L))
  # The infant reconciliation 3 carried across a bound stands in the kept
  # content at its reconciled days: judged by the stored 300 its warning
  # would fall outside every recount of the range its 203 days place it in.
  # The text identifies the row; the slot's key is the import's integer id.
  repaired <- dplyr::filter(whole$editionClassValues,
                            .data$gest_age == "29+0")
  expect_equal(nrow(repaired), 1L)
  expect_equal(repaired$total_gestation_days, 203L)
  # A bare judge's frame, not a patient table wearing the class of the
  # table its columns were read from.
  expect_false(inherits(whole$editionClassValues, "neoipcr_pat"))

  # The reconciliation log trimmed to its keys, values and audit fields
  # left behind: the three computed gestation totals stand in it.
  expect_false(is.null(whole$reconciliationLog))
  expect_named(whole$reconciliationLog,
               c("reconciliation_id", "action", "patient_key",
                 "enrollment_key", "event_key"))
  expect_equal(nrow(whole$reconciliationLog), 3L)
  expect_true(all(whole$reconciliationLog$reconciliation_id == 3L))
  expect_true(all(whole$reconciliationLog$action == "repair"))
})

test_that("an edition's recount equals the summaries of an import at its bounds", {
  whole <- edition_recount_import()
  parts <- list(
    "a birth-weight class"    = list(birth_weight_from = 1000L, birth_weight_to = 1499L),
    "a gestational-age range" = list(gestational_age_from = 24L, gestational_age_to = 31L),
    "a joint edition"         = list(birth_weight_from = 1000L, birth_weight_to = 1499L,
                                     gestational_age_from = 24L, gestational_age_to = 31L))
  for (bounds in parts) {
    narrowed <- neoipcr:::.narrow_edition_import(whole, bounds)
    bounded  <- do.call(edition_recount_import, bounds)
    expect_equal(narrowed$validationSummary, bounded$validationSummary)
    expect_equal(narrowed$reconciliationSummary, bounded$reconciliationSummary)
  }
  # The parts are not vacuous on any count the bounds move: the
  # birth-weight class counts one removal (PAT_DEL), one exemption
  # (PAT_EXC), and three warnings (PAT_NOWEIGHT, PAT_TEXT, and
  # PAT_REPAIR_IN, none with a birth weight) fewer than the whole range;
  # the gestational-age range holds PAT_DEL out of its findings by the
  # 161 days and PAT_REPAIR_OUT out of its repairs by the 252.
  # Totals of the summary's own count columns, not `all.equal` over the
  # whole tables: a table of a different length compares through the
  # factor's levels and warns about recycling on the way.
  bw <- neoipcr:::.narrow_edition_import(whole, parts[["a birth-weight class"]])
  expect_lt(sum(bw$validationSummary$n_removed),
            sum(whole$validationSummary$n_removed))
  expect_lt(sum(bw$validationSummary$n_exempted),
            sum(whole$validationSummary$n_exempted))
  expect_lt(sum(bw$validationSummary$n_warned),
            sum(whole$validationSummary$n_warned))
  ga <- neoipcr:::.narrow_edition_import(whole, parts[["a gestational-age range"]])
  expect_lt(sum(ga$validationSummary$n_removed),
            sum(whole$validationSummary$n_removed))
  expect_lt(sum(ga$reconciliationSummary$n_repaired),
            sum(whole$reconciliationSummary$n_repaired))
  # Bounds every finding's patient stands in recount the whole range's
  # summaries unchanged: the recount adds no rows no bound asked for.
  wide <- neoipcr:::.narrow_edition_import(
    whole, list(gestational_age_from = 20L, gestational_age_to = 45L))
  expect_equal(wide$validationSummary, whole$validationSummary)
  expect_equal(wide$reconciliationSummary, whole$reconciliationSummary)
})

test_that("the recount keeps an ineligible finding's patient an import at its bounds keeps", {
  # The eligibility filter would drop this infant at 1600 g and 252 days,
  # both at or above the thresholds; the options keep it, and a bound that
  # encloses it counts its rule-58 exemption the same as an import at those
  # bounds. A recount that forced the flag to FALSE leaves the part below
  # the bounded import.
  whole <- edition_recount_ineligible_import()
  # The slot's own key is the import's integer patient id, not the id string
  # the exception list names, so the single named patient is the whole slot;
  # judge it by the values the recount filters on, not by a key.
  slot <- whole$editionClassValues
  expect_equal(nrow(slot), 1L)
  expect_type(slot$patient_key, "integer")
  expect_equal(slot$birth_weight, 1600L)
  expect_equal(slot$total_gestation_days, 252L)
  # Ineligible on both criteria the eligibility filter reads.
  expect_gte(slot$birth_weight, 1500L)
  expect_gte(slot$total_gestation_days, 224L)

  bounds <- list(birth_weight_from = 1000L, birth_weight_to = 2000L,
                 gestational_age_from = 20L, gestational_age_to = 40L)
  narrowed <- neoipcr:::.narrow_edition_import(whole, bounds)
  bounded  <- do.call(edition_recount_ineligible_import, bounds)
  expect_equal(narrowed$validationSummary, bounded$validationSummary)
  expect_gt(sum(bounded$validationSummary$n_exempted), 0L)
})

test_that("a reconciliation the options did not run is neither recounted nor asked for", {
  whole <- edition_recount_import(reconcile = FALSE)
  expect_equal(ncol(whole$reconciliationSummary), 0L)
  expect_null(whole$reconciliationLog)
  bounds <- list(birth_weight_from = 1000L, birth_weight_to = 1499L)
  narrowed <- neoipcr:::.narrow_edition_import(whole, bounds)
  expect_equal(ncol(narrowed$reconciliationSummary), 0L)
  bounded <- do.call(edition_recount_import,
                     utils::modifyList(bounds, list(reconcile = FALSE)))
  expect_equal(narrowed$reconciliationSummary, bounded$reconciliationSummary)
  # The validation summary, whose pass ran, still recounts.
  expect_equal(narrowed$validationSummary, bounded$validationSummary)
})

test_that("a dataset without usable kept recount content is refused for an edition", {
  # NEOIPC-PERMANENT(dataset-format): see .assert_edition_recount_slots().
  # A dataset imported before the kept content outlives the code that
  # wrote it, and the edition's recount has no way to rebuild it.
  # A dataset in the old shape reads as it did: only the recount needs the
  # kept content, and it is the edition that runs the recount. The refusal
  # names the slot it misses; re-importing at the whole range is the way to
  # an edition over such a dataset, and the message says so.
  x <- make_calc_test_ds()
  slots <- c("validationExempted", "editionClassValues", "reconciliationLog")
  for (slot in slots) {
    stale <- x
    stale[[slot]] <- NULL
    err <- expect_error(
      neoipcr:::.narrow_edition_import(stale, list(birth_weight_from = 1000L,
                                                   birth_weight_to = 1499L)),
      class = "neoipcr_edition_needs_kept_slots")
    expect_match(conditionMessage(err), slot, fixed = TRUE)
  }
  # A slot of another shape is as unusable as a missing one: a judge
  # column `editionClassValues` lacks would make `filter_patients()`
  # answer differently from the bounded import's read, silently, and a
  # missing key or count column empties a recount's findings without a
  # word. Each of these drops one of the columns the import keeps.
  narrowed_shapes <- list(
    validationExempted  = c("rule_id", "patient_key", "enrollment_key"),
    editionClassValues  = c("patient_key", "birth_weight",
                            "total_gestation_days"),
    reconciliationLog   = c("reconciliation_id", "patient_key",
                            "enrollment_key", "event_key"))
  for (slot in names(narrowed_shapes)) {
    stale <- x
    stale[[slot]] <- stale[[slot]][, narrowed_shapes[[slot]]]
    err <- expect_error(
      neoipcr:::.narrow_edition_import(stale, list(birth_weight_from = 1000L,
                                                   birth_weight_to = 1499L)),
      class = "neoipcr_edition_needs_kept_slots")
    expect_match(conditionMessage(err), slot, fixed = TRUE)
  }
  # The same dataset without any of the three reads as before for a run
  # without an edition: the refusal guards the recount alone.
  stale <- x
  for (slot in slots) stale[[slot]] <- NULL
  expect_no_error(calculate_reference_data(stale, use_cache = FALSE))
  # And an import whose options ran neither the pass nor the reconciliation
  # — one that tolerates invalid patients and reconciles nothing — stores
  # only 0×0 summaries, keeps none of the slots, is narrowed without a
  # recount, and asks for none of them.
  lenient <- edition_recount_import(include_invalid_patients = TRUE,
                                    reconcile = FALSE)
  expect_equal(ncol(lenient$validationSummary), 0L)
  expect_equal(ncol(lenient$reconciliationSummary), 0L)
  for (slot in slots) expect_null(lenient[[slot]])
  lenient_narrowed <- neoipcr:::.narrow_edition_import(
    lenient, list(birth_weight_from = 1000L, birth_weight_to = 1499L))
  expect_equal(ncol(lenient_narrowed$validationSummary), 0L)
  expect_equal(ncol(lenient_narrowed$reconciliationSummary), 0L)
})

test_that("the reference dataset carries the recounted summaries and none of the kept content", {
  whole <- edition_recount_import()
  bounds <- list(birth_weight_from = 1000L, birth_weight_to = 1499L)
  via_edition <- calculate_reference_data(whole, edition = bounds, use_cache = FALSE)
  expect_null(via_edition$validationExempted)
  expect_null(via_edition$editionClassValues)
  expect_null(via_edition$reconciliationLog)
  bounded <- do.call(edition_recount_import, bounds)
  via_bounds <- calculate_reference_data(bounded, use_cache = FALSE)
  # The summaries are counts, not keys: they compare across the two
  # imports' per-import pseudonyms.
  expect_equal(via_edition$validationSummary, via_bounds$validationSummary)
  expect_equal(via_edition$reconciliationSummary, via_bounds$reconciliationSummary)
  # The class's own summaries on the edition's reference dataset, and the
  # JSON carries them without one of the kept slots.
  json <- as.character(write_json(via_edition))
  expect_match(json, "\"validationSummary\"", fixed = TRUE)
  for (slot in c("validationExempted", "editionClassValues", "reconciliationLog"))
    expect_false(grepl(slot, json, fixed = TRUE))
  # The department-report dataset, the other published shape carrying the
  # summaries, sheds the kept content the same way.
  report <- calculate_department_data(make_calc_test_ds(), use_cache = FALSE)
  expect_null(report$validationExempted)
  expect_null(report$editionClassValues)
  expect_null(report$reconciliationLog)
})

test_that("the recount judges an unreconciled infant with no stored total by its text", {
  # PAT_TEXT's gestation stands only in its 26+0 text and nothing repairs
  # it under `reconcile = FALSE`: the recount keeps its rule 73 warning in
  # the gestational-age part by that text, as the bounded import's own
  # read keeps the patient by the same text.
  whole <- edition_recount_import(reconcile = FALSE)
  bounds <- list(gestational_age_from = 24L, gestational_age_to = 31L)
  narrowed <- neoipcr:::.narrow_edition_import(whole, bounds)
  bounded <- edition_recount_import(gestational_age_from = 24L,
                                    gestational_age_to = 31L,
                                    reconcile = FALSE)
  expect_equal(narrowed$validationSummary, bounded$validationSummary)
  expect_equal(narrowed$validationSummary$n_warned[
                 which(narrowed$validationSummary$rule_id == 73L)], 2L)
})

test_that("the kept class values hold only the attributes the returned patients carry", {
  # The pass reads the bound's columns whatever the selection asks for;
  # the kept slot follows the returned dataset, so an import stripped of
  # patient attributes keeps none of them beside the public tables. The
  # column check refuses an edition on such an import outright — the
  # refusal must not have to lean on a slot that carried the attributes
  # anyway.
  stripped <- edition_recount_import(patient_columns = "id")
  expect_named(stripped$editionClassValues, "patient_key")
  expect_error(
    calculate_reference_data(
      stripped,
      edition = list(birth_weight_from = 1000L, birth_weight_to = 1499L),
      use_cache = FALSE),
    class = "neoipcr_unmet_import_options")
  # The pseudonymized tier carries no patient attribute at all, so the
  # slot keeps none — the pass still runs, just without an exception
  # list, which needs the full tier.
  pseudo <- edition_recount_import(include_patient = "pseudo",
                                   include_invalid_patients = FALSE)
  expect_named(pseudo$editionClassValues, "patient_key")
})

test_that("a pseudonymized patient tier is refused for a reference calculation", {
  # The reference calculation reads `birth_weight` and `total_gestation_days`
  # from the patient table on every run, which the pseudonymized tier does not
  # carry: the gate names `include_patient` before a table is read, edition or
  # no edition. The fixture's tables stay full-shaped so nothing but the gate
  # could refuse this run.
  x <- make_calc_test_ds()
  x$metadata$dataset_options$include_patient <- "pseudo"
  for (edition in list(NULL,
                       list(birth_weight_from = 1000L, birth_weight_to = 1499L))) {
    err <- expect_error(
      calculate_reference_data(x, edition = edition, use_cache = FALSE),
      class = "neoipcr_unmet_import_options")
    expect_match(conditionMessage(err), "include_patient", fixed = TRUE)
  }
})

test_that("a dataset with a range stores no infection counts", {
  # Under a range the overview counts keep their totals alone; `n_infections`
  # is the departments' distribution of the infection counts itself, and a
  # dataset narrowed to a class or range stores none of it — by an edition or
  # over an import bound by hand, the range decides, not the route.
  x <- make_calc_test_ds()
  class_bounds <- list(birth_weight_from = 1000L, birth_weight_to = 1499L)

  via_edition <- calculate_reference_data(x, edition = class_bounds, use_cache = FALSE)
  expect_null(via_edition$n_infections)
  # A named `NULL` slot is still a slot: it stays among the names, gets
  # stamped into `metadata$rate_definitions` as a carried table, and travels
  # with the dataset's JSON, so a range stores no slot at all.
  expect_false("n_infections" %in% names(via_edition))
  expect_false("n_infections" %in% via_edition$metadata$rate_definitions$table)

  opts <- x$metadata$dataset_options
  opts$birth_weight_from <- 1000L
  opts$birth_weight_to <- 1499L
  hand <- neoipcr:::filter_dataset(x, opts)
  hand$metadata$dataset_options <- opts
  by_hand <- calculate_reference_data(hand, use_cache = FALSE)
  expect_null(by_hand$n_infections)
  expect_false("n_infections" %in% names(by_hand))
  expect_false("n_infections" %in% by_hand$metadata$rate_definitions$table)

  # The whole range keeps the slot with the departments' distribution.
  whole <- calculate_reference_data(x, use_cache = FALSE)
  expect_s3_class(whole$n_infections, "data.frame")
  expect_true(all(c("pooled_mean", "q1", "q2", "q3") %in% names(whole$n_infections)))
  expect_true("n_infections" %in% names(whole))
  expect_true("n_infections" %in% whole$metadata$rate_definitions$table)
})

test_that("an edition run carries the import's country filter under the pseudo tier", {
  # The import applied `country_filter` when it read the countries; the
  # narrowing re-runs only what a bound changes, and the pseudo tier's
  # countries carry no `code` to re-apply the filter on. The edition still
  # computes its part, over the countries the import kept.
  x <- make_calc_test_ds()
  x$metadata$dataset_options$include_country <- "pseudo"
  x$metadata$dataset_options$country_filter <- c("C1")
  x$metadata$countries <- make_test_metadata_countries(
    include_country = "pseudo", include_world_bank_class = "pseudo")

  part <- calculate_reference_data(
    x, edition = list(birth_weight_from = 1000L, birth_weight_to = 1499L),
    use_cache = FALSE)
  expect_identical(part$n_patients$total, 1L)
  # The dataset still states the import's country filter on the way out.
  expect_identical(part$metadata$dataset_options$country_filter, "C1")
})

test_that("the withholding decides over a pseudonymized-country import", {
  # Each edition's decisions read the whole-range import as its options serve
  # it, the same import `calculate_reference_data()` accepts on this fixture;
  # the pseudo tier's countries carry no `code`, so no decision function may
  # re-apply the import's own `country_filter` (API-DESIGN.md §13.11.2). The
  # fixture holds three patients, below the floor of 5 departments, so every
  # edition withholds its counts and the run decides from the parts alone.
  x <- make_calc_test_ds()
  x$metadata$dataset_options$include_country <- "pseudo"
  x$metadata$dataset_options$country_filter <- c("C1")
  x$metadata$countries <- make_test_metadata_countries(
    include_country = "pseudo", include_world_bank_class = "pseudo")
  den <- neoipcr:::.division_denominators(x, "birth_weight")
  expect_setequal(unique(den$part),
                  c("500–999 g", "1000–1499 g", "rest"))
  counts <- neoipcr:::.counts_withheld_decisions(x, "birth_weight")
  expect_equal(unname(as.logical(counts)), c(TRUE, TRUE))
  rows <- neoipcr:::.row_withheld_decisions(
    x, "birth_weight", "patient_days", counts)
  expect_equal(unname(as.logical(rows)), c(TRUE, TRUE))
})

test_that("an edition run over a warm cache reads the part, not the whole range", {
  # The whole range's risk time and denominators stand in the import's cache
  # once a whole-range run has filled it; the narrowing runs over a fresh
  # cache, so an edition's figures are its part's own. This pins that reuse of
  # the whole range's entries cannot answer an edition: the fixture holds
  # three patients, and the class 1000 to 1499 g keeps the 1200 g one alone.
  x <- make_calc_test_ds()
  whole <- calculate_reference_data(x, use_cache = TRUE)
  part <- calculate_reference_data(
    x, edition = list(birth_weight_from = 1000L, birth_weight_to = 1499L),
    use_cache = TRUE)
  expect_identical(part$n_patients$total, 1L)
  expect_identical(whole$n_patients$total, 3L)
  expect_identical(part$n_patient_days$total, 16L)
  expect_gt(whole$n_patient_days$total, part$n_patient_days$total)
})
