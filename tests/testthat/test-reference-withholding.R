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
    "not a list"               = "500-999 g",
    "empty list"               = list(),
    "unnamed list"             = list(500, 999),
    "unrecognized name"        = list(foo = 1),
    "duplicate name"           = list(birth_weight_from = 500, birth_weight_from = 999),
    "fraction"                 = list(birth_weight_from = 500.5),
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
  # narrowing, not a second computation. A malformed edition is refused, and
  # so is an edition with a bound over an import that already carries a
  # range bound.
  x <- make_calc_test_ds()
  # The clean fixture's validation and reconciliation summaries are all-zero
  # shapes, which carried-forward and recomputed-over-the-part would share;
  # counts written in before the run make the equality below say both routes
  # state the import's own summaries, not a recomputation over the part.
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
  expect_identical(via_edition$validationSummary, x$validationSummary)
  expect_identical(via_edition$reconciliationSummary, x$reconciliationSummary)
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
  # on their own below; every other slot must match.
  expect_identical(via_edition$metadata$effective_analysis_period,
                   neoipcr:::get_effective_analysis_period(x))
  expect_identical(by_hand$metadata$effective_analysis_period,
                   neoipcr:::get_effective_analysis_period(hand_import))
  expect_true(via_edition$metadata$effective_analysis_period_is_whole_range_import)
  via_edition$metadata$effective_analysis_period <- NULL
  by_hand$metadata$effective_analysis_period <- NULL
  via_edition$metadata$effective_analysis_period_is_whole_range_import <- NULL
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

test_that("a class or range edition computes the same report on a pseudonymized import", {
  # The pseudonymized tiers carry everything the reference calculation bins and
  # joins but the identifiers only the full tier adds, so the same three stays
  # read through the pseudonymized schemas must answer for the same report: a
  # protection tier withholds who, never a computed figure. Both the birth-weight
  # class and the gestational-age range editions run on a patient table that is
  # narrower yet still holds the two columns the calculation reads, brought by the
  # import's `patient_columns` opt-in. Two metadata slots differ by construction and
  # are set aside before the comparison: `metadata$calculated`, the moment each call
  # records, and `metadata$dataset_options`, the tier each import declares. Among
  # what remains, every reference table, count, and metadata slot agrees; the one
  # further difference is `metadata$countries`: the full report carries the country
  # its benchmark was read against with its display name and World Bank class, and
  # the pseudonymized report holds `NULL` there because that tier withholds both
  # readable columns. The benchmark itself is the same one, because the selection
  # keys on `world_bank_class_key`, which the pseudonymized schema keeps, so no rate
  # moves.
  editions <- list(
    class = list(birth_weight_from = 1000L, birth_weight_to = 1499L),
    range = list(gestational_age_from = 26L, gestational_age_to = 31L))

  raw_full <- make_calc_test_ds()
  x_full <- neoipcr:::filter_dataset(raw_full, raw_full$metadata$dataset_options)
  raw_pseudo <- make_pseudo_calc_test_ds()
  x_pseudo <- neoipcr:::filter_dataset(raw_pseudo, raw_pseudo$metadata$dataset_options)

  # The pseudonymized import is genuinely narrowed and still carries both columns
  # the calculation reads: not a full import wearing pseudo options.
  expect_false("patient_id" %in% names(x_pseudo$patients))
  expect_true(all(c("birth_weight", "total_gestation_days") %in% names(x_pseudo$patients)))

  # The differing slot is pinned to its exact value at each tier before the rest of
  # the report is compared, so the difference is asserted rather than dropped from
  # the comparison. That value is the same for both editions: the one row the
  # benchmark was read against, holding the country's display name and World Bank
  # class in its two columns.
  for (edition in editions) {
    full_report <- calculate_reference_data(x_full, edition = edition, use_cache = FALSE)
    pseudo_report <- calculate_reference_data(x_pseudo, edition = edition, use_cache = FALSE)
    full_report$metadata$calculated <- NULL
    pseudo_report$metadata$calculated <- NULL
    full_report$metadata$dataset_options <- NULL
    pseudo_report$metadata$dataset_options <- NULL

    expect_null(pseudo_report$metadata$countries)
    expect_s3_class(full_report$metadata$countries, "neoipcr_enr")
    expect_identical(dim(full_report$metadata$countries), c(1L, 2L))
    expect_identical(as.character(full_report$metadata$countries$name), "Country 2")
    expect_identical(as.character(full_report$metadata$countries$wb_class), "LM")

    rest_full <- full_report
    rest_pseudo <- pseudo_report
    rest_full$metadata$countries <- NULL
    rest_pseudo$metadata$countries <- NULL
    expect_identical(rest_pseudo, rest_full)
  }
})

test_that("the reference route refuses an import missing a column it reads, at either tier", {
  # The column check is driven by the patient table, never the protection tier, so
  # a pseudonymized import that did not opt into a column the calculation bins on
  # is refused exactly as a full import missing one, both naming the missing
  # column. The tier guard runs ahead of the column check and accepts both tiers,
  # so an import that reaches the column check is refused there whatever its tier.
  edition <- list(birth_weight_from = 1000L, birth_weight_to = 1499L)
  raw_full <- make_calc_test_ds()
  x_full <- neoipcr:::filter_dataset(raw_full, raw_full$metadata$dataset_options)
  raw_pseudo <- make_pseudo_calc_test_ds()
  x_pseudo <- neoipcr:::filter_dataset(raw_pseudo, raw_pseudo$metadata$dataset_options)

  for (drop in c("birth_weight", "total_gestation_days")) {
    narrowed_pseudo <- x_pseudo
    narrowed_pseudo$patients[[drop]] <- NULL
    narrowed_full <- x_full
    narrowed_full$patients[[drop]] <- NULL
    pseudo_err <- expect_error(
      calculate_reference_data(narrowed_pseudo, edition = edition, use_cache = FALSE),
      class = "neoipcr_unmet_import_options")
    full_err <- expect_error(
      calculate_reference_data(narrowed_full, edition = edition, use_cache = FALSE),
      class = "neoipcr_unmet_import_options")
    expect_match(conditionMessage(pseudo_err), "which the import does not carry",
                 fixed = TRUE)
    expect_match(conditionMessage(pseudo_err), drop, fixed = TRUE)
    expect_match(conditionMessage(full_err), "which the import does not carry",
                 fixed = TRUE)
    expect_match(conditionMessage(full_err), drop, fixed = TRUE)
  }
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
})

test_that("an import without patient records is refused for a reference calculation", {
  # The reference calculation reads `birth_weight` and `total_gestation_days`
  # from the patient table on every run; an import at `include_patient = "no"`
  # holds no patient records, so the gate names `include_patient` before a
  # table is read, edition or no edition. The pseudonymized tier carries both
  # columns through `patient_columns`, which the route's column check verifies
  # (the equivalence and column-refusal tests above), so what this gate refuses
  # is only the absent records. The fixture's tables stay full-shaped, and the
  # table builders below the gate would refuse `"no"` too, so the refusal is
  # pinned to `calculate_reference_data()`'s own header to be sure it is the
  # route's gate that refuses, not a builder reached past it.
  x <- make_calc_test_ds()
  x$metadata$dataset_options$include_patient <- "no"
  for (edition in list(NULL,
                       list(birth_weight_from = 1000L, birth_weight_to = 1499L))) {
    err <- expect_error(
      calculate_reference_data(x, edition = edition, use_cache = FALSE),
      class = "neoipcr_unmet_import_options")
    expect_match(conditionMessage(err), "calculate_reference_data", fixed = TRUE)
    expect_match(conditionMessage(err), "include_patient", fixed = TRUE)
    expect_match(conditionMessage(err), "patient records on every run", fixed = TRUE)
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
