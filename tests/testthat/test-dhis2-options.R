# Tests for R/dhis2-options.R — dhis2_dataset_options() constructor.

test_that("dhis2_dataset_options() serialises cleanly via jsonlite", {
  # The "list" entry in the object's class vector is what lets jsonlite (and the
  # package's write_json) serialise the dsopt as its underlying list without a
  # bespoke asJSON method. Before it was added this call errored with
  # "No method asJSON S3 class: neoipcr_dhis2_dsopt".
  expect_no_error(jsonlite::toJSON(dhis2_dataset_options()))
})

test_that("dhis2_dataset_options() keeps its S3 class first in the class vector", {
  # neoipcr_dhis2_dsopt must precede "list" so S3 dispatch keeps finding the
  # dsopt methods first; a well-meaning reorder would silently change dispatch.
  expect_identical(
    class(dhis2_dataset_options()),
    c("neoipcr_dhis2_dsopt", "list"))
})

test_that("include_custom_attributes defaults to empty and accepts the org-unit entities", {
  expect_identical(dhis2_dataset_options()$include_custom_attributes, character())
  expect_identical(
    dhis2_dataset_options(include_custom_attributes = "departments")$include_custom_attributes,
    "departments")
  expect_setequal(
    dhis2_dataset_options(
      include_custom_attributes = c("hospitals", "departments"))$include_custom_attributes,
    c("departments", "hospitals"))
})

test_that("reconcile defaults to TRUE and takes a single logical only", {
  expect_true(dhis2_dataset_options()$reconcile)
  expect_false(dhis2_dataset_options(reconcile = FALSE)$reconcile)
  expect_error(dhis2_dataset_options(reconcile = "yes"), "reconcile")
  expect_error(dhis2_dataset_options(reconcile = NA), "reconcile")
  expect_error(dhis2_dataset_options(reconcile = c(TRUE, FALSE)), "reconcile")
})

test_that("reconcile leaves the package in a calculated dataset's options as it is", {
  # A boolean names no record, so it needs no marker on its way out.
  for (value in c(TRUE, FALSE)) {
    opts <- dhis2_dataset_options(reconcile = value)
    for (keep in c(TRUE, FALSE)) {
      emitted <- neoipcr:::serializable_dataset_options(
        opts, keep_department_filter = keep)
      expect_identical(emitted$reconcile, value)
      expect_no_error(neoipcr:::assert_serializable_dataset_options(
        emitted, allow_department_filter = keep))
    }
    expect_match(
      as.character(jsonlite::toJSON(opts)),
      sprintf('"reconcile":[%s]', tolower(value)), fixed = TRUE)
  }
})

test_that("include_custom_attributes rejects an entity it does not know", {
  expect_error(dhis2_dataset_options(include_custom_attributes = "countries"))
  expect_error(dhis2_dataset_options(include_custom_attributes = "users"))
})

test_that("a range option refuses a negative bound and refuses an inverted pair", {
  # The ranges narrow the cohort by a lower and an upper bound; a negative gram
  # or week names nothing, and a `from` above its `to` would select no patient
  # while reading like a range. Equal bounds stand: one gram, one completed week.
  # Every refusal of a range option carries the class
  # `neoipcr_invalid_range_options`, which each expectation matches; the message
  # matcher beside it pins the reason the one class cannot: the accepted range
  # for a negative, the order for an inverted pair, and the option for a
  # refused string.
  expect_error(dhis2_dataset_options(birth_weight_from = -1),
               "birth_weight_from.*between 0 and 2147483647",
               class = "neoipcr_invalid_range_options")
  expect_error(dhis2_dataset_options(birth_weight_to = -2),
               "birth_weight_to.*between 0 and 2147483647",
               class = "neoipcr_invalid_range_options")
  expect_error(dhis2_dataset_options(gestational_age_from = -1),
               "gestational_age_from.*between 0 and 2147483647",
               class = "neoipcr_invalid_range_options")
  expect_error(dhis2_dataset_options(gestational_age_to = -2),
               "gestational_age_to.*between 0 and 2147483647",
               class = "neoipcr_invalid_range_options")
  # A bound beyond R's integers names no gram count either, refused whatever
  # it is given as: the check refuses the double 2^31 beside the string
  # "2147483648", which is refused where it is read. The message matcher beside
  # each class names the reason: the range for the number above the maximum, the
  # given string for one read past what `as.integer()` reaches.
  expect_error(dhis2_dataset_options(birth_weight_to = 2^31),
               "birth_weight_to.*between 0 and 2147483647",
               class = "neoipcr_invalid_range_options")
  expect_error(dhis2_dataset_options(gestational_age_to = "2147483648"),
               "gestational_age_to.*2147483648",
               class = "neoipcr_invalid_range_options")
  expect_error(
    dhis2_dataset_options(birth_weight_from = 1499, birth_weight_to = 1000),
    "birth_weight_from.*must not be above",
    class = "neoipcr_invalid_range_options")
  expect_error(
    dhis2_dataset_options(gestational_age_from = 30, gestational_age_to = 25),
    "gestational_age_from.*must not be above",
    class = "neoipcr_invalid_range_options")
  # The constructor keeps a numeric bound as entered, converting only a
  # string — `expect_identical` pins the very value: unlike `expect_equal`,
  # it compares without tolerance and is exact about types.
  opts <- dhis2_dataset_options(
    birth_weight_from = 1000, birth_weight_to = 1000,
    gestational_age_from = 27, gestational_age_to = 27)
  expect_identical(opts$birth_weight_from, 1000)
  expect_identical(opts$birth_weight_to, 1000)
  expect_identical(opts$gestational_age_from, 27)
  expect_identical(opts$gestational_age_to, 27)
  # A fractional string is refused, not truncated: "1000.7" must not enter as
  # 1000 beside a "1000", and "-0.5" not as 0. The edition route refuses the
  # same strings, so both routes do. The refusal carries the class a caller
  # matches, and its message names the option and the string the caller gave.
  err <- expect_error(dhis2_dataset_options(birth_weight_from = "1000.7"),
                      "birth_weight_from",
                      class = "neoipcr_invalid_range_options")
  expect_match(conditionMessage(err), "1000\\.7")
  expect_error(dhis2_dataset_options(gestational_age_to = "26.5"),
               "gestational_age_to",
               class = "neoipcr_invalid_range_options")
  expect_error(dhis2_dataset_options(birth_weight_to = "-0.5"),
               "birth_weight_to",
               class = "neoipcr_invalid_range_options")
  # The remaining ways a bound is no whole number are refused where each is
  # read — a non-numeric string where it is read, the rest by the numeric
  # check — and each message names the given value by its kind.
  expect_error(dhis2_dataset_options(birth_weight_from = "abc"),
               "birth_weight_from.*not the string \"abc\"",
               class = "neoipcr_invalid_range_options")
  expect_error(dhis2_dataset_options(birth_weight_from = 1000.5),
               "birth_weight_from.*not the number 1000\\.5",
               class = "neoipcr_invalid_range_options")
  expect_error(dhis2_dataset_options(birth_weight_to = Inf),
               "birth_weight_to.*not `Inf`",
               class = "neoipcr_invalid_range_options")
  expect_error(dhis2_dataset_options(birth_weight_to = NA),
               "birth_weight_to.*not `NA`",
               class = "neoipcr_invalid_range_options")
  expect_error(dhis2_dataset_options(gestational_age_from = TRUE),
               "gestational_age_from.*not `TRUE`",
               class = "neoipcr_invalid_range_options")
  # A missing string is named as missing, as the numeric check names its NA
  # kinds: no caller hands in the two-letter string "NA" as a bound, which
  # stays a string refusal.
  expect_error(dhis2_dataset_options(gestational_age_to = NA_character_),
               "gestational_age_to.*not a character `NA`",
               class = "neoipcr_invalid_range_options")
  expect_error(dhis2_dataset_options(birth_weight_from = "NA"),
               "birth_weight_from.*not the string \"NA\"",
               class = "neoipcr_invalid_range_options")
  # A string naming a whole number beyond the integer range is refused as a
  # number, not through `as.integer()`'s coercion warning on the way to `NA`.
  warns <- character()
  expect_error(
    withCallingHandlers(
      dhis2_dataset_options(birth_weight_to = "-3000000000"),
      warning = function(w) {
        warns <<- c(warns, conditionMessage(w))
        invokeRestart("muffleWarning")
      }),
    "birth_weight_to",
    class = "neoipcr_invalid_range_options")
  expect_equal(warns, character())
  # R's `as.integer()` reads down to -2147483647, so "-2147483648" is beyond
  # the read as well: refused as a number, and again without a warning.
  warns <- character()
  expect_error(
    withCallingHandlers(
      dhis2_dataset_options(birth_weight_to = "-2147483648"),
      warning = function(w) {
        warns <<- c(warns, conditionMessage(w))
        invokeRestart("muffleWarning")
      }),
    "birth_weight_to",
    class = "neoipcr_invalid_range_options")
  expect_equal(warns, character())
})

test_that("patient_columns refuses the id token at the pseudonymized patient tier", {
  # "id" names the patient's DHIS2 tracked-entity id, a direct identifier.
  # The pseudonymized tier carries the other patient attributes but never
  # the id, so naming "id" there is refused; at "no" `patient_columns` is
  # ignored (the entity gate closes the patient table), and at "full" the
  # id is kept by selection.
  expect_error(
    dhis2_dataset_options(include_patient = "pseudo", patient_columns = "id"),
    class = "neoipcr_patient_id_needs_full_tier")
  expect_no_error(dhis2_dataset_options(include_patient = "no", patient_columns = "id"))
  expect_no_error(dhis2_dataset_options(include_patient = "full", patient_columns = "id"))
  expect_no_error(dhis2_dataset_options(include_patient = "pseudo", patient_columns = "sex"))
})
