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
      sprintf('"reconcile":[%s]', neoipcr:::.fold_identifier_lower(value)), fixed = TRUE)
  }
})

test_that("include_custom_attributes rejects an entity it does not know", {
  expect_error(dhis2_dataset_options(include_custom_attributes = "countries"))
  expect_error(dhis2_dataset_options(include_custom_attributes = "users"))
})

test_that("dhis2_dataset_options() accepts a date, a YYYY-MM-DD string, and NULL as surveillance-end bounds", {
  dates <- dhis2_dataset_options(
    surveillance_end_from = as.Date("2026-01-01"),
    surveillance_end_to = as.Date("2026-06-30"))
  expect_identical(dates$surveillance_end_from, as.Date("2026-01-01"))
  expect_identical(dates$surveillance_end_to, as.Date("2026-06-30"))
  strings <- dhis2_dataset_options(
    surveillance_end_from = "2026-01-01",
    surveillance_end_to = "2026-06-30")
  expect_identical(strings$surveillance_end_from, as.Date("2026-01-01"))
  expect_identical(strings$surveillance_end_to, as.Date("2026-06-30"))
  leap <- dhis2_dataset_options(surveillance_end_to = "2024-02-29")
  expect_identical(leap$surveillance_end_to, as.Date("2024-02-29"))
  expect_null(leap$surveillance_end_from)
  today <- Sys.Date()
  from_today <- dhis2_dataset_options(surveillance_end_from = today)
  expect_identical(from_today$surveillance_end_from, today)
  defaults <- dhis2_dataset_options(
    surveillance_end_from = NULL,
    surveillance_end_to = NULL)
  expect_null(defaults$surveillance_end_from)
  expect_null(defaults$surveillance_end_to)
  # The class of a string decides nothing: `as.Date()` would stop at the first
  # and hand the second back as text that prints and compares as no date.
  for (classed in list(I("2026-01-01"),
                       structure("2026-01-01", class = "Date")))
    expect_identical(
      dhis2_dataset_options(
        surveillance_end_from = classed)$surveillance_end_from,
      as.Date("2026-01-01"))
})

test_that("dhis2_dataset_options() refuses a surveillance-end period that ends before it begins", {
  expect_error(
    dhis2_dataset_options(surveillance_end_from = "2026-06-30",
                          surveillance_end_to = "2026-06-29"),
    "surveillance_end_from.*must not be after.*surveillance_end_to",
    class = "neoipcr_invalid_surveillance_end_options")
  one_day <- dhis2_dataset_options(surveillance_end_from = "2026-06-30",
                                   surveillance_end_to = "2026-06-30")
  expect_identical(one_day$surveillance_end_from, one_day$surveillance_end_to)
})

test_that("dhis2_dataset_options() refuses a bound that is no date, no YYYY-MM-DD string, and not NULL", {
  # One rule for both bounds: a bound is a date holding a whole day, a
  # string written as YYYY-MM-DD, or NULL. The rest reaches this refusal
  # naming the argument, because the enrolment filter guards only `is.null`:
  # a missing bound makes every comparison against it missing and keeps no
  # row, a longer one recycles the comparison row by row, and `as.Date()`
  # reads several of the forms below into a wrong date without any error at
  # all. The message beside the class names the accepted forms.
  bounds <- list(
    missing_logical = NA,
    missing_string = NA_character_,
    missing_number = NA_real_,
    missing_date = as.Date(NA),
    infinite_date = structure(Inf, class = "Date"),
    part_of_a_day = seq(as.Date("2024-01-01"), as.Date("2026-10-31"),
                        length.out = 4)[2],
    not_a_number = NaN,
    empty_string = "",
    trailing_garbage = "2026-01-01xyz",
    trailing_newline = "2026-01-01\n",
    two_digit_year = "26-01-01",
    slashes_between = "01/02/2026",
    not_a_date = "abc",
    month_out_of_range = "2026-13-45",
    day_out_of_range = "2026-02-30",
    day_in_a_non_leap_year = "2026-02-29",
    slashes_instead_of_hyphens = "2026/01/01",
    leading_space = " 2026-01-01",
    unpadded = "2026-1-1",
    plain_number = 2026,
    date_time = as.POSIXct("2026-01-01 12:00:00", tz = "UTC"),
    factor = factor("2026-01-01"),
    list = list("2026-01-01"),
    empty_vector = character(0),
    two_strings = c("2026-01-01", "2026-02-01"),
    no_date = as.Date(character(0)),
    two_dates = as.Date(c("2026-01-01", "2026-02-01")),
    impossible_day_classed_as_a_date =
      structure("2026-13-45", class = "Date"))
  for (kind in names(bounds)) {
    expect_error(
      dhis2_dataset_options(surveillance_end_from = bounds[[kind]]),
      "surveillance_end_from.*YYYY-MM-DD",
      class = "neoipcr_invalid_surveillance_end_options",
      info = kind)
    expect_error(
      dhis2_dataset_options(surveillance_end_to = bounds[[kind]]),
      "surveillance_end_to.*YYYY-MM-DD",
      class = "neoipcr_invalid_surveillance_end_options",
      info = kind)
  }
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
  # A string naming a whole number becomes its integer, exponent notation
  # included: what stands in the options is an integer, not the string and
  # not a double.
  opts <- dhis2_dataset_options(birth_weight_from = "1000", gestational_age_to = "1e3")
  expect_identical(opts$birth_weight_from, 1000L)
  expect_identical(opts$gestational_age_to, 1000L)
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

test_that("dhis2_dataset_options() refuses include_deleted below the full tier on a kept entity", {
  # include_deleted asks the import for deleted records, whose `deleted` flag
  # the schema carries only at the full tier; an entity kept at the
  # pseudonymized tier would import its deleted records with no column to tell
  # them from live ones, so the combination is refused where it is asked for,
  # naming the entity and its tier.
  for (entity in c("include_patient", "include_enrollment", "include_event")) {
    args <- list(include_deleted = TRUE)
    args[[entity]] <- "pseudo"
    cnd <- expect_error(
      do.call(dhis2_dataset_options, args),
      class = "neoipcr_unmet_import_options")
    expect_match(conditionMessage(cnd), entity, fixed = TRUE)
  }
})

test_that("dhis2_dataset_options() keeps include_deleted at the full tier, at no, and by default", {
  # The full tier carries the deleted flag, an entity left at "no" holds no
  # records, and the default tiers are "no" — none is a reason to refuse.
  expect_no_error(dhis2_dataset_options(
    include_deleted = TRUE, include_patient = "full",
    include_enrollment = "full", include_event = "full"))
  expect_no_error(dhis2_dataset_options(
    include_deleted = TRUE, include_patient = "no",
    include_enrollment = "no", include_event = "no"))
  expect_no_error(dhis2_dataset_options(include_deleted = TRUE))
  # A pseudonymized entity that does not ask for deleted records is unaffected.
  expect_no_error(dhis2_dataset_options(
    include_patient = "pseudo", include_enrollment = "pseudo",
    include_event = "pseudo"))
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
