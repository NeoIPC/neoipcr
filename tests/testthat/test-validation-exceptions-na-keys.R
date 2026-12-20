# Tests for the exception list's NA-key contract, documented on
# `read_validation_exceptions()`: an exception record whose key is `NA`
# exempts nothing, so a record that did not resolve — it names a record the
# dataset does not hold — exempts no finding, not even one whose key is
# likewise missing. The contract governs caller-built datasets: an import's
# keys are row numbers and never `NA`, while hand-built fixtures and a
# downstream tool's dataset can hold `NA` keys. One test per key level, plus
# rule 49, whose walk over the infection sequence reads its exceptions
# through base `%in%` besides its exception anti-join.

test_that("an unresolved exception exempts nothing on an NA event key (rule 30)", {
  # One COMPLETED stay enrolled 2024-01-01; the sepsis form on 2024-01-02 is
  # rule 30's finding, its event key set to `NA_integer_` by the caller.
  ds <- make_test_ds(
    patients    = make_test_patients(1),
    enrollments = make_test_enrollments(1, patient_keys = 1L,
                                        enrolledAt = as.Date("2024-01-01")),
    events      = make_test_events(2, enrollment_keys = c(1L, 1L),
                                   patient_keys    = c(1L, 1L),
                                   event_type_keys = c("adm", "bsi"),
                                   occurredAt = as.Date(c("2024-01-01", "2024-01-02"))))
  ds$metadata$departments <- make_test_metadata_departments(n = 1)
  ds$events$event_key[2] <- NA_integer_
  # A rule 30 record naming a patient the dataset does not hold: it resolves
  # to `NA` keys throughout, keeping its rule id.
  ex <- tibble::tibble(
    RULE_ID           = 30L,
    NEOIPC_PATIENT_ID = "PAT_999",
    ENROLMENT_DATE    = as.Date("2024-01-01"),
    EVENT_TYPE        = "bsi",
    EVENT_DATE        = as.Date("2024-01-02"))
  plain <- neoipcr::validate(ds, rules = 30L)
  expect_equal(nrow(plain), 1L)
  fex <- neoipcr::validate(ds, rules = 30L, exceptions = ex)
  # The unresolved record exempts nothing: the finding stays reported, and
  # nothing is recorded as exempted.
  expect_equal(nrow(fex), 1L)
  expect_true(is.na(fex$event_key))
  expect_equal(nrow(attr(fex, "findings_exempted")), 0L)
  # The record side of the same contract: the list's upkeep sees the record
  # as unmatched and exempting nothing.
  usage <- neoipcr::validation_exception_usage(ds, ex, fex)
  expect_false(usage$matched)
  expect_equal(usage$n_exempted, 0L)
})

test_that("an unresolved exception exempts nothing on an NA enrolment key (rule 26)", {
  # One COMPLETED enrolment with no admission event, rule 26's finding, its
  # enrolment key set to `NA_integer_` by the caller.
  ds <- make_test_ds(
    patients    = make_test_patients(1),
    enrollments = make_test_enrollments(1, patient_keys = 1L,
                                        enrolledAt = as.Date("2024-01-01")),
    events      = make_test_events(0))
  ds$metadata$departments <- make_test_metadata_departments(n = 1)
  ds$enrollments$enrollment_key[1] <- NA_integer_
  ex <- tibble::tibble(
    RULE_ID           = 26L,
    NEOIPC_PATIENT_ID = "PAT_999",
    ENROLMENT_DATE    = as.Date("2024-01-01"),
    EVENT_TYPE        = NA_character_,
    EVENT_DATE        = as.Date(NA))
  plain <- neoipcr::validate(ds, rules = 26L)
  expect_equal(nrow(plain), 1L)
  fex <- neoipcr::validate(ds, rules = 26L, exceptions = ex)
  expect_equal(nrow(fex), 1L)
  expect_true(is.na(fex$enrollment_key))
  expect_equal(nrow(attr(fex, "findings_exempted")), 0L)
  usage <- neoipcr::validation_exception_usage(ds, ex, fex)
  expect_false(usage$matched)
  expect_equal(usage$n_exempted, 0L)
})

test_that("an unresolved exception exempts nothing on an NA patient key (rule 57)", {
  # Two patients, the first with neither birth weight nor gestational age in
  # either form, rule 57's finding, its patient key set to `NA_integer_` by
  # the caller.
  ds <- make_test_ds(
    patients = make_test_patients(2,
      birth_weight         = c(NA_integer_, 1500L),
      total_gestation_days = c(NA_integer_, 210L),
      gest_age             = c(NA_character_, "30+0")),
    enrollments = make_test_enrollments(0),
    events      = make_test_events(0))
  ds$metadata$departments <- make_test_metadata_departments(n = 1)
  ds$patients$patient_key[1] <- NA_integer_
  ex <- tibble::tibble(
    RULE_ID           = 57L,
    NEOIPC_PATIENT_ID = "PAT_999",
    ENROLMENT_DATE    = as.Date(NA),
    EVENT_TYPE        = NA_character_,
    EVENT_DATE        = as.Date(NA))
  plain <- neoipcr::validate(ds, rules = 57L)
  expect_equal(nrow(plain), 1L)
  fex <- neoipcr::validate(ds, rules = 57L, exceptions = ex)
  expect_equal(nrow(fex), 1L)
  expect_true(is.na(fex$patient_key))
  expect_equal(nrow(attr(fex, "findings_exempted")), 0L)
  usage <- neoipcr::validation_exception_usage(ds, ex, fex)
  expect_false(usage$matched)
  expect_equal(usage$n_exempted, 0L)
})

test_that("an unresolved exception exempts nothing on an NA event key and is no repeat's base (rule 49)", {
  # Three sepsis forms on 2024-01-01, 2024-01-10 and 2024-01-20, the second
  # one's event key set to `NA_integer_` by the caller. Without exceptions
  # the second fails at nine days; it is a failing repeat, so it resets
  # nothing and the third is judged against the first, at nineteen days.
  ds <- make_test_ds(
    patients    = make_test_patients(1),
    enrollments = make_test_enrollments(1, patient_keys = 1L,
                                        enrolledAt = as.Date("2024-01-01")),
    events = make_test_events(3,
      enrollment_keys = rep(1L, 3),
      patient_keys    = rep(1L, 3),
      event_type_keys = rep("bsi", 3),
      occurredAt      = as.Date(c("2024-01-01", "2024-01-10", "2024-01-20")),
      infection_rank  = c(1L, 2L, 3L)),
    infectiousAgentFindings = make_test_iaf(integer(0)))
  ds$metadata$departments <- make_test_metadata_departments(n = 1)
  ds$events$event_key[2] <- NA_integer_
  ex <- tibble::tibble(
    RULE_ID           = 49L,
    NEOIPC_PATIENT_ID = "PAT_999",
    ENROLMENT_DATE    = as.Date("2024-01-01"),
    EVENT_TYPE        = "bsi",
    EVENT_DATE        = as.Date("2024-01-10"))
  plain <- neoipcr::validate(ds, rules = 49L)
  expect_equal(plain$event_key, NA_integer_)
  fex <- neoipcr::validate(ds, rules = 49L, exceptions = ex)
  # The unresolved record exempts nothing, and is not an accepted infection
  # the walk judges against either: the result is the plain one.
  expect_equal(fex$event_key, NA_integer_)
  expect_equal(nrow(attr(fex, "findings_exempted")), 0L)
  usage <- neoipcr::validation_exception_usage(ds, ex, fex)
  expect_false(usage$matched)
  expect_equal(usage$n_exempted, 0L)
})
