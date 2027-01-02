# Tests for R/import-dhis2.R — the import_dhis2() pipeline and its helpers.
#
# The end-to-end pipeline tests intercept all HTTP with
# httr2::local_mocked_responses via the dispatcher in helper-dhis2-mock.R
# (no real network calls, per the package's no-real-HTTP test rule).

# ---------------------------------------------------------------------------
# dhis2_ou_dialect() — version -> tracker org-unit request dialect.
# Pure function of a numeric_version; no HTTP.
# ---------------------------------------------------------------------------

test_that("dhis2_ou_dialect selects 2.40 param names + %3B-encoded semicolons", {
  for (v in c("2.40.3.2", "2.40.12.0", "2.40.99")) {
    d <- neoipcr:::dhis2_ou_dialect(as.numeric_version(v))
    expect_equal(d$mode_key, "ouMode", info = v)
    expect_equal(d$ou_key, "orgUnit", info = v)
    joined <- d$multi_uid(c("AAA", "BBB", "CCC"))
    # I()-wrapped so httr2 does not re-encode the pre-encoded %3B.
    expect_s3_class(joined, "AsIs")
    expect_equal(as.character(joined), "AAA%3BBBB%3BCCC", info = v)
  }
})

test_that("dhis2_ou_dialect selects >= 2.41 param names + plain comma", {
  for (v in c("2.41.0", "2.41.9.0", "2.42.5.1", "2.43.0.1")) {
    d <- neoipcr:::dhis2_ou_dialect(as.numeric_version(v))
    expect_equal(d$mode_key, "orgUnitMode", info = v)
    expect_equal(d$ou_key, "orgUnits", info = v)
    joined <- d$multi_uid(c("AAA", "BBB", "CCC"))
    expect_false(inherits(joined, "AsIs"), info = v)
    expect_equal(joined, "AAA,BBB,CCC", info = v)
  }
})

test_that("dhis2_ou_dialect switches dialect exactly at 2.41.0", {
  expect_equal(
    neoipcr:::dhis2_ou_dialect(as.numeric_version("2.40.99"))$mode_key,
    "ouMode")
  expect_equal(
    neoipcr:::dhis2_ou_dialect(as.numeric_version("2.41.0"))$mode_key,
    "orgUnitMode")
})

# ---------------------------------------------------------------------------
# import_dhis2() end-to-end — full pipeline against mocked responses.
# ---------------------------------------------------------------------------

# Dataset options for the offline pipeline tests: fetch the patient/enrollment/
# event tibbles, and bypass eligibility + validation filtering so the read
# path is exercised on its own (validation is covered by test-validation*).
import_test_opts <- function(...) {
  defaults <- list(
    include_patient             = "full",
    patient_columns             = "id",
    include_enrollment          = "full",
    include_event               = "full",
    include_department          = "pseudo",
    include_ineligible_patients = TRUE,
    include_invalid_patients    = TRUE)
  # Overrides replace a default rather than duplicating its argument.
  do.call(dhis2_dataset_options, utils::modifyList(defaults, list(...)))
}

# The data elements of the surveillance-end form's patient days and of its
# eight day counts, the latter named by the dataset's columns.
end_form_patient_days <- "Xn8q3giOGcB"
end_form_day_counts <- c(
  cvc_days = "Z3GQcwMosHH", pvc_days = "ZrBvuqbXY0I", inv_days = "mRAdPplmm5a",
  niv_days = "nHIk8qJetwF", ab_days = "huoQuMzJwgw", human_milk_days = "vlFLj6rwVgf",
  probiotic_days = "U4ys5n9dSRR", kangaroo_care_days = "gCZe3wijCy4")

# The stored values of a complete surveillance-end form: the discharge as the
# reason, the patient days, and a stated 0 for every day count, but for the
# reason and the counts that `blank` names, which rules 75 and 74 warn of.
# `days = NULL` with these all blank leaves a form that stores no value.
end_form_values <- function(days, blank = character()) {
  counts <- end_form_day_counts[setdiff(names(end_form_day_counts), blank)]
  c(if (!"reason" %in% blank)
      list(list(dataElement = "wxIOvNRgLIE", value = "1")),
    if (!is.null(days))
      list(list(dataElement = end_form_patient_days, value = as.character(days))),
    lapply(unname(counts), \(id) list(dataElement = id, value = "0")))
}

# A completed surveillance-end event of `day`, complete for a stay admitted on
# `admitted`, for metadata served with the Surveillance-End stage's fixture.
complete_end_event <- function(id, enrollment, entity, admitted, day,
                               unit = "OU_DEPT_1") list(
  event = id, programStage = "DDLi3OGC5Yh", enrollment = enrollment,
  trackedEntity = entity, occurredAt = paste0(day, "T12:00:00.000"),
  followup = FALSE, orgUnit = unit,
  dataValues = end_form_values(1L + as.integer(as.Date(day) - as.Date(admitted))))

# Fixture set for the default no-filter (ACCESSIBLE) path at a given version.
# `org_unit_attributes` merges the custom-attribute definitions into the
# metadata response and mocks the IsTestunit follow-up they trigger; without
# them no follow-up is mocked, so an unwanted one aborts in the mock.
# `patient_eligibility` gives both patients an eligible birth weight and
# gestational age, with the attributes that carry them; without it the
# patients have neither, which rule 57 flags wherever the pass runs.
import_test_fixtures <- function(version = "2.40.12.0", me = "me-nested.json",
                                 org_unit_attributes = FALSE,
                                 patient_eligibility = FALSE, sex = FALSE) {
  fx <- list(
    me                = read_fixture_text(me),
    metadata          = build_metadata_response(
      version, org_unit_attributes, patient_eligibility = patient_eligibility,
      sex = sex),
    organisationUnits = read_fixture_text("orgunits-departments.json"),
    trackedEntities   = read_fixture_text(
      if (patient_eligibility) "tracker-trackedEntities-eligibility.json"
      else "tracker-trackedEntities.json"),
    enrollments       = read_fixture_text("tracker-enrollments.json"),
    events            = read_fixture_text("tracker-events.json"))
  if (org_unit_attributes)
    fx$testUnits <- '{"organisationUnits":[]}'
  fx
}

# The org-unit requests an import issued, parsed: the department request and,
# when the instance defines `IsTestunit`, the test-unit follow-up.
orgunit_requests <- function(urls) {
  parsed <- Filter(function(u) grepl("/organisationUnits", u, fixed = TRUE), urls) |>
    lapply(httr2::url_parse)
  is_flag <- vapply(parsed, function(u)
    any(grepl("^[^.]+:eq:true$", unlist(u$query[names(u$query) == "filter"]))),
    logical(1))
  list(departments = parsed[!is_flag], test_units = parsed[is_flag])
}

test_that("import_dhis2 reads a full dataset from mocked 2.40 responses", {
  m <- new_dhis2_mock(import_test_fixtures())
  httr2::local_mocked_responses(m$mock)

  conn <- dhis2_connection_options(
    session_id = "test", hostname = "dhis2.example.org")

  ds <- import_dhis2(conn, import_test_opts())

  expect_s3_class(ds, "neoipcr_ds")
  expect_equal(nrow(ds$patients), 2L)
  expect_equal(nrow(ds$enrollments), 2L)
  expect_equal(nrow(ds$events), 2L)
  expect_setequal(as.character(ds$patients$patient_id), c("PAT_1", "PAT_2"))
  # Both events are Admission-stage; their per-event admission data reads out.
  expect_equal(nrow(ds$admissionData), 2L)
  expect_setequal(ds$admissionData$dol, c(3L, 5L))
  # No real HTTP: the mock served every request off a fixture.
  expect_true(all(grepl("dhis2.example.org", m$urls(), fixed = TRUE)))
})

test_that("import_dhis2 surfaces an HTTP error from a failed tracker request", {
  m <- new_dhis2_mock(
    import_test_fixtures(), status = list(trackedEntities = 409L))
  httr2::local_mocked_responses(m$mock)

  conn <- dhis2_connection_options(
    session_id = "test", hostname = "dhis2.example.org")

  expect_error(import_dhis2(conn, import_test_opts()), "trackedEntities")
})

test_that("import_dhis2 makes no real HTTP call for an unmocked endpoint", {
  # Drops the events fixture: reaching /tracker/events must abort in the mock
  # rather than fall through to a real network request.
  fx <- import_test_fixtures()
  fx$events <- NULL
  m <- new_dhis2_mock(fx)
  httr2::local_mocked_responses(m$mock)

  conn <- dhis2_connection_options(
    session_id = "test", hostname = "dhis2.example.org")

  expect_error(import_dhis2(conn, import_test_opts()), "unmocked DHIS2 request")
})

test_that("import_dhis2 puts the links and hierarchy keys on pseudonymized events, which the forms reach by event_key", {
  # Under the pseudonymized event tier the events table itself carries the
  # links and hierarchy keys, and the per-event-type tibbles inherit them —
  # they reach them through their `event_key` instead of materializing them.
  # Keys are per-import pseudonyms, renumbered at every import, so the pseudo
  # import is checked against itself: the stay's department is the department
  # of the enrolment each form reaches through this import's own `event_key →
  # events → enrollment_key`.
  m <- new_dhis2_mock(import_test_fixtures())
  httr2::local_mocked_responses(m$mock)

  conn <- dhis2_connection_options(
    session_id = "test", hostname = "dhis2.example.org")

  pseudo <- import_dhis2(conn, import_test_opts(include_event = "pseudo"))

  ev <- pseudo$events
  key_cols <- c("enrollment_key", "patient_key",
                "event_department_key", "enrollment_department_key")
  expect_true(all(key_cols %in% names(ev)))
  expect_gt(nrow(ev), 0L)
  expect_false(anyNA(ev$enrollment_key))
  expect_false(anyNA(ev$patient_key))
  expect_false(anyNA(ev$event_department_key))
  expect_false(anyNA(ev$enrollment_department_key))

  forms <- pseudo$admissionData
  expect_identical(nrow(forms), 2L)
  expect_false("enrollment_key"            %in% names(forms))
  expect_false("enrollment_department_key" %in% names(forms))

  keyed <- forms |>
    dplyr::left_join(
      ev |>
        dplyr::select("event_key", "enrollment_key", "enrollment_department_key"),
      dplyr::join_by("event_key")) |>
    dplyr::left_join(
      pseudo$enrollments |>
        dplyr::select("enrollment_key", "department_key"),
      dplyr::join_by("enrollment_key"))
  expect_identical(keyed$enrollment_department_key, keyed$department_key)
})

# Fixture set for the drift scenario: the patients sit in one
# department, their stays in another, and one event was recorded under
# a third unit again.
import_drift_fixtures <- function(version = "2.40.12.0") {
  list(
    me                = read_fixture_text("me-nested.json"),
    metadata          = build_metadata_response(version),
    organisationUnits = read_fixture_text("orgunits-departments-drift.json"),
    trackedEntities   = read_fixture_text("tracker-trackedEntities-drift.json"),
    enrollments       = read_fixture_text("tracker-enrollments-drift.json"),
    events            = read_fixture_text("tracker-events-drift.json"))
}

test_that("import_dhis2 gives a drifted event its recording department and its stay's", {
  m <- new_dhis2_mock(import_drift_fixtures())
  httr2::local_mocked_responses(m$mock)

  conn <- dhis2_connection_options(
    session_id = "test", hostname = "dhis2.example.org")

  ds <- import_dhis2(conn, import_test_opts())

  # The unit an event was recorded under and the unit of its stay are two
  # facts, so the events table keeps both: the stay's department is the
  # department of the enrolment the event belongs to, whatever unit the
  # event itself stands under.
  pair <- ds$events |>
    dplyr::left_join(
      ds$enrollments |>
        dplyr::select("enrollment_key", "department_key"),
      dplyr::join_by("enrollment_key"))
  expect_identical(pair$enrollment_department_key, pair$department_key)
  # Both stays sit in one department; the events recorded under two.
  expect_identical(length(unique(pair$enrollment_department_key)), 1L)
  expect_identical(length(unique(pair$event_department_key)), 2L)
})

test_that("import_dhis2 keeps an event recorded outside the imported departments of its stay", {
  # The department list omits the unit the drifted event was recorded
  # under, as an instance whose recording unit stands outside the
  # departments serves it. The exclusion of test data, countries, and
  # trials runs on the stays, so the event of a kept stay is kept and
  # counts for the stay's department; only its own recording side falls
  # empty, for its unit's chain is not imported.
  fixtures <- import_drift_fixtures()
  fixtures$organisationUnits <- paste0(
    '{"organisationUnits": [{"id": "OU_DEPT_PATIENT",',
    ' "path": "/haxLFU9equr/OU_DEPT_1/OU_DEPT_PATIENT"},',
    ' {"id": "OU_DEPT_ENROLLMENT",',
    ' "path": "/haxLFU9equr/OU_DEPT_1/OU_DEPT_ENROLLMENT"}]}')
  m <- new_dhis2_mock(fixtures)
  httr2::local_mocked_responses(m$mock)

  conn <- dhis2_connection_options(
    session_id = "test", hostname = "dhis2.example.org")

  ds <- import_dhis2(conn, import_test_opts())

  expect_identical(nrow(ds$enrollments), 2L)
  expect_identical(nrow(ds$events), 2L)
  pair <- ds$events |>
    dplyr::left_join(
      ds$enrollments |>
        dplyr::select("enrollment_key", "department_key"),
      dplyr::join_by("enrollment_key"))
  expect_false(anyNA(pair$enrollment_department_key))
  expect_identical(pair$enrollment_department_key, pair$department_key)
  drifted <- pair |> dplyr::filter(is.na(.data$event_department_key))
  expect_identical(nrow(drifted), 1L)
  expect_identical(nrow(drifted |> dplyr::filter(is.na(.data$department_key))), 0L)
})

test_that("import_dhis2 puts the department pair on pseudonymized events, which the forms reach by event_key", {
  m <- new_dhis2_mock(import_drift_fixtures())
  httr2::local_mocked_responses(m$mock)

  conn <- dhis2_connection_options(
    session_id = "test", hostname = "dhis2.example.org")

  pseudo <- import_dhis2(conn, import_test_opts(include_event = "pseudo"))

  # The events table carries the department pair under "pseudo"; the forms
  # reach it through this import's own `event_key`, with the payload values as
  # row anchors: the form of the drifted event (5 days) carries two different
  # departments, the form of the recorded-at-home event (3 days) one and the
  # same, and the stay's side always holds the department of the enrolment the
  # form reaches through this import's own `enrollment_key`.
  ev <- pseudo$events
  pair_cols <- c("event_department_key", "enrollment_department_key")
  expect_true(all(pair_cols %in% names(ev)))
  expect_gt(nrow(ev), 0L)
  expect_false(anyNA(ev$event_department_key))
  expect_false(anyNA(ev$enrollment_department_key))

  keyed <- pseudo$admissionData |>
    dplyr::left_join(
      ev |>
        dplyr::select("event_key", "enrollment_key", "event_department_key",
                      "enrollment_department_key"),
      dplyr::join_by("event_key")) |>
    dplyr::left_join(
      pseudo$enrollments |>
        dplyr::select("enrollment_key", "department_key"),
      dplyr::join_by("enrollment_key"))
  expect_identical(keyed$enrollment_department_key, keyed$department_key)
  expect_identical(length(unique(keyed$enrollment_department_key)), 1L)
  expect_identical(length(unique(keyed$event_department_key)), 2L)
  stayed  <- keyed |> dplyr::filter(.data$dol == 3L)
  drifted <- keyed |> dplyr::filter(.data$dol == 5L)
  expect_identical(stayed$event_department_key, stayed$enrollment_department_key)
  expect_false(identical(drifted$event_department_key,
                         drifted$enrollment_department_key))
})

# The tracked-entity request an import issued, parsed.
tracked_entity_request <- function(urls)
  httr2::url_parse(
    Filter(function(u) grepl("/tracker/trackedEntities", u, fixed = TRUE), urls)[[1]])

test_that("import_dhis2 keeps a patient with no enrolment only when asked for the unenrolled ones", {
  # A third tracked entity with no enrollment, beside the two the fixture
  # enrols. The mock serves it whatever the request asks, so the default
  # import shows the orphan removal pruning it and the opt-in import shows
  # the removal leaving it in place.
  fx <- import_test_fixtures(patient_eligibility = TRUE)
  tes <- jsonlite::fromJSON(fx$trackedEntities, simplifyVector = FALSE)
  unenrolled <- tes$trackedEntities[[1]]
  unenrolled$trackedEntity <- "TE_3"
  unenrolled$attributes[[1]]$value <- "PAT_3"
  tes$trackedEntities <- c(tes$trackedEntities, list(unenrolled))
  fx$trackedEntities <- jsonlite::toJSON(tes, auto_unbox = TRUE, null = "null")
  conn <- dhis2_connection_options(
    session_id = "test", hostname = "dhis2.example.org")

  # By default the request goes by program and the patient does not survive.
  m <- new_dhis2_mock(fx)
  httr2::local_mocked_responses(m$mock)
  ds <- import_dhis2(conn, import_test_opts())
  expect_setequal(as.character(ds$patients$patient_id), c("PAT_1", "PAT_2"))
  request <- tracked_entity_request(m$urls())
  expect_true("program" %in% names(request$query))
  expect_false("trackedEntityType" %in% names(request$query))

  # Asked for the unenrolled patients, the request goes by tracked-entity type
  # and the patient reaches the dataset, where rule 1 is the one to flag it.
  m <- new_dhis2_mock(fx)
  httr2::local_mocked_responses(m$mock)
  ds <- import_dhis2(conn, import_test_opts(include_unenrolled_patients = TRUE))
  expect_setequal(as.character(ds$patients$patient_id), c("PAT_1", "PAT_2", "PAT_3"))
  expect_equal(nrow(ds$enrollments), 2L)
  request <- tracked_entity_request(m$urls())
  expect_true("trackedEntityType" %in% names(request$query))
  expect_false("program" %in% names(request$query))
  flagged <- validate(ds, rules = 1L)
  expect_equal(nrow(flagged), 1L)
  expect_equal(
    as.character(ds$patients$patient_id[ds$patients$patient_key == flagged$patient_key]),
    "PAT_3")

  # Under the validation pass, rule 1 removes the patient before the orphan
  # removal is reached; an exception naming it under rule 1 keeps it.
  m <- new_dhis2_mock(fx)
  httr2::local_mocked_responses(m$mock)
  ds <- import_dhis2(conn, import_test_opts(
    include_unenrolled_patients = TRUE, include_invalid_patients = FALSE))
  expect_false("PAT_3" %in% as.character(ds$patients$patient_id))
  expect_true(1L %in% ds$validationResults$rule_id)

  m <- new_dhis2_mock(fx)
  httr2::local_mocked_responses(m$mock)
  exceptions <- tibble::tibble(
    RULE_ID           = 1L,
    NEOIPC_PATIENT_ID = "PAT_3",
    ENROLMENT_DATE    = as.Date(NA),
    EVENT_TYPE        = NA_character_,
    EVENT_DATE        = as.Date(NA))
  ds <- import_dhis2(conn, import_test_opts(
    include_unenrolled_patients = TRUE, include_invalid_patients = exceptions))
  expect_true("PAT_3" %in% as.character(ds$patients$patient_id))
  expect_false(1L %in% ds$validationResults$rule_id)
})

test_that("import_dhis2 keeps an enrolment without an admission form only when it skips the validation pass", {
  # The second enrolment loses its only event, the admission.
  fx <- import_test_fixtures(patient_eligibility = TRUE)
  events <- jsonlite::fromJSON(fx$events, simplifyVector = FALSE)
  events$events <- Filter(function(e) e$enrollment != "ENR_2", events$events)
  fx$events <- jsonlite::toJSON(events, auto_unbox = TRUE, null = "null")
  conn <- dhis2_connection_options(
    session_id = "test", hostname = "dhis2.example.org")

  # Skipping the pass keeps the enrolment for a validate() on the dataset,
  # which reports it under rule 26.
  m <- new_dhis2_mock(fx)
  httr2::local_mocked_responses(m$mock)
  ds <- import_dhis2(conn, import_test_opts())
  expect_equal(nrow(ds$enrollments), 2L)
  flagged <- validate(ds, rules = 26L)
  expect_equal(nrow(flagged), 1L)
  expect_equal(
    as.character(ds$patients$patient_id[ds$patients$patient_key == flagged$patient_key]),
    "PAT_2")

  # Running the pass removes the patient on that finding, and the invariant
  # drops the enrolment either way.
  m <- new_dhis2_mock(fx)
  httr2::local_mocked_responses(m$mock)
  ds <- import_dhis2(conn, import_test_opts(include_invalid_patients = FALSE))
  expect_true(26L %in% ds$validationResults$rule_id)
  expect_false("PAT_2" %in% as.character(ds$patients$patient_id))

  # An exception keeps the record from the pass, not from the dataset's
  # shape: exempted under rule 26, the enrolment counts as exempted and
  # still leaves with the orphan removal, its patient with it.
  exempt_all <- tibble::tibble(
    RULE_ID           = c(3L, 25L, 25L, 26L),
    NEOIPC_PATIENT_ID = c("PAT_1", "PAT_1", "PAT_2", "PAT_2"),
    ENROLMENT_DATE    = as.Date(c("2024-01-01", "2024-01-01", "2024-01-05", "2024-01-05")),
    EVENT_TYPE        = NA_character_,
    EVENT_DATE        = as.Date(NA))
  m <- new_dhis2_mock(fx)
  httr2::local_mocked_responses(m$mock)
  ds <- import_dhis2(conn, import_test_opts(include_invalid_patients = exempt_all))
  expect_equal(nrow(ds$validationResults), 0L)
  expect_equal(as.character(ds$patients$patient_id), "PAT_1")
  expect_equal(nrow(ds$enrollments), 1L)
  rule_26 <- ds$validationSummary[ds$validationSummary$rule_id %in% 26L, ]
  expect_equal(rule_26$n_removed, 0L)
  expect_equal(rule_26$n_exempted, 1L)
  # The rows for all rules count the records that are still in the dataset.
  totals <- ds$validationSummary[is.na(ds$validationSummary$rule_id), ]
  expect_equal(totals$n_removed, c(0L, 0L, 0L))
  expect_equal(totals$n_exempted, c(1L, 1L, 0L))
})

# ---------------------------------------------------------------------------
# Compatibility matrix — every DHIS2 version the offline read path is driven
# against. This set is deliberately WIDER than neoipcr_supported_versions():
# the declared range follows live verification, while these fixture runs keep
# the version-dependent request-shape and /me-shape logic covered on releases
# that are NOT declared. A green run here is not evidence that a real server of
# that version works, which is precisely why the two lists are kept separate.
# The read path must produce an identical dataset across every version; the
# tracker request shape must follow the version's org-unit dialect.
# ---------------------------------------------------------------------------

# Live-verified: a full import has been run against a real server on these.
# 2.40.3.2 is deliberately absent — it is a known-broken patch release. Because
# the runtime gate compares major.minor lines, excluding it here does not make a
# 2.40.3.2 server warn; it keeps the declaration and this matrix honest.
matrix_supported_versions <- c("2.40.12.0", "2.41.11.0", "2.42.7.1", "2.43.3.0")

# Not live-verified, and driven here for request-shape coverage only: a line
# after the last declared one, which must therefore raise the
# unsupported-version warning.
matrix_unsupported_versions <- "2.44.0.0"

# The declared range is a claim about live verification, so pin it here: a
# silent widening (adding a line nobody has run a real server on) goes red.
test_that("neoipcr_supported_versions declares only live-verified DHIS2 lines", {
  expect_equal(neoipcr_supported_versions()$dhis2, matrix_supported_versions)
})

# Muffle only the unsupported-version warning, so a test that deliberately
# drives an unsupported line still surfaces every other warning.
without_unsupported_warning <- function(expr)
  withCallingHandlers(
    expr,
    neoipcr_unsupported_dhis2_version = function(w) rlang::cnd_muffle(w))

# The /me lastLogin shape follows the DHIS2 line: 2.40 and 2.41 nest it under
# the `userCredentials` shim; 2.42+ drop it from /me entirely.
me_fixture_for <- function(version) {
  if (as.numeric_version(version) >= "2.42") "me-no-lastlogin.json"
  else "me-nested.json"
}

test_conn <- function()
  dhis2_connection_options(session_id = "test", hostname = "dhis2.example.org")

for (v in c(matrix_supported_versions, matrix_unsupported_versions)) {
  local({
    version <- v
    supported <- version %in% matrix_supported_versions
    test_that(sprintf("import_dhis2 reads an identical dataset at DHIS2 %s", version), {
      m <- new_dhis2_mock(
        import_test_fixtures(version, me_fixture_for(version)))
      httr2::local_mocked_responses(m$mock)

      # The gate is asserted in BOTH directions. Only checking that an
      # unsupported line warns leaves a regression that warns unconditionally
      # undetected — a stray warning does not fail a testthat test, so the
      # supported branch has to assert absence explicitly.
      if (supported)
        expect_no_warning(
          ds <- import_dhis2(test_conn(), import_test_opts()),
          class = "neoipcr_unsupported_dhis2_version")
      else
        expect_warning(
          ds <- import_dhis2(test_conn(), import_test_opts()),
          class = "neoipcr_unsupported_dhis2_version")

      expect_equal(nrow(ds$patients), 2L)
      expect_equal(nrow(ds$enrollments), 2L)
      expect_equal(nrow(ds$events), 2L)
      expect_equal(nrow(ds$admissionData), 2L)
      expect_setequal(
        as.character(ds$patients$patient_id), c("PAT_1", "PAT_2"))
    })

    # NEOIPC-COMPAT(dhis2-240-event-follow-up): see get_events_request(); the
    # 2.40 case goes with it. A server leaves a field that it does not know out
    # of its answer without an error, so that a mark asked for under the wrong
    # name is missing on every event.
    test_that(sprintf("an event keeps its follow-up mark at DHIS2 %s", version), {
      fx <- import_test_fixtures(version, me_fixture_for(version))
      ev <- jsonlite::fromJSON(fx$events, simplifyVector = FALSE)
      ev$events[[1L]]$followup <- TRUE
      fx$events <- as.character(jsonlite::toJSON(ev, auto_unbox = TRUE, null = "null"))
      m <- new_dhis2_mock(fx)
      httr2::local_mocked_responses(m$mock)
      ds <- without_unsupported_warning(
        import_dhis2(test_conn(), import_test_opts()))

      marks <- ds$events[order(ds$events$occurredAt), ]
      expect_identical(marks$occurredAt, as.Date(c("2024-01-02", "2024-01-06")))
      expect_identical(marks$followup, c(TRUE, FALSE))
      expect_false("followUp" %in% names(ds$events))
    })
  })
}

# Serve an events fixture as DHIS2 answers a request scoped by enrolment:
# only the events whose enrolment the request's `enrollments` parameter names.
serve_events_by_enrolment <- function(events_json) {
  # force(): the callers rebind fx$events to the returned function, and R
  # would otherwise force this promise when the function runs — after the
  # rebinding — handing it itself instead of the fixture text.
  force(events_json)
  function(req) {
    requested <- query_values(httr2::url_build(httr2::url_parse(req$url)),
                              "enrollments")
    if (length(requested) == 0L) return(events_json)
    body <- jsonlite::fromJSON(events_json, simplifyVector = FALSE)
    body$events <- Filter(
      \(event) event$enrollment %in% as.character(requested), body$events)
    as.character(jsonlite::toJSON(body, auto_unbox = TRUE, null = "null"))
  }
}

# Fixtures for the two-department `department_filter` path — the only path that
# populates multi-UID org-unit values on the patient and stay requests, so the
# only one that reveals the separator difference. The path requests its events
# by enrolment, so each request is served the events of the enrolments it
# names.
dept_filter_fixtures <- function(version) {
  fx <- import_test_fixtures(version, me_fixture_for(version))
  fx$organisationUnits <- read_fixture_text("orgunits-departments-2.json")
  fx$events <- serve_events_by_enrolment(
    read_fixture_text("tracker-events.json"))
  fx
}

# Extract a single query parameter's RAW (still percent-encoded) value from a
# URL. Exact-name match via the trailing "=" so "orgUnit=" does not also catch
# "orgUnitMode="/"orgUnits=". Used to assert the on-the-wire id separator.
raw_query_param <- function(url, name) {
  qs <- sub("^[^?]*\\?", "", url)
  parts <- strsplit(qs, "&", fixed = TRUE)[[1]]
  hit <- parts[startsWith(parts, paste0(name, "="))]
  sub(paste0("^", name, "="), "", hit)
}

# Every value of a query parameter, decoded, in URL order. url_parse keeps a
# repeated parameter as duplicate list entries and `$` hands out only the
# first, so a repeated `enrollments` must be read from the URL itself. The
# split goes on the encoded URL so a percent-encoded `&` inside a value
# cannot fake a separator; each value is decoded after.
query_values <- function(url, name) {
  qs <- sub("^[^?]*\\?", "", url)
  parts <- strsplit(qs, "&", fixed = TRUE)[[1]]
  hit <- startsWith(parts, paste0(name, "="))
  vapply(parts[hit],
         function(p) utils::URLdecode(sub(paste0("^", name, "="), "", p)),
         character(1), USE.NAMES = FALSE)
}

# Run the department-filtered import and return the trackedEntities and (first)
# events request URLs with their parsed (percent-decoded) queries.
tracker_requests_for <- function(version) {
  m <- new_dhis2_mock(dept_filter_fixtures(version))
  httr2::local_mocked_responses(m$mock, env = rlang::caller_env())
  import_dhis2(
    test_conn(),
    import_test_opts(department_filter = c("DEPT_01", "DEPT_02")))
  te_url <- Find(
    function(u) grepl("/tracker/trackedEntities", u, fixed = TRUE), m$urls())
  ev_url <- Find(
    function(u) grepl("/tracker/events", u, fixed = TRUE), m$urls())
  list(
    te_url = te_url, te = httr2::url_parse(te_url)$query,
    ev_url = ev_url, ev = httr2::url_parse(ev_url)$query)
}

test_that("2.40 tracker requests use ouMode/orgUnit with %3B-joined ids", {
  r <- tracker_requests_for("2.40.12.0")

  expect_true("ouMode" %in% names(r$te))
  expect_false("orgUnitMode" %in% names(r$te))
  expect_true("orgUnit" %in% names(r$te))
  # add_key_column randomizes id order, so assert the id set + separator, not a
  # fixed string. url_parse decodes %3B back to ';'.
  expect_setequal(
    strsplit(r$te$orgUnit, ";", fixed = TRUE)[[1]],
    c("OU_DEPT_1", "OU_DEPT_2"))
  # The org-unit id value itself is joined with pre-encoded %3B — never a
  # literal or encoded comma (the fields= param has its own commas, so assert
  # on the orgUnit value, not the whole URL).
  raw <- raw_query_param(r$te_url, "orgUnit")
  expect_true(grepl("%3B", raw, fixed = TRUE))
  expect_false(grepl(",", raw, fixed = TRUE))
  expect_false(grepl("%2C", raw, fixed = TRUE))

  # The department-filtered import asks the events endpoint by enrolment, the
  # one parameter it parses for that on every line; no org-unit parameter of
  # either generation rides an enrolment-scoped event request.
  expect_setequal(query_values(r$ev_url, "enrollments"), c("ENR_1", "ENR_2"))
  expect_false("ouMode" %in% names(r$ev))
  expect_false("orgUnit" %in% names(r$ev))
  expect_false("orgUnitMode" %in% names(r$ev))
  expect_false("orgUnits" %in% names(r$ev))
  # The enrolments travel as repeats of their own parameter, one UID each —
  # never the 2.40 org-unit id's semicolon form.
  expect_identical(
    length(strsplit(r$ev_url, "enrollments=", fixed = TRUE)[[1]]) - 1L, 2L)
  expect_false(grepl("%3B", r$ev_url, fixed = TRUE))
})

test_that("an event recorded outside a department filter keeps its test-unit marker", {
  # The department filter narrows the departments a stay may sit in; the events
  # an enrolment holds are read whole, so an event recorded in another unit on a
  # kept stay survives. Its test-unit marker belongs to the unit that recorded
  # it and must survive the filter. ENR_1 stays in OU_DEPT_1 (DEPT_01); one of
  # its events is recorded in OU_DEPT_2 (DEPT_02), a test unit the filter drops.
  # The marker rests on the TEST_UNITS membership itself, so the department
  # filter does not narrow what it answers.
  fx <- dept_filter_fixtures("2.40.12.0")
  # OU_DEPT_2 is a test unit, through membership in the TEST_UNITS org-unit group.
  meta <- jsonlite::fromJSON(fx$metadata, simplifyVector = FALSE)
  meta$organisationUnitGroups <- c(meta$organisationUnitGroups, list(list(
    code = "TEST_UNITS", organisationUnits = list(list(id = "OU_DEPT_2")))))
  fx$metadata <- as.character(jsonlite::toJSON(
    meta, auto_unbox = TRUE, null = "null"))
  # ENR_1's stay is in OU_DEPT_1; its second event is recorded in OU_DEPT_2.
  fx$events <- serve_events_by_enrolment(as.character(jsonlite::toJSON(
    list(events = list(
      list(event = "EVT_1A", programStage = "YGowWPumDia", enrollment = "ENR_1",
           trackedEntity = "TE_1", occurredAt = "2024-01-02T12:00:00",
           orgUnit = "OU_DEPT_1",
           dataValues = list(list(dataElement = "rvq4L9wWbwW", value = "3"))),
      list(event = "EVT_1B", programStage = "YGowWPumDia", enrollment = "ENR_1",
           trackedEntity = "TE_1", occurredAt = "2024-01-03T12:00:00",
           orgUnit = "OU_DEPT_2",
           dataValues = list(list(dataElement = "rvq4L9wWbwW", value = "4"))))),
    auto_unbox = TRUE, null = "null")))
  m <- new_dhis2_mock(fx)
  httr2::local_mocked_responses(m$mock)

  ds <- import_dhis2(
    test_conn(),
    import_test_opts(department_filter = "DEPT_01", include_test_data = TRUE,
                     include_dhis2_ids = "events"))

  expect_setequal(ds$events$event, c("EVT_1A", "EVT_1B"))
  marked <- stats::setNames(ds$events$isTest, ds$events$event)
  # The out-of-filter event keeps the marker of the unit that recorded it:
  # joining the filtered map leaves the marker missing for that unit.
  expect_true(marked[["EVT_1B"]])
  expect_false(marked[["EVT_1A"]])
})

test_that("an event recorded in a test unit that is no department is marked", {
  # A unit may belong to the TEST_UNITS group without being a NEO_DEPARTMENT
  # unit, and DHIS2 accepts events recorded in any unit: such an event sits in
  # no department the import reads, and the marker must come from the test
  # units themselves. OU_LAB is in TEST_UNITS but in no department; OU_OTHER
  # is in neither.
  fx <- dept_filter_fixtures("2.40.12.0")
  meta <- jsonlite::fromJSON(fx$metadata, simplifyVector = FALSE)
  meta$organisationUnitGroups <- c(meta$organisationUnitGroups, list(list(
    code = "TEST_UNITS", organisationUnits = list(list(id = "OU_LAB")))))
  fx$metadata <- as.character(jsonlite::toJSON(
    meta, auto_unbox = TRUE, null = "null"))
  fx$events <- serve_events_by_enrolment(as.character(jsonlite::toJSON(
    list(events = list(
      list(event = "EVT_1A", programStage = "YGowWPumDia", enrollment = "ENR_1",
           trackedEntity = "TE_1", occurredAt = "2024-01-02T12:00:00",
           orgUnit = "OU_LAB",
           dataValues = list(list(dataElement = "rvq4L9wWbwW", value = "3"))),
      list(event = "EVT_1B", programStage = "YGowWPumDia", enrollment = "ENR_1",
           trackedEntity = "TE_1", occurredAt = "2024-01-03T12:00:00",
           orgUnit = "OU_OTHER",
           dataValues = list(list(dataElement = "rvq4L9wWbwW", value = "4"))))),
    auto_unbox = TRUE, null = "null")))
  m <- new_dhis2_mock(fx)
  httr2::local_mocked_responses(m$mock)

  ds <- import_dhis2(
    test_conn(),
    import_test_opts(include_test_data = TRUE, include_dhis2_ids = "events"))

  marked <- stats::setNames(ds$events$isTest, ds$events$event)
  expect_true(marked[["EVT_1A"]])
  expect_false(marked[["EVT_1B"]])
})

test_that("a patient registered in a test unit that is no department is marked", {
  # TE_1 is registered at OU_LAB, a TEST_UNITS unit that is no department;
  # TE_2 stays at a department. The marker of a record answers whether the
  # unit of the record is a test unit, whatever that unit is in the
  # department hierarchy.
  fx <- dept_filter_fixtures("2.40.12.0")
  meta <- jsonlite::fromJSON(fx$metadata, simplifyVector = FALSE)
  meta$organisationUnitGroups <- c(meta$organisationUnitGroups, list(list(
    code = "TEST_UNITS", organisationUnits = list(list(id = "OU_LAB")))))
  fx$metadata <- as.character(jsonlite::toJSON(
    meta, auto_unbox = TRUE, null = "null"))
  te <- jsonlite::fromJSON(fx$trackedEntities, simplifyVector = FALSE)
  te$trackedEntities[[1]]$orgUnit <- "OU_LAB"
  fx$trackedEntities <- as.character(jsonlite::toJSON(
    te, auto_unbox = TRUE, null = "null"))
  m <- new_dhis2_mock(fx)
  httr2::local_mocked_responses(m$mock)

  ds <- import_dhis2(
    test_conn(),
    import_test_opts(include_test_data = TRUE))

  marked <- stats::setNames(ds$patients$isTest, ds$patients$patient_id)
  expect_true(marked[["PAT_1"]])
  expect_false(marked[["PAT_2"]])
})

test_that("an instance whose TEST_UNITS group has no member imports, no record marked", {
  # An instance may hold the group before it has a test unit, or flag its test
  # units by the attribute alone. DHIS2 then answers the group with an empty
  # list, or without the member; beside another group and as the only one.
  other <- list(code = "COUNTRY",
                organisationUnits = list(list(id = "OU_COUNTRY")))
  for (empty in list(list(code = "TEST_UNITS", organisationUnits = list()),
                     list(code = "TEST_UNITS"))) {
    for (alone in c(FALSE, TRUE)) {
      fx <- dept_filter_fixtures("2.40.12.0")
      meta <- jsonlite::fromJSON(fx$metadata, simplifyVector = FALSE)
      meta$organisationUnitGroups <- c(if (!alone) list(other), list(empty))
      fx$metadata <- as.character(jsonlite::toJSON(
        meta, auto_unbox = TRUE, null = "null"))
      m <- new_dhis2_mock(fx)
      httr2::local_mocked_responses(m$mock)
      case <- sprintf("%s, %s", if (alone) "alone" else "beside another group",
                      if ("organisationUnits" %in% names(empty)) "empty" else "without the member")

      marked <- import_dhis2(test_conn(), import_test_opts(include_test_data = TRUE))
      expect_gt(nrow(marked$patients), 0L)
      expect_false(any(marked$patients$isTest), label = case)
      expect_false(any(marked$events$isTest), label = case)
      plain <- import_dhis2(test_conn(), import_test_opts())
      expect_identical(nrow(plain$patients), nrow(marked$patients), label = case)
    }
  }
})

test_that("an enrolment in a test unit that is no department is marked", {
  # A stay stands in a department: with the department tier requested, the
  # post-filter narrows enrolments to the units the department metadata names
  # (`filter.R`, prefilter piece c), so such a record reaches the dataset only
  # where no department tier is asked for — and there the marker answers the
  # record's own unit.
  fx <- dept_filter_fixtures("2.40.12.0")
  meta <- jsonlite::fromJSON(fx$metadata, simplifyVector = FALSE)
  meta$organisationUnitGroups <- c(meta$organisationUnitGroups, list(list(
    code = "TEST_UNITS", organisationUnits = list(list(id = "OU_LAB")))))
  fx$metadata <- as.character(jsonlite::toJSON(
    meta, auto_unbox = TRUE, null = "null"))
  enr <- jsonlite::fromJSON(fx$enrollments, simplifyVector = FALSE)
  enr$enrollments[[1]]$orgUnit <- "OU_LAB"
  fx$enrollments <- as.character(jsonlite::toJSON(
    enr, auto_unbox = TRUE, null = "null"))
  m <- new_dhis2_mock(fx)
  httr2::local_mocked_responses(m$mock)

  ds <- import_dhis2(
    test_conn(),
    import_test_opts(include_test_data = TRUE, include_dhis2_ids = "enrollments",
                     include_department = "no"))

  marked <- stats::setNames(ds$enrollments$isTest, ds$enrollments$enrollment)
  expect_true(marked[["ENR_1"]])
  expect_false(marked[["ENR_2"]])
})

test_that("event enrolment requests are chunked to the request-line budget", {
  chunks <- neoipcr:::.enrolment_chunks(paste0("E", 1:401))
  expect_length(chunks, 3L)
  expect_length(chunks[[1]], 200L)
  expect_identical(unname(chunks)[[3]], "E401")
  expect_length(neoipcr:::.enrolment_chunks(character()), 0L)
})

test_that("2.41+ tracker requests use orgUnitMode/orgUnits with comma-joined ids", {
  for (v in c("2.41.9.0", "2.42.5.1", "2.43.0.1")) {
    # 2.42/2.43 are outside the declared range and warn; that is asserted in the
    # matrix above, so muffle just that warning here and keep this test on the
    # request shape. Any other warning still surfaces.
    r <- without_unsupported_warning(tracker_requests_for(v))

    expect_true("orgUnitMode" %in% names(r$te), info = v)
    expect_false("ouMode" %in% names(r$te), info = v)
    expect_true("orgUnits" %in% names(r$te), info = v)
    expect_setequal(
      strsplit(r$te$orgUnits, ",", fixed = TRUE)[[1]],
      c("OU_DEPT_1", "OU_DEPT_2"))
    # The decoded value above already proves comma-joining; the raw URL must carry
    # NO semicolon encoding (the 2.40 dialect). Accept the comma in whatever form
    # httr2 emits it -- a literal "," or the percent-encoded "%2C" -- so the test is
    # not coupled to httr2's encoding choice (both are valid for a query value).
    raw <- raw_query_param(r$te_url, "orgUnits")
    expect_true(grepl("%2C", raw, fixed = TRUE) || grepl(",", raw, fixed = TRUE), info = v)
    expect_false(grepl("%3B", raw, fixed = TRUE), info = v)
    expect_false(grepl(";", raw, fixed = TRUE), info = v)

    # The enrolment-scoped event requests carry no org-unit parameter on any
    # line: `EventRequestParams.enrollments` scopes them.
    expect_true(
      setequal(query_values(r$ev_url, "enrollments"), c("ENR_1", "ENR_2")),
      info = v)
    expect_false("orgUnitMode" %in% names(r$ev), info = v)
    expect_false("orgUnit" %in% names(r$ev), info = v)
    expect_false("orgUnits" %in% names(r$ev), info = v)
  }
})

# The paging parameters of every tracker endpoint of a department-filtered
# import, as one parsed query per endpoint (first recorded request of each).
# Paging rides the shared tracker request builder, but each endpoint is read
# off its own URL because the lines parse these parameters with different
# classes of request object.
tracker_paging_queries_for <- function(version) {
  m <- new_dhis2_mock(dept_filter_fixtures(version))
  httr2::local_mocked_responses(m$mock, env = rlang::caller_env())
  import_dhis2(
    test_conn(),
    import_test_opts(department_filter = c("DEPT_01", "DEPT_02")))
  endpoints <- c("trackedEntities", "enrollments", "events")
  names(endpoints) <- endpoints
  lapply(endpoints, function(endpoint) {
    url <- Find(
      function(u) grepl(paste0("/tracker/", endpoint), u, fixed = TRUE),
      m$urls())
    if (is.null(url))
      fail(sprintf("No %s request was recorded for DHIS2 %s.", endpoint, version))
    httr2::url_parse(url)$query
  })
}

test_that("2.40 tracker requests skip paging with skipPaging", {
  # NEOIPC-COMPAT(dhis2-240-paging): see `dhis2_paging_query()`; remove this
  # test once `neoipcr_supported_versions()` lists no DHIS2 2.40 release.
  # The 2.40 tracker endpoints parse `skipPaging` and nothing else
  # (PagingAndSortingCriteriaAdapter at 2.40.12); `paging` means nothing to
  # them. A 2.40 tracker request therefore carries `skipPaging=true` and no
  # `paging`.
  q <- tracker_paging_queries_for("2.40.12.0")
  for (endpoint in names(q)) {
    expect_equal(q[[endpoint]]$skipPaging, "true", info = endpoint)
    expect_false("paging" %in% names(q[[endpoint]]), info = endpoint)
  }
})

test_that("2.41+ tracker requests skip paging with paging=false", {
  # From 2.42 on the tracker requests do not know `skipPaging` at all and
  # ignore it silently (no skipPaging in any 2.42.7 or 2.43.3 tracker-export
  # request class), while the servers now paginate by default
  # (`paging = true` in EnrollmentRequestParams at 2.42.7): an import that
  # keeps sending `skipPaging=true` reads the first page as the whole
  # result. 2.41 parses both parameters and refuses them when they carry
  # equal values (RequestParamsValidator at 2.41.11); alone, either one
  # reads whole there, and `paging=false` is sent from 2.41 on because its
  # classes honour `paging` too (PageRequestParams.isPaged at 2.41.11).
  for (v in c("2.41.0", "2.41.9.0", "2.42.5.1", "2.43.0.1")) {
    q <- without_unsupported_warning(tracker_paging_queries_for(v))
    for (endpoint in names(q)) {
      expect_equal(q[[endpoint]]$paging, "false", info = paste(v, endpoint))
      expect_false("skipPaging" %in% names(q[[endpoint]]),
                   info = paste(v, endpoint))
    }
  }
})

test_that("import_dhis2 warns when the DHIS2 server line is unsupported", {
  # A line above the declared range still reads (>= 2.41 dialect), but neoipcr
  # flags that it is unverified rather than failing.
  m <- new_dhis2_mock(import_test_fixtures("2.44.0.0", "me-no-lastlogin.json"))
  httr2::local_mocked_responses(m$mock)

  expect_warning(
    import_dhis2(test_conn(), import_test_opts()),
    class = "neoipcr_unsupported_dhis2_version")
})

test_that("patients/events/enrollments requests always fetch orgUnit (isTest mark + test-unit filter)", {
  # read_patients()/read_events()/read_enrollments() need orgUnit in BOTH
  # test-data states — to mark isTest when include_test_data = TRUE, and to
  # filter out test units when FALSE — so each request must carry it regardless
  # of the hierarchy includes. Asserted directly on the request builders (the
  # offline mock serves the full fixture regardless of the requested fields, so
  # it cannot see this).
  base <- httr2::request("https://dhis2.example.org/api/tracker")
  for (test_data in c(TRUE, FALSE)) {
    opts <- dhis2_dataset_options(
      include_patient    = "full",
      include_event      = "full",
      include_enrollment = "full",
      include_test_data  = test_data)
    info <- paste("include_test_data =", test_data)
    te_fields <- httr2::url_parse(
      neoipcr:::get_trackedEntities_request(base, opts, "PROG", "TET")$url
    )$query$fields
    ev_fields <- httr2::url_parse(
      neoipcr:::get_events_request(base, opts, "PROG")$url)$query$fields
    enr_fields <- httr2::url_parse(
      neoipcr:::get_enrollments_request(base, opts, "PROG")$url)$query$fields
    expect_match(te_fields, "orgUnit", info = info)
    expect_match(ev_fields, "orgUnit", info = info)
    expect_match(enr_fields, "orgUnit", info = info)
  }
})

test_that("import_dhis2 runs parameterless from NEOIPC_DHIS2_HOST + env auth", {
  # With the host in NEOIPC_DHIS2_HOST and credentials in the env, import_dhis2()
  # needs no arguments — the default connection_options resolves both.
  withr::local_envvar(
    NEOIPC_DHIS2_HOST       = "dhis2.example.org",
    NEOIPC_DHIS2_SESSION_ID = "test-session")
  m <- new_dhis2_mock(import_test_fixtures())
  httr2::local_mocked_responses(m$mock)

  ds <- import_dhis2(dataset_options = import_test_opts())

  expect_equal(nrow(ds$patients), 2L)
  expect_true(any(grepl("dhis2.example.org", m$urls(), fixed = TRUE)))
})

# ---------------------------------------------------------------------------
# Org-unit attribute values end to end — the opt-in import and the always-on
# IsTestunit test-unit source. The attribute fixture carries three departments
# under one hospital: DEPT_01 with typed values (one of them unparseable, one
# on an attribute without a definition, and IsTestunit "false"), DEPT_02 with
# none, DEPT_03 flagged IsTestunit "true"; the hospital carries a text value
# and IsTestunit "true" — the resolved values never hold that flag, and it
# marks the departments beneath the hospital only where a follow-up answer
# carries the hospital's id; the provisioned answer below holds DEPT_03
# alone, and some tests replace it with the hospital. The matching tracker
# fixtures put PAT_3 in DEPT_03.
# ---------------------------------------------------------------------------

attribute_fixtures <- function(version = "2.40.12.0") {
  fx <- import_test_fixtures(
    version, me_fixture_for(version), org_unit_attributes = TRUE)
  fx$organisationUnits <- read_fixture_text("orgunits-departments-attributes.json")
  fx$trackedEntities   <- read_fixture_text("tracker-trackedEntities-attributes.json")
  fx$enrollments       <- read_fixture_text("tracker-enrollments-attributes.json")
  fx$events            <- read_fixture_text("tracker-events-attributes.json")
  # What the IsTestunit follow-up request returns for this org-unit fixture.
  fx$testUnits         <- paste0(
    '{"organisationUnits":[{"id":"OU_DEPT_3",',
    '"path":"/haxLFU9equr/OU_DEPT_1/OU_HOSP_1/OU_DEPT_3"}]}')
  fx
}

typed_value_columns <- c(
  "value_text", "value_logical", "value_integer", "value_number",
  "value_date", "value_datetime")

# A mock organisationUnits answer served only to a read scoped to one
# capture unit by a `path:like:<uid>` filter, answering it with the units
# `by_root` lists for that uid. A request without exactly one such filter
# — the unscoped read of DHIS2's `withinUserHierarchy` — aborts: the
# fixture stands in for a server whose hierarchy filter misbehaves, and
# the answer proves neoipcr asked its scoped question.
scoped_orgunit_fixture <- function(by_root) {
  function(req) {
    filters <- unlist(
      httr2::url_parse(req$url)$query[names(httr2::url_parse(req$url)$query) == "filter"])
    scopes <- grep("^path:like:", filters, value = TRUE)
    if (length(scopes) != 1L)
      rlang::abort(paste0(
        "org-unit read carries no single capture-unit scope: ", req$url))
    root <- sub("^path:like:", "", scopes)
    if (is.null(by_root[[root]]))
      rlang::abort(paste0("no org-unit fixture for capture unit ", root))
    by_root[[root]]
  }
}

# Serve one static department answer under every capture unit the read asks,
# each unit carrying the asked capture root as the ancestor segment of its
# path: the fixture stands for a subtree every capture unit of the account
# contains. The static fixture's own capture segment (its first two path
# segments) falls away.
rescoped_department_fixture <- function(json) {
  function(req) {
    parsed <- httr2::url_parse(req$url)
    scopes <- grep("^path:like:", orgunit_request_filters(parsed), value = TRUE)
    if (length(scopes) != 1L)
      rlang::abort(paste0(
        "org-unit read carries no single capture-unit scope: ", req$url))
    root <- sub("^path:like:", "", scopes)
    body <- jsonlite::fromJSON(json, simplifyVector = FALSE)
    for (i in seq_along(body$organisationUnits))
      body$organisationUnits[[i]]$path <- paste0(
        "/haxLFU9equr/", root, "/",
        sub("^/[^/]+/[^/]+/", "", body$organisationUnits[[i]]$path))
    jsonlite::toJSON(body, auto_unbox = TRUE)
  }
}

# The metadata-only shape of the same import: no fact table anchors the
# post-filter cascade, so every department the org-unit reads answer with
# stands in the returned metadata — what makes the fan-out visible (the
# same setup the "yields empty" patients-off tests use).
fanout_opts <- function(...)
  import_test_opts(
    include_patient             = "no",
    include_enrollment          = "no",
    include_event               = "no",
    include_ineligible_patients = FALSE,
    include_invalid_patients    = FALSE,
    ...)

orgunit_request_filters <- function(parsed)
  unname(unlist(parsed$query[names(parsed$query) == "filter"]))

# NEOIPC-COMPAT(capture_unit_scoped_orgunit_reads): pins the per-capture-unit
# request shapes and the join the DHIS2-22383 workaround needs (see
# `get_organisationUnit_request()`); these fall away with it.
test_that("import_dhis2 reads the departments of every capture unit, scoping one request to each capture-unit root and joining the answers by uid", {
  fx <- import_test_fixtures(me = "me-two-capture-units.json")
  fx$organisationUnits <- scoped_orgunit_fixture(list(
    OU_CAP_A = paste0(
      '{"organisationUnits": [',
      '{"id": "OU_DEPT_1", "path": "/haxLFU9equr/OU_CAP_A/OU_DEPT_1"}, ',
      '{"id": "OU_DEPT_1", "path": "/haxLFU9equr/OU_CAP_A/OU_DEPT_1"}, ',
      '{"id": "OU_DEPT_8", "path": "/haxLFU9equr/OU_CAP_A/OU_DEPT_8"}]}'),
    OU_CAP_B = paste0(
      '{"organisationUnits": [',
      '{"id": "OU_DEPT_2", "path": "/haxLFU9equr/OU_CAP_B/OU_DEPT_2"}]}')))
  m <- new_dhis2_mock(fx)
  httr2::local_mocked_responses(m$mock)

  ds <- import_dhis2(test_conn(),
                    fanout_opts(include_dhis2_ids = "departments"))

  requests <- orgunit_requests(m$urls())
  expect_length(requests$departments, 2L)
  scopes <- sort(unlist(lapply(requests$departments, function(u)
    grep("^path:like:", orgunit_request_filters(u), value = TRUE))))
  expect_equal(scopes, c("path:like:OU_CAP_A", "path:like:OU_CAP_B"))
  expect_setequal(
    as.character(ds$metadata$departments$orgUnit),
    c("OU_DEPT_1", "OU_DEPT_2", "OU_DEPT_8"))
  # OU_CAP_A's answer repeated OU_DEPT_1, and OU_CAP_B's answer could
  # repeat it again, and the join still gives that uid one row.
  expect_equal(nrow(ds$metadata$departments), 3L)
})

# NEOIPC-COMPAT(capture_unit_scoped_orgunit_reads): the nested-capture-unit
# pruning only the workaround needs (see `get_organisationUnit_request()`).
test_that("import_dhis2 asks the outer capture unit once when one capture unit nests below another", {
  fx <- import_test_fixtures(
    me = "me-capture-nested.json", org_unit_attributes = TRUE)
  # The inner capture unit gets an answer too: what the import must prove is
  # that it never asks the inner one, and that is the request assertion below
  # that fails, not the mock aborting.
  fx$organisationUnits <- scoped_orgunit_fixture(list(
    OU_CAP_OUTER = paste0(
      '{"organisationUnits": [',
      '{"id": "OU_DEPT_1", "path": "/haxLFU9equr/OU_CAP_OUTER/OU_DEPT_1"}]}'),
    OU_CAP_INNER = '{"organisationUnits": []}'))
  fx$testUnits <- scoped_orgunit_fixture(list(
    OU_CAP_OUTER = '{"organisationUnits": []}',
    OU_CAP_INNER = '{"organisationUnits": []}'))
  m <- new_dhis2_mock(fx)
  httr2::local_mocked_responses(m$mock)

  ds <- import_dhis2(test_conn(),
                     fanout_opts(include_dhis2_ids = "departments"))

  requests <- orgunit_requests(m$urls())
  expect_length(requests$departments, 1L)
  expect_length(requests$test_units, 1L)
  for (u in c(requests$departments, requests$test_units))
    expect_true(
      "path:like:OU_CAP_OUTER" %in% orgunit_request_filters(u),
      info = "every org-unit read asks the outer capture unit")
  # The recorded URL percent-encodes the colons, so the decoded query of
  # every org-unit request is what no filter may name the inner unit in.
  expect_false(any(vapply(
    c(requests$departments, requests$test_units),
    \(u) "path:like:OU_CAP_INNER" %in% orgunit_request_filters(u),
    logical(1))))
  expect_equal(as.character(ds$metadata$departments$orgUnit), "OU_DEPT_1")
})

# NEOIPC-COMPAT(capture_unit_scoped_orgunit_reads): the per-capture-unit
# IsTestunit fan-out (see `get_organisationUnit_request()`).
test_that("import_dhis2 reaches the IsTestunit flag of every capture unit's subtree", {
  fx <- attribute_fixtures()
  fx$me <- read_fixture_text("me-two-capture-units.json")
  # One department subtree, answered under each capture unit asked.
  fx$organisationUnits <- rescoped_department_fixture(
    read_fixture_text("orgunits-departments-attributes.json"))
  fx$testUnits <- scoped_orgunit_fixture(list(
    OU_CAP_A = paste0(
      '{"organisationUnits": [',
      '{"id": "OU_DEPT_3", "path": "/haxLFU9equr/OU_CAP_A/OU_DEPT_3"}]}'),
    OU_CAP_B = paste0(
      '{"organisationUnits": [',
      '{"id": "OU_DEPT_2", "path": "/haxLFU9equr/OU_CAP_B/OU_DEPT_2"}]}')))
  m <- new_dhis2_mock(fx)
  httr2::local_mocked_responses(m$mock)

  ds <- import_dhis2(test_conn(), fanout_opts(
    include_department = "full", include_test_data = TRUE))

  expect_length(orgunit_requests(m$urls())$test_units, 2L)
  depts <- ds$metadata$departments
  expect_setequal(
    as.character(depts$code), c("DEPT_01", "DEPT_02", "DEPT_03"))
  # DEPT_02 is flagged only in OU_CAP_B's answer and DEPT_03 only in
  # OU_CAP_A's: both flags arriving shows each scoped answer was read.
  expect_true(depts$isTest[depts$code == "DEPT_02"])
  expect_true(depts$isTest[depts$code == "DEPT_03"])
  expect_false(depts$isTest[depts$code == "DEPT_01"])
})

test_that("import_dhis2 refuses an answer that carries an organisation unit outside the capture unit asked", {
  fx <- import_test_fixtures(me = "me-two-capture-units.json")
  fx$organisationUnits <- scoped_orgunit_fixture(list(
    OU_CAP_A = paste0(
      '{"organisationUnits": [',
      '{"id": "OU_DEPT_1", "path": "/haxLFU9equr/OU_CAP_A/OU_DEPT_1"}, ',
      '{"id": "OU_EVIL", "path": "/haxLFU9equr/OU_CAP_B/OU_EVIL"}]}'),
    OU_CAP_B = '{"organisationUnits": []}'))
  m <- new_dhis2_mock(fx)
  httr2::local_mocked_responses(m$mock)

  cnd <- expect_error(
    import_dhis2(test_conn(), fanout_opts()),
    class = "neoipcr_org_unit_outside_capture_unit")
  msg <- conditionMessage(cnd)
  expect_match(msg, "OU_EVIL", fixed = TRUE)
  expect_match(msg, "Campus North", fixed = TRUE)
})

test_that("import_dhis2 refuses an answer that carries an organisation unit without the path asked for", {
  fx <- import_test_fixtures(me = "me-two-capture-units.json")
  fx$organisationUnits <- scoped_orgunit_fixture(list(
    OU_CAP_A = '{"organisationUnits": [{"id": "OU_DEPT_1"}]}',
    OU_CAP_B = '{"organisationUnits": []}'))
  m <- new_dhis2_mock(fx)
  httr2::local_mocked_responses(m$mock)

  cnd <- expect_error(
    import_dhis2(test_conn(), fanout_opts()),
    class = "neoipcr_org_unit_without_path")
  expect_match(conditionMessage(cnd), "OU_DEPT_1", fixed = TRUE)
  expect_match(conditionMessage(cnd), "OU_CAP_A (Campus North)", fixed = TRUE)
})

test_that("import_dhis2 refuses an account whose /me read carries no capture unit", {
  me_with_units <- paste0(
    '{ "id": "meUser0001", "username": "neoipc_user",',
    ' "firstName": "Test", "surname": "User",',
    ' "email": "neoipc_user@example.org",',
    ' "created": "2023-01-15T09:30:00.000+0000",',
    ' "organisationUnits": [],',
    ' "dataViewOrganisationUnits": [],',
    ' "teiSearchOrganisationUnits": [],',
    ' "userRoles": [{ "name": "NeoIPC Data Entry", "authorities": [] }],',
    ' "userGroups": [] }')
  me_without_the_key <- paste0(
    '{ "id": "meUser0001", "username": "neoipc_user",',
    ' "firstName": "Test", "surname": "User",',
    ' "email": "neoipc_user@example.org",',
    ' "created": "2023-01-15T09:30:00.000+0000",',
    ' "dataViewOrganisationUnits": [],',
    ' "teiSearchOrganisationUnits": [],',
    ' "userRoles": [{ "name": "NeoIPC Data Entry", "authorities": [] }],',
    ' "userGroups": [] }')

  for (me in list(me_with_units, me_without_the_key)) {
    fx <- import_test_fixtures()
    fx$me <- me
    m <- new_dhis2_mock(fx)
    httr2::local_mocked_responses(m$mock)

    cnd <- expect_error(
      import_dhis2(test_conn(), import_test_opts()),
      class = "neoipcr_account_without_capture_unit")
    expect_match(
      conditionMessage(cnd),
      "no capture unit, so the organisation-unit read has no hierarchy",
      fixed = TRUE)
  }
})

test_that("import_dhis2 names the request when the metadata or a scoped department read fails", {
  # HTTP 500 on the department reads: the refusal names the endpoint, the
  # capture unit the failed request was scoped to, and the status.
  fx <- import_test_fixtures(me = "me-two-capture-units.json")
  fx$organisationUnits <- scoped_orgunit_fixture(list(
    OU_CAP_A = '{"organisationUnits": []}',
    OU_CAP_B = '{"organisationUnits": []}'))
  m <- new_dhis2_mock(fx, status = list(organisationUnits = 500L))
  httr2::local_mocked_responses(m$mock)

  msg <- conditionMessage(expect_error(
    import_dhis2(test_conn(), fanout_opts()), "HTTP 500"))
  expect_match(msg, "DHIS2 organisationUnits", fixed = TRUE)
  expect_match(msg, "department read for capture unit OU_CAP_A (Campus North)",
               fixed = TRUE)

  # The metadata request travels in the same batch: its failure names it too.
  fx <- import_test_fixtures()
  m <- new_dhis2_mock(fx, status = list(metadata = 500L))
  httr2::local_mocked_responses(m$mock)

  expect_error(
    import_dhis2(test_conn(), fanout_opts()),
    "DHIS2 metadata \\(the metadata read\\) returned HTTP 500")
})

test_that("import_dhis2 imports typed org-unit attribute values for the opted-in entities", {
  m <- new_dhis2_mock(attribute_fixtures())
  httr2::local_mocked_responses(m$mock)

  # DEPT_01's unparseable NUMBER value is reported to the caller who opted
  # into the values — and only then (the tests below assert the silence).
  expect_warning(
    ds <- import_dhis2(test_conn(), import_test_opts(
      include_department        = "full",
      include_hospital          = "full",
      include_custom_attributes = c("departments", "hospitals"))),
    class = "neoipcr_attribute_value_parse_failure")

  defs <- ds$metadata$orgUnitAttributes
  expect_named(defs, c("code", "name", "valueType"))
  expect_true(all(c("IsTestunit", "TEST_ATTR_TEXT", "TEST_ATTR_DATE",
                    "TEST_ATTR_INT", "TEST_ATTR_NUMBER") %in% defs$code))

  dept_values <- ds$metadata$departmentAttributeValues
  expect_named(dept_values, c("department_key", "attribute_code", typed_value_columns))
  dept_1 <- ds$metadata$departments$department_key[
    ds$metadata$departments$code == "DEPT_01"]
  rows <- dept_values[dept_values$department_key == dept_1, ]
  expect_setequal(
    rows$attribute_code,
    c("TEST_ATTR_TEXT", "TEST_ATTR_DATE", "TEST_ATTR_INT", "TEST_ATTR_NUMBER"))
  expect_equal(
    rows$value_date[rows$attribute_code == "TEST_ATTR_DATE"],
    as.Date("2024-08-03"))
  expect_true(is.na(rows$value_text[rows$attribute_code == "TEST_ATTR_DATE"]))
  expect_identical(rows$value_integer[rows$attribute_code == "TEST_ATTR_INT"], 12L)
  expect_equal(rows$value_text[rows$attribute_code == "TEST_ATTR_TEXT"], "A text value")
  expect_true(is.na(rows$value_number[rows$attribute_code == "TEST_ATTR_NUMBER"]))
  # The undefined attribute's value is dropped, IsTestunit never surfaces as
  # a value, and DEPT_02 (no values) / DEPT_03 (test unit, excluded)
  # contribute nothing.
  expect_equal(nrow(dept_values), 4L)
  expect_false("IsTestunit" %in% dept_values$attribute_code)

  hosp_values <- ds$metadata$hospitalAttributeValues
  expect_named(hosp_values, c("hospital_key", "attribute_code", typed_value_columns))
  # The hospital's own IsTestunit flag is dropped like a department's.
  expect_equal(nrow(hosp_values), 1L)
  expect_equal(hosp_values$attribute_code, "TEST_ATTR_TEXT")
  expect_equal(hosp_values$value_text, "Hospital text")
  expect_equal(hosp_values$hospital_key, ds$metadata$hospitals$hospital_key)

  expect_null(ds$metadata$.orgUnitAttributes_internal_map)
  expect_false("attributeValues" %in% names(ds$metadata$departments))
  expect_false("attributeValues" %in% names(ds$metadata$hospitals))

  requests <- orgunit_requests(m$urls())
  expect_length(requests$departments, 1L)
  expect_match(
    requests$departments[[1]]$query$fields,
    "attributeValues[attribute[id],value]", fixed = TRUE)
  # The IsTestunit follow-up: ids and paths only, filtered by the
  # attribute's value and the capture unit's path, with the uid resolved
  # from the definitions by code — no group filter, so a flagged unit of
  # any level answers.
  expect_length(requests$test_units, 1L)
  flag_query <- requests$test_units[[1]]$query
  expect_equal(flag_query$fields, "id,path")
  expect_null(flag_query$withinUserHierarchy)
  expect_setequal(
    unlist(flag_query[names(flag_query) == "filter"]),
    c("ATTR_FLAG_01:eq:true", "path:like:OU_DEPT_1"))
  md_url <- Find(function(u) grepl("/metadata", u, fixed = TRUE), m$urls())
  expect_equal(
    httr2::url_parse(md_url)$query[["attributes:filter"]],
    "organisationUnitAttribute:eq:true")
})

# The same import on every supported line, in outline: the request shapes
# above are version-independent, but a line-specific regression anywhere in
# the pipeline would otherwise pass unseen.
for (v in matrix_supported_versions) {
  local({
    version <- v
    test_that(sprintf("import_dhis2 imports typed attribute values and the IsTestunit flag at DHIS2 %s", version), {
      m <- new_dhis2_mock(attribute_fixtures(version))
      httr2::local_mocked_responses(m$mock)

      expect_warning(
        ds <- import_dhis2(test_conn(), import_test_opts(
          include_department        = "full",
          include_hospital          = "full",
          include_custom_attributes = c("departments", "hospitals"))),
        class = "neoipcr_attribute_value_parse_failure")

      expect_equal(as.character(ds$metadata$system$version), version)
      expect_setequal(as.character(ds$patients$patient_id), c("PAT_1", "PAT_2"))
      expect_false("DEPT_03" %in% ds$metadata$departments$code)

      dept_values <- ds$metadata$departmentAttributeValues
      expect_setequal(
        dept_values$attribute_code,
        c("TEST_ATTR_TEXT", "TEST_ATTR_DATE", "TEST_ATTR_INT", "TEST_ATTR_NUMBER"))
      expect_equal(
        dept_values$value_date[dept_values$attribute_code == "TEST_ATTR_DATE"],
        as.Date("2024-08-03"))
      expect_equal(ds$metadata$hospitalAttributeValues$attribute_code, "TEST_ATTR_TEXT")

      requests <- orgunit_requests(m$urls())
      expect_length(requests$test_units, 1L)
      flag_query <- requests$test_units[[1]]$query
      expect_true("ATTR_FLAG_01:eq:true" %in% unlist(flag_query[names(flag_query) == "filter"]))
    })
  })
}

test_that("import_dhis2 excludes a department flagged IsTestunit like a TEST_UNITS member", {
  # Under the pseudonymized department default no attribute value is
  # requested at all: the flag arrives from the follow-up request, and the
  # unparseable value on DEPT_01 never reaches the client.
  m <- new_dhis2_mock(attribute_fixtures())
  httr2::local_mocked_responses(m$mock)

  expect_no_warning(
    ds <- import_dhis2(test_conn(), import_test_opts()),
    class = "neoipcr_attribute_value_parse_failure")

  expect_setequal(as.character(ds$patients$patient_id), c("PAT_1", "PAT_2"))
  # DEPT_01 survives; DEPT_03 is a test unit and DEPT_02 has no patients.
  expect_equal(nrow(ds$metadata$departments), 1L)

  requests <- orgunit_requests(m$urls())
  expect_equal(requests$departments[[1]]$query$fields, "id,path")
  expect_length(requests$test_units, 1L)
})

test_that("import_dhis2 names the IsTestunit lookup when its follow-up request fails", {
  m <- new_dhis2_mock(attribute_fixtures(), status = list(testUnits = 500L))
  httr2::local_mocked_responses(m$mock)

  expect_error(
    import_dhis2(test_conn(), import_test_opts()),
    "IsTestunit.*HTTP 500")

  # A connection failure has no response to report a status from.
  fx <- attribute_fixtures()
  fx$testUnits <- function(req)
    rlang::abort("no route to host", class = c("httr2_failure", "httr2_error"))
  m <- new_dhis2_mock(fx)
  httr2::local_mocked_responses(m$mock)

  expect_error(
    import_dhis2(test_conn(), import_test_opts()),
    "IsTestunit.*could not be performed: no route to host")
})

test_that("import_dhis2 issues no test-unit follow-up when the instance defines no IsTestunit attribute", {
  # The baseline metadata fixture carries no attribute definitions and the
  # fixture set mocks no follow-up, so an unwanted one aborts in the mock.
  m <- new_dhis2_mock(import_test_fixtures())
  httr2::local_mocked_responses(m$mock)

  ds <- import_dhis2(test_conn(), import_test_opts())

  expect_length(orgunit_requests(m$urls())$test_units, 0L)
  expect_setequal(as.character(ds$patients$patient_id), c("PAT_1", "PAT_2"))
})

test_that("import_dhis2 marks a department flagged IsTestunit as isTest under include_test_data", {
  m <- new_dhis2_mock(attribute_fixtures())
  httr2::local_mocked_responses(m$mock)

  expect_no_warning(
    ds <- import_dhis2(test_conn(), import_test_opts(
      include_department = "full", include_test_data = TRUE)),
    class = "neoipcr_attribute_value_parse_failure")

  expect_setequal(as.character(ds$patients$patient_id), c("PAT_1", "PAT_2", "PAT_3"))
  depts <- ds$metadata$departments
  expect_true(depts$isTest[depts$code == "DEPT_03"])
  # DEPT_01 carries IsTestunit "false", and its hospital's "true" is not
  # consulted.
  expect_false(depts$isTest[depts$code == "DEPT_01"])
  # The records of the flagged department carry the marker as those of a
  # member of the group do, and no others.
  for (table in c("patients", "enrollments", "events")) {
    key <- if (table == "events") "event_department_key" else "department_key"
    code <- depts$code[match(ds[[table]][[key]], depts$department_key)]
    expect_true("DEPT_03" %in% code, label = table)
    expect_identical(ds[[table]]$isTest, code == "DEPT_03", label = table)
  }
  # Without the opt-in the values tables and the definitions stay 0x0.
  expect_equal(ncol(ds$metadata$departmentAttributeValues), 0L)
  expect_equal(ncol(ds$metadata$hospitalAttributeValues), 0L)
  expect_equal(ncol(ds$metadata$orgUnitAttributes), 0L)
})

test_that("import_dhis2 yields empty, schema-shaped attribute tables when the response carries no attribute values", {
  # orgunits-departments.json carries `id` only — no `attributeValues` key.
  m <- new_dhis2_mock(import_test_fixtures(org_unit_attributes = TRUE))
  httr2::local_mocked_responses(m$mock)

  ds <- import_dhis2(test_conn(), import_test_opts(
    include_department = "full", include_custom_attributes = "departments"))

  expect_named(
    ds$metadata$departmentAttributeValues,
    c("department_key", "attribute_code", typed_value_columns))
  expect_equal(nrow(ds$metadata$departmentAttributeValues), 0L)
  expect_equal(ncol(ds$metadata$hospitalAttributeValues), 0L)
  # The five coded definitions; the code-less one is listed nowhere.
  expect_equal(nrow(ds$metadata$orgUnitAttributes), 5L)
})

test_that("import_dhis2 reads the org-unit metadata alone when every fact entity is switched off", {
  # A site list: the departments with their attribute values, but no
  # patients, enrollments or events — under the default eligibility filter,
  # which has no admission data to act on, and the default validation pass,
  # which has no patients to validate.
  m <- new_dhis2_mock(attribute_fixtures())
  httr2::local_mocked_responses(m$mock)

  expect_warning(
    ds <- import_dhis2(test_conn(), import_test_opts(
      include_patient             = "no",
      include_enrollment          = "no",
      include_event               = "no",
      include_department          = "full",
      include_custom_attributes   = "departments",
      include_ineligible_patients = FALSE,
      include_invalid_patients    = FALSE)),
    class = "neoipcr_attribute_value_parse_failure")

  expect_equal(ncol(ds$patients), 0L)
  expect_equal(ncol(ds$enrollments), 0L)
  expect_equal(ncol(ds$admissionData), 0L)
  # Without patients there was no validation pass to report on.
  expect_equal(ncol(ds$validationResults), 0L)
  expect_equal(ncol(ds$validationSummary), 0L)
  # No fact tibble anchors the post-filter, so every non-test department
  # stays listed, whether or not it has patients.
  expect_setequal(ds$metadata$departments$code, c("DEPT_01", "DEPT_02"))
  expect_equal(nrow(ds$metadata$departmentAttributeValues), 4L)
})

test_that("import_dhis2 completes a metadata-only import under the public defaults", {
  # `dhis2_dataset_options()` itself, not the test helper's overrides: the
  # default eligibility filter and validation pass must both stand aside.
  # Departments default to "no" as well, so the pseudonymized tier is asked
  # for to have something to observe.
  m <- new_dhis2_mock(import_test_fixtures())
  httr2::local_mocked_responses(m$mock)

  ds <- import_dhis2(test_conn(), dhis2_dataset_options(
    include_patient    = "no",
    include_enrollment = "no",
    include_event      = "no",
    include_department = "pseudo"))

  expect_equal(ncol(ds$patients), 0L)
  expect_gt(nrow(ds$metadata$departments), 0L)
})

test_that("import_dhis2 refuses to validate patients without their enrolments and events", {
  m <- new_dhis2_mock(import_test_fixtures())
  httr2::local_mocked_responses(m$mock)

  # Either one left out leaves nothing to check the patients against.
  for (tiers in list(c("no", "no"), c("no", "full"), c("pseudo", "no"))) {
    error <- expect_error(
      import_dhis2(test_conn(), import_test_opts(
        include_enrollment       = tiers[[1L]],
        include_event            = tiers[[2L]],
        include_invalid_patients = FALSE)),
      class = "neoipcr_validation_needs_facts")
    expect_match(conditionMessage(error), "\"pseudo\" or \"full\"", fixed = TRUE)
  }
  # The precondition reads the options alone, so it fails before any request.
  expect_length(m$urls(), 0L)

  # At every tier that holds them the pass runs, and its summary stands.
  for (tiers in list(c("pseudo", "full"), c("full", "pseudo"),
                     c("full", "full"))) {
    ds <- import_dhis2(test_conn(), import_test_opts(
      include_enrollment       = tiers[[1L]],
      include_event            = tiers[[2L]],
      include_invalid_patients = FALSE))
    expect_gt(nrow(ds$validationSummary), 0L)
  }

  # An exception list must be a data frame of exception records; anything
  # else is refused before the first request, since the list is mapped onto
  # the imported records by those columns.
  m <- new_dhis2_mock(import_test_fixtures())
  httr2::local_mocked_responses(m$mock)
  expect_error(
    import_dhis2(test_conn(), import_test_opts(
      include_invalid_patients = c("PAT_1", "PAT_2"))),
    class = "neoipcr_invalid_exception_list")
  expect_error(
    import_dhis2(test_conn(), import_test_opts(
      include_invalid_patients = tibble::tibble(NEOIPC_PATIENT_ID = "PAT_1"))),
    class = "neoipcr_invalid_exception_list")
  # `NULL` is neither switch nor list; the message names what was supplied.
  expect_error(
    import_dhis2(test_conn(), dhis2_dataset_options(
      include_patient          = "full",
      include_enrollment       = "full",
      include_event            = "full",
      include_department       = "pseudo",
      include_invalid_patients = NULL)),
    "Got `NULL`", class = "neoipcr_invalid_exception_list")
  # The dates join onto `Date` columns, so text dates are refused up front.
  expect_error(
    import_dhis2(test_conn(), import_test_opts(
      include_invalid_patients = tibble::tibble(
        RULE_ID           = 1L,
        NEOIPC_PATIENT_ID = "PAT_1",
        ENROLMENT_DATE    = "2024-01-01",
        EVENT_TYPE        = "adm",
        EVENT_DATE        = "2024-01-01"))),
    class = "neoipcr_invalid_exception_list")
  expect_length(m$urls(), 0L)

  # A well-formed list is matched by the patients' ids, and across
  # departments by the department key. The full tier keeps the id on the
  # returned patients; a pseudonymized tier reads it only to resolve the list
  # to record keys and drops it before the dataset returns, so a
  # pseudonymized import with a list succeeds and carries no id. A
  # pseudonymized department tier satisfies the department matching.
  exceptions <- tibble::tibble(
    RULE_ID           = integer(),
    NEOIPC_PATIENT_ID = character(),
    ENROLMENT_DATE    = as.Date(character()),
    EVENT_TYPE        = character(),
    EVENT_DATE        = as.Date(character()))
  ds <- import_dhis2(test_conn(), import_test_opts(
    include_patient          = "pseudo",
    patient_columns          = character(),
    include_invalid_patients = exceptions))
  expect_true(is.data.frame(ds$validationResults))
  expect_false("patient_id" %in% names(ds$patients))
  # The pseudonymized options echo the marker, not the list: the ids it holds
  # are exactly what this tier promises to return none of.
  expect_identical(ds$metadata$dataset_options$include_invalid_patients,
                   "exception_list_applied")
  ds <- import_dhis2(test_conn(), import_test_opts(
    include_patient          = "full",
    patient_columns          = character(),
    include_invalid_patients = exceptions))
  expect_true(is.data.frame(ds$validationResults))
  expect_true("patient_id" %in% names(ds$patients))
  # Beside the pseudonymized departments of these options, the list is the
  # marker here too, since it can name the departments by their codes. With
  # both at the full tier, the dataset keeps the list itself.
  expect_identical(ds$metadata$dataset_options$include_invalid_patients,
                   "exception_list_applied")
  ds <- import_dhis2(test_conn(), import_test_opts(
    include_department       = "full",
    include_invalid_patients = exceptions |>
      dplyr::mutate(DEPARTMENT_CODE = character())))
  expect_true(is.data.frame(ds$metadata$dataset_options$include_invalid_patients))

  # The no-patient tier echoes the marker too, not the list: the scrub that
  # keeps the patient ids out of the echoed options covers every tier below the
  # full one, because the no-patient tier promises to return no id just as the
  # pseudonymized one does. A scrub keyed to "pseudo" alone leaks the list here.
  ds <- import_dhis2(test_conn(), dhis2_dataset_options(
    include_patient          = "no",
    include_enrollment       = "no",
    include_event            = "no",
    include_department       = "pseudo",
    include_invalid_patients = exceptions))
  expect_identical(ds$metadata$dataset_options$include_invalid_patients,
                   "exception_list_applied")

  # The list's columns must be of the types the records join on, and an
  # event type outside the stage vocabulary would silently match nothing.
  # A fresh mock, so the request count below covers these cases alone.
  m <- new_dhis2_mock(import_test_fixtures())
  httr2::local_mocked_responses(m$mock)
  for (bad in list(
    list(NEOIPC_PATIENT_ID = 1L),
    list(RULE_ID = "3"),
    list(EVENT_TYPE = "admission"),
    list(EVENT_TYPE = "bsi"),
    list(EVENT_DATE = as.Date("2024-01-02")),
    list(DEPARTMENT_CODE = 1L),
    list(ENROLMENT_DATE = as.POSIXct("2024-01-01", tz = "UTC")))) {
    malformed <- tibble::tibble(
      RULE_ID           = 3L,
      NEOIPC_PATIENT_ID = "PAT_1",
      ENROLMENT_DATE    = as.Date("2024-01-01"),
      EVENT_TYPE        = NA_character_,
      EVENT_DATE        = as.Date(NA))
    malformed[[names(bad)]] <- bad[[1]]
    expect_error(
      import_dhis2(test_conn(), import_test_opts(
        include_invalid_patients = malformed)),
      class = "neoipcr_invalid_exception_list")
  }
  # The records are matched within their department, which a department
  # tier of "no" cannot provide.
  expect_error(
    import_dhis2(test_conn(), import_test_opts(
      include_department       = "no",
      include_invalid_patients = exceptions)),
    class = "neoipcr_validation_needs_facts")
  expect_length(m$urls(), 0L)

  # Without patients the pass never reads the list, so a metadata-only
  # import accepts one under the public constructor.
  ds <- import_dhis2(test_conn(), dhis2_dataset_options(
    include_patient          = "no",
    include_enrollment       = "no",
    include_event            = "no",
    include_department       = "pseudo",
    include_invalid_patients = exceptions))
  expect_equal(ncol(ds$patients), 0L)
  expect_equal(ncol(ds$validationResults), 0L)
  expect_equal(ncol(ds$validationSummary), 0L)

  # With more than one department the records join on the department code
  # as well; a list without it is refused as soon as the metadata read has
  # settled the count, before any tracker request.
  m <- new_dhis2_mock(attribute_fixtures())
  httr2::local_mocked_responses(m$mock)
  expect_error(
    import_dhis2(test_conn(), import_test_opts(
      include_patient          = "full",
      include_department       = "full",
      include_test_data        = TRUE,
      include_invalid_patients = exceptions)),
    class = "neoipcr_invalid_exception_list")
  expect_false(any(grepl("/tracker/", m$urls(), fixed = TRUE)))
})

test_that("import_dhis2 refuses to validate patients without a department tier", {
  # Rules 64 and 65 compare a record's department with its stay's, which a
  # tier of "no" leaves out of every table; both rules would skip and the
  # pass would abort under `neoipcr_validation_rule_skipped` only after its
  # last request, so the option check refuses the combination before any
  # request.
  m <- new_dhis2_mock(import_test_fixtures())
  httr2::local_mocked_responses(m$mock)
  expect_error(
    import_dhis2(test_conn(), import_test_opts(
      include_department       = "no",
      include_invalid_patients = FALSE)),
    class = "neoipcr_validation_needs_facts")
  expect_length(m$urls(), 0L)

  # Without patients the pass runs nowhere and needs nothing: a
  # metadata-only import keeps the tier of "no".
  ds <- import_dhis2(test_conn(), import_test_opts(
    include_patient            = "no",
    include_enrollment         = "no",
    include_event              = "no",
    include_department         = "no",
    include_invalid_patients   = FALSE))
  expect_equal(ncol(ds$validationResults), 0L)
})

test_that("import_dhis2 keeps the records an exception list names", {
  # On the mock, rules 3 and 25 flag both patients at the enrollment level
  # (their admission events are dated a day after the enrollment). A list
  # naming those records — `NA` event type and date for enrollment-level
  # findings — keeps both patients with nothing left flagged.
  flagged <- tibble::tibble(
    RULE_ID           = c(3L, 3L, 25L, 25L),
    NEOIPC_PATIENT_ID = c("PAT_1", "PAT_2", "PAT_1", "PAT_2"),
    ENROLMENT_DATE    = as.Date(c("2024-01-01", "2024-01-05", "2024-01-01", "2024-01-05")),
    EVENT_TYPE        = NA_character_,
    EVENT_DATE        = as.Date(NA))

  m <- new_dhis2_mock(import_test_fixtures(patient_eligibility = TRUE))
  httr2::local_mocked_responses(m$mock)
  removed <- import_dhis2(test_conn(), import_test_opts(
    include_department       = "full",
    include_invalid_patients = FALSE))
  expect_equal(nrow(removed$patients), 0L)
  expect_setequal(removed$validationResults$rule_id, c(3L, 25L))
  # The summary: both enrolment-level rules flagged both enrolments, which
  # count once in the row for all rules of their kind, and the two patients
  # the import removed count in theirs with the admission form of each.
  per_rule <- removed$validationSummary[!is.na(removed$validationSummary$rule_id), ]
  expect_equal(per_rule$rule_id, c(3L, 25L))
  expect_equal(as.character(per_rule$record_kind), c("enrollments", "enrollments"))
  expect_equal(per_rule$n_removed, c(2L, 2L))
  expect_equal(per_rule$n_exempted, c(0L, 0L))
  totals <- removed$validationSummary[is.na(removed$validationSummary$rule_id), ]
  expect_equal(as.character(totals$record_kind), c("patients", "enrollments", "events"))
  expect_equal(totals$n_removed, c(2L, 2L, 2L))
  expect_equal(totals$n_exempted, c(0L, 0L, 0L))

  kept <- import_dhis2(test_conn(), import_test_opts(
    include_department       = "full",
    include_invalid_patients = flagged))
  expect_setequal(as.character(kept$patients$patient_id), c("PAT_1", "PAT_2"))
  expect_equal(nrow(kept$validationResults), 0L)
  # The pass's bookkeeping stays out of the dataset: the exempted findings
  # are counted below, not stored.
  expect_null(attr(kept$validationResults, "findings_exempted"))
  expect_null(attr(kept$validationResults, "rules_run"))
  expect_null(attr(kept$validationResults, "rules_skipped"))
  per_rule <- kept$validationSummary[!is.na(kept$validationSummary$rule_id), ]
  expect_equal(per_rule$rule_id, c(3L, 25L))
  expect_equal(per_rule$n_removed, c(0L, 0L))
  expect_equal(per_rule$n_exempted, c(2L, 2L))
  totals <- kept$validationSummary[is.na(kept$validationSummary$rule_id), ]
  expect_equal(totals$n_removed, c(0L, 0L, 0L))
  expect_equal(totals$n_exempted, c(2L, 2L, 0L))

  # A list naming only the first patient keeps that one and not the other,
  # and each column counts its own records.
  partial <- import_dhis2(test_conn(), import_test_opts(
    include_department       = "full",
    include_invalid_patients = flagged[flagged$NEOIPC_PATIENT_ID == "PAT_1", ]))
  expect_equal(as.character(partial$patients$patient_id), "PAT_1")
  per_rule <- partial$validationSummary[!is.na(partial$validationSummary$rule_id), ]
  expect_equal(per_rule$rule_id, c(3L, 25L))
  expect_equal(per_rule$n_removed, c(1L, 1L))
  expect_equal(per_rule$n_exempted, c(1L, 1L))
  totals <- partial$validationSummary[is.na(partial$validationSummary$rule_id), ]
  expect_equal(totals$n_removed, c(1L, 1L, 1L))
  expect_equal(totals$n_exempted, c(1L, 1L, 0L))

  # An exception keeps a record from the rule it names, not from the
  # others: exempted under rule 3 and still flagged under rule 25, both
  # enrolments are removed, so that they count in the row of each rule, and
  # in the rows for all rules as removed alone.
  one_rule <- import_dhis2(test_conn(), import_test_opts(
    include_department       = "full",
    include_invalid_patients = flagged[flagged$RULE_ID == 3L, ]))
  expect_equal(nrow(one_rule$patients), 0L)
  per_rule <- one_rule$validationSummary[!is.na(one_rule$validationSummary$rule_id), ]
  expect_equal(per_rule$rule_id, c(3L, 25L))
  expect_equal(per_rule$n_removed, c(0L, 2L))
  expect_equal(per_rule$n_exempted, c(2L, 0L))
  totals <- one_rule$validationSummary[is.na(one_rule$validationSummary$rule_id), ]
  expect_equal(totals$n_removed, c(2L, 2L, 2L))
  expect_equal(totals$n_exempted, c(0L, 0L, 0L))

  # With a second department in the import the records join on the
  # department code as well.
  fx <- import_test_fixtures(patient_eligibility = TRUE)
  fx$organisationUnits <- read_fixture_text("orgunits-departments-2.json")
  m <- new_dhis2_mock(fx)
  httr2::local_mocked_responses(m$mock)
  kept <- import_dhis2(test_conn(), import_test_opts(
    include_department       = "full",
    include_invalid_patients = flagged |> dplyr::mutate(DEPARTMENT_CODE = "DEPT_01")))
  expect_setequal(as.character(kept$patients$patient_id), c("PAT_1", "PAT_2"))
  expect_equal(nrow(kept$validationResults), 0L)

  # The import resolves the list under the pseudo tier too, since it holds
  # the department codes while it runs. (A returned pseudo dataset that
  # still holds several departments cannot resolve the list again; the
  # resolver's own tests cover that refusal.)
  m <- new_dhis2_mock(fx)
  httr2::local_mocked_responses(m$mock)
  kept <- import_dhis2(test_conn(), import_test_opts(
    include_department       = "pseudo",
    include_invalid_patients = flagged |> dplyr::mutate(DEPARTMENT_CODE = "DEPT_01")))
  expect_setequal(as.character(kept$patients$patient_id), c("PAT_1", "PAT_2"))
  expect_equal(nrow(kept$validationResults), 0L)

  # Opting out of validation is the way to a patient-only import; with no
  # pass to report on, both validation slots are 0×0.
  ds <- import_dhis2(test_conn(), import_test_opts(
    include_enrollment = "no",
    include_event      = "no"))
  expect_equal(ncol(ds$enrollments), 0L)
  expect_setequal(as.character(ds$patients$patient_id), c("PAT_1", "PAT_2"))
  expect_equal(ncol(ds$validationResults), 0L)
  expect_equal(ncol(ds$validationSummary), 0L)
})

test_that("import_dhis2 resolves an exception list at the pseudonymized patient tier and returns no id", {
  # The same two enrolment-level findings as the full-tier test, imported at
  # the "pseudo" patient tier: the list is resolved to record keys while the
  # id is in hand, both patients survive, and the returned dataset carries the
  # department key the records matched within but never the `patient_id`.
  flagged <- tibble::tibble(
    RULE_ID           = c(3L, 3L, 25L, 25L),
    NEOIPC_PATIENT_ID = c("PAT_1", "PAT_2", "PAT_1", "PAT_2"),
    ENROLMENT_DATE    = as.Date(c("2024-01-01", "2024-01-05", "2024-01-01", "2024-01-05")),
    EVENT_TYPE        = NA_character_,
    EVENT_DATE        = as.Date(NA))

  m <- new_dhis2_mock(import_test_fixtures(patient_eligibility = TRUE))
  httr2::local_mocked_responses(m$mock)
  kept <- import_dhis2(test_conn(), import_test_opts(
    include_patient          = "pseudo",
    patient_columns          = character(),
    include_department       = "pseudo",
    include_invalid_patients = flagged))
  expect_equal(nrow(kept$validationResults), 0L)
  expect_equal(nrow(kept$patients), 2L)
  expect_false("patient_id" %in% names(kept$patients))
  expect_true("department_key" %in% names(kept$patients))

  # Across two departments the records match on the department code the list
  # carries; the id is read for that matching and stays out of the result.
  fx <- import_test_fixtures(patient_eligibility = TRUE)
  fx$organisationUnits <- read_fixture_text("orgunits-departments-2.json")
  m <- new_dhis2_mock(fx)
  httr2::local_mocked_responses(m$mock)
  kept <- import_dhis2(test_conn(), import_test_opts(
    include_patient          = "pseudo",
    patient_columns          = character(),
    include_department       = "pseudo",
    include_invalid_patients = flagged |> dplyr::mutate(DEPARTMENT_CODE = "DEPT_01")))
  expect_equal(nrow(kept$validationResults), 0L)
  expect_equal(nrow(kept$patients), 2L)
  expect_false("patient_id" %in% names(kept$patients))
})

test_that("import_dhis2 runs the open-enrolment rules on the active enrolments it requests", {
  # The mock's first enrolment made active: dated 2024-01-01, it is 312 days
  # old on the fixture's server date and has no end form, which is rule 43's
  # finding on an active enrolment and rule 25's on the completed second one.
  # Both admission events are dated a day after their enrolment, so rule 3
  # flags both patients as before.
  with_active <- function(fx, event_status = TRUE) {
    enr <- jsonlite::fromJSON(fx$enrollments, simplifyVector = FALSE)
    enr$enrollments[[1L]]$status <- "ACTIVE"
    enr$enrollments[[2L]]$status <- "COMPLETED"
    fx$enrollments <- as.character(jsonlite::toJSON(enr, auto_unbox = TRUE, null = "null"))
    if (event_status) {
      ev <- jsonlite::fromJSON(fx$events, simplifyVector = FALSE)
      ev$events <- lapply(ev$events, function(e) { e$status <- "COMPLETED"; e })
      fx$events <- as.character(jsonlite::toJSON(ev, auto_unbox = TRUE, null = "null"))
    }
    fx
  }

  m <- new_dhis2_mock(with_active(import_test_fixtures(patient_eligibility = TRUE)))
  httr2::local_mocked_responses(m$mock)
  removed <- import_dhis2(test_conn(), import_test_opts(
    include_incomplete       = c("enrollments", "events"),
    include_invalid_patients = FALSE))
  expect_equal(nrow(removed$patients), 0L)
  # Rule 43 is a warning: it removes nothing, and its record counts apart.
  per_rule <- removed$validationSummary[!is.na(removed$validationSummary$rule_id), ]
  expect_equal(per_rule$rule_id, c(3L, 25L, 43L))
  expect_equal(per_rule$n_removed, c(2L, 1L, 0L))
  expect_equal(per_rule$n_warned, c(0L, 0L, 1L))
  totals <- removed$validationSummary[is.na(removed$validationSummary$rule_id), ]
  expect_equal(totals$n_removed, c(2L, 2L, 2L))
  # The warned enrolment left with its patient.
  expect_equal(totals$n_warned, c(0L, 0L, 0L))
  finding <- removed$validationResults[removed$validationResults$rule_id == 43L, ]
  expect_equal(nrow(finding), 1L)
  expect_equal(finding$context[[1L]]$days_open,
               as.integer(as.Date("2024-11-08") - as.Date("2024-01-01")))

  # With the first patient's rule 3 finding exempted, only the warning flags
  # it, and the pass keeps it with the finding reported; the second patient's
  # errors still remove it.
  kept <- import_dhis2(test_conn(), import_test_opts(
    include_incomplete       = c("enrollments", "events"),
    include_invalid_patients = tibble::tibble(
      RULE_ID           = 3L,
      NEOIPC_PATIENT_ID = "PAT_1",
      ENROLMENT_DATE    = as.Date("2024-01-01"),
      EVENT_TYPE        = NA_character_,
      EVENT_DATE        = as.Date(NA))))
  expect_equal(as.character(kept$patients$patient_id), "PAT_1")
  expect_equal(kept$validationResults$rule_id[
    kept$validationResults$patient_key == kept$patients$patient_key], 43L)
  per_rule <- kept$validationSummary[!is.na(kept$validationSummary$rule_id), ]
  expect_equal(per_rule$rule_id, c(3L, 25L, 43L))
  expect_equal(per_rule$n_removed, c(1L, 1L, 0L))
  expect_equal(per_rule$n_exempted, c(1L, 0L, 0L))
  expect_equal(per_rule$n_warned, c(0L, 0L, 1L))
  totals <- kept$validationSummary[is.na(kept$validationSummary$rule_id), ]
  expect_equal(totals$n_removed, c(1L, 1L, 1L))
  expect_equal(totals$n_warned, c(1L, 1L, 0L))

  # Requested with the active enrolments but only the completed events, the
  # dataset holds no open end form, so a missing one and an open one look
  # alike on it: the pass cannot run rule 43, and the import refuses with it.
  m <- new_dhis2_mock(with_active(
    import_test_fixtures(patient_eligibility = TRUE), event_status = FALSE))
  httr2::local_mocked_responses(m$mock)
  error <- capture_neoipcr_log_warns(
    expect_error(
      import_dhis2(test_conn(), import_test_opts(
        include_incomplete       = "enrollments",
        include_invalid_patients = FALSE)),
      class = "neoipcr_validation_rule_skipped"),
    expected = rule_skip_pattern(43L))$value
  expect_match(conditionMessage(error), "Rule 43 did not run: the dataset lacks what it reads")
  # Without the pass the import succeeds, and a later pass names the rule.
  ds <- import_dhis2(test_conn(), import_test_opts(
    include_incomplete       = "enrollments",
    include_invalid_patients = TRUE))
  skipped <- capture_neoipcr_log_warns(
    neoipcr::validate(ds, rules = 43L),
    expected = function(valid) rule_skips_of(valid))$value
  expect_identical(attr(skipped, "rules_skipped"), 43L)
})

test_that("import_dhis2 reads the multiple-birth flag and the number of infants for its pass under either patient tier", {
  # The first patient is recorded as a multiple birth with one infant, which
  # rule 56 flags; the mock's admission dates flag both patients under rule 3
  # as before.
  with_multiple_birth <- function(fx) {
    te <- jsonlite::fromJSON(fx$trackedEntities, simplifyVector = FALSE)
    te$trackedEntities[[1L]]$attributes <- c(
      te$trackedEntities[[1L]]$attributes,
      list(list(attribute = "q2ijTWehrUh", value = "true"),
           list(attribute = "RWgBBhSiu5U", value = "1")))
    fx$trackedEntities <- as.character(jsonlite::toJSON(te, auto_unbox = TRUE, null = "null"))
    fx
  }

  # The number of infants the finding recorded, which is `NA` where the
  # dataset does not return it.
  siblings_of <- function(ds) {
    finding <- ds$validationResults[ds$validationResults$rule_id == 56L, ]
    expect_equal(nrow(finding), 1L)
    expect_named(finding$context[[1L]], "siblings")
    finding$context[[1L]]$siblings
  }

  # The full tier reads both attributes for the pass whatever
  # `patient_columns` selects and drops them again unless selected, and the
  # number the finding recorded with them.
  m <- new_dhis2_mock(with_multiple_birth(import_test_fixtures()))
  httr2::local_mocked_responses(m$mock)
  ds <- import_dhis2(test_conn(), import_test_opts(include_invalid_patients = FALSE))
  expect_false(any(c("multiple_birth", "siblings") %in% names(ds$patients)))
  expect_identical(siblings_of(ds), NA_integer_)
  m <- new_dhis2_mock(with_multiple_birth(import_test_fixtures()))
  httr2::local_mocked_responses(m$mock)
  ds <- import_dhis2(test_conn(), import_test_opts(
    patient_columns          = c("id", "multiple_birth", "siblings"),
    include_invalid_patients = FALSE))
  expect_true(all(c("multiple_birth", "siblings") %in% names(ds$patients)))
  expect_identical(siblings_of(ds), 1L)
  # Without the pass the selection alone decides.
  m <- new_dhis2_mock(with_multiple_birth(import_test_fixtures()))
  httr2::local_mocked_responses(m$mock)
  ds <- import_dhis2(test_conn(), import_test_opts(include_invalid_patients = TRUE))
  expect_false(any(c("multiple_birth", "siblings") %in% names(ds$patients)))

  # The pseudonymized tier reads both for the pass and narrows to the key and
  # the department key afterwards (a department tier is open), the finding's
  # number with it.
  m <- new_dhis2_mock(with_multiple_birth(import_test_fixtures()))
  httr2::local_mocked_responses(m$mock)
  ds <- import_dhis2(test_conn(), import_test_opts(
    include_patient          = "pseudo",
    patient_columns          = character(),
    include_invalid_patients = FALSE))
  expect_named(ds$patients, c("patient_key", "department_key"))
  expect_identical(siblings_of(ds), NA_integer_)
})

test_that("import_dhis2 keeps a patient attribute the caller selected under the pseudonymized tier", {
  # The validation pass widens the patient read to the full tier so its rules
  # can run, whatever the caller selected (`R/import-dhis2.R`). That wide read
  # must carry the caller's own selection too, so an attribute selected under
  # the pseudonymized tier keeps its value; were it to carry only the pass's
  # columns, the narrowing back to the requested shape would leave the selected
  # attribute a schema column with every value missing.
  #
  # The sex the pass does not itself read is the one that proves this: a pass
  # column is read for the pass regardless of the selection, so only a non-pass
  # attribute shows whether the selection rode the wide read. Its option set and
  # two options come through the metadata builder's `sex` flag and the values
  # onto the tracked entities here, leaving every fixture file untouched; a real
  # instance carries the option set and values, the baseline graph neither.
  with_sex <- function(fx) {
    te <- jsonlite::fromJSON(fx$trackedEntities, simplifyVector = FALSE)
    te$trackedEntities <- lapply(seq_along(te$trackedEntities), function(i) {
      te$trackedEntities[[i]]$attributes <- c(
        te$trackedEntities[[i]]$attributes,
        list(list(attribute = "E5OMg8BC8be",
                  value = if (i == 1L) "M" else "F")))
      te$trackedEntities[[i]]
    })
    fx$trackedEntities <- as.character(
      jsonlite::toJSON(te, auto_unbox = TRUE, null = "null"))
    fx
  }

  # The baseline patients trip rules 3 and 25, which the pass would remove them
  # on; an exception list exempts both patients from both rules so they survive
  # the pass, whose wide read is the thing that must carry the selected sex.
  flagged <- tibble::tibble(
    RULE_ID           = c(3L, 3L, 25L, 25L),
    NEOIPC_PATIENT_ID = c("PAT_1", "PAT_2", "PAT_1", "PAT_2"),
    ENROLMENT_DATE    = as.Date(c("2024-01-01", "2024-01-05", "2024-01-01", "2024-01-05")),
    EVENT_TYPE        = NA_character_,
    EVENT_DATE        = as.Date(NA))

  m <- new_dhis2_mock(with_sex(
    import_test_fixtures(patient_eligibility = TRUE, sex = TRUE)))
  httr2::local_mocked_responses(m$mock)
  ds <- import_dhis2(test_conn(), import_test_opts(
    include_patient          = "pseudo",
    patient_columns          = "sex",
    include_department       = "pseudo",
    include_invalid_patients = flagged))

  expect_equal(nrow(ds$patients), 2L)
  expect_true("sex" %in% names(ds$patients))
  expect_false(anyNA(ds$patients$sex))
  expect_setequal(as.character(ds$patients$sex), c("M", "F"))
})

test_that("import_dhis2 leaves the eligibility rule out of its pass when ineligible patients are requested", {
  # The first admission is retyped as a transfer after the day of birth on
  # day of life 130: rule 45's finding, and an admission the eligibility
  # filter removes under its default.
  with_late_admission <- function(fx) {
    ev <- jsonlite::fromJSON(fx$events, simplifyVector = FALSE)
    ev$events[[1L]]$dataValues <- list(
      list(dataElement = "AgBqfnnsUzd", value = "3"),
      list(dataElement = "rvq4L9wWbwW", value = "130"))
    fx$events <- as.character(jsonlite::toJSON(ev, auto_unbox = TRUE, null = "null"))
    fx
  }

  # With ineligible patients requested, the pass does not apply rule 45,
  # while a later `validate()` on the same dataset does.
  m <- new_dhis2_mock(with_late_admission(import_test_fixtures()))
  httr2::local_mocked_responses(m$mock)
  ds <- import_dhis2(test_conn(), import_test_opts(
    include_ineligible_patients = TRUE,
    include_invalid_patients    = FALSE))
  expect_false(45L %in% ds$validationResults$rule_id)
  # A list naming the rule does not bring it back as exempted: the pass
  # counts what the rules it ran exempted.
  m <- new_dhis2_mock(with_late_admission(import_test_fixtures()))
  httr2::local_mocked_responses(m$mock)
  ds <- import_dhis2(test_conn(), import_test_opts(
    include_ineligible_patients = TRUE,
    include_invalid_patients    = tibble::tibble(
      RULE_ID           = 45L,
      NEOIPC_PATIENT_ID = "PAT_1",
      ENROLMENT_DATE    = as.Date("2024-01-01"),
      EVENT_TYPE        = NA_character_,
      EVENT_DATE        = as.Date(NA))))
  expect_false(45L %in% ds$validationSummary$rule_id)
  m <- new_dhis2_mock(with_late_admission(import_test_fixtures()))
  httr2::local_mocked_responses(m$mock)
  kept <- import_dhis2(test_conn(), import_test_opts(
    include_ineligible_patients = TRUE,
    include_invalid_patients    = TRUE))
  expect_true(45L %in% neoipcr::validate(kept, rules = 45L)$rule_id)

  # Under the default the eligibility filter has removed the admission form
  # before the pass, so rule 45 has nothing to find there either. The filter
  # compared the birth weight and the gestational age, which the selection
  # of `patient_columns` did not ask for and the patient tibble does not carry.
  m <- new_dhis2_mock(with_late_admission(
    import_test_fixtures(patient_eligibility = TRUE)))
  httr2::local_mocked_responses(m$mock)
  ds <- import_dhis2(test_conn(), import_test_opts(
    include_ineligible_patients = FALSE,
    include_invalid_patients    = FALSE))
  expect_false(45L %in% ds$validationResults$rule_id)
  expect_false(any(c("birth_weight", "total_gestation_days") %in% names(ds$patients)))
})

# The exception records for what the pass finds on both mock enrolments
# whatever a test changes: rule 3, their admission events being dated a day
# after the enrolment, and rule 25, neither having a surveillance-end form.
# With them a test's own change is the pass's only finding.
mock_enrolment_exceptions <- function()
  tibble::tibble(
    RULE_ID           = c(3L, 3L, 25L, 25L),
    NEOIPC_PATIENT_ID = c("PAT_1", "PAT_2", "PAT_1", "PAT_2"),
    ENROLMENT_DATE    = as.Date(c("2024-01-01", "2024-01-05", "2024-01-01", "2024-01-05")),
    EVENT_TYPE        = NA_character_,
    EVENT_DATE        = as.Date(NA))

test_that("import_dhis2 keeps an admission without a day of life for its pass, which reports it under rule 46", {
  # Both admissions lose their day of life: the first is retyped as a
  # transfer after the day of birth (type 3), whose day of life the team
  # enters, the second as an admission from the delivery room (type 1),
  # whose day 1 the client assigns.
  without_day_of_life <- function(fx) {
    ev <- jsonlite::fromJSON(fx$events, simplifyVector = FALSE)
    ev$events[[1L]]$dataValues <- list(list(dataElement = "AgBqfnnsUzd", value = "3"))
    ev$events[[2L]]$dataValues <- list(list(dataElement = "AgBqfnnsUzd", value = "1"))
    fx$events <- as.character(jsonlite::toJSON(ev, auto_unbox = TRUE, null = "null"))
    fx
  }

  m <- new_dhis2_mock(without_day_of_life(import_test_fixtures(patient_eligibility = TRUE)))
  httr2::local_mocked_responses(m$mock)
  ds <- import_dhis2(test_conn(), import_test_opts(
    include_ineligible_patients = FALSE,
    include_invalid_patients    = mock_enrolment_exceptions()))

  # The eligibility filter leaves both forms in place. The pass removes the
  # first patient on rule 46 and counts it; the second admission was on the
  # day of birth, so its missing value is no finding the team could act on,
  # and it stays in the dataset with its enrolment.
  expect_equal(ds$validationResults$rule_id, 46L)
  expect_equal(as.character(ds$patients$patient_id), "PAT_2")
  expect_equal(nrow(ds$enrollments), 1L)
  expect_equal(nrow(ds$admissionData), 1L)
  # The client's day 1 is what the reconciliation stores for it.
  expect_identical(ds$admissionData$dol, 1L)
  per_rule <- ds$validationSummary[ds$validationSummary$rule_id %in% 46L, ]
  expect_equal(as.character(per_rule$record_kind), "enrollments")
  expect_equal(per_rule$n_removed, 1L)
  totals <- ds$validationSummary[is.na(ds$validationSummary$rule_id), ]
  expect_equal(totals$n_removed, c(1L, 1L, 1L))
})

test_that("import_dhis2 keeps a patient with neither birth weight nor gestational age for its pass, which reports it under rule 57", {
  # The first patient loses both values; the second keeps a birth weight of
  # 1600 g and loses its gestational age, so the one criterion it records
  # fails.
  with_missing_values <- function(fx) {
    te <- jsonlite::fromJSON(fx$trackedEntities, simplifyVector = FALSE)
    te$trackedEntities[[1L]]$attributes <- list(
      list(attribute = "yQwpowV0o08", value = "PAT_1"))
    te$trackedEntities[[2L]]$attributes <- list(
      list(attribute = "yQwpowV0o08", value = "PAT_2"),
      list(attribute = "ZbL9VmLRB6D", value = "1600"))
    fx$trackedEntities <- as.character(jsonlite::toJSON(te, auto_unbox = TRUE, null = "null"))
    fx
  }

  # Under the default the first patient reaches the pass, which removes it
  # and counts it; the second is left out as ineligible before the pass, as
  # registration treats it. The two values were read for the pass and leave
  # with it, `patient_columns` selecting neither.
  m <- new_dhis2_mock(with_missing_values(import_test_fixtures(patient_eligibility = TRUE)))
  httr2::local_mocked_responses(m$mock)
  ds <- import_dhis2(test_conn(), import_test_opts(
    include_ineligible_patients = FALSE,
    include_invalid_patients    = mock_enrolment_exceptions()))
  expect_equal(ds$validationResults$rule_id, 57L)
  expect_equal(nrow(ds$patients), 0L)
  per_rule <- ds$validationSummary[ds$validationSummary$rule_id %in% 57L, ]
  expect_equal(as.character(per_rule$record_kind), "patients")
  expect_equal(per_rule$n_removed, 1L)
  expect_false(any(c("birth_weight", "gest_age", "total_gestation_days") %in% names(ds$patients)))

  # Not an eligibility rule: with ineligible patients requested the pass
  # still removes the first patient on rule 57, and keeps the second.
  m <- new_dhis2_mock(with_missing_values(import_test_fixtures(patient_eligibility = TRUE)))
  httr2::local_mocked_responses(m$mock)
  ds <- import_dhis2(test_conn(), import_test_opts(
    include_ineligible_patients = TRUE,
    include_invalid_patients    = mock_enrolment_exceptions()))
  expect_equal(ds$validationResults$rule_id, 57L)
  expect_equal(as.character(ds$patients$patient_id), "PAT_2")
})

# The fixture set with the `i`-th tracked entity's attributes replaced.
with_attributes <- function(fx, i, attributes) {
  te <- jsonlite::fromJSON(fx$trackedEntities, simplifyVector = FALSE)
  te$trackedEntities[[i]]$attributes <- attributes
  fx$trackedEntities <- as.character(jsonlite::toJSON(te, auto_unbox = TRUE, null = "null"))
  fx
}

test_that("import_dhis2 keeps a patient that records none of the selected attributes", {
  # The second patient has no birth weight, the one attribute selected.
  fx <- with_attributes(import_test_fixtures(patient_eligibility = TRUE), 2L, list(
    list(attribute = "yQwpowV0o08", value = "PAT_2"),
    list(attribute = "qLGOhTzMVyY", value = "27+3"),
    list(attribute = "Qyu9KOWyazL", value = "192")))
  m <- new_dhis2_mock(fx)
  httr2::local_mocked_responses(m$mock)

  ds <- import_dhis2(test_conn(), import_test_opts(patient_columns = "birth_weight"))

  expect_equal(sort(ds$patients$birth_weight, na.last = TRUE), c(1200L, NA))
  expect_equal(nrow(ds$enrollments), 2L)
})

test_that("import_dhis2 judges eligibility by a gestational-age text in the required format where the total is missing", {
  # Neither patient records a birth weight or a total, only the text: 33+0
  # (231 days) is ineligible, 25+4 (179 days) eligible. As stored, with no
  # reconciliation to compute the total, the eligibility filter judges the
  # total the client computes from the text, and the stored total stays
  # missing.
  fx <- import_test_fixtures(patient_eligibility = TRUE) |>
    with_attributes(1L, list(
      list(attribute = "yQwpowV0o08", value = "PAT_1"),
      list(attribute = "qLGOhTzMVyY", value = "33+0"))) |>
    with_attributes(2L, list(
      list(attribute = "yQwpowV0o08", value = "PAT_2"),
      list(attribute = "qLGOhTzMVyY", value = "25+4")))
  m <- new_dhis2_mock(fx)
  httr2::local_mocked_responses(m$mock)

  ds <- import_dhis2(test_conn(), import_test_opts(
    patient_columns             = c("id", "gestational_age"),
    include_ineligible_patients = FALSE,
    reconcile                   = FALSE))

  expect_equal(as.character(ds$patients$patient_id), "PAT_2")
  expect_identical(ds$patients$gest_age, "25+4")
  expect_identical(ds$patients$total_gestation_days, NA_integer_)

  # The filter reads the text whatever `patient_columns` selects, and drops
  # it again.
  ds <- import_dhis2(test_conn(), import_test_opts(
    include_ineligible_patients = FALSE,
    reconcile                   = FALSE))
  expect_equal(as.character(ds$patients$patient_id), "PAT_2")
  expect_false(any(c("gest_age", "total_gestation_days") %in% names(ds$patients)))
})

test_that("import_dhis2 validates pseudonymized patients none of which records an attribute its pass reads", {
  # The baseline patients carry their patient id alone, which the
  # pseudonymized tier does not read, so the pass gets no attribute value.
  m <- new_dhis2_mock(import_test_fixtures())
  httr2::local_mocked_responses(m$mock)

  ds <- import_dhis2(test_conn(), import_test_opts(
    include_patient = "pseudo", patient_columns = character(),
    include_invalid_patients = FALSE))

  expect_equal(sum(ds$validationResults$rule_id == 57L), 2L)
})

test_that("import_dhis2 reports a pseudonymized patient without birth weight or gestational age under rule 57", {
  # The first patient keeps its patient id alone; the second records both.
  fx <- with_attributes(import_test_fixtures(patient_eligibility = TRUE), 1L, list(
    list(attribute = "yQwpowV0o08", value = "PAT_1")))
  m <- new_dhis2_mock(fx)
  httr2::local_mocked_responses(m$mock)

  ds <- import_dhis2(test_conn(), import_test_opts(
    include_patient = "pseudo", patient_columns = character(),
    include_invalid_patients = FALSE))

  expect_equal(sum(ds$validationResults$rule_id == 57L), 1L)
  per_rule <- ds$validationSummary[ds$validationSummary$rule_id %in% 57L, ]
  expect_equal(per_rule$n_removed, 1L)
})

test_that("import_dhis2 narrows a reporting period to the enrolments that ended in it, before the pass", {
  # The mock with surveillance-end forms, a readmission and an unenrolled
  # patient: the first patient's first stay ended in January and a second
  # stay, admitted and ended in February, on the day of its enrolment; the
  # second patient's stay ended in March; a third patient arrived without
  # any enrolment. A period from February holds the readmission and the
  # second patient's stay; the January stay is outside it, and being outside
  # the period is not a finding.
  with_period <- function(fx) {
    te <- jsonlite::fromJSON(fx$trackedEntities, simplifyVector = FALSE)
    unenrolled <- te$trackedEntities[[1L]]
    unenrolled$trackedEntity <- "TE_3"
    unenrolled$attributes[[1L]]$value <- "PAT_3"
    te$trackedEntities <- c(te$trackedEntities, list(unenrolled))
    fx$trackedEntities <- as.character(jsonlite::toJSON(te, auto_unbox = TRUE, null = "null"))
    md <- jsonlite::fromJSON(fx$metadata, simplifyVector = FALSE)
    md$programs[[1L]]$programStages <- c(md$programs[[1L]]$programStages, list(
      jsonlite::fromJSON(read_fixture_text("program-stage-surveillance-end.json"),
                         simplifyVector = FALSE)))
    fx$metadata <- as.character(jsonlite::toJSON(md, auto_unbox = TRUE, null = "null"))
    enr <- jsonlite::fromJSON(fx$enrollments, simplifyVector = FALSE)
    readmission <- enr$enrollments[[1L]]
    readmission$enrollment <- "ENR_3"
    readmission$enrolledAt <- "2024-02-10T12:00:00.000"
    enr$enrollments <- c(enr$enrollments, list(readmission))
    fx$enrollments <- as.character(jsonlite::toJSON(enr, auto_unbox = TRUE, null = "null"))
    ev <- jsonlite::fromJSON(fx$events, simplifyVector = FALSE)
    readmission_adm <- ev$events[[1L]]
    readmission_adm$event <- "EVT_5"
    readmission_adm$enrollment <- "ENR_3"
    readmission_adm$occurredAt <- "2024-02-10T12:00:00.000"
    ev$events <- c(ev$events, list(
      complete_end_event("EVT_3", "ENR_1", "TE_1", "2024-01-01", "2024-01-20"),
      complete_end_event("EVT_4", "ENR_2", "TE_2", "2024-01-05", "2024-03-01"),
      readmission_adm,
      complete_end_event("EVT_6", "ENR_3", "TE_1", "2024-02-10", "2024-02-20")))
    fx$events <- as.character(jsonlite::toJSON(ev, auto_unbox = TRUE, null = "null"))
    fx
  }

  m <- new_dhis2_mock(with_period(import_test_fixtures(patient_eligibility = TRUE)))
  httr2::local_mocked_responses(m$mock)
  from_february <- as.Date("2024-02-01")
  from_march    <- as.Date("2024-03-01")

  # Without the pass: both enrolled patients, each with the stay that ended
  # in the period, and the events of those stays only; the third patient,
  # who arrived without any enrolment, is pruned as unenrolled unless the
  # dataset was requested with such patients.
  ds <- import_dhis2(test_conn(), import_test_opts(surveillance_end_from = from_february))
  expect_setequal(as.character(ds$patients$patient_id), c("PAT_1", "PAT_2"))
  expect_equal(nrow(ds$enrollments), 2L)
  expect_setequal(as.character(ds$enrollments$enrolledAt), c("2024-02-10", "2024-01-05"))
  expect_equal(nrow(ds$events), 4L)
  expect_equal(nrow(ds$admissionData), 2L)
  # Nothing in the period lacks its end form.
  expect_equal(nrow(neoipcr::validate(ds, rules = 25L)), 0L)
  ds <- import_dhis2(test_conn(), import_test_opts(
    surveillance_end_from = from_february, include_unenrolled_patients = TRUE))
  expect_setequal(as.character(ds$patients$patient_id), c("PAT_1", "PAT_2", "PAT_3"))
  # A period only the second patient's stay falls in: the first patient had
  # stays and keeps none, so it goes; the third never had one and stays.
  ds <- import_dhis2(test_conn(), import_test_opts(
    surveillance_end_from = from_march, include_unenrolled_patients = TRUE))
  expect_setequal(as.character(ds$patients$patient_id), c("PAT_2", "PAT_3"))
  expect_equal(nrow(ds$enrollments), 1L)

  # With the pass: rule 3 flags the second patient, whose admission form is
  # dated a day after the enrolment, rule 1 the third, and nothing else; the
  # first patient stays with the readmission, the January stay having been
  # outside the period rather than invalid.
  removed <- import_dhis2(test_conn(), import_test_opts(
    surveillance_end_from    = from_february,
    include_invalid_patients = FALSE))
  expect_equal(as.character(removed$patients$patient_id), "PAT_1")
  expect_equal(nrow(removed$enrollments), 1L)
  expect_setequal(removed$validationResults$rule_id, c(1L, 3L))
  per_rule <- removed$validationSummary[!is.na(removed$validationSummary$rule_id), ]
  expect_equal(per_rule$rule_id, c(1L, 3L))
  expect_equal(per_rule$n_removed, c(1L, 1L))
  totals <- removed$validationSummary[is.na(removed$validationSummary$rule_id), ]
  # The second patient's admission left with its 2 forms.
  expect_equal(totals$n_removed, c(2L, 1L, 2L))
  # Under the March period the first patient is outside it, not invalid:
  # the pass counts the same two findings and no more.
  removed <- import_dhis2(test_conn(), import_test_opts(
    surveillance_end_from    = from_march,
    include_invalid_patients = FALSE))
  expect_equal(nrow(removed$patients), 0L)
  per_rule <- removed$validationSummary[!is.na(removed$validationSummary$rule_id), ]
  expect_equal(per_rule$rule_id, c(1L, 3L))
  expect_equal(per_rule$n_removed, c(1L, 1L))

  # A tier without enrolments has nothing the period can select by and
  # imports as without one. A "pseudo" tier carries the enrolments'
  # patient link, so it narrows to the enrolled patients the same way the
  # full tier does: a patient with no stay goes unless
  # include_unenrolled_patients is set.
  ds <- import_dhis2(test_conn(), import_test_opts(
    include_enrollment = "no", surveillance_end_from = from_february))
  expect_equal(nrow(ds$patients), 3L)
  expect_equal(ncol(ds$enrollments), 0L)
  ds <- import_dhis2(test_conn(), import_test_opts(
    include_enrollment = "pseudo", surveillance_end_from = from_march))
  expect_setequal(as.character(ds$patients$patient_id), "PAT_2")
})

test_that("import_dhis2 keeps a within-network transfer silent under a reporting period", {
  # The first patient stands in the first department, with its own tracked
  # entity there. Its first stay ends in January under that department, its
  # second, the transfer, in February under the second one. A period from
  # February holds the transfer and drops the January stay, yet the record
  # sits in the department of one of its stays and rule 65 leaves it alone:
  # a period puts stays outside itself, it does not take them from the
  # record, so the pass judges the patient on the stays the import read.
  fx <- import_test_fixtures(patient_eligibility = TRUE)
  fx$organisationUnits <- read_fixture_text("orgunits-departments-2.json")
  md <- jsonlite::fromJSON(fx$metadata, simplifyVector = FALSE)
  md$programs[[1L]]$programStages <- c(md$programs[[1L]]$programStages, list(
    jsonlite::fromJSON(read_fixture_text("program-stage-surveillance-end.json"),
                       simplifyVector = FALSE)))
  fx$metadata <- as.character(jsonlite::toJSON(md, auto_unbox = TRUE, null = "null"))
  enr <- jsonlite::fromJSON(fx$enrollments, simplifyVector = FALSE)
  transfer <- enr$enrollments[[1L]]
  transfer$enrollment <- "ENR_3"
  transfer$enrolledAt <- "2024-02-10T12:00:00.000"
  transfer$orgUnit <- "OU_DEPT_2"
  enr$enrollments <- c(enr$enrollments, list(transfer))
  fx$enrollments <- as.character(jsonlite::toJSON(enr, auto_unbox = TRUE, null = "null"))
  ev <- jsonlite::fromJSON(fx$events, simplifyVector = FALSE)
  transfer_adm <- ev$events[[1L]]
  transfer_adm$event <- "EVT_5"
  transfer_adm$enrollment <- "ENR_3"
  transfer_adm$occurredAt <- "2024-02-10T12:00:00.000"
  transfer_adm$orgUnit <- "OU_DEPT_2"
  ev$events <- c(ev$events, list(
    complete_end_event("EVT_3", "ENR_1", "TE_1", "2024-01-01", "2024-01-20"),
    complete_end_event("EVT_4", "ENR_2", "TE_2", "2024-01-05", "2024-03-01"),
    transfer_adm,
    complete_end_event("EVT_6", "ENR_3", "TE_1", "2024-02-10", "2024-02-20", "OU_DEPT_2")))
  fx$events <- as.character(jsonlite::toJSON(ev, auto_unbox = TRUE, null = "null"))

  m <- new_dhis2_mock(fx)
  httr2::local_mocked_responses(m$mock)

  # Without a period the January stay is in the dataset and holds the
  # record silent; with it only the transfer stands, and the rule stays
  # silent too, on the stays the import read.
  ds <- import_dhis2(test_conn(), import_test_opts(
    include_invalid_patients = FALSE))
  expect_equal(sum(ds$validationResults$rule_id == 65L), 0L)
  ds <- import_dhis2(test_conn(), import_test_opts(
    surveillance_end_from    = as.Date("2024-02-01"),
    include_invalid_patients = FALSE))
  expect_true("PAT_1" %in% as.character(ds$patients$patient_id))
  expect_equal(nrow(ds$enrollments), 1L)
  expect_equal(sum(ds$validationResults$rule_id == 65L), 0L)
})

test_that("import_dhis2 keeps the department metadata a warning context names", {
  # The first patient stands in the first department, with one stay under
  # the second one, ended in January outside the period, and one under the
  # third, ended in February inside it. Rule 65's context names all three
  # departments, and only the third department has a stay in the returned
  # dataset: the metadata must keep every department a finding names, so a
  # reader of the finding can resolve each key, while the out-of-period
  # stay itself stays out and the fourth department, named by nothing, is
  # still pruned.
  fx <- import_test_fixtures(patient_eligibility = TRUE)
  fx$organisationUnits <- paste0(
    '{"organisationUnits": [{"id": "OU_DEPT_1", "code": "DEPT_01",',
    ' "path": "/haxLFU9equr/OU_DEPT_1"},',
    ' {"id": "OU_DEPT_2", "code": "DEPT_02",',
    ' "path": "/haxLFU9equr/OU_DEPT_1/OU_DEPT_2"},',
    ' {"id": "OU_DEPT_3", "code": "DEPT_03",',
    ' "path": "/haxLFU9equr/OU_DEPT_1/OU_DEPT_3"},',
    ' {"id": "OU_DEPT_4", "code": "DEPT_04",',
    ' "path": "/haxLFU9equr/OU_DEPT_1/OU_DEPT_4"}]}')
  md <- jsonlite::fromJSON(fx$metadata, simplifyVector = FALSE)
  md$programs[[1L]]$programStages <- c(md$programs[[1L]]$programStages, list(
    jsonlite::fromJSON(read_fixture_text("program-stage-surveillance-end.json"),
                       simplifyVector = FALSE)))
  fx$metadata <- as.character(jsonlite::toJSON(md, auto_unbox = TRUE, null = "null"))
  enr <- jsonlite::fromJSON(fx$enrollments, simplifyVector = FALSE)
  enr$enrollments[[1L]]$orgUnit <- "OU_DEPT_2"
  transfer <- enr$enrollments[[1L]]
  transfer$enrollment <- "ENR_3"
  transfer$enrolledAt <- "2024-02-10T12:00:00.000"
  transfer$orgUnit <- "OU_DEPT_3"
  enr$enrollments <- c(enr$enrollments, list(transfer))
  fx$enrollments <- as.character(jsonlite::toJSON(enr, auto_unbox = TRUE, null = "null"))
  ev <- jsonlite::fromJSON(fx$events, simplifyVector = FALSE)
  ev$events[[1L]]$orgUnit <- "OU_DEPT_2"
  transfer_adm <- ev$events[[1L]]
  transfer_adm$event <- "EVT_5"
  transfer_adm$enrollment <- "ENR_3"
  transfer_adm$occurredAt <- "2024-02-10T12:00:00.000"
  transfer_adm$orgUnit <- "OU_DEPT_3"
  ev$events <- c(ev$events, list(
    complete_end_event("EVT_3", "ENR_1", "TE_1", "2024-01-01", "2024-01-20", "OU_DEPT_2"),
    complete_end_event("EVT_4", "ENR_2", "TE_2", "2024-01-05", "2024-03-01"),
    transfer_adm,
    complete_end_event("EVT_6", "ENR_3", "TE_1", "2024-02-10", "2024-02-20", "OU_DEPT_3")))
  fx$events <- as.character(jsonlite::toJSON(ev, auto_unbox = TRUE, null = "null"))

  m <- new_dhis2_mock(fx)
  httr2::local_mocked_responses(m$mock)

  ds <- import_dhis2(test_conn(), import_test_opts(
    surveillance_end_from    = as.Date("2024-02-01"),
    include_invalid_patients = FALSE))
  expect_equal(sum(ds$validationResults$rule_id == 65L), 1L)
  expect_equal(nrow(ds$enrollments), 1L)
  context_keys <- dplyr::bind_rows(
    ds$validationResults |>
      dplyr::filter(.data$rule_id == 65L) |>
      dplyr::pull("context"))
  named <- unique(c(context_keys$department_key,
                    context_keys$enrollment_department_key))
  expect_length(named, 3L)
  expect_true(all(named %in% ds$metadata$departments$department_key))
  expect_equal(nrow(ds$metadata$departments), 3L)
})

test_that("import_dhis2 completes for full enrolments with a department tier and no patients", {
  # `patient_key` on the enrolments needs the patient tier, while the stay's
  # department key needs only the department tier; the enrolment reader
  # keys its rows on patients it does not read, so the table stands empty
  # with the stay-side column on it. The import completes, and the stay-side
  # snapshot for rule 65 is offered only where both keys are present.
  m <- new_dhis2_mock(import_test_fixtures())
  httr2::local_mocked_responses(m$mock)

  ds <- import_dhis2(test_conn(), import_test_opts(
    include_patient    = "no",
    include_enrollment = "full"))
  expect_s3_class(ds, "neoipcr_ds")
  expect_true("department_key" %in% names(ds$enrollments))
  expect_false("patient_key" %in% names(ds$enrollments))
})

# ---------------------------------------------------------------------------
# Audit fields end to end. A live server returns the user and timestamp fields
# on every tracked entity, enrolment and event, and on each of an event's data
# values, whenever `include_user` or `include_timestamps` asks for them. The
# audit fixtures carry all of them, on the base patients and admission forms
# plus a surveillance-end form per enrolment holding antibiotic-substance
# slots; the second patient's second slot had its days corrected a day after
# the substance was entered. Served through the mock's field filter, each
# response holds only what its request selected.
# ---------------------------------------------------------------------------

audit_fixtures <- function(version = "2.40.12.0") {
  fx <- import_test_fixtures(version, me_fixture_for(version))
  fx$metadata        <- build_metadata_response(version, surveillance_end = TRUE)
  fx$trackedEntities <- read_fixture_text("tracker-trackedEntities-audit.json")
  fx$enrollments     <- read_fixture_text("tracker-enrollments-audit.json")
  fx$events          <- read_fixture_text("tracker-events-audit.json")
  fx
}

utc <- function(x) as.POSIXct(x, tz = "UTC")

test_that("import_dhis2 parses the event and data-value timestamps under include_timestamps", {
  m <- new_dhis2_mock(audit_fixtures())
  httr2::local_mocked_responses(m$mock)

  ds <- import_dhis2(test_conn(), import_test_opts(include_timestamps = TRUE))

  # `occurredAt` stays the event date; the six instants the schema declares
  # parse to date-times, and `scheduledAt`, which only the first
  # surveillance-end form carries, reads as NA on the other events.
  events <- ds$events
  expect_equal(nrow(events), 4L)
  expect_s3_class(events$occurredAt, "Date")
  end_1 <- events$occurredAt == as.Date("2024-01-20")
  end_2 <- events$occurredAt == as.Date("2024-03-01")
  expect_equal(events$scheduledAt[end_1], utc("2024-01-20 00:00:00"))
  expect_true(all(is.na(events$scheduledAt[!end_1])))
  expect_equal(events$completedAt[end_2], utc("2024-03-01 12:05:00"))
  expect_equal(events$createdAt[end_2], utc("2024-03-01 12:05:00"))
  expect_equal(events$createdAtClient[end_2], utc("2024-03-01 12:04:30"))
  expect_equal(events$updatedAt[end_2], utc("2024-03-02 09:00:00"))
  expect_equal(events$updatedAtClient[end_2], utc("2024-03-02 08:59:30"))

  # One row per substance slot, each of its two values with its own
  # timestamps: the corrected days do not split the slot.
  sbd <- ds$substanceDays
  expect_equal(nrow(sbd), 3L)
  slot <- sbd[sbd$index == 2L, ]
  expect_equal(nrow(slot), 1L)
  expect_equal(slot$substance_code, "J01DH02")
  expect_equal(slot$days, 2L)
  expect_equal(slot$substance_code_updatedAt, utc("2024-03-01 12:05:00"))
  expect_equal(slot$days_updatedAt, utc("2024-03-02 09:00:00"))
  expect_equal(slot$days_createdAt, utc("2024-03-01 12:05:00"))

  # The surveillance-end form's own fields carry theirs beside the slots,
  # and so do the admission form's.
  end_data <- ds$surveillanceEndData
  expect_setequal(end_data$patient_days, c(19L, 56L))
  expect_equal(
    end_data$patient_days_updatedAt[end_data$patient_days == 56L],
    utc("2024-03-01 12:05:00"))
  adm <- ds$admissionData
  expect_equal(adm$dol_createdAt[adm$dol == 5L], utc("2024-01-06 12:05:00"))
})

test_that("import_dhis2 reads a declared event instant no event carries as NA", {
  # DHIS2 omits a field that is null, so an instant null on every event in
  # the response arrives as no column at all.
  fx <- audit_fixtures()
  body <- jsonlite::fromJSON(fx$events, simplifyVector = FALSE)
  body$events <- lapply(body$events, \(event) {
    event$scheduledAt <- NULL
    event
  })
  fx$events <- as.character(jsonlite::toJSON(body, auto_unbox = TRUE, null = "null"))
  m <- new_dhis2_mock(fx)
  httr2::local_mocked_responses(m$mock)

  ds <- import_dhis2(test_conn(), import_test_opts(include_timestamps = TRUE))

  expect_s3_class(ds$events$scheduledAt, "POSIXct")
  expect_true(all(is.na(ds$events$scheduledAt)))
  expect_false(anyNA(ds$events$createdAt))
})

for (mode in c("pseudo", "full")) {
  local({
    include_user <- mode
    test_that(sprintf("import_dhis2 resolves the data-value users under include_user = \"%s\"", include_user), {
      m <- new_dhis2_mock(audit_fixtures())
      httr2::local_mocked_responses(m$mock)

      ds <- import_dhis2(test_conn(), import_test_opts(include_user = include_user))

      # Every record was entered by the one user the /me fallback reads.
      user_key <- ds$metadata$users$user_key
      expect_length(user_key, 1L)

      sbd <- ds$substanceDays
      expect_equal(nrow(sbd), 3L)
      expect_setequal(sbd$substance_code, c("J01CA04", "J01DH02"))
      for (col in c("substance_code_storedBy", "substance_code_createdBy",
                    "substance_code_updatedBy", "days_storedBy",
                    "days_createdBy", "days_updatedBy"))
        expect_identical(sbd[[col]], rep(user_key, 3L), info = col)

      expect_identical(
        ds$surveillanceEndData$patient_days_createdBy, rep(user_key, 2L))
      expect_identical(ds$events$completedBy, rep(user_key, 4L))
    })
  })
}

# The audit fixtures as DHIS2 returns them when `fields` is null on every
# record of each response: DHIS2 omits a null field, so the field is absent
# throughout. `createdBy` and `updatedBy` are null on every record created
# before the instance was upgraded to 2.36 (events) or 2.37 (enrolments,
# tracked entities), which added the columns behind them without filling
# them in.
audit_fixtures_without <- function(fields) {
  drop <- function(x) {
    if (!is.list(x)) return(x)
    if (!is.null(names(x))) x <- x[setdiff(names(x), fields)]
    lapply(x, drop)
  }
  fx <- audit_fixtures()
  for (endpoint in c("trackedEntities", "enrollments", "events"))
    fx[[endpoint]] <- as.character(jsonlite::toJSON(
      drop(jsonlite::fromJSON(fx[[endpoint]], simplifyVector = FALSE)),
      auto_unbox = TRUE, null = "null"))
  fx
}

for (mode in c("pseudo", "full")) {
  local({
    include_user <- mode

    test_that(sprintf("import_dhis2 reads records without a stored creator under include_user = \"%s\"", include_user), {
      m <- new_dhis2_mock(
        audit_fixtures_without(c("createdBy", "updatedBy")))
      httr2::local_mocked_responses(m$mock)

      ds <- import_dhis2(test_conn(), import_test_opts(include_user = include_user))

      user_key <- ds$metadata$users$user_key
      for (tbl in c("patients", "enrollments", "events")) {
        n <- nrow(ds[[tbl]])
        expect_identical(ds[[tbl]]$createdBy, rep(NA_integer_, n), info = tbl)
        expect_identical(ds[[tbl]]$updatedBy, rep(NA_integer_, n), info = tbl)
        expect_identical(ds[[tbl]]$storedBy, rep(user_key, n), info = tbl)
      }
      expect_identical(ds$events$completedBy, rep(user_key, 4L))
      expect_identical(ds$substanceDays$days_createdBy, rep(NA_integer_, 3L))
      expect_identical(ds$substanceDays$days_storedBy, rep(user_key, 3L))
    })

    test_that(sprintf("import_dhis2 reads records without storedBy under include_user = \"%s\"", include_user), {
      m <- new_dhis2_mock(audit_fixtures_without("storedBy"))
      httr2::local_mocked_responses(m$mock)

      ds <- import_dhis2(test_conn(), import_test_opts(include_user = include_user))

      user_key <- ds$metadata$users$user_key
      for (tbl in c("patients", "enrollments", "events")) {
        n <- nrow(ds[[tbl]])
        expect_identical(ds[[tbl]]$storedBy, rep(NA_integer_, n), info = tbl)
        expect_identical(ds[[tbl]]$createdBy, rep(user_key, n), info = tbl)
      }
      expect_identical(ds$patients$patient_id_storedBy, rep(NA_integer_, 2L))
      expect_identical(ds$substanceDays$days_storedBy, rep(NA_integer_, 3L))
    })

    test_that(sprintf("import_dhis2 reads an event note without a stored author under include_user = \"%s\"", include_user), {
      fx <- audit_fixtures()
      body <- jsonlite::fromJSON(fx$events, simplifyVector = FALSE)
      body$events[[1]]$notes <- list(list(
        note = "NOTE_1", value = "A note", storedBy = "neoipc_user",
        storedAt = "2024-01-02T12:10:00.000"))
      fx$events <- as.character(jsonlite::toJSON(body, auto_unbox = TRUE, null = "null"))
      m <- new_dhis2_mock(fx)
      httr2::local_mocked_responses(m$mock)

      ds <- import_dhis2(test_conn(), import_test_opts(
        include_user = include_user, include_notes = "events"))

      expect_equal(nrow(ds$eventNotes), 1L)
      expect_identical(ds$eventNotes$createdBy, NA_integer_)
      expect_identical(ds$eventNotes$storedBy, ds$metadata$users$user_key)
    })

    test_that(sprintf("import_dhis2 matches an event note's author on its uid under include_user = \"%s\"", include_user), {
      # The author is the whole tracker User object a server returns for a
      # note, and its username no user of the map has, so only a match on
      # its uid finds the author.
      fx <- audit_fixtures()
      body <- jsonlite::fromJSON(fx$events, simplifyVector = FALSE)
      body$events[[1]]$notes <- list(list(
        note = "NOTE_1", value = "A note", storedBy = "neoipc_user",
        storedAt = "2024-01-02T12:10:00.000",
        createdBy = list(
          uid = "meUser0001", username = "not_in_the_map", firstName = "Test",
          surname = "User", displayName = "Test User")))
      fx$events <- as.character(jsonlite::toJSON(body, auto_unbox = TRUE, null = "null"))
      m <- new_dhis2_mock(fx)
      httr2::local_mocked_responses(m$mock)

      ds <- import_dhis2(test_conn(), import_test_opts(
        include_user = include_user, include_notes = "events"))

      expect_equal(nrow(ds$eventNotes), 1L)
      expect_identical(ds$eventNotes$createdBy, ds$metadata$users$user_key)
    })
  })
}

# ---------------------------------------------------------------------------
# Enrolment notes. The audit fixtures with a note on each enrolment; the first
# enrolment's surveillance ended on 2024-01-20, the second's on 2024-03-01.
# `author` is the first note's author, the whole tracker User object a server
# returns for a note. By default it carries the test user's uid and a username
# no user of the map has, so only a match on the uid finds it; `NULL` leaves
# the author out. The second note names none.
# ---------------------------------------------------------------------------

with_enrollment_notes <- function(fx, author = list(
                                    uid = "meUser0001", username = "not_in_the_map",
                                    firstName = "Test", surname = "User",
                                    displayName = "Test User")) {
  body <- jsonlite::fromJSON(fx$enrollments, simplifyVector = FALSE)
  first <- list(
    note = "NOTE_ENR_1", value = "First enrolment", storedBy = "neoipc_user",
    storedAt = "2024-01-01T12:10:00.000")
  first$createdBy <- author
  body$enrollments[[1]]$notes <- list(first)
  body$enrollments[[2]]$notes <- list(list(
    note = "NOTE_ENR_2", value = "Second enrolment", storedBy = "neoipc_user",
    storedAt = "2024-01-05T12:10:00.000"))
  fx$enrollments <- as.character(jsonlite::toJSON(body, auto_unbox = TRUE, null = "null"))
  fx
}

test_that("import_dhis2 reads the enrolment notes without the DHIS2 enrolment ids", {
  m <- new_dhis2_mock(with_enrollment_notes(audit_fixtures()))
  httr2::local_mocked_responses(m$mock)

  ds <- import_dhis2(test_conn(), import_test_opts(include_notes = "enrollments"))

  expect_false("enrollment" %in% names(ds$enrollments))
  notes <- ds$enrollment_notes |>
    dplyr::inner_join(
      ds$enrollments |> dplyr::select("enrollment_key", "enrolledAt"),
      dplyr::join_by("enrollment_key"))
  expect_equal(nrow(notes), 2L)
  expect_equal(notes$value[notes$enrolledAt == as.Date("2024-01-01")], "First enrolment")
  expect_equal(notes$value[notes$enrolledAt == as.Date("2024-01-05")], "Second enrolment")

  # Under pseudonymized enrolments the notes still link to them by the
  # enrolment key.
  ds <- import_dhis2(test_conn(), import_test_opts(
    include_enrollment = "pseudo", include_notes = "enrollments"))
  expect_equal(nrow(ds$enrollment_notes), 2L)
  expect_setequal(ds$enrollment_notes$enrollment_key, ds$enrollments$enrollment_key)
})

for (mode in c("pseudo", "full")) {
  local({
    include_user <- mode
    test_that(sprintf("import_dhis2 resolves the enrolment notes' authors under include_user = \"%s\"", include_user), {
      m <- new_dhis2_mock(with_enrollment_notes(audit_fixtures()))
      httr2::local_mocked_responses(m$mock)

      ds <- import_dhis2(test_conn(), import_test_opts(
        include_user = include_user, include_notes = "enrollments"))

      # The author is matched on the User's `uid`; the note without one
      # has no author.
      user_key <- ds$metadata$users$user_key
      notes <- ds$enrollment_notes |>
        dplyr::inner_join(
          ds$enrollments |> dplyr::select("enrollment_key", "enrolledAt"),
          dplyr::join_by("enrollment_key"))
      first <- notes$enrolledAt == as.Date("2024-01-01")
      expect_identical(notes$createdBy[first], user_key)
      expect_identical(notes$createdBy[!first], NA_integer_)
      expect_identical(notes$storedBy, rep(user_key, 2L))

      # A response in which no note names an author.
      m <- new_dhis2_mock(
        with_enrollment_notes(audit_fixtures(), author = NULL))
      httr2::local_mocked_responses(m$mock)
      ds <- import_dhis2(test_conn(), import_test_opts(
        include_user = include_user, include_notes = "enrollments"))
      expect_identical(ds$enrollment_notes$createdBy, rep(NA_integer_, 2L))
      expect_identical(ds$enrollment_notes$storedBy, rep(user_key, 2L))
    })
  })
}

test_that("import_dhis2 keeps the notes of the enrolments it keeps and no others", {
  m <- new_dhis2_mock(with_enrollment_notes(audit_fixtures()))
  httr2::local_mocked_responses(m$mock)

  # A reporting period from February holds the second enrolment only.
  ds <- import_dhis2(test_conn(), import_test_opts(
    include_notes = "enrollments", surveillance_end_from = as.Date("2024-02-01")))
  expect_equal(nrow(ds$enrollments), 1L)
  expect_equal(ds$enrollment_notes$value, "Second enrolment")
  expect_identical(ds$enrollment_notes$enrollment_key, ds$enrollments$enrollment_key)

  # The validation pass flags both patients: each admission form is dated a
  # day after its enrolment (rule 3), each surveillance-end form's patient
  # days are one short of the count from the enrolment (rule 18), and
  # neither patient records a birth weight or gestational age (rule 57).
  # Exceptions keep the second patient, so the pass removes the first, and
  # only the second enrolment's note stays.
  exceptions <- tibble::tibble(
    RULE_ID           = c(3L, 18L, 57L),
    NEOIPC_PATIENT_ID = "PAT_2",
    ENROLMENT_DATE    = as.Date(c("2024-01-05", "2024-01-05", NA)),
    EVENT_TYPE        = NA_character_,
    EVENT_DATE        = as.Date(NA))
  ds <- import_dhis2(test_conn(), import_test_opts(
    include_notes = "enrollments", include_invalid_patients = exceptions))
  totals <- ds$validationSummary[is.na(ds$validationSummary$rule_id), ]
  expect_equal(totals$n_removed[totals$record_kind == "enrollments"], 1L)
  expect_equal(nrow(ds$enrollments), 1L)
  expect_equal(ds$enrollment_notes$value, "Second enrolment")
  expect_identical(ds$enrollment_notes$enrollment_key, ds$enrollments$enrollment_key)
})

# ---------------------------------------------------------------------------
# Trials: `include_trials` shows the trials of the imported departments,
# `trial_filter` selects the departments by their trials.
# ---------------------------------------------------------------------------

# The mock with two departments and the trials group set: TRIAL_A holds the
# first department, TRIAL_B both, TRIAL_C only an org unit outside the
# user's reach, TRIAL_D only the second department. With
# `move_second_patient` the second patient, its enrolment and its admission
# are in the second department; without it that department has no data.
trials_fixtures <- function(move_second_patient = TRUE) {
  fx <- import_test_fixtures()
  fx$organisationUnits <- read_fixture_text("orgunits-departments-2.json")

  trial <- function(code, name, ...)
    list(code = code, displayName = name, displayShortName = code,
         displayDescription = paste(name, "description"),
         organisationUnits = lapply(c(...), \(id) list(id = id)))
  md <- jsonlite::fromJSON(fx$metadata, simplifyVector = FALSE)
  md$organisationUnitGroupSets <- list(list(
    code = "NEOIPC_TRIALS",
    organisationUnitGroups = list(
      trial("TRIAL_A", "Trial A", "OU_DEPT_1"),
      trial("TRIAL_B", "Trial B", "OU_DEPT_1", "OU_DEPT_2"),
      trial("TRIAL_C", "Trial C", "OU_ELSEWHERE"),
      trial("TRIAL_D", "Trial D", "OU_DEPT_2"))))
  fx$metadata <- as.character(jsonlite::toJSON(md, auto_unbox = TRUE, null = "null"))

  if (move_second_patient) {
    to_second_department <- function(json, collection, id_field, id) {
      body <- jsonlite::fromJSON(json, simplifyVector = FALSE)
      body[[collection]] <- lapply(body[[collection]], \(record) {
        if (identical(record[[id_field]], id)) record$orgUnit <- "OU_DEPT_2"
        record
      })
      as.character(jsonlite::toJSON(body, auto_unbox = TRUE, null = "null"))
    }
    fx$trackedEntities <- to_second_department(
      fx$trackedEntities, "trackedEntities", "trackedEntity", "TE_2")
    fx$enrollments <- to_second_department(
      fx$enrollments, "enrollments", "enrollment", "ENR_2")
    fx$events <- to_second_department(
      fx$events, "events", "enrollment", "ENR_2")
  }
  # The events follow the stays: each request gets only the events of the
  # enrolments it names, as DHIS2 answers an enrolment-scoped request.
  fx$events <- serve_events_by_enrolment(fx$events)
  fx
}

# The organisation-unit group-set fields an import asked the metadata endpoint for.
group_set_fields <- function(urls) {
  metadata <- grep("/api/metadata", urls, fixed = TRUE, value = TRUE)
  httr2::url_parse(metadata[[1]])$query[["organisationUnitGroupSets:fields"]]
}

# A dataset's department–trial links as sorted "department:trial" codes,
# read through the keys.
trial_links <- function(ds) {
  departments <- ds$metadata$departments
  trials      <- ds$metadata$trials
  links       <- ds$metadata$departmentTrials
  sort(paste(
    departments$code[match(links$department_key, departments$department_key)],
    trials$code[match(links$trial_key, trials$trial_key)],
    sep = ":"))
}

test_that("import_dhis2 lists the trials of the imported departments and links each department to its own", {
  m <- new_dhis2_mock(trials_fixtures())
  httr2::local_mocked_responses(m$mock)

  ds <- import_dhis2(test_conn(), import_test_opts(
    include_department = "full", include_trials = "full"))

  # TRIAL_C has no department in the dataset, so it is not listed.
  expect_schema_matches(
    ds$metadata$trials,
    neoipcr:::get_trials_schema(import_test_opts(include_trials = "full")))
  expect_setequal(ds$metadata$trials$code, c("TRIAL_A", "TRIAL_B", "TRIAL_D"))
  expect_setequal(ds$metadata$trials$displayName, c("Trial A", "Trial B", "Trial D"))
  expect_identical(
    trial_links(ds),
    c("DEPT_01:TRIAL_A", "DEPT_01:TRIAL_B", "DEPT_02:TRIAL_B", "DEPT_02:TRIAL_D"))
  expect_true(any(grepl("NEOIPC_TRIALS", utils::URLdecode(m$urls()), fixed = TRUE)))
  expect_match(group_set_fields(m$urls()), "displayName", fixed = TRUE)
  # The trials' internal map carries the departments' raw DHIS2 ids, so no
  # internal map may leave the import.
  expect_false(any(startsWith(names(ds$metadata), ".")))
})

test_that("import_dhis2 shows pseudonymized trials by their key alone", {
  m <- new_dhis2_mock(trials_fixtures())
  httr2::local_mocked_responses(m$mock)

  ds <- import_dhis2(test_conn(), import_test_opts(include_trials = "pseudo"))

  # Nothing shows the trials' names, so the request does not fetch them.
  expect_identical(group_set_fields(m$urls()), "code,organisationUnitGroups[code,organisationUnits[id]]")
  expect_identical(names(ds$metadata$trials), "trial_key")
  expect_equal(nrow(ds$metadata$trials), 3L)
  expect_identical(names(ds$metadata$departmentTrials), c("department_key", "trial_key"))
  expect_equal(nrow(ds$metadata$departmentTrials), 4L)
  expect_true(all(ds$metadata$departmentTrials$trial_key %in% ds$metadata$trials$trial_key))
})

test_that("import_dhis2 lists the trials without departments, but links none", {
  m <- new_dhis2_mock(trials_fixtures())
  httr2::local_mocked_responses(m$mock)

  # The pass is kept off: a validating import needs a department tier.
  ds <- import_dhis2(test_conn(), import_test_opts(
    include_department       = "no",
    include_trials           = "full",
    include_invalid_patients = TRUE))

  expect_setequal(ds$metadata$trials$code, c("TRIAL_A", "TRIAL_B", "TRIAL_D"))
  expect_equal(ncol(ds$metadata$departmentTrials), 0L)
})

test_that("import_dhis2 lists, without departments, the trials of every department it read", {
  # The second department has no data. Without the department tier the
  # dataset has no departments to tell that by, so TRIAL_D, which only that
  # department takes part in, stays listed.
  m <- new_dhis2_mock(trials_fixtures(move_second_patient = FALSE))
  httr2::local_mocked_responses(m$mock)

  # The pass is kept off: a validating import needs a department tier.
  ds <- import_dhis2(test_conn(), import_test_opts(
    include_department       = "no",
    include_trials           = "full",
    include_invalid_patients = TRUE))

  expect_setequal(ds$metadata$trials$code, c("TRIAL_A", "TRIAL_B", "TRIAL_D"))
  expect_equal(ncol(ds$metadata$departmentTrials), 0L)
})

test_that("import_dhis2 drops the trials of a department that leaves the dataset", {
  # The second department has no data, so it leaves the dataset, and with it
  # its links and TRIAL_D, which only it takes part in.
  m <- new_dhis2_mock(trials_fixtures(move_second_patient = FALSE))
  httr2::local_mocked_responses(m$mock)

  ds <- import_dhis2(test_conn(), import_test_opts(
    include_department = "full", include_trials = "full"))

  expect_identical(ds$metadata$departments$code, "DEPT_01")
  expect_setequal(ds$metadata$trials$code, c("TRIAL_A", "TRIAL_B"))
  expect_identical(trial_links(ds), c("DEPT_01:TRIAL_A", "DEPT_01:TRIAL_B"))
})

test_that("import_dhis2 neither requests nor shows the trials by default", {
  m <- new_dhis2_mock(trials_fixtures())
  httr2::local_mocked_responses(m$mock)

  ds <- import_dhis2(test_conn(), import_test_opts(include_department = "full"))

  expect_equal(ncol(ds$metadata$trials), 0L)
  expect_equal(ncol(ds$metadata$departmentTrials), 0L)
  expect_false(any(grepl("NEOIPC_TRIALS", utils::URLdecode(m$urls()), fixed = TRUE)))
})

test_that("import_dhis2 keeps the departments of the trials trial_filter names", {
  m <- new_dhis2_mock(trials_fixtures())
  httr2::local_mocked_responses(m$mock)

  ds <- import_dhis2(test_conn(), import_test_opts(
    include_department = "full", trial_filter = "TRIAL_A"))

  expect_identical(ds$metadata$departments$code, "DEPT_01")
  expect_identical(as.character(ds$patients$patient_id), "PAT_1")
  expect_equal(nrow(ds$enrollments), 1L)
  expect_equal(nrow(ds$events), 1L)
  # The tracker requests go to the selected department alone, and the filter
  # does not show the trials.
  request <- tracked_entity_request(m$urls())
  expect_identical(request$query$ouMode, "SELECTED")
  expect_identical(request$query$orgUnit, "OU_DEPT_1")
  expect_equal(ncol(ds$metadata$trials), 0L)
  # The filter reads the trials group set even though the trials are not shown:
  # a server returns it only when asked. It needs the memberships, not the names.
  expect_true(any(grepl("NEOIPC_TRIALS", utils::URLdecode(m$urls()), fixed = TRUE)))
  expect_identical(group_set_fields(m$urls()), "code,organisationUnitGroups[code,organisationUnits[id]]")
  expect_false(any(startsWith(names(ds$metadata), ".")))

  # A department stays when it takes part in any of the named trials, and each
  # department's events are read once.
  m <- new_dhis2_mock(trials_fixtures())
  httr2::local_mocked_responses(m$mock)
  ds <- import_dhis2(test_conn(), import_test_opts(
    include_department = "full", trial_filter = c("TRIAL_A", "TRIAL_D")))
  expect_setequal(ds$metadata$departments$code, c("DEPT_01", "DEPT_02"))
  expect_setequal(as.character(ds$patients$patient_id), c("PAT_1", "PAT_2"))
  expect_equal(nrow(ds$enrollments), 2L)
  expect_equal(nrow(ds$events), 2L)
})

test_that("import_dhis2 refuses a trial_filter that selects no department it can import", {
  # A code the instance has no trial for aborts before the tracker requests.
  m <- new_dhis2_mock(trials_fixtures())
  httr2::local_mocked_responses(m$mock)
  expect_error(
    import_dhis2(test_conn(), import_test_opts(trial_filter = "TRIAL_X")),
    "TRIAL_X", class = "neoipcr_unknown_trial")
  expect_false(any(grepl("/tracker/", m$urls(), fixed = TRUE)))

  # A trial whose departments are all out of reach leaves no org unit to
  # request, and the error names the filter that was set and the likely cause.
  m <- new_dhis2_mock(trials_fixtures())
  httr2::local_mocked_responses(m$mock)
  error <- expect_error(
    import_dhis2(test_conn(), import_test_opts(trial_filter = "TRIAL_C")),
    class = "neoipcr_empty_department_filter")
  expect_match(conditionMessage(error), "^trial_filter matched")
  expect_match(conditionMessage(error), "outside the org units the account can see")
  expect_no_match(conditionMessage(error), "department_filter")
  expect_false(any(grepl("/tracker/", m$urls(), fixed = TRUE)))

  # A missing code would match a trial group without a code.
  expect_error(dhis2_dataset_options(trial_filter = NA_character_), "trial_filter")
})

# ---------------------------------------------------------------------------
# The coordinating centre's reconciliations end to end (`reconcile`). The
# reconciliation mock adds the sepsis and SSI stages and eleven patients, all
# in one department and enrolled on 2024-03-01 unless said otherwise:
#   PAT_R01  25+4 with a stale total of 170 (3); enrolled on day 150 with a
#            type-1 admission (1), a sepsis form whose day of life 160 the
#            client derived from it (2), one on day 7 and a culture-negative
#            one meeting the clinical-sepsis definition beside its agent (6),
#            and an SSI with a secondary agent under No (5); readmitted on
#            2024-05-01 with a type-1 admission on day 5, rule 47's finding;
#            both stays end, on 2024-04-10 and 2024-05-20.
#   PAT_R02  25+4 with a matching total; a type-2 admission without a day of
#            life (1), and an SSI without one (2), whose section under No
#            follow-up holds a name alone (5); the stay ends on 2024-03-20.
#   PAT_R03  no text and a total of 0 (4), 1600 g; a type-3 admission.
#   PAT_R04  neither text nor birth weight, a total of 350 (4); an admission
#            without a type on day 150.
#   PAT_R05  19+6 and 139 (4); a sepsis form with an agent.
#   PAT_R06  25+7 and 140, left as stored; a culture-negative sepsis whose
#            only agent slot holds a name (6).
#   PAT_R07  49+6 and 349; a culture-negative sepsis without the therapy
#            beside two agents, reported (6).
#   PAT_R08  25 +4 and 349, left as stored; an SSI with two secondary agents
#            and an unanswered item (5), and one with a secondary agent
#            under Yes.
#   PAT_R09  31+6 and 230, 1600 g (3): eligible only as reconciled.
#   PAT_R10  32+0 and 200, 1600 g (3): eligible only as stored.
#   PAT_R11  20+0 without a total (3); an SSI whose only stored value is a
#            secondary agent, so it has no form row (5).
# Every admission of PAT_R05 to PAT_R11 is of type 1 on day 1.
# ---------------------------------------------------------------------------

reconciliation_fixtures <- function(version = "2.40.12.0") {
  fx <- import_test_fixtures(version)
  fx$metadata <- build_metadata_response(
    version, surveillance_end = TRUE, patient_eligibility = TRUE,
    reconciliation = TRUE)
  fx$trackedEntities <- read_fixture_text("tracker-trackedEntities-reconciliation.json")
  fx$enrollments     <- read_fixture_text("tracker-enrollments-reconciliation.json")
  fx$events          <- read_fixture_text("tracker-events-reconciliation.json")
  fx
}

reconciliation_patients <- sprintf("PAT_R%02d", 1:11)

# The records of the mock each reconciliation acts on, by the patient they
# belong to; no patient has more than one of a reconciliation's records.
reconciled_in_mock <- tibble::tribble(
  ~reconciliation_id, ~action,  ~patient_id,
  1L,                 "repair", "PAT_R01",
  1L,                 "repair", "PAT_R02",
  2L,                 "repair", "PAT_R01",
  2L,                 "repair", "PAT_R02",
  3L,                 "repair", "PAT_R01",
  3L,                 "repair", "PAT_R09",
  3L,                 "repair", "PAT_R10",
  3L,                 "repair", "PAT_R11",
  4L,                 "repair", "PAT_R03",
  4L,                 "repair", "PAT_R04",
  4L,                 "repair", "PAT_R05",
  5L,                 "repair", "PAT_R01",
  5L,                 "repair", "PAT_R02",
  5L,                 "repair", "PAT_R08",
  5L,                 "repair", "PAT_R11",
  6L,                 "repair", "PAT_R01",
  6L,                 "repair", "PAT_R06",
  6L,                 "report", "PAT_R07")

# The reconciliation summary of a dataset holding the patients `patient_ids`
# of the mock with every record of theirs, less the rows of `without` — for a
# record the pass removed from its patient while keeping that patient.
expected_reconciliation_summary <- function(patient_ids, without = NULL) {
  held <- reconciled_in_mock[reconciled_in_mock$patient_id %in% patient_ids, ]
  if (!is.null(without))
    held <- dplyr::anti_join(
      held, without, dplyr::join_by("patient_id", "reconciliation_id"))
  count <- function(action)
    vapply(1:6, \(id) sum(held$reconciliation_id == id & held$action == action),
           integer(1))
  tibble::tibble(
    reconciliation_id = 1:6,
    record_kind       = factor(
      c("enrollments", "events", "patients", "patients", "events", "events"),
      levels = c("patients", "enrollments", "events")),
    n_repaired        = count("repair"),
    n_reported        = count("report"))
}

# A form slot of `ds` with each form's patient id and event date.
located_forms <- function(ds, slot)
  ds[[slot]] |>
    dplyr::inner_join(
      ds$events |>
        dplyr::select("event_key", "patient_key", "occurredAt"),
      dplyr::join_by("event_key")) |>
    dplyr::inner_join(
      ds$patients |>
        dplyr::select("patient_key", "patient_id"),
      dplyr::join_by("patient_key"))

# The day of life of the form of `slot` that the patient `patient_id` has on
# `date`.
form_dol <- function(ds, slot, patient_id, date) {
  forms <- located_forms(ds, slot)
  forms$dol[forms$patient_id == patient_id & forms$occurredAt == as.Date(date)]
}

# The number of findings on the events of type `type` that the patient
# `patient_id` has on `date`, and whether each is a secondary-BSI finding.
findings_of <- function(ds, patient_id, type, date) {
  located <- ds$infectiousAgentFindings |>
    dplyr::inner_join(
      ds$events |>
        dplyr::select("event_key", "patient_key", "event_type_key", "occurredAt"),
      dplyr::join_by("event_key")) |>
    dplyr::inner_join(
      ds$patients |>
        dplyr::select("patient_key", "patient_id"),
      dplyr::join_by("patient_key"))
  located$secondary_bsi[
    located$patient_id == patient_id & located$event_type_key == type &
      located$occurredAt == as.Date(date)]
}

test_that("import_dhis2 reconciles every reconciliation's records and counts them in the dataset it returns", {
  m <- new_dhis2_mock(reconciliation_fixtures())
  httr2::local_mocked_responses(m$mock)

  ds <- import_dhis2(test_conn(), import_test_opts(
    patient_columns = c("id", "gestational_age")))

  expect_schema_matches(
    ds$reconciliationSummary,
    neoipcr:::get_reconciliationSummary_schema(ds$metadata$dataset_options))
  expect_equal(ds$reconciliationSummary,
               expected_reconciliation_summary(reconciliation_patients))
  # Every reconciliation acts on something, so one that silently read
  # nothing fails here rather than pass as a zero.
  expect_true(all(ds$reconciliationSummary$n_repaired +
                    ds$reconciliationSummary$n_reported > 0L))
  # The per-record log leaves with the other internal lookups.
  expect_false(any(startsWith(names(ds$metadata), ".")))

  # 1: the first stays' type-1 and type-2 admissions get day 1; the
  # readmission, the type-3 and the untyped admission keep theirs.
  expect_identical(form_dol(ds, "admissionData", "PAT_R01", "2024-03-01"), 1L)
  expect_identical(form_dol(ds, "admissionData", "PAT_R01", "2024-05-01"), 5L)
  expect_identical(form_dol(ds, "admissionData", "PAT_R02", "2024-03-01"), 1L)
  expect_identical(form_dol(ds, "admissionData", "PAT_R03", "2024-03-01"), 2L)
  expect_identical(form_dol(ds, "admissionData", "PAT_R04", "2024-03-01"), 150L)
  # 2: the form derived from day 150 and the one without a day of life are
  # derived from day 1; the others keep their own.
  expect_identical(form_dol(ds, "sepsisData", "PAT_R01", "2024-03-11"), 11L)
  expect_identical(form_dol(ds, "sepsisData", "PAT_R01", "2024-03-15"), 7L)
  expect_identical(form_dol(ds, "sepsisData", "PAT_R01", "2024-03-20"), 20L)
  expect_identical(form_dol(ds, "ssiData", "PAT_R02", "2024-03-10"), 10L)
  expect_identical(form_dol(ds, "ssiData", "PAT_R01", "2024-03-25"), 25L)
  # 3 and 4.
  totals <- rlang::set_names(ds$patients$total_gestation_days, ds$patients$patient_id)
  expect_identical(
    totals[reconciliation_patients],
    rlang::set_names(
      c(179L, 179L, NA, NA, NA, 140L, 349L, 349L, 223L, 224L, 140L),
      reconciliation_patients))
  # 5: the hidden secondary sections go, the primary agent and the section
  # under Yes stay.
  expect_identical(findings_of(ds, "PAT_R01", "ssi", "2024-03-25"), FALSE)
  expect_length(findings_of(ds, "PAT_R02", "ssi", "2024-03-10"), 0L)
  expect_length(findings_of(ds, "PAT_R08", "ssi", "2024-03-10"), 0L)
  expect_identical(findings_of(ds, "PAT_R08", "ssi", "2024-03-20"), TRUE)
  expect_length(findings_of(ds, "PAT_R11", "ssi", "2024-03-10"), 0L)
  # 6: the agent of the form that is a clinical sepsis without it goes, as
  # does a name alone; the form without the therapy keeps both agents; a
  # form not recorded as culture-negative keeps its own.
  expect_length(findings_of(ds, "PAT_R01", "bsi", "2024-03-20"), 0L)
  expect_length(findings_of(ds, "PAT_R06", "bsi", "2024-03-05"), 0L)
  expect_length(findings_of(ds, "PAT_R07", "bsi", "2024-03-05"), 2L)
  expect_length(findings_of(ds, "PAT_R05", "bsi", "2024-03-05"), 1L)
  expect_length(findings_of(ds, "PAT_R01", "bsi", "2024-03-11"), 1L)
  expect_equal(nrow(ds$infectiousAgentFindings), 7L)
  # Both free-text names stood in removed sections.
  expect_equal(nrow(ds$unknownPathogenNames), 0L)
  # The repaired culture-negative forms keep the culture result and the
  # antibiotic therapy as stored.
  stored <- import_dhis2(test_conn(), import_test_opts(
    patient_columns = c("id", "gestational_age"), reconcile = FALSE))
  sepsis_items <- function(ds, patient_id, date) {
    forms <- located_forms(ds, "sepsisData")
    forms[forms$patient_id == patient_id & forms$occurredAt == as.Date(date),
          c("no_pos_culture", "ab_treatment")]
  }
  for (form in list(c("PAT_R01", "2024-03-20"), c("PAT_R06", "2024-03-05"))) {
    reconciled_items <- sepsis_items(ds, form[[1]], form[[2]])
    expect_identical(reconciled_items$no_pos_culture, TRUE, info = form[[1]])
    expect_identical(reconciled_items,
                     sepsis_items(stored, form[[1]], form[[2]]), info = form[[1]])
  }
})

test_that("import_dhis2 keeps every value as stored under reconcile = FALSE", {
  m <- new_dhis2_mock(reconciliation_fixtures())
  httr2::local_mocked_responses(m$mock)

  ds <- import_dhis2(test_conn(), import_test_opts(
    patient_columns = c("id", "gestational_age"), reconcile = FALSE))

  expect_equal(dim(ds$reconciliationSummary), c(0L, 0L))
  expect_identical(form_dol(ds, "admissionData", "PAT_R01", "2024-03-01"), 150L)
  expect_identical(form_dol(ds, "admissionData", "PAT_R02", "2024-03-01"), NA_integer_)
  expect_identical(form_dol(ds, "sepsisData", "PAT_R01", "2024-03-11"), 160L)
  expect_identical(form_dol(ds, "ssiData", "PAT_R02", "2024-03-10"), NA_integer_)
  totals <- rlang::set_names(ds$patients$total_gestation_days, ds$patients$patient_id)
  expect_identical(
    totals[reconciliation_patients],
    rlang::set_names(
      c(170L, 179L, 0L, 350L, 139L, 140L, 349L, 349L, 230L, 200L, NA),
      reconciliation_patients))
  expect_equal(nrow(ds$infectiousAgentFindings), 14L)
  expect_setequal(ds$unknownPathogenNames$name, c("Mystery agent", "Unnamed agent"))
  expect_false(any(startsWith(names(ds$metadata), ".")))
})

test_that("reconciliation_details lists on the stored values what the import repairs", {
  m <- new_dhis2_mock(reconciliation_fixtures())
  httr2::local_mocked_responses(m$mock)
  reconciled <- import_dhis2(test_conn(), import_test_opts())
  stored <- import_dhis2(test_conn(), import_test_opts(
    patient_columns = c("id", "gestational_age"), reconcile = FALSE))

  details <- reconciliation_details(stored)

  counted <- details |>
    dplyr::count(.data$reconciliation_id, .data$action)
  summary <- reconciled$reconciliationSummary
  for (id in reconciliation_ids()) {
    expect_equal(
      sum(counted$n[counted$reconciliation_id == id & counted$action == "repair"]),
      summary$n_repaired[summary$reconciliation_id == id], info = id)
    expect_equal(
      sum(counted$n[counted$reconciliation_id == id & counted$action == "report"]),
      summary$n_reported[summary$reconciliation_id == id], info = id)
  }
  stale <- details[details$reconciliation_id == 3L, ] |>
    dplyr::inner_join(
      stored$patients |>
        dplyr::select("patient_key", "patient_id"),
      dplyr::join_by("patient_key"))
  first <- stale$context[[which(stale$patient_id == "PAT_R01")]]
  expect_equal(first$gest_age, "25+4")
  expect_equal(first$total_gestation_days, 170L)
  expect_equal(first$total_gestation_days_reconciled, 179L)

  # The reconciled dataset holds no stored values to list.
  expect_error(reconciliation_details(reconciled),
               class = "neoipcr_reconciliation_needs_stored_values")
})

test_that("import_dhis2 applies its eligibility filter to the reconciled values", {
  m <- new_dhis2_mock(reconciliation_fixtures())
  httr2::local_mocked_responses(m$mock)
  patient_columns <- c("id", "birth_weight", "gestational_age")
  eligible <- function(reconcile)
    import_dhis2(test_conn(), import_test_opts(
      include_ineligible_patients = FALSE, reconcile = reconcile,
      patient_columns = patient_columns))
  # The patient ids of `ds` that the validation rule `rule` flags.
  flagged <- function(ds, rule)
    as.character(ds$patients$patient_id[
      ds$patients$patient_key %in% neoipcr::validate(ds, rules = rule)$patient_key])

  ds <- eligible(TRUE)
  # PAT_R03 (1600 g) loses its total of 0 and with it the eligibility the 0
  # gave it; PAT_R10 (1600 g) reaches 224 days. PAT_R04 has neither value
  # once its total of 350 is removed, and stays for rule 57; PAT_R09 reaches
  # 223 days.
  expect_setequal(
    as.character(ds$patients$patient_id),
    setdiff(reconciliation_patients, c("PAT_R03", "PAT_R10")))
  expect_identical(flagged(ds, 57L), "PAT_R04")
  # The texts in the wrong format are rule 58's findings.
  expect_setequal(flagged(ds, 58L), c("PAT_R05", "PAT_R06", "PAT_R08"))
  # As stored, with the patient kept, the total of 350 is a value, and rule
  # 57 has nothing to report: its finding is the reconciliation's doing.
  stored <- import_dhis2(test_conn(), import_test_opts(
    reconcile = FALSE, patient_columns = patient_columns))
  expect_true("PAT_R04" %in% as.character(stored$patients$patient_id))
  expect_length(flagged(stored, 57L), 0L)
  # The type-1 admission stored on day 150 is on day 1 and stays; the
  # untyped one on day 150 leaves.
  expect_identical(form_dol(ds, "admissionData", "PAT_R01", "2024-03-01"), 1L)
  expect_length(form_dol(ds, "admissionData", "PAT_R04", "2024-03-01"), 0L)
  # The patients the filter removed are not counted.
  expect_equal(
    ds$reconciliationSummary,
    expected_reconciliation_summary(
      setdiff(reconciliation_patients, c("PAT_R03", "PAT_R10"))))

  # As stored, the filter decides the other way on the four patients, and
  # removes the admission stored on day 150.
  ds <- eligible(FALSE)
  expect_setequal(
    as.character(ds$patients$patient_id),
    setdiff(reconciliation_patients, c("PAT_R04", "PAT_R09")))
  expect_length(form_dol(ds, "admissionData", "PAT_R01", "2024-03-01"), 0L)
})

test_that("import_dhis2 applies its gestational-age range filters to the reconciled totals", {
  m <- new_dhis2_mock(reconciliation_fixtures())
  httr2::local_mocked_responses(m$mock)
  within <- function(reconcile, ...)
    as.character(import_dhis2(test_conn(), import_test_opts(
      reconcile = reconcile, ...))$patients$patient_id)

  # Up to 31 completed weeks, below 224 days. A removed total fails the
  # filter. As stored, PAT_R11's missing total is judged by its text, 20+0.
  expect_setequal(
    within(TRUE, gestational_age_to = 31L),
    c("PAT_R01", "PAT_R02", "PAT_R06", "PAT_R09", "PAT_R11"))
  expect_setequal(
    within(FALSE, gestational_age_to = 31L),
    c("PAT_R01", "PAT_R02", "PAT_R03", "PAT_R05", "PAT_R06", "PAT_R10",
      "PAT_R11"))
  # From 20 completed weeks, 140 days on.
  expect_setequal(
    within(TRUE, gestational_age_from = 20L),
    setdiff(reconciliation_patients, c("PAT_R03", "PAT_R04", "PAT_R05")))
  expect_setequal(
    within(FALSE, gestational_age_from = 20L),
    setdiff(reconciliation_patients, c("PAT_R03", "PAT_R05")))
})

test_that("import_dhis2 records rule 58's text only where the returned patients carry the gestational age", {
  m <- new_dhis2_mock(reconciliation_fixtures())
  httr2::local_mocked_responses(m$mock)
  # The texts rule 58's findings record, one per patient with a text in the
  # wrong format: PAT_R05, PAT_R06 and PAT_R08.
  texts <- function(...) {
    ds <- import_dhis2(test_conn(), import_test_opts(
      include_invalid_patients = FALSE, ...))
    findings <- ds$validationResults[ds$validationResults$rule_id == 58L, ]
    for (context in findings$context)
      expect_named(context, "gest_age")
    vapply(findings$context, \(context) context$gest_age, character(1))
  }

  expect_setequal(texts(patient_columns = c("id", "gestational_age")),
                  c("19+6", "25+7", "25 +4"))
  # The pass read the text for the rule, but the dataset does not return it.
  expect_identical(texts(patient_columns = "id"), rep(NA_character_, 3L))
  expect_identical(texts(include_patient = "pseudo",
                         patient_columns = character()), rep(NA_character_, 3L))
})

test_that("import_dhis2 counts the reconciled records the reporting period keeps", {
  m <- new_dhis2_mock(reconciliation_fixtures())
  httr2::local_mocked_responses(m$mock)

  # From April only PAT_R01's two stays ended in the period; every other
  # patient leaves with its stay.
  ds <- import_dhis2(test_conn(), import_test_opts(
    surveillance_end_from = as.Date("2024-04-01")))
  expect_equal(as.character(ds$patients$patient_id), "PAT_R01")
  expect_equal(ds$reconciliationSummary, expected_reconciliation_summary("PAT_R01"))

  # From May only the readmission did. The patient stays, and so does its
  # reconciled total, but the first stay's reconciled records do not. The
  # readmission's type-1 admission follows the first stay, which the import
  # read although the period leaves it out, so it keeps its stored day of
  # life as it does without a period.
  ds <- import_dhis2(test_conn(), import_test_opts(
    surveillance_end_from = as.Date("2024-05-01")))
  expect_equal(as.character(ds$patients$patient_id), "PAT_R01")
  expect_equal(nrow(ds$enrollments), 1L)
  expect_equal(ds$reconciliationSummary$n_repaired, c(0L, 0L, 1L, 0L, 0L, 0L))
  expect_equal(ds$reconciliationSummary$n_reported, rep(0L, 6L))
  expect_identical(form_dol(ds, "admissionData", "PAT_R01", "2024-05-01"), 5L)
})

# Exception records exempting every finding `validate()` makes on the
# patients `patient_ids` of `ds`, each at its rule's level.
exceptions_for <- function(ds, patient_ids) {
  levels <- neoipcr:::.rule_levels()
  neoipcr::validate(ds) |>
    dplyr::inner_join(
      ds$patients |>
        dplyr::select("patient_key", "patient_id"),
      dplyr::join_by("patient_key")) |>
    dplyr::filter(.data$patient_id %in% patient_ids) |>
    dplyr::left_join(
      ds$enrollments |>
        dplyr::select("enrollment_key", "enrolledAt"),
      dplyr::join_by("enrollment_key")) |>
    dplyr::left_join(
      ds$events |>
        dplyr::select("event_key", "event_type_key", "occurredAt"),
      dplyr::join_by("event_key")) |>
    dplyr::mutate(
      level             = unname(levels[as.character(.data$rule_id)]),
      RULE_ID           = .data$rule_id,
      NEOIPC_PATIENT_ID = .data$patient_id,
      ENROLMENT_DATE    = dplyr::if_else(
        .data$level == "patient", as.Date(NA), .data$enrolledAt),
      EVENT_TYPE        = dplyr::if_else(
        .data$level == "event", as.character(.data$event_type_key), NA_character_),
      EVENT_DATE        = dplyr::if_else(
        .data$level == "event", .data$occurredAt, as.Date(NA)),
      .keep = "none") |>
    dplyr::select(!"level") |>
    dplyr::distinct()
}

test_that("import_dhis2 counts the reconciled records the validation pass keeps", {
  m <- new_dhis2_mock(reconciliation_fixtures())
  httr2::local_mocked_responses(m$mock)
  unvalidated <- import_dhis2(test_conn(), import_test_opts(
    patient_columns = character()))
  # The pass removes a patient only for an error of a rule that names the
  # patient record; the rules that flag an infection — 19, 29, 30, 33, 34,
  # 37, 38, and 49 — leave the patient with that one infection out. A patient
  # only those rules flag stays, so they do not belong in `removed`. The list
  # stands here by number: reading it from `.infection_removal_rules` would
  # let a wrong entry there hide itself from this test.
  flagged_by_patient_rules <- neoipcr::validate(unvalidated) |>
    dplyr::filter(
      !.data$rule_id %in% c(19L, 29L, 30L, 33L, 34L, 37L, 38L, 49L))
  flagged <- unique(as.character(
    unvalidated$patients$patient_id[
      unvalidated$patients$patient_key %in% flagged_by_patient_rules$patient_key]))
  # The pass would remove PAT_R01 and patients the mock reconciles, so an
  # exception list keeping PAT_R01 alone tells the counts of the records the
  # pass removed from the ones it kept.
  expect_true("PAT_R01" %in% flagged)
  removed <- setdiff(flagged, "PAT_R01")
  expect_true(any(reconciled_in_mock$patient_id %in% removed))

  ds <- import_dhis2(test_conn(), import_test_opts(
    patient_columns          = character(),
    include_invalid_patients = exceptions_for(unvalidated, "PAT_R01")))

  kept <- setdiff(reconciliation_patients, removed)
  expect_setequal(as.character(ds$patients$patient_id), kept)
  # PAT_R02 is the patient its rule 19 finding alone flags: the SSI leaves,
  # and the events reconciliations 2 and 5 acted on leave with it, while the
  # patient and the admission record of reconciliation 1 stay.
  expect_equal(ds$reconciliationSummary, expected_reconciliation_summary(
    kept,
    without = tibble::tibble(patient_id = "PAT_R02",
                             reconciliation_id = c(2L, 5L))))
})

test_that("import_dhis2 reconciles the same records under the pseudonymized tiers", {
  m <- new_dhis2_mock(reconciliation_fixtures())
  httr2::local_mocked_responses(m$mock)
  full <- import_dhis2(test_conn(), import_test_opts())

  pseudo <- import_dhis2(test_conn(), import_test_opts(
    include_patient    = "pseudo",
    patient_columns    = character(),
    include_enrollment = "pseudo",
    include_event      = "pseudo"))

  expect_equal(pseudo$reconciliationSummary, full$reconciliationSummary)
  # The forms keep their values under the pseudonymized event tier, and show
  # the same repairs.
  expect_equal(sort(pseudo$admissionData$dol), sort(full$admissionData$dol))
  expect_equal(sort(pseudo$sepsisData$dol), sort(full$sepsisData$dol))
  expect_equal(sort(pseudo$ssiData$dol), sort(full$ssiData$dol))
  expect_equal(nrow(pseudo$infectiousAgentFindings), nrow(full$infectiousAgentFindings))
  expect_equal(nrow(pseudo$unknownPathogenNames), 0L)
})

test_that("import_dhis2 leaves a count missing where it could not read the records a reconciliation acts on", {
  m <- new_dhis2_mock(reconciliation_fixtures())
  httr2::local_mocked_responses(m$mock)
  patient_counts <- expected_reconciliation_summary(reconciliation_patients)$n_repaired[3:4]

  # Without the enrolments the import reads neither enrolments nor events,
  # and so no form.
  ds <- import_dhis2(test_conn(), import_test_opts(include_enrollment = "no"))
  expect_equal(ds$reconciliationSummary$n_repaired,
               c(NA, NA, patient_counts, NA, NA))
  expect_equal(ds$reconciliationSummary$n_reported,
               c(NA, NA, 0L, 0L, NA, NA))
  # Without the events it holds the enrolments but reads no admission form,
  # so reconciliation 1 could not look at any: its count is missing, not 0.
  ds <- import_dhis2(test_conn(), import_test_opts(include_event = "no"))
  expect_gt(nrow(ds$enrollments), 0L)
  expect_equal(ds$reconciliationSummary$n_repaired,
               c(NA, NA, patient_counts, NA, NA))
  expect_equal(ds$reconciliationSummary$n_reported,
               c(NA, NA, 0L, 0L, NA, NA))

  # Without patients the import reconciles nothing.
  ds <- import_dhis2(test_conn(), import_test_opts(
    include_patient = "no", include_enrollment = "no", include_event = "no"))
  expect_equal(dim(ds$reconciliationSummary), c(0L, 0L))
})

test_that("import_dhis2 writes a summary at zero where nothing needs reconciling", {
  # The baseline mock has neither infection forms nor gestational ages, so
  # the findings reader takes its early return.
  m <- new_dhis2_mock(import_test_fixtures())
  httr2::local_mocked_responses(m$mock)
  ds <- import_dhis2(test_conn(), import_test_opts())
  expect_equal(ds$reconciliationSummary$reconciliation_id, reconciliation_ids())
  expect_equal(ds$reconciliationSummary$n_repaired, rep(0L, 6L))
  expect_equal(ds$reconciliationSummary$n_reported, rep(0L, 6L))

  # Nor does an import that reads no tracked entity at all.
  fx <- import_test_fixtures()
  fx$trackedEntities <- '{"trackedEntities":[]}'
  m <- new_dhis2_mock(fx)
  httr2::local_mocked_responses(m$mock)
  ds <- import_dhis2(test_conn(), import_test_opts())
  expect_equal(nrow(ds$patients), 0L)
  expect_equal(ds$reconciliationSummary$n_repaired, rep(0L, 6L))
})

# ---------------------------------------------------------------------------
# The every-stay read of the validation pass — rules 19 and 49, and the
# attribution warnings 70 to 72, judge each period infection against every
# stay of its patient record, the ones of other periods and the ones not
# yet completed included, while the dataset returned still holds only what
# `surveillance_end_*` and `include_incomplete` select; the infections
# rules 19 and 49 flag leave with their infectious agents, the patient
# record staying, while the warnings 70 to 72 remove nothing.
# ---------------------------------------------------------------------------

# Stage and data-element ids of the forms the metadata builder merges in with
# `surveillance_end` and `reconciliation`; the admission and procedure stages
# are the baseline program's own.
pass_stages <- list(
  adm = "YGowWPumDia", pro = "BHWwaviIFvy", bsi = "wDQxhhyAkEU",
  ssi = "cZhr3Wm2fc8", end = "DDLi3OGC5Yh",
  nec = "Cp8UiWONR1B", hap = "gS3zQzPpsgV")
pass_des <- list(
  adm_dol      = "rvq4L9wWbwW",
  adm_type     = "AgBqfnnsUzd",
  pro_emergency = "DTZ9HfILgnX",
  pro_main_code = pro_main_code_de_id,
  pro_implant         = "OVCzlltgwNt",
  pro_revision        = "vVHhhpB31DW",
  pro_primary_closure = "BsacMxp5fja",
  pro_wound_class     = "Yu7iGKrtyeL",
  ssi_infection_type = "bRwNwkGZDnx",
  ssi_infection_present = "kMJlTTKr5VN",
  ssi_purulent_superf = "P38wa79hn0H",
  ssi_sec_bsi        = "SWwmWqVfFX4",
  ssi_organs_superf  = "vNw0rqjhgW1",
  ssi_pathogen_1     = "Au49L8nPTTv",
  ssi_pathogen_sec_1 = "HkACxREEfaT",
  bsi_org1     = "aeua6ZD9pb7",
  bsi_dev_ass  = "rzfND0l97Fl",
  bsi_no_pos_culture = "i4yQcpPDttA",
  bsi_ab_treatment   = "NjFq3pakY2I",
  bsi_finding_temperature = "kjLgZFbq5fZ",
  bsi_finding_wbc           = "si9TqVvY3ZS",
  nec_finding_imaging    = "nIqZE9xCVJ8",
  nec_finding_clinical   = "JUwWBsov9Gr",
  nec_sec_bsi  = "ntOxPtrVkNx",
  hap_dev_ass  = "bIBORtrmPPh",
  hap_sec_bsi  = "uvcHUgCtACj",
  hap_test     = "Z2GhKrAdO2c",
  end_days     = end_form_patient_days)

pass_enrolment <- function(id, te, at, status = "COMPLETED")
  list(enrollment = id, trackedEntity = te,
       enrolledAt = paste0(at, "T12:00:00.000"),
       followUp = FALSE, orgUnit = "OU_DEPT_1", status = status)

# The creation time stands at midday of the event date by default: the
# import's fetch always requests `createdAt` for the infection rank, so a
# fixture always carries it; a test that wants the creation elsewhere passes
# `created_at`.
pass_event <- function(id, stage, enrolment, te, at, dv = list(),
                       status = "COMPLETED", created_at = NULL) {
  if (is.null(created_at)) created_at <- paste0(at, "T12:00:00.000")
  list(
    event = id, programStage = stage, enrollment = enrolment,
    trackedEntity = te, occurredAt = paste0(at, "T12:00:00.000"),
    createdAt = created_at,
    followup = FALSE, orgUnit = "OU_DEPT_1", status = status,
    dataValues = dv)
}

# The admission, dated with its enrolment as the program rule keeps them at
# capture, carrying the day of life the onset rules derive the event's from;
# `type` adds the admission type — only a type-3 admission may hold a recorded
# day of life other than the first. Without it, `pass_fixtures()` completes the
# form with the type and day of life that the patient's enrolments give.
pass_admission <- function(id, enrolment, te, at, dol, type = NULL,
                           status = "COMPLETED") {
  dv <- list(list(dataElement = pass_des$adm_dol, value = as.character(dol)))
  if (!is.null(type))
    dv <- c(dv, list(list(dataElement = pass_des$adm_type,
                          value = as.character(type))))
  pass_event(id, pass_stages$adm, enrolment, te, at, dv, status = status)
}

# Every form this suite builds states the compulsory answers that rule 75 asks
# for, a denial where the form can deny; a procedure without a code is the one
# that it warns of.
#
# Every sepsis form this suite builds clears rule 59: `agent = TRUE` records
# an infectious agent of the ontology by its code, and the form without an
# agent is the clinical sepsis the definition accepts — a culture recorded
# with no positive result, antibiotic therapy initiated, two findings.
pass_bsi <- function(id, enrolment, te, at, agent = TRUE,
                     status = "COMPLETED", created_at = NULL,
                     agent_code = "42") {
  dv <- if (agent)
    list(list(dataElement = pass_des$bsi_org1, value = agent_code))
  else
    list(
      list(dataElement = pass_des$bsi_no_pos_culture, value = "true"),
      list(dataElement = pass_des$bsi_ab_treatment, value = "true"),
      list(dataElement = pass_des$bsi_finding_temperature, value = "true"),
      list(dataElement = pass_des$bsi_finding_wbc, value = "true"))
  dv <- c(dv, list(list(dataElement = pass_des$bsi_dev_ass, value = "0")))
  pass_event(id, pass_stages$bsi, enrolment, te, at, dv, status, created_at)
}

pass_end <- function(id, enrolment, te, at, days = 10L, blank = character())
  pass_event(id, pass_stages$end, enrolment, te, at, end_form_values(days, blank))

# A form with no stored value gets no row in its slot, and rule 19 judges an
# SSI only where the SSI and the procedure carry one. The SSI records its
# superficial infection type together with the criterion that makes it an SSI
# (rule 61 otherwise removes the patient for a depth no criterion confirms);
# the procedure is a clean one without an implant that revises none.
# `code` records the main ICHI code; `pass_fixtures` declares its data
# element as soon as any event carries one, so a coded form can never be
# served by metadata that drops the code. Without `code` the form is a
# codeless one.
pass_procedure <- function(id, enrolment, te, at, code = NULL) {
  dv <- list(
    list(dataElement = pass_des$pro_emergency, value = "false"),
    list(dataElement = pass_des$pro_implant, value = "false"),
    list(dataElement = pass_des$pro_revision, value = "false"),
    list(dataElement = pass_des$pro_primary_closure, value = "true"),
    list(dataElement = pass_des$pro_wound_class, value = "1"))
  if (!is.null(code))
    dv <- c(dv, list(list(dataElement = pass_des$pro_main_code,
                          value = code)))
  pass_event(id, pass_stages$pro, enrolment, te, at, dv)
}

# `sec_bsi`, `superficial_agent`, and `agent` record the SSI items beyond the
# superficial depth and its purulent criterion: the secondary-BSI follow-up
# answer, the superficial culture result, and an infectious agent in the
# form's own first slot.
pass_ssi <- function(id, enrolment, te, at, status = "COMPLETED",
                     sec_bsi = "0", superficial_agent = NULL, agent = NULL) {
  dv <- list(
    list(dataElement = pass_des$ssi_infection_type, value = "1"),
    list(dataElement = pass_des$ssi_infection_present, value = "false"),
    list(dataElement = pass_des$ssi_sec_bsi, value = as.character(sec_bsi)),
    list(dataElement = pass_des$ssi_purulent_superf, value = "true"))
  if (!is.null(superficial_agent))
    dv <- c(dv, list(list(dataElement = pass_des$ssi_organs_superf,
                          value = as.character(superficial_agent))))
  if (!is.null(agent))
    dv <- c(dv, list(list(dataElement = pass_des$ssi_pathogen_1,
                          value = as.character(agent))))
  pass_event(id, pass_stages$ssi, enrolment, te, at, dv, status = status)
}

# An SSI form recording a superficial depth no criterion confirms: rule 61,
# which is none of the eight infection rules, removes its patient for it.
pass_ssi_undefined <- function(id, enrolment, te, at)
  pass_event(id, pass_stages$ssi, enrolment, te, at,
             list(list(dataElement = pass_des$ssi_infection_type, value = "1"),
                  list(dataElement = pass_des$ssi_infection_present, value = "false"),
                  list(dataElement = pass_des$ssi_sec_bsi, value = "0")))

# The necrotizing enterocolitis and pneumonia forms this suite builds carry
# no NEC- or pneumonia-stage dates: the early-onset rules read the event and
# the stay's admission form alone. Every NEC form clears rule 60 with the
# definition by imaging and clinical findings — one of each — since rule 60
# judges a completed NEC form from the schema's finding columns and would
# otherwise remove the patient beside the rule under test; pneumonia has no
# such definition rule, so its form records no finding. The stages come with the
# metadata only where a test asks `pass_fixtures` for them.
pass_nec <- function(id, enrolment, te, at, status = "COMPLETED",
                     created_at = NULL) {
  dv <- list(
    list(dataElement = pass_des$nec_sec_bsi, value = "0"),
    list(dataElement = pass_des$nec_finding_imaging, value = "true"),
    list(dataElement = pass_des$nec_finding_clinical, value = "true"))
  pass_event(id, pass_stages$nec, enrolment, te, at, dv,
             status = status, created_at = created_at)
}

pass_hap <- function(id, enrolment, te, at)
  pass_event(id, pass_stages$hap, enrolment, te, at, list(
    list(dataElement = pass_des$hap_dev_ass, value = "0"),
    list(dataElement = pass_des$hap_sec_bsi, value = "0"),
    list(dataElement = pass_des$hap_test, value = "-1")))

# A URL-faithful tracker mock of one patient record: each tracker response
# holds only the records its request's `status` and `programStatus` filters
# select, as a DHIS2 server's does, so a test tells the wide read of the
# validation pass from a narrow one by the responses the import receives. The
# metadata carries the surveillance-end, sepsis and SSI stages and the
# eligible patients' birth weight and gestational age, so the pass runs the
# whole registry on these fixtures.
pass_fixtures <- function(enrolments, events, nec_hap = FALSE,
                          procedure_codes = FALSE) {
  # A form that carries a main code cannot be served by metadata without its
  # data element: the import's join drops an undeclared id, and the form
  # would import as codeless instead of failing. Declaring the data element
  # follows from the events, so the two cannot disagree.
  if (any(vapply(events, function(e) {
        dv <- e$dataValues
        !is.null(dv) && any(vapply(
          dv, function(d) identical(d$dataElement, pass_des$pro_main_code),
          logical(1)))
      }, logical(1))))
    procedure_codes <- TRUE
  # An admission without a type gets the one its dates give: a patient's first
  # stay begins in the delivery room, and a later one is a readmission on the day
  # of life counted from there, whatever day of life the form states.
  events <- lapply(events, function(e) {
    recorded <- vapply(e$dataValues, function(d) d$dataElement, character(1))
    if (e$programStage != pass_stages$adm || pass_des$adm_type %in% recorded)
      return(e)
    stays <- Filter(function(s) s$trackedEntity == e$trackedEntity, enrolments)
    first <- min(as.Date(vapply(stays, function(s) s$enrolledAt, character(1))))
    dol <- 1L + as.integer(as.Date(e$occurredAt) - first)
    if (dol > 1L)
      e$dataValues[[match(pass_des$adm_dol, recorded)]]$value <- as.character(dol)
    e$dataValues <- c(e$dataValues, list(list(
      dataElement = pass_des$adm_type, value = if (dol > 1L) "3" else "1")))
    e
  })
  completed <- vapply(
    Filter(function(e) identical(e$status, "COMPLETED"), enrolments),
    function(e) e$enrollment, character(1))
  # The eligibility fixture holds two patients; serve only those these
  # fixtures give enrolments, so no test fights a second patient's rule 1.
  patients_fixture <- jsonlite::fromJSON(
    read_fixture_text("tracker-trackedEntities-eligibility.json"),
    simplifyVector = FALSE)
  served_tes <- vapply(enrolments, function(e) e$trackedEntity, character(1))
  completed_tes <- vapply(
    Filter(function(e) identical(e$status, "COMPLETED"), enrolments),
    function(e) e$trackedEntity, character(1))
  served_patients <- function(req) {
    query <- httr2::url_parse(req$url)$query
    rows <- Filter(
      function(te) te$trackedEntity %in% served_tes,
      patients_fixture$trackedEntities)
    if (identical(query$programStatus, "COMPLETED"))
      rows <- Filter(function(te) te$trackedEntity %in% completed_tes, rows)
    body <- patients_fixture
    body$trackedEntities <- I(rows)
    jsonlite::toJSON(body, auto_unbox = TRUE, null = "null")
  }
  served_enrolments <- function(req) {
    query <- httr2::url_parse(req$url)$query
    rows <- enrolments
    if (identical(query$programStatus, "COMPLETED"))
      rows <- Filter(function(e) identical(e$status, "COMPLETED"), rows)
    jsonlite::toJSON(list(enrollments = rows), auto_unbox = TRUE,
                     null = "null")
  }
  served_events <- function(req) {
    query <- httr2::url_parse(req$url)$query
    rows <- events
    if (identical(query$status, "COMPLETED"))
      rows <- Filter(function(e) identical(e$status, "COMPLETED"), rows)
    if (identical(query$programStatus, "COMPLETED"))
      rows <- Filter(function(e) e$enrollment %in% completed, rows)
    # The import asks the events per chunk of enrolment uids it read first;
    # the server answers only with events of the named enrolments.
    requested <- query_values(httr2::url_build(httr2::url_parse(req$url)),
                              "enrollments")
    if (length(requested) > 0L)
      rows <- Filter(
        function(e) e$enrollment %in% as.character(requested), rows)
    jsonlite::toJSON(list(events = rows), auto_unbox = TRUE, null = "null")
  }
  list(
    me                = read_fixture_text("me-nested.json"),
    metadata          = build_metadata_response(
      "2.40.12.0", surveillance_end = TRUE, patient_eligibility = TRUE,
      reconciliation = TRUE, nec_hap = nec_hap,
      procedure_codes = procedure_codes),
    organisationUnits = read_fixture_text("orgunits-departments.json"),
    trackedEntities   = served_patients,
    enrollments       = served_enrolments,
    events            = served_events)
}

# A period import with the pass on; the eligibility filter and its rule stay
# off, as everywhere else in this file's pass tests. The switch off of the
# pass and the choice of no period are named parameters rather than elements
# of `...`, since `import_test_opts()` merges overrides with `modifyList()`,
# which keeps the first of two entries of one name: an exception list or a
# `surveillance_end_from` sent through `...` would leave the standing entry
# in force.
pass_opts <- function(include_invalid_patients = FALSE, ...,
                      surveillance_end_from = as.Date("2024-01-01"))
  import_test_opts(
    surveillance_end_from      = surveillance_end_from,
    include_invalid_patients   = include_invalid_patients, ...)

# The patient with the stay the period keeps and one earlier stay the tests
# place their base infection on; the period's own stay is the second. The
# period's infection of 01-05 derives its day of life 5, clear of rule 29,
# and stands eight days after the earlier stay's of 12-28.
two_stay_record <- function(earlier_bsi = pass_bsi(
    "EVT_B0", "ENR_0", "TE_1", "2023-12-28")) {
  list(
    enrolments = list(
      pass_enrolment("ENR_0", "TE_1", "2023-12-20"),
      pass_enrolment("ENR_1", "TE_1", "2024-01-01")),
    events = list(
      pass_admission("EVT_A0", "ENR_0", "TE_1", "2023-12-20", 1),
      earlier_bsi,
      pass_end("EVT_E0", "ENR_0", "TE_1", "2023-12-30", 11),
      pass_admission("EVT_A1", "ENR_1", "TE_1", "2024-01-01", 1),
      pass_bsi("EVT_B1", "ENR_1", "TE_1", "2024-01-05"),
      pass_end("EVT_E1", "ENR_1", "TE_1", "2024-01-10")))
}

# The records the period keeps of the fixture above once the repeat leaves:
# the earlier stay is outside the period, the repeat's patient stays.
expect_only_period_stay <- function(ds, patient_id = "PAT_1") {
  expect_equal(as.character(ds$patients$patient_id), patient_id)
  expect_equal(nrow(ds$enrollments), 1L)
  expect_equal(sum(ds$events$event_type_key == "end"), 1L)
}

test_that("import_dhis2 warns of each blank day count and keeps the patient", {
  m <- new_dhis2_mock(pass_fixtures(
    list(pass_enrolment("ENR_1", "TE_1", "2024-01-01")),
    list(
      pass_admission("EVT_A1", "ENR_1", "TE_1", "2024-01-01", 1),
      pass_end("EVT_E1", "ENR_1", "TE_1", "2024-01-10", 10,
               blank = c("pvc_days", "probiotic_days")))))
  httr2::local_mocked_responses(m$mock)

  ds <- import_dhis2(test_conn(), pass_opts())

  expect_only_period_stay(ds)
  expect_equal(ds$validationResults$rule_id, c(74L, 74L))
  expect_setequal(vapply(ds$validationResults$context, \(ctx) ctx$count, character(1)),
                  c("pvc_days", "probiotic_days"))
  per_rule <- ds$validationSummary[!is.na(ds$validationSummary$rule_id), ]
  expect_equal(per_rule$rule_id, 74L)
  expect_equal(as.character(per_rule$record_kind), "enrollments")
  # Two findings on one stay count the stay once.
  expect_equal(per_rule$n_warned, 1L)
  expect_equal(per_rule$n_removed, 0L)
})

test_that("import_dhis2 removes the patient whose completed surveillance-end form stores no value", {
  m <- new_dhis2_mock(pass_fixtures(
    list(pass_enrolment("ENR_1", "TE_1", "2024-01-01")),
    list(
      pass_admission("EVT_A1", "ENR_1", "TE_1", "2024-01-01", 1),
      pass_end("EVT_E1", "ENR_1", "TE_1", "2024-01-10", days = NULL,
               blank = c("reason", names(end_form_day_counts))))))
  httr2::local_mocked_responses(m$mock)

  ds <- import_dhis2(test_conn(), pass_opts())

  expect_equal(nrow(ds$patients), 0L)
  expect_true(18L %in% ds$validationResults$rule_id)
})

test_that("import_dhis2 judges rule 49 by an infection of a stay outside the period and removes the repeat alone", {
  record <- two_stay_record()
  m <- new_dhis2_mock(pass_fixtures(record$enrolments, record$events))
  httr2::local_mocked_responses(m$mock)

  ds <- import_dhis2(test_conn(), pass_opts())

  # Eight days after the earlier stay's infection: a repeat, and it leaves
  # with nothing else of the period's stays.
  expect_equal(sum(ds$events$event_type_key == "bsi"), 0L)
  expect_only_period_stay(ds)
  expect_equal(ds$validationResults$rule_id, 49L)
  # The finding names the record the dataset held: the earlier stay's own
  # infection, judged in the wide read, is not stored and not counted.
  expect_equal(nrow(ds$validationResults), 1L)
  per_rule <- ds$validationSummary[!is.na(ds$validationSummary$rule_id), ]
  expect_equal(per_rule$rule_id, 49L)
  expect_equal(as.character(per_rule$record_kind), "events")
  expect_equal(per_rule$n_removed, 1L)
  totals <- ds$validationSummary[is.na(ds$validationSummary$rule_id), ]
  expect_equal(as.character(totals$record_kind),
               c("patients", "enrollments", "events"))
  # The rule removed the infection, not the patient or the stay: only the
  # event row counts a removal.
  expect_equal(totals$n_removed, c(0L, 0L, 1L))
})

test_that("import_dhis2 leaves the flagged infection with its agents and keeps the patient's other stays, infections and forms", {
  record <- two_stay_record()
  # The earlier stay of this fixture stands in for a second in-period stay:
  # move its whole record into the period, one stay after the other. Both
  # BSIs record an infectious agent — infection 1, 01-05, and infection 2,
  # 01-10; infection 2 leaves as the repeat and infection 1 keeps its
  # findings, the walk still judging against its base. Overlapping stays
  # would be rule 17's finding, not this test's infection.
  record$enrolments <- list(
    pass_enrolment("ENR_0", "TE_1", "2024-01-01"),
    pass_enrolment("ENR_1", "TE_1", "2024-01-07"))
  record$events <- list(
    pass_admission("EVT_A0", "ENR_0", "TE_1", "2024-01-01", 1),
    pass_bsi("EVT_B0", "ENR_0", "TE_1", "2024-01-05", agent = TRUE),
    pass_end("EVT_E0", "ENR_0", "TE_1", "2024-01-06", 6),
    pass_admission("EVT_A1", "ENR_1", "TE_1", "2024-01-07", 1),
    pass_bsi("EVT_B1", "ENR_1", "TE_1", "2024-01-10", agent = TRUE),
    pass_end("EVT_E1", "ENR_1", "TE_1", "2024-01-16", 10))
  m <- new_dhis2_mock(pass_fixtures(record$enrolments, record$events))
  httr2::local_mocked_responses(m$mock)

  ds <- import_dhis2(test_conn(), pass_opts())

  # The repeat (01-10, five days after 01-05) leaves; the base infection and
  # everything else of both stays stays: two admissions, two ends, and
  # infection 1's infectious agent with it.
  expect_equal(sum(ds$events$event_type_key == "bsi"), 1L)
  expect_equal(
    format(ds$events$occurredAt[ds$events$event_type_key == "bsi"],
           "%Y-%m-%d"),
    "2024-01-05")
  expect_equal(nrow(ds$admissionData), 2L)
  expect_equal(nrow(ds$surveillanceEndData), 2L)
  expect_equal(nrow(ds$enrollments), 2L)
  expect_equal(nrow(ds$infectiousAgentFindings), 1L)
  expect_equal(nrow(ds$unknownPathogenNames), 0L)
  expect_equal(as.character(ds$patients$patient_id), "PAT_1")
  expect_equal(ds$validationResults$rule_id, 49L)
})

test_that("import_dhis2 counts rule 49's 14 days from the previous infection that did not itself fail, over a chain of three", {
  record <- two_stay_record()
  # One stay, one chain: A on 01-13 passes, B on 01-18 is a repeat of A, and
  # C on 01-27 is 14 days after A although nine after the failing B.
  record$enrolments <- list(pass_enrolment("ENR_1", "TE_1", "2024-01-10"))
  record$events <- list(
    pass_admission("EVT_A1", "ENR_1", "TE_1", "2024-01-10", 1),
    pass_bsi("EVT_B1", "ENR_1", "TE_1", "2024-01-13"),
    pass_bsi("EVT_B2", "ENR_1", "TE_1", "2024-01-18"),
    pass_bsi("EVT_B3", "ENR_1", "TE_1", "2024-01-27"),
    pass_end("EVT_E1", "ENR_1", "TE_1", "2024-02-05", 27))
  m <- new_dhis2_mock(pass_fixtures(record$enrolments, record$events))
  httr2::local_mocked_responses(m$mock)

  ds <- import_dhis2(test_conn(), pass_opts())

  # A failing repeat never becomes the base the next infection is judged
  # against: A and C stay, B alone leaves, and the walk keeps the patient.
  expect_equal(sum(ds$events$event_type_key == "bsi"), 2L)
  expect_equal(
    format(sort(ds$events$occurredAt[ds$events$event_type_key == "bsi"]),
           "%Y-%m-%d"),
    c("2024-01-13", "2024-01-27"))
  expect_only_period_stay(ds)
  expect_equal(ds$validationResults$rule_id, 49L)
})

test_that("import_dhis2 removes a sepsis 10 days after an early-onset one that itself leaves, and keeps the patient", {
  record <- two_stay_record()
  record$enrolments <- list(pass_enrolment("ENR_1", "TE_1", "2024-01-01"))
  record$events <- list(
    pass_admission("EVT_A1", "ENR_1", "TE_1", "2024-01-01", 1),
    # 01-03 on day of life 3: an early onset under rule 29; 01-13 ten days
    # after it: a repeat under rule 49, whose base the early onset is.
    pass_bsi("EVT_B1", "ENR_1", "TE_1", "2024-01-03"),
    pass_bsi("EVT_B2", "ENR_1", "TE_1", "2024-01-13"),
    pass_end("EVT_E1", "ENR_1", "TE_1", "2024-01-20", 20))
  m <- new_dhis2_mock(pass_fixtures(record$enrolments, record$events))
  httr2::local_mocked_responses(m$mock)

  ds <- import_dhis2(test_conn(), pass_opts())

  # Both infections leave, each with its own finding; the patient stays with
  # its admission and its surveillance end.
  expect_equal(sum(ds$events$event_type_key == "bsi"), 0L)
  expect_equal(ds$validationResults$rule_id, c(29L, 49L))
  expect_only_period_stay(ds)
})

test_that("import_dhis2 judges an SSI by a procedure of an earlier stay and removes only an SSI outside every window", {
  # PAT_1's SSI of 04-01 stands 113 days after its December procedure,
  # outside either follow-up window rule 19 grants, the 30-day one and the
  # 90-day one an implant opens; PAT_2's of 01-02 lies 23 days after its
  # own, inside the 30-day window its earlier stay's procedure opens.
  fx <- pass_fixtures(
    list(
      pass_enrolment("ENR_0", "TE_1", "2023-12-01"),
      pass_enrolment("ENR_1", "TE_1", "2024-01-01"),
      pass_enrolment("ENR_2", "TE_2", "2023-12-01"),
      pass_enrolment("ENR_3", "TE_2", "2024-01-01")),
    list(
      pass_admission("EVT_A0", "ENR_0", "TE_1", "2023-12-01", 1),
      pass_procedure("EVT_P0", "ENR_0", "TE_1", "2023-12-10",
                     code = "PAM.MK.AA"),
      pass_end("EVT_E0", "ENR_0", "TE_1", "2023-12-20", 20),
      pass_admission("EVT_A1", "ENR_1", "TE_1", "2024-01-01", 1),
      pass_ssi("EVT_S1", "ENR_1", "TE_1", "2024-04-01"),
      pass_end("EVT_E1", "ENR_1", "TE_1", "2024-04-05", 96),
      pass_admission("EVT_A2", "ENR_2", "TE_2", "2023-12-01", 1),
      pass_procedure("EVT_P2", "ENR_2", "TE_2", "2023-12-10",
                     code = "PAM.MK.AA"),
      pass_end("EVT_E2", "ENR_2", "TE_2", "2023-12-20", 20),
      pass_admission("EVT_A3", "ENR_3", "TE_2", "2024-01-01", 1),
      pass_ssi("EVT_S3", "ENR_3", "TE_2", "2024-01-02"),
      pass_end("EVT_E3", "ENR_3", "TE_2", "2024-01-10")))
  m <- new_dhis2_mock(fx)
  httr2::local_mocked_responses(m$mock)

  ds <- import_dhis2(test_conn(), pass_opts())

  # The wide read judges both SSIs against the coded December procedures of
  # the earlier stays: PAT_2's is covered and stays, PAT_1's leaves alone,
  # its patient and stays kept.
  expect_setequal(as.character(ds$patients$patient_id), c("PAT_1", "PAT_2"))
  expect_equal(ds$validationResults$rule_id, 19L)
  expect_equal(nrow(ds$validationResults), 1L)
  expect_equal(sum(ds$events$event_type_key == "ssi"), 1L)
  expect_equal(nrow(ds$ssiData), 1L)
  expect_equal(
    format(ds$events$occurredAt[ds$events$event_type_key == "ssi"],
           "%Y-%m-%d"),
    "2024-01-02")
})

test_that("import_dhis2's pass judges warnings 70 and 72 over every stay", {
  # The attribution reads the patient's other stays, and so must the
  # warnings that report what it cannot settle. PAT_1: the puncture of
  # 01-15 holds the SSI of 01-20 in its naive window, but the coded
  # procedure of 12-22 holds it in a real window over the earlier stay —
  # warning 72 belongs to neither read. PAT_2: the December procedure and
  # the one of 01-15 both hold the SSI of 01-20; the most recent takes it
  # and rule 70 names the earlier holder, which only the wide read sees.
  fx <- pass_fixtures(
    list(
      pass_enrolment("ENR_0", "TE_1", "2023-12-01"),
      pass_enrolment("ENR_1", "TE_1", "2024-01-01"),
      pass_enrolment("ENR_2", "TE_2", "2023-12-01"),
      pass_enrolment("ENR_3", "TE_2", "2024-01-01")),
    list(
      pass_admission("EVT_A0", "ENR_0", "TE_1", "2023-12-01", 1),
      pass_procedure("EVT_P0", "ENR_0", "TE_1", "2023-12-22",
                     code = "PAM.MK.AA"),
      pass_end("EVT_E0", "ENR_0", "TE_1", "2023-12-30", 30),
      pass_admission("EVT_A1", "ENR_1", "TE_1", "2024-01-01", 1),
      pass_procedure("EVT_P1", "ENR_1", "TE_1", "2024-01-15",
                     code = "KMA.JB.AE"),
      pass_ssi("EVT_S1", "ENR_1", "TE_1", "2024-01-20"),
      pass_end("EVT_E1", "ENR_1", "TE_1", "2024-01-25", 25),
      pass_admission("EVT_A2", "ENR_2", "TE_2", "2023-12-01", 1),
      pass_procedure("EVT_P2", "ENR_2", "TE_2", "2023-12-27",
                     code = "PAM.MK.AA"),
      pass_end("EVT_E2", "ENR_2", "TE_2", "2023-12-31", 31),
      pass_admission("EVT_A3", "ENR_3", "TE_2", "2024-01-01", 1),
      pass_procedure("EVT_P3", "ENR_3", "TE_2", "2024-01-15",
                     code = "PAM.MK.AA"),
      pass_ssi("EVT_S3", "ENR_3", "TE_2", "2024-01-20"),
      pass_end("EVT_E3", "ENR_3", "TE_2", "2024-01-25", 25)))
  m <- new_dhis2_mock(fx)
  httr2::local_mocked_responses(m$mock)

  ds <- import_dhis2(test_conn(), pass_opts())

  # The warnings remove nothing: both SSIs stand in the returned dataset
  # and the findings are no errors — the puncture's warning 69 and the one
  # warning 70 beside it.
  expect_equal(sum(ds$events$event_type_key == "ssi"), 2L)
  expect_setequal(ds$validationResults$rule_id, c(69L, 70L))
  expect_false(72L %in% ds$validationResults$rule_id)
  expect_equal(sum(ds$validationResults$rule_id == 70L), 1L)
  expect_false(71L %in% ds$validationResults$rule_id)
})

test_that("import_dhis2's pass makes warning 71 name two procedures of an earlier stay the period dropped", {
  # The two procedures of 12-27 hold the SSI of the period's stay together,
  # 24 days on, so the most recent holder date is theirs and warning 71
  # names both: the narrow pass never sees them and would answer rule 19's
  # error, which removes the SSI, instead.
  fx <- pass_fixtures(
    list(
      pass_enrolment("ENR_0", "TE_1", "2023-12-01"),
      pass_enrolment("ENR_1", "TE_1", "2024-01-01")),
    list(
      pass_admission("EVT_A0", "ENR_0", "TE_1", "2023-12-01", 1),
      pass_procedure("EVT_P1", "ENR_0", "TE_1", "2023-12-27",
                     code = "PAM.MK.AA"),
      pass_procedure("EVT_P2", "ENR_0", "TE_1", "2023-12-27",
                     code = "KBF.LI.AA"),
      pass_end("EVT_E0", "ENR_0", "TE_1", "2023-12-31", 31),
      pass_admission("EVT_A1", "ENR_1", "TE_1", "2024-01-01", 1),
      pass_ssi("EVT_S1", "ENR_1", "TE_1", "2024-01-20"),
      pass_end("EVT_E1", "ENR_1", "TE_1", "2024-01-25", 25)))
  m <- new_dhis2_mock(fx)
  httr2::local_mocked_responses(m$mock)

  ds <- import_dhis2(test_conn(), pass_opts())

  # The warning removes nothing: the SSI stands with its stay, no procedure
  # of 12-27 returns, and the finding's context names both of them — a pair
  # only the wide read could see.
  expect_only_period_stay(ds)
  expect_equal(sum(ds$events$event_type_key == "ssi"), 1L)
  expect_equal(sum(ds$events$event_type_key == "pro"), 0L)
  expect_equal(ds$validationResults$rule_id, 71L)
  context <- ds$validationResults$context[[1L]]
  expect_equal(nrow(context), 2L)
  expect_setequal(as.character(context$procedure_code),
                  c("PAM.MK.AA", "KBF.LI.AA"))
})

test_that("an edition's recount counts a finding only the wide pass answers", {
  # The wide read alone answers this record's only finding: the two
  # procedures of 12-27 hold the SSI of the period's stay together, 24 days
  # on, and warning 71 names both — the narrow pass, which never sees those
  # procedures, would answer rule 19 instead. The kept content must hold
  # this finding's infant all the same: the recount of the class the 1200 g
  # infant stands in counts its warning, the recount of a class outside it
  # does not. A kept-content build that read the narrow findings alone
  # loses the in-class count, the assertion that tells the two builds
  # apart: the outside class holds no patient to count and states 0
  # either way.
  fx <- pass_fixtures(
    list(
      pass_enrolment("ENR_0", "TE_1", "2023-12-01"),
      pass_enrolment("ENR_1", "TE_1", "2024-01-01")),
    list(
      pass_admission("EVT_A0", "ENR_0", "TE_1", "2023-12-01", 1),
      pass_procedure("EVT_P1", "ENR_0", "TE_1", "2023-12-27",
                     code = "PAM.MK.AA"),
      pass_procedure("EVT_P2", "ENR_0", "TE_1", "2023-12-27",
                     code = "KBF.LI.AA"),
      pass_end("EVT_E0", "ENR_0", "TE_1", "2023-12-31", 31),
      pass_admission("EVT_A1", "ENR_1", "TE_1", "2024-01-01", 1),
      pass_ssi("EVT_S1", "ENR_1", "TE_1", "2024-01-20"),
      pass_end("EVT_E1", "ENR_1", "TE_1", "2024-01-25", 25)))
  m <- new_dhis2_mock(fx)
  httr2::local_mocked_responses(m$mock)
  ds <- import_dhis2(test_conn(), pass_opts(
    patient_columns = c("id", "birth_weight", "gestational_age")))
  expect_equal(ds$validationResults$rule_id, 71L)

  in_class <- neoipcr:::.narrow_edition_import(
    ds, list(birth_weight_from = 1000L, birth_weight_to = 1499L))
  # `which()`, not the mask: the totals rows' `rule_id` is `NA`, and a
  # logical `NA` in a row mask selects a row of `NA`s.
  expect_equal(in_class$validationSummary$n_warned[
    which(in_class$validationSummary$rule_id == 71L)], 1L)
  out_class <- neoipcr:::.narrow_edition_import(
    ds, list(birth_weight_from = 1500L, birth_weight_to = 1999L))
  expect_false(71L %in% out_class$validationSummary$rule_id)
  expect_equal(sum(out_class$validationSummary$n_warned), 0L)
})

# ---------------------------------------------------------------------------
# The stored SSI attribution — the import stores the attribution of the wide
# read as a slot, so an SSI a readmission outside the period records still
# counts with the procedure it is attributed to, in that procedure's period
# and department. The slot holds the period's whole SSI set: every SSI the
# attribution places on a procedure the dataset keeps, the period's own
# SSIs among them, each row marked `from_other_period` where its own form
# stands on a stay the dataset does not hold.
# ---------------------------------------------------------------------------

# One patient: a stay of the period carrying a coded procedure and a
# superficial SSI, and a readmission the period drops carrying a second SSI
# still inside the procedure's follow-up window. The two SSIs stand sixteen
# days apart, clear of the fourteen-day repeat rule, and the readmission
# starts the day the first stay's surveillance ends, so the whole record
# stands a complete read too, which imports the two stays as they are.
readmission_slot_record <- function(readmission_ssi_at = "2024-01-28",
                                    undefined = FALSE,
                                    sec_bsi = "0", superficial_agent = NULL,
                                    agent = NULL, sec_agent = NULL) {
  readmission_form <- if (undefined)
    pass_ssi_undefined("EVT_S1", "ENR_1", "TE_1", readmission_ssi_at)
    else
      pass_ssi("EVT_S1", "ENR_1", "TE_1", readmission_ssi_at,
               sec_bsi = sec_bsi, superficial_agent = superficial_agent, agent = agent)
  if (!is.null(sec_agent))
    readmission_form$dataValues <- c(
      readmission_form$dataValues,
      list(list(dataElement = pass_des$ssi_pathogen_sec_1,
                value = as.character(sec_agent))))
  list(
    enrolments = list(
      pass_enrolment("ENR_0", "TE_1", "2024-01-01"),
      pass_enrolment("ENR_1", "TE_1", "2024-01-21")),
    events = list(
      pass_admission("EVT_A0", "ENR_0", "TE_1", "2024-01-01", 1),
      pass_procedure("EVT_P0", "ENR_0", "TE_1", "2024-01-05",
                     code = "PAM.MK.AA"),
      pass_ssi("EVT_S0", "ENR_0", "TE_1", "2024-01-12"),
      pass_end("EVT_E0", "ENR_0", "TE_1", "2024-01-20", 20),
      pass_admission("EVT_A1", "ENR_1", "TE_1", "2024-01-21", 1),
      readmission_form,
      pass_end("EVT_E1", "ENR_1", "TE_1", "2024-02-05", 16)))
}

slot_opts <- function(...)
  pass_opts(surveillance_end_to = as.Date("2024-01-31"), ...)

test_that("import_dhis2 leaves the period's own procedure cells in the dataset, not the wide read's", {
  # A stay the period drops carries a surgical procedure. The wide read, taken
  # before the period narrows the dataset, sees that procedure; the returned
  # dataset holds only the period's stay and its one procedure. The wide read
  # shares the returned dataset's cache environment, so its procedure cells must
  # not reach it — were they to, the SSI rate table would count the dropped
  # stay's procedure among the denominator.
  record <- list(
    enrolments = list(
      pass_enrolment("ENR_0", "TE_1", "2024-01-01"),
      pass_enrolment("ENR_1", "TE_1", "2024-02-10")),
    events = list(
      pass_admission("EVT_A0", "ENR_0", "TE_1", "2024-01-01", 1),
      pass_procedure("EVT_P0", "ENR_0", "TE_1", "2024-01-05", code = "PAM.MK.AA"),
      pass_ssi("EVT_S0", "ENR_0", "TE_1", "2024-01-12"),
      pass_end("EVT_E0", "ENR_0", "TE_1", "2024-01-20", 20),
      pass_admission("EVT_A1", "ENR_1", "TE_1", "2024-02-10", 1),
      pass_procedure("EVT_P1", "ENR_1", "TE_1", "2024-02-15", code = "PAM.MK.AA"),
      pass_end("EVT_E1", "ENR_1", "TE_1", "2024-02-25", 15)))
  m <- new_dhis2_mock(pass_fixtures(record$enrolments, record$events))
  httr2::local_mocked_responses(m$mock)
  ds <- import_dhis2(test_conn(), slot_opts())

  expect_only_period_stay(ds)
  expect_equal(sum(ds$events$event_type_key == "pro"), 1L)

  # The default cache holds the period's one procedure, not the wide read's two;
  # a fresh cache agrees.
  tbl <- get_ssi_rate_table(ds)
  expect_equal(tbl$n_procedures[tbl$row_kind == "overall"], 1L)
  tbl_fresh <- get_ssi_rate_table(ds, use_cache = FALSE)
  expect_equal(tbl_fresh$n_procedures[tbl_fresh$row_kind == "overall"], 1L)
})

test_that("the slot flags a carried SSI that repeats the period's own infection within fourteen days", {
  # The period's own SSI of 01-12 and a carried SSI on the dropped readmission
  # twelve days later, at 01-24, stand within the fourteen days rule 49 takes a
  # repeat infection by. The stored carried row carries rule 49 among its
  # flagged rules. This pins that verdict on the row the wide SSI-form run writes;
  # the carried form's own narrow-rule errors are the merge's concern, tested on
  # `.ssi_slot_flags()` directly.
  record <- readmission_slot_record(readmission_ssi_at = "2024-01-24")
  m <- new_dhis2_mock(pass_fixtures(record$enrolments, record$events))
  httr2::local_mocked_responses(m$mock)
  ds <- import_dhis2(test_conn(), slot_opts())

  expect_only_period_stay(ds)
  carried <- ds$ssiAttribution[ds$ssiAttribution$from_other_period, ]
  expect_equal(nrow(carried), 1L)
  expect_true(49L %in% carried$flagged_rule_ids[[1L]])
})

test_that("import_dhis2 carries a rule-55 SSI of a dropped readmission into no SSI figure", {
  # A readmission outside the period answers the secondary-BSI item Yes and
  # records no secondary infectious agent: rule 55 flags its form. Rule 55 takes
  # the patient, so a readmission the period keeps loses the whole record to it,
  # and the pass that judges a carried stay holds the readmission to the same
  # rule: it removes the readmission's patient in its own copy, so the SSI is
  # never carried and enters no figure. The period's own SSI of 01-12, which was
  # followed up without a secondary BSI, stands untouched.
  record <- readmission_slot_record(sec_bsi = "1")
  m <- new_dhis2_mock(pass_fixtures(record$enrolments, record$events))
  httr2::local_mocked_responses(m$mock)
  ds <- import_dhis2(test_conn(), slot_opts())

  expect_only_period_stay(ds)
  # The readmission loses its patient in the carried stay's pass, so no row of the
  # slot is carried: only the period's own SSI of 01-12 stands, unflagged.
  slot <- ds$ssiAttribution[order(ds$ssiAttribution$occurredAt), ]
  expect_equal(nrow(slot), 1L)
  expect_false(any(slot$from_other_period))
  expect_equal(slot$occurredAt, as.Date("2024-01-12"))
  expect_equal(lengths(slot$flagged_rule_ids), 0L)

  # None of the three SSI figures counts a carried SSI that is never carried: the
  # rate, the infection counts, and the secondary-BSI counts each hold only the
  # in-period SSI of 01-12, whose follow-up answers No. The carried Yes counts
  # nowhere, the record that carried it never arriving.
  tbl <- get_ssi_rate_table(ds, use_cache = FALSE)
  expect_equal(tbl$n_ssi[tbl$row_kind == "overall"], 1L)
  by_type <- get_infection_counts(ds, group_cols = "event_type_key",
                                  use_cache = FALSE)
  expect_equal(by_type$n[by_type$event_type_key == "ssi"], 1L)
  sec <- get_secondary_bsi_rates(ds, use_cache = FALSE)
  expect_equal(sec$total_n[sec$event_type_key == "ssi"], 1L)
  expect_equal(sec$followup_n[sec$event_type_key == "ssi"], 1L)
  expect_equal(sec$n[sec$event_type_key == "ssi"], 0L)
})

test_that("import_dhis2 carries an unknown-agent SSI of a dropped readmission into no SSI figure", {
  # A readmission outside the period records its SSI with the unknown agent
  # (concept key 0): rule 20 flags that finding. Rule 20 takes the patient, so a
  # readmission the period keeps loses the record to it, and the pass that judges a
  # carried stay holds the readmission to the same rule — removing its patient in
  # its own copy, so the SSI is never carried. The form is otherwise a valid SSI,
  # but the patient-removing rule, not the flag, is what drops it. The period's own
  # SSI of 01-12, which names no agent, stands.
  record <- readmission_slot_record(agent = 0)
  m <- new_dhis2_mock(pass_fixtures(record$enrolments, record$events))
  httr2::local_mocked_responses(m$mock)
  ds <- import_dhis2(test_conn(), slot_opts())

  expect_only_period_stay(ds)
  # No row of the slot is carried; only the period's own SSI of 01-12 stands.
  slot <- ds$ssiAttribution[order(ds$ssiAttribution$occurredAt), ]
  expect_equal(nrow(slot), 1L)
  expect_false(any(slot$from_other_period))
  expect_equal(slot$occurredAt, as.Date("2024-01-12"))

  # The unknown-agent SSI never arrives to count, so the rate, the infection
  # counts, and the secondary-BSI denominator hold only the in-period SSI of 01-12.
  tbl <- get_ssi_rate_table(ds, use_cache = FALSE)
  expect_equal(tbl$n_ssi[tbl$row_kind == "overall"], 1L)
  by_type <- get_infection_counts(ds, group_cols = "event_type_key",
                                  use_cache = FALSE)
  expect_equal(by_type$n[by_type$event_type_key == "ssi"], 1L)
  sec <- get_secondary_bsi_rates(ds, use_cache = FALSE)
  expect_equal(sec$total_n[sec$event_type_key == "ssi"], 1L)
})

test_that("import_dhis2 loses a carried SSI whose dropped stay a patient-removing SSI form removes", {
  # A dropped readmission carries a clean SSI of 01-28 and, at 02-01, a second
  # superficial form no criterion confirms (rule 61, which takes the patient). The
  # rule-61 form stands inside the procedure's window and inside the readmission, so
  # it is a carry candidate, and the pass that judges a carried stay holds the
  # readmission to the rule an in-period stay answers for: rule 61 removes its
  # patient in that pass, and the clean SSI of 01-28 leaves with it, uncounted. A
  # second form four days behind the first also draws the rule-49 repeat; 61 is what
  # drops the patient. The period's own SSI of 01-12 stands.
  record <- readmission_slot_record()
  record$events <- c(record$events, list(
    pass_ssi_undefined("EVT_S2", "ENR_1", "TE_1", "2024-02-01")))
  m <- new_dhis2_mock(pass_fixtures(record$enrolments, record$events))
  httr2::local_mocked_responses(m$mock)
  ds <- import_dhis2(test_conn(), slot_opts())

  expect_only_period_stay(ds)
  # Neither of the readmission's forms is carried: only the period's own SSI of
  # 01-12 stands, and the rate counts it alone.
  slot <- ds$ssiAttribution
  expect_false(any(slot$from_other_period))
  expect_equal(slot$occurredAt, as.Date("2024-01-12"))
  tbl <- get_ssi_rate_table(ds, use_cache = FALSE)
  expect_equal(tbl$n_ssi[tbl$row_kind == "overall"], 1L)
})

test_that("import_dhis2 keeps one dropped stay's clean carried SSI clear of another dropped stay's patient-removing defect", {
  # A readmission of 01-21 carries a clean SSI of 01-28. A third dropped stay of the
  # same patient, unrelated to that SSI, carries its own SSI the window holds to
  # nothing (rule 19, so it never enters a figure) and an end form whose patient days
  # disagree with its dates (rule 18, which takes the patient). Each carried stay is
  # judged against the period stays plus that one carried stay alone, so a carried
  # stay's defect reaches no other carried stay — unlike two in-period stays of one
  # patient, where a patient-removing rule takes them together. The first readmission's clean
  # SSI is therefore carried and counted, and the third stay contributes none of its
  # own. The period's SSI of 01-12 and the first readmission's of 01-28 are the two.
  record <- readmission_slot_record()
  record$enrolments <- c(record$enrolments, list(
    pass_enrolment("ENR_2", "TE_1", "2024-02-01")))
  record$events <- c(record$events, list(
    pass_admission("EVT_A2", "ENR_2", "TE_1", "2024-02-01", 1),
    pass_ssi("EVT_S2", "ENR_2", "TE_1", "2024-02-05"),
    pass_end("EVT_E2", "ENR_2", "TE_1", "2024-02-10", 99)))
  m <- new_dhis2_mock(pass_fixtures(record$enrolments, record$events))
  httr2::local_mocked_responses(m$mock)
  ds <- import_dhis2(test_conn(), slot_opts())

  expect_only_period_stay(ds)
  # The first readmission's clean SSI survives its stay's pass untouched by the
  # third stay's rule-18 defect; the third stay's own SSI (rule 19) never counts.
  expect_equal(sum(ds$ssiAttribution$from_other_period), 1L)
  tbl <- get_ssi_rate_table(ds, use_cache = FALSE)
  expect_equal(tbl$n_ssi[tbl$row_kind == "overall"], 2L)
})

test_that("import_dhis2 counts an in-period SSI attributed to a procedure of a stay the pass would not keep", {
  # The SSI of the stay the period keeps falls in the follow-up window of a
  # surgical procedure on a stay the period drops, so the wide read attributes it
  # outside the period and the importing period's event-based readers would leave
  # its own event out. But that outside stay's end form records patient days that
  # disagree with its dates (rule 18, which takes the patient), so it would not
  # stand as a stay of the period. `attributed_outside_period` stands only on a
  # procedure that would stand as a stay of the period — it does not here — so the
  # SSI counts with its own stay, the mirror of a carried SSI on an ineligible stay.
  record <- list(
    enrolments = list(
      pass_enrolment("ENR_0", "TE_1", "2024-01-01"),
      pass_enrolment("ENR_1", "TE_1", "2023-12-01")),
    events = list(
      pass_admission("EVT_A0", "ENR_0", "TE_1", "2024-01-01", 1),
      pass_ssi("EVT_S0", "ENR_0", "TE_1", "2024-01-12"),
      pass_end("EVT_E0", "ENR_0", "TE_1", "2024-01-20", 20),
      pass_admission("EVT_A1", "ENR_1", "TE_1", "2023-12-01", 1),
      pass_procedure("EVT_P1", "ENR_1", "TE_1", "2023-12-20", code = "PAM.MK.AA"),
      pass_end("EVT_E1", "ENR_1", "TE_1", "2023-12-28", 99)))
  m <- new_dhis2_mock(pass_fixtures(record$enrolments, record$events))
  httr2::local_mocked_responses(m$mock)
  ds <- import_dhis2(test_conn(), slot_opts())

  expect_only_period_stay(ds)
  # The outside stay would not survive, so the flag is false and the event-based
  # infection count holds the in-period SSI with its own stay.
  expect_false(any(ds$ssiAttribution$attributed_outside_period))
  counts <- get_infection_counts(
    ds, group_cols = "event_type_key", use_cache = FALSE)
  expect_equal(counts$n[counts$event_type_key == "ssi"], 1L)
})

test_that("import_dhis2 loses the patient of a rule-55 SSI whose stay the period keeps", {
  # The same record read over a period that keeps both stays: rule 55's finding
  # comes from the narrow pass, which removes the patient, so the patient is lost
  # whether or not the wide attribution ran.
  record <- readmission_slot_record(sec_bsi = "1")
  m <- new_dhis2_mock(pass_fixtures(record$enrolments, record$events))
  httr2::local_mocked_responses(m$mock)
  opts <- pass_opts(surveillance_end_to = as.Date("2024-02-28"))
  ds <- import_dhis2(test_conn(), opts)

  # The whole record leaves with the patient.
  expect_equal(nrow(ds$patients), 0L)
})

test_that("import_dhis2 stores the SSI set with the SSI a readmission outside the period records", {
  record <- readmission_slot_record()
  m <- new_dhis2_mock(pass_fixtures(record$enrolments, record$events))
  httr2::local_mocked_responses(m$mock)

  ds <- import_dhis2(test_conn(), slot_opts())

  # The readmission leaves the dataset with its SSI form; the attribution the
  # wide read made of that SSI stays as a slot row beside the period's own
  # SSI, both attributed to the procedure of 01-05. The rows stand in the
  # attribution's event-key order, and the import assigns those keys at
  # random, so the tests below read the rows by date, not by place.
  expect_only_period_stay(ds)
  expect_equal(sum(ds$events$event_type_key == "ssi"), 1L)
  pro_key <- ds$events$event_key[ds$events$event_type_key == "pro"]
  slot <- ds$ssiAttribution[order(ds$ssiAttribution$occurredAt), ]
  expect_equal(nrow(slot), 2L)
  expect_equal(format(slot$occurredAt, "%Y-%m-%d"),
               c("2024-01-12", "2024-01-28"))
  expect_equal(slot$from_other_period, c(FALSE, TRUE))
  expect_equal(slot$attributed_key, rep(pro_key, 2L))
  expect_equal(slot$eligible, c(TRUE, TRUE))
  expect_equal(lengths(slot$flagged_rule_ids), c(0L, 0L))
  # The slot's rows come from the attribution, so they carry the form
  # fields and the verdicts the tables decide with: the SSI of the
  # readmission keeps its depth and its case-definition pass.
  expect_equal(as.character(slot$infection_type), c("1", "1"))
  # The wide read's shared verdict and the patient's death date are stored on the
  # rows, so a later narrowing cannot re-derive them differently. Both SSIs ride
  # the one procedure's group and stratum; this fixture's patient never died, so
  # no date.
  expect_identical(as.character(slot$shared_group),
                   rep("inguinal_umbilical_hernia_repair", 2L))
  expect_identical(as.character(slot$shared_stratum), rep("clean", 2L))
  expect_s3_class(slot$patient_death_date, "Date")
  expect_true(all(is.na(slot$patient_death_date)))
  # Nothing else moved: the validation report is what it was without the
  # slot — the dropped SSI form is still no finding's subject.
  expect_equal(nrow(ds$validationResults), 0L)
})

test_that("import_dhis2's stored attribution places the readmission's SSI in its procedure's cell", {
  record <- readmission_slot_record()
  m <- new_dhis2_mock(pass_fixtures(record$enrolments, record$events))
  httr2::local_mocked_responses(m$mock)
  ds <- import_dhis2(test_conn(), slot_opts())

  num <- neoipcr:::.ssi_numerator_cells(ds, use_cache = FALSE)
  expect_equal(nrow(num), 2L)
  expect_equal(unique(num$department_key), 1L)
  expect_identical(
    as.character(unique(num$shared_group)),
    "inguinal_umbilical_hernia_repair")

  # The same record whole, both stays inside the period, counts the same two
  # SSIs: the narrowed dataset and the whole one cannot disagree.
  record2 <- readmission_slot_record()
  m2 <- new_dhis2_mock(pass_fixtures(record2$enrolments, record2$events))
  httr2::local_mocked_responses(m2$mock)
  whole <- import_dhis2(test_conn(), pass_opts())
  num_whole <- neoipcr:::.ssi_numerator_cells(whole, use_cache = FALSE)
  expect_equal(nrow(num_whole), 2L)
  expect_equal(sort(num$department_key), sort(num_whole$department_key))
})

test_that("import_dhis2's SSI figures count the readmission's SSI with the period's own", {
  record <- readmission_slot_record(
    sec_bsi = "1", superficial_agent = "1", agent = "42", sec_agent = "42")
  m <- new_dhis2_mock(pass_fixtures(record$enrolments, record$events))
  httr2::local_mocked_responses(m$mock)
  ds <- import_dhis2(test_conn(), slot_opts())

  # The infection counts, the secondary-BSI answers, and the way the
  # infectious-agent tables read an SSI form all hold both SSIs.
  counts <- neoipcr:::get_infection_counts(
    ds, group_cols = "event_type_key", use_cache = FALSE)
  expect_equal(counts$n[counts$event_type_key == "ssi"], 2L)

  sec <- neoipcr:::get_secondary_bsi_rates(ds, use_cache = FALSE)
  expect_equal(sec$total_n[sec$event_type_key == "ssi"], 2L)
  expect_equal(sec$followup_n[sec$event_type_key == "ssi"], 2L)
  expect_equal(sec$n[sec$event_type_key == "ssi"], 1L)

  recording <- neoipcr:::.infectious_agent_recording(ds)
  expect_equal(nrow(recording), 2L)
  carried <- ds$ssiAttribution$event_key[ds$ssiAttribution$from_other_period]
  expect_true(recording$primary_counts[recording$event_key == carried])
  expect_true(recording$secondary_counts[recording$event_key == carried])
  expect_true(recording$tested[recording$event_key == carried])
  expect_true(recording$positive[recording$event_key == carried])
})

test_that("import_dhis2 stores the infectious-agent codes of a readmission's SSI with their slot sides", {
  # The readmission's SSI names code 42 in its own slot and Escherichia
  # coli (1807) in its secondary-BSI slot. Its findings leave with its
  # stay, so the slot row is the dataset's only trace of these codes.
  record <- readmission_slot_record(sec_bsi = "1", superficial_agent = "1",
                                    agent = "42", sec_agent = "1807")
  m <- new_dhis2_mock(pass_fixtures(record$enrolments, record$events))
  httr2::local_mocked_responses(m$mock)
  ds <- import_dhis2(test_conn(), slot_opts())

  slot <- ds$ssiAttribution[order(ds$ssiAttribution$occurredAt), ]
  # The period's own SSI names no agent; the readmission's names the two,
  # each kept with the side it stood in. Their order within the row is the
  # findings' own and of no consequence to the readers, so the pairs are
  # what stands asserted, keyed by code.
  expect_equal(slot$named_agent_keys[[1L]], integer(0))
  expect_equal(slot$named_agent_secondary[[1L]], logical(0))
  pairs <- data.frame(
    pathogen_key = slot$named_agent_keys[[2L]],
    secondary_bsi = slot$named_agent_secondary[[2L]])
  pairs <- pairs[order(pairs$pathogen_key), ]
  rownames(pairs) <- NULL
  expect_equal(pairs, data.frame(pathogen_key = c(42L, 1807L),
                                 secondary_bsi = c(FALSE, TRUE)))
  expect_false(any(ds$infectiousAgentFindings$event_key %in%
                     slot$event_key[[2L]]))
})

test_that("the infectious-agent tables count a readmission's SSI with the agent its slot stores", {
  # The readmission's SSI names one agent in its own slot and denies a secondary
  # BSI: a valid carried SSI, read by both per-agent tables.
  record <- readmission_slot_record(superficial_agent = "1", agent = "1807")
  m <- new_dhis2_mock(pass_fixtures(record$enrolments, record$events))
  httr2::local_mocked_responses(m$mock)
  ds <- import_dhis2(test_conn(), slot_opts())

  carried <- ds$ssiAttribution$event_key[ds$ssiAttribution$from_other_period]
  closure <- neoipcr:::internal_infectious_agent_closure
  path <- closure$node_id[closure$version == "ontology" &
                          closure$input_id == 1807L]
  r <- neoipcr:::get_infectious_agent_detection_rates(
    ds, rows = "ontology", use_cache = FALSE)
  own <- r$rows[r$rows$node_id %in% path, ]
  expect_equal(nrow(own), length(path))
  expect_equal(own$n, rep(1L, length(path)))

  d <- neoipcr:::get_infectious_agent_detections(ds, use_cache = FALSE)
  expect_equal(d$concept_key[d$event_key == carried], 1807L)
  expect_equal(d$department_key[d$event_key == carried], 1L)
  expect_false(d$tested_3gcr[d$event_key == carried])
})

# A carried SSI that answers the secondary-BSI item Yes and names a SECONDARY
# infectious agent beside its own-slot agent, provisioned apart from the
# one-agent record above so the secondary path has its own fixture. Its form
# passes rule 55 (a secondary infectious agent is present); the readmission lies outside
# the period, so the stored slot row is the only trace of these codes.
carried_secondary_agent_slot_record <- function() {
  ssi_form <- pass_ssi("EVT_S1", "ENR_1", "TE_1", "2024-01-28",
                       sec_bsi = "1", superficial_agent = "1", agent = "42")
  ssi_form$dataValues <- c(
    ssi_form$dataValues,
    list(list(dataElement = pass_des$ssi_pathogen_sec_1, value = "1807")))
  list(
    enrolments = list(
      pass_enrolment("ENR_0", "TE_1", "2024-01-01"),
      pass_enrolment("ENR_1", "TE_1", "2024-01-21")),
    events = list(
      pass_admission("EVT_A0", "ENR_0", "TE_1", "2024-01-01", 1),
      pass_procedure("EVT_P0", "ENR_0", "TE_1", "2024-01-05",
                     code = "PAM.MK.AA"),
      pass_ssi("EVT_S0", "ENR_0", "TE_1", "2024-01-12"),
      pass_end("EVT_E0", "ENR_0", "TE_1", "2024-01-20", 20),
      pass_admission("EVT_A1", "ENR_1", "TE_1", "2024-01-21", 1),
      ssi_form,
      pass_end("EVT_E1", "ENR_1", "TE_1", "2024-02-05", 16)))
}

test_that("the infectious-agent tables count a carried SSI's secondary-BSI agent from its slot", {
  # The readmission's SSI names code 42 in its own slot and code 1807
  # (Escherichia coli) in its secondary-BSI slot. Both per-agent tables must
  # read the secondary agent from the slot, not only the own-slot agent.
  record <- carried_secondary_agent_slot_record()
  m <- new_dhis2_mock(pass_fixtures(record$enrolments, record$events))
  httr2::local_mocked_responses(m$mock)
  ds <- import_dhis2(test_conn(), slot_opts())

  carried <- ds$ssiAttribution$event_key[ds$ssiAttribution$from_other_period]
  expect_equal(length(carried), 1L)
  rec <- neoipcr:::.infectious_agent_recording(ds)
  expect_true(rec$secondary_counts[rec$event_key == carried])

  d <- neoipcr:::get_infectious_agent_detections(ds, use_cache = FALSE)
  expect_setequal(d$concept_key[d$event_key == carried], c(42L, 1807L))

  closure <- neoipcr:::internal_infectious_agent_closure
  r <- neoipcr:::get_infectious_agent_detection_rates(
    ds, rows = "ontology", use_cache = FALSE)
  path <- closure$node_id[closure$version == "ontology" &
                          closure$input_id == 1807L]
  own <- r$rows[r$rows$node_id %in% path, ]
  expect_equal(nrow(own), length(path))
  expect_equal(own$n, rep(1L, length(path)))
})

test_that("import_dhis2 leaves an SSI the wide read attributed to a procedure of another period out of the period its form stands in, so the two periods do not count it twice", {
  # §13.1.5: an SSI counts with the stay of the procedure it is attributed to.
  # The 01-28 SSI stands on the readmission's stay (ENR_1) and falls in the
  # window of the 01-05 procedure (EVT_P0, ENR_0); the two stays lie on
  # opposite sides of each period window here. The record's SSI names one
  # agent (42), so the per-agent readers see it too.
  #
  # Period A (`surveillance_end_from = 01-21`) keeps ENR_1's stay and drops
  # ENR_0: the SSI's own form is an event of the dataset, its attributed
  # procedure is not. Period B (`slot_opts`, `surveillance_end_to = 01-31`)
  # keeps ENR_0 and drops ENR_1: the SSI is carried to its procedure there.
  # Counting the SSI with the procedure means period A leaves its own event
  # out and period B counts it once; without the attributed_outside_period
  # verdict period A would also count it, and the two periods would sum it twice.
  record_a <- readmission_slot_record(superficial_agent = "1", agent = "1807")
  m_a <- new_dhis2_mock(pass_fixtures(record_a$enrolments, record_a$events))
  httr2::local_mocked_responses(m_a$mock)
  period_a <- import_dhis2(
    test_conn(), pass_opts(surveillance_end_from = as.Date("2024-01-21")))

  # Non-vacuity: period A really holds the SSI form as its own in-period
  # event — one SSI, named 42 — and marks it attributed outside. Without this
  # the count assertions below would pass for an empty dataset.
  ssi_a <- period_a$events$event_key[period_a$events$event_type_key == "ssi"]
  expect_equal(length(ssi_a), 1L)
  expect_true(ssi_a %in% period_a$infectiousAgentFindings$event_key)
  expect_true(neoipcr:::.ssi_attributed_outside_keys(period_a) == ssi_a)
  expect_false(any(period_a$ssiAttribution$from_other_period))

  # Every event-based reader leaves it out: no infection, no secondary-BSI
  # denominator, and no detection.
  counts_a <- neoipcr:::get_infection_counts(
    period_a, group_cols = "event_type_key", use_cache = FALSE)
  expect_equal(counts_a$n[counts_a$event_type_key == "ssi"], 0L)
  sec_a <- neoipcr:::get_secondary_bsi_rates(period_a, use_cache = FALSE)
  expect_equal(sec_a$total_n[sec_a$event_type_key == "ssi"], 0L)
  expect_equal(nrow(neoipcr:::get_infectious_agent_detections(
    period_a, use_cache = FALSE)), 0L)
  # It enters no SSI rate cell: the period holds no stay to group it by.
  expect_equal(nrow(neoipcr:::.ssi_numerator_cells(
    period_a, use_cache = FALSE)), 0L)

  # Period B carries the same SSI to its procedure and counts it there, once.
  record_b <- readmission_slot_record(superficial_agent = "1", agent = "1807")
  m_b <- new_dhis2_mock(pass_fixtures(record_b$enrolments, record_b$events))
  httr2::local_mocked_responses(m_b$mock)
  period_b <- import_dhis2(test_conn(), slot_opts())
  carried_b <- period_b$ssiAttribution$event_key[
    period_b$ssiAttribution$from_other_period]
  expect_equal(neoipcr:::.ssi_attributed_outside_keys(period_b), integer(0))
  counts_b <- neoipcr:::get_infection_counts(
    period_b, group_cols = "event_type_key", use_cache = FALSE)
  # The 01-12 form (in period B) plus the carried 01-28 SSI: two, the same SSI
  # period A left out. Across the two imports the 01-28 SSI is counted once.
  expect_equal(counts_b$n[counts_b$event_type_key == "ssi"], 2L)
  det_b <- neoipcr:::get_infectious_agent_detections(
    period_b, use_cache = FALSE)
  expect_true(carried_b %in% det_b$event_key)
})

# One patient: a stay of the period, and a readmission the period drops that is
# ineligible for the surveillance — a transfer on day 130 of life, past the 120-
# day window — carrying its own SSI. `filter_admissions()` removes that read-
# mission's admission form, so as an in-period stay it would leave with the
# orphan removal that follows the pass; its SSI must therefore count in no period,
# not ride its attributed procedure into the earlier one.
ineligible_readmission_record <- function() {
  list(
    enrolments = list(
      pass_enrolment("ENR_0", "TE_1", "2024-01-01"),
      pass_enrolment("ENR_1", "TE_1", "2024-01-21")),
    events = list(
      pass_admission("EVT_A0", "ENR_0", "TE_1", "2024-01-01", 1),
      pass_procedure("EVT_P0", "ENR_0", "TE_1", "2024-01-05", code = "PAM.MK.AA"),
      pass_ssi("EVT_S0", "ENR_0", "TE_1", "2024-01-12"),
      pass_end("EVT_E0", "ENR_0", "TE_1", "2024-01-20", 20),
      pass_admission("EVT_A1", "ENR_1", "TE_1", "2024-01-21", 130, type = 3),
      pass_ssi("EVT_S1", "ENR_1", "TE_1", "2024-01-28"),
      pass_end("EVT_E1", "ENR_1", "TE_1", "2024-02-05", 16)))
}

ssi_count <- function(ds) {
  nc <- neoipcr:::get_infection_counts(
    ds, group_cols = "event_type_key", use_cache = FALSE)
  nc$n[nc$event_type_key == "ssi"]
}

test_that("import_dhis2 leaves an ineligible readmission's carried SSI out of the period it rides into, as it does when the period covers the stay", {
  # The ineligible readmission's SSI stands on a stay the period drops. As an
  # in-period stay it leaves with the orphan removal, so its carried slot row
  # must gate on the same survival and count nowhere — the period that covers
  # the stay already leaves it out; the earlier period must too.
  m_before <- new_dhis2_mock(pass_fixtures(
    ineligible_readmission_record()$enrolments,
    ineligible_readmission_record()$events))
  httr2::local_mocked_responses(m_before$mock)
  before <- import_dhis2(test_conn(),
    slot_opts(include_ineligible_patients = FALSE))

  # The gate changes nothing but the slot: the period keeps ENR_0 alone, its one
  # procedure, and reports no validation finding (the ineligible readmission
  # leaves by the orphan removal, which writes none).
  expect_only_period_stay(before)
  expect_equal(sum(before$events$event_type_key == "pro"), 1L)
  expect_equal(nrow(before$validationResults), 0L)
  # The ineligible SSI no longer rides the procedure into this period: the slot
  # holds only the period's own SSI, carried by nothing.
  expect_false(any(before$ssiAttribution$from_other_period))
  expect_equal(nrow(before$ssiAttribution), 1L)
  expect_equal(ssi_count(before), 1L)

  m_cover <- new_dhis2_mock(pass_fixtures(
    ineligible_readmission_record()$enrolments,
    ineligible_readmission_record()$events))
  httr2::local_mocked_responses(m_cover$mock)
  covering <- import_dhis2(test_conn(),
    pass_opts(surveillance_end_to = as.Date("2024-02-28"),
              include_ineligible_patients = FALSE))
  # The period that covers the stay counts the period's own SSI once; the
  # ineligible readmission left with the orphan removal and is no carried row. Its
  # admission form states every answer, so no finding asks for one.
  expect_equal(nrow(covering$validationResults), 0L)
  expect_equal(ssi_count(covering), 1L)
  expect_false(any(covering$ssiAttribution$from_other_period))
})

test_that("import_dhis2 counts an ineligible readmission's SSI in both periods once its admission is kept", {
  # Under include_ineligible_patients = TRUE the readmission's admission form
  # stays, so the gate (which runs the pass, not the day of life itself) keeps the
  # stay: its SSI rides into the earlier period and counts in the period that
  # covers it — two each, so the gate is a survival pass, not a day-of-life test.
  m_before <- new_dhis2_mock(pass_fixtures(
    ineligible_readmission_record()$enrolments,
    ineligible_readmission_record()$events))
  httr2::local_mocked_responses(m_before$mock)
  before <- import_dhis2(test_conn(),
    slot_opts(include_ineligible_patients = TRUE))
  expect_equal(ssi_count(before), 2L)

  m_cover <- new_dhis2_mock(pass_fixtures(
    ineligible_readmission_record()$enrolments,
    ineligible_readmission_record()$events))
  httr2::local_mocked_responses(m_cover$mock)
  covering <- import_dhis2(test_conn(),
    pass_opts(surveillance_end_to = as.Date("2024-02-28"),
              include_ineligible_patients = TRUE))
  expect_equal(ssi_count(covering), 2L)
})

test_that("import_dhis2 loses a carried SSI the case definition removes its stay for", {
  # The readmission's SSI records a depth no criterion confirms: rule 61 takes the
  # patient, so the pass that judges a carried stay drops the readmission and its
  # SSI is never carried, exactly as an in-period form loses its whole record to 61.
  # The period's own SSI of 01-12 stands, and the dataset keeps the patient: the
  # narrow pass judges only the period's stay, whose form is clean.
  record <- readmission_slot_record(undefined = TRUE)
  m <- new_dhis2_mock(pass_fixtures(record$enrolments, record$events))
  httr2::local_mocked_responses(m$mock)
  ds <- import_dhis2(test_conn(), slot_opts())

  slot <- ds$ssiAttribution[order(ds$ssiAttribution$occurredAt), ]
  # No row of the slot is carried: only the period's own SSI of 01-12 stands.
  expect_equal(nrow(slot), 1L)
  expect_false(any(slot$from_other_period))
  expect_equal(slot$occurredAt, as.Date("2024-01-12"))
  expect_equal(lengths(slot$flagged_rule_ids), 0L)

  expect_equal(nrow(neoipcr:::.ssi_numerator_cells(ds, use_cache = FALSE)),
               1L)
  counts <- neoipcr:::get_infection_counts(
    ds, group_cols = "event_type_key", use_cache = FALSE)
  expect_equal(counts$n[counts$event_type_key == "ssi"], 1L)
  # The patient record stands: the 61 verdict removed the patient only in the
  # carried stay's own pass; the narrow pass, judging the period's clean stay,
  # keeps it.
  expect_equal(as.character(ds$patients$patient_id), "PAT_1")
})

test_that("write_json serializes the stored SSI attribution", {
  record <- readmission_slot_record()
  m <- new_dhis2_mock(pass_fixtures(record$enrolments, record$events))
  httr2::local_mocked_responses(m$mock)
  ds <- import_dhis2(test_conn(), slot_opts())

  # The slot member alone: an imported dataset carries the server's system
  # identifier in `metadata$system$id` as a `uuid` object, which `write_json()`
  # has never serialized — its declared remit is the tables and the metadata
  # block `calculate_reference_data()` returns, not a whole imported dataset.
  # What the slot adds to the JSON contract is its member's shape.
  json <- write_json(list(ssiAttribution = ds$ssiAttribution))
  parsed <- jsonlite::fromJSON(as.character(json))$ssiAttribution
  parsed <- parsed[order(parsed$occurredAt), ]
  expect_equal(nrow(parsed), 2L)
  expect_equal(as.logical(parsed$from_other_period), c(FALSE, TRUE))
  expect_equal(as.character(parsed$occurredAt),
               c("2024-01-12", "2024-01-28"))
})

test_that("filter_dataset takes a stored attribution row with the procedure it was attributed to", {
  record <- readmission_slot_record()
  m <- new_dhis2_mock(pass_fixtures(record$enrolments, record$events))
  httr2::local_mocked_responses(m$mock)
  ds <- import_dhis2(test_conn(),
                     slot_opts(patient_columns = c("id", "birth_weight")))

  # The birth-weight bound of a narrower read drops the patient with its
  # procedure; both attribution rows follow the procedure, the carried one
  # included.
  narrower <- slot_opts(patient_columns = c("id", "birth_weight"),
                        birth_weight_from = 1500)
  filtered <- neoipcr:::filter_dataset(ds, narrower)
  expect_equal(nrow(filtered$patients), 0L)
  expect_equal(nrow(filtered$ssiAttribution), 0L)
})

# Two stays of one patient inside the import's window: `ENR_0` carries the
# procedure and ends 01-20; the readmission `ENR_2` carries an SSI the wide read
# attributes to that procedure and ends 01-28. The import stores the SSI as one
# in-period slot row — its own event stands in the dataset — so a later narrowing
# can remove that row by the procedure clause alone, or by the own-event clause
# alone, with the patient and the other condition surviving in each case.
cascade_slot_record <- function() {
  list(
    enrolments = list(
      pass_enrolment("ENR_0", "TE_1", "2024-01-01"),
      pass_enrolment("ENR_2", "TE_1", "2024-01-21")),
    events = list(
      pass_admission("EVT_A0", "ENR_0", "TE_1", "2024-01-01", 1),
      pass_procedure("EVT_P0", "ENR_0", "TE_1", "2024-01-05",
                     code = "PAM.MK.AA"),
      pass_end("EVT_E0", "ENR_0", "TE_1", "2024-01-20", 20),
      pass_admission("EVT_A2", "ENR_2", "TE_1", "2024-01-21", 1),
      pass_ssi("EVT_S2", "ENR_2", "TE_1", "2024-01-25"),
      pass_end("EVT_E2", "ENR_2", "TE_1", "2024-01-28", 8)))
}

test_that("filter_dataset drops a stored attribution row by the procedure clause when the patient and own event stay", {
  record <- cascade_slot_record()
  m <- new_dhis2_mock(pass_fixtures(record$enrolments, record$events))
  httr2::local_mocked_responses(m$mock)
  ds <- import_dhis2(test_conn(), slot_opts())

  # The SSI stands as one in-period row, its own event in the dataset.
  expect_equal(nrow(ds$ssiAttribution), 1L)
  expect_false(ds$ssiAttribution$from_other_period)

  # Narrow to stays ending on or after 01-25: `ENR_0` and its procedure leave,
  # the readmission, its SSI event, and the patient stay. Only the procedure
  # clause can then remove the row — the patient and own-event clauses hold.
  narrower <- slot_opts(surveillance_end_from = as.Date("2024-01-25"))
  filtered <- neoipcr:::filter_dataset(ds, narrower)
  expect_equal(nrow(filtered$patients), 1L)                       # patient holds
  expect_gte(sum(filtered$events$event_type_key == "ssi"), 1L)   # own event holds
  expect_equal(sum(filtered$events$event_type_key == "pro"), 0L) # procedure gone
  expect_equal(nrow(filtered$ssiAttribution), 0L)
})

test_that("filter_dataset drops a stored attribution row by the own-event clause when the patient and procedure stay", {
  record <- cascade_slot_record()
  m <- new_dhis2_mock(pass_fixtures(record$enrolments, record$events))
  httr2::local_mocked_responses(m$mock)
  ds <- import_dhis2(test_conn(), slot_opts())

  expect_equal(nrow(ds$ssiAttribution), 1L)
  expect_false(ds$ssiAttribution$from_other_period)

  # Narrow to stays ending on or before 01-24: the readmission and its SSI event
  # leave, the procedure's stay, its procedure, and the patient stay. Only the
  # own-event clause can then remove the row — the documented asymmetry that a
  # narrowing keeping the attributed procedure still loses the SSI with its form.
  narrower <- pass_opts(surveillance_end_to = as.Date("2024-01-24"))
  filtered <- neoipcr:::filter_dataset(ds, narrower)
  expect_equal(nrow(filtered$patients), 1L)                       # patient holds
  expect_gte(sum(filtered$events$event_type_key == "pro"), 1L)   # procedure holds
  expect_equal(sum(filtered$events$event_type_key == "ssi"), 0L) # own event gone
  expect_equal(nrow(filtered$ssiAttribution), 0L)
})

test_that("filter_dataset keeps a stored attribution row attributed outside the period", {
  # The two-period record of §13.1.5 read as period A (`surveillance_end_from =
  # 01-21`): the 01-28 SSI's own form is an in-period event while its attributed
  # procedure (ENR_0's, on the other side of the window) is not, so its row
  # stands `from_other_period` false and `attributed_outside_period` true. The
  # event-based readers leave that event out through the stored verdict; a later
  # narrowing that keeps the SSI's own event and its patient must keep the row,
  # though the period holds neither the procedure nor a stay to group it by, or
  # the exclusion lapses and the two periods would count the SSI twice again.
  record <- readmission_slot_record(superficial_agent = "1", agent = "1807")
  m <- new_dhis2_mock(pass_fixtures(record$enrolments, record$events))
  httr2::local_mocked_responses(m$mock)
  period_a <- import_dhis2(
    test_conn(), pass_opts(surveillance_end_from = as.Date("2024-01-21")))

  # Premise: one in-period row, attributed outside, its key in the exclusion.
  outside <- neoipcr:::.ssi_attributed_outside_keys(period_a)
  expect_equal(nrow(period_a$ssiAttribution), 1L)
  expect_false(period_a$ssiAttribution$from_other_period)
  expect_true(period_a$ssiAttribution$attributed_outside_period)
  expect_equal(length(outside), 1L)

  # Narrow the window's end in, keeping the readmission, its SSI event, and the
  # patient. Only the procedure clause could then remove the row, and it must not.
  narrower <- pass_opts(surveillance_end_from = as.Date("2024-01-21"),
                        surveillance_end_to = as.Date("2024-02-10"))
  filtered <- neoipcr:::filter_dataset(period_a, narrower)
  # The narrowing keeps the SSI's own event and patient, so the procedure
  # clause is the only term that could remove the row.
  expect_gte(sum(filtered$events$event_type_key == "ssi"), 1L)
  expect_equal(nrow(filtered$patients), 1L)
  expect_equal(nrow(filtered$ssiAttribution), 1L)
  expect_equal(neoipcr:::.ssi_attributed_outside_keys(filtered), outside)
})

test_that("write_json refuses a whole imported dataset carrying the slot but serializes the slot's member", {
  # write_json's remit is the tables and the metadata block
  # calculate_reference_data() returns, not a whole imported dataset: one
  # carries the server's system identifier as a `uuid` object jsonlite has no
  # method for, so the whole dataset is refused. The SSI attribution slot does
  # not change that — it adds a member, not a serialization path — so the
  # boundary is the dataset, not the slot: the slot's member serializes on its
  # own, and the refusal is the pre-existing whole-dataset limit, not a new
  # hazard the slot brings. No shipped path hands the slot to a write_json
  # consumer (the calculated datasets carry no ssiAttribution and a whole dataset
  # is refused), so this pins only that the member's columns survive write_json
  # and jsonlite re-reads them, not a value contract: write_json's `auto_unbox`
  # varies the JSON type of the slot's list columns row to row.
  record <- readmission_slot_record(superficial_agent = "1", agent = "1807")
  m <- new_dhis2_mock(pass_fixtures(record$enrolments, record$events))
  httr2::local_mocked_responses(m$mock)
  ds <- import_dhis2(test_conn(), slot_opts())

  expect_gt(ncol(ds$ssiAttribution), 0L)  # non-vacuity: the slot stands
  expect_error(write_json(ds))  # the whole dataset is refused, not the member
  member <- write_json(list(ssiAttribution = ds$ssiAttribution))  # member serializes
  parsed <- jsonlite::fromJSON(as.character(member))$ssiAttribution
  expect_setequal(names(parsed), names(ds$ssiAttribution))  # every column survives
})

test_that("import_dhis2 breaks a same-date pair of infections alike in its pass and in a later validate()", {
  record <- two_stay_record()
  record$enrolments <- list(pass_enrolment("ENR_1", "TE_1", "2024-01-01"))
  record$events <- list(
    pass_admission("EVT_A1", "ENR_1", "TE_1", "2024-01-01", 1),
    # 01-04 twice: the microbiologically confirmed one stays, its
    # unconfirmed twin — a clinical sepsis, clear of rule 59 — leaves.
    pass_bsi("EVT_B1", "ENR_1", "TE_1", "2024-01-04", agent = TRUE),
    pass_bsi("EVT_B2", "ENR_1", "TE_1", "2024-01-04", agent = FALSE),
    pass_end("EVT_E1", "ENR_1", "TE_1", "2024-01-20", 20))
  m <- new_dhis2_mock(pass_fixtures(record$enrolments, record$events))
  httr2::local_mocked_responses(m$mock)

  ds <- import_dhis2(test_conn(), pass_opts(
    include_timestamps = FALSE))

  expect_equal(sum(ds$events$event_type_key == "bsi"), 1L)
  # The survivor is the microbiologically confirmed one, the only one whose
  # infectious-agent finding the cascade could keep.
  expect_equal(nrow(ds$infectiousAgentFindings), 1L)
  expect_equal(ds$validationResults$rule_id, 49L)
  # The returned dataset broke the tie the same way its pass did: the rank
  # the pass judged by is the rank the dataset keeps, so a validation over
  # what it holds finds nothing left to break.
  later <- validate(ds, rules = 49L)
  expect_equal(nrow(later), 0L)
})

test_that("import_dhis2 breaks two same-date infections saved in one request by the DHIS2 event id", {
  record <- two_stay_record()
  record$enrolments <- list(pass_enrolment("ENR_1", "TE_1", "2024-01-01"))
  record$events <- list(
    pass_admission("EVT_A1", "ENR_1", "TE_1", "2024-01-01", 1),
    pass_bsi("EVT_B7", "ENR_1", "TE_1", "2024-01-04", agent = TRUE,
             created_at = "2024-01-03T00:00:00.000", agent_code = "42"),
    pass_bsi("EVT_B8", "ENR_1", "TE_1", "2024-01-04", agent = TRUE,
             created_at = "2024-01-03T00:00:00.000", agent_code = "43"),
    pass_end("EVT_E1", "ENR_1", "TE_1", "2024-01-20", 20))
  m <- new_dhis2_mock(pass_fixtures(record$enrolments, record$events))
  httr2::local_mocked_responses(m$mock)

  ds <- import_dhis2(test_conn(), pass_opts(
    include_timestamps = FALSE))

  # The event id, in code-point order, completed the creation rank: EVT_B8
  # is the later of the two and the one that leaves — its infectious agent
  # of the ontology, code 43, leaves with it, and code 42, EVT_B7's, is all
  # the dataset holds.
  expect_equal(sum(ds$events$event_type_key == "bsi"), 1L)
  expect_equal(ds$events$infection_rank[ds$events$event_type_key == "bsi"], 1L)
  expect_equal(as.integer(ds$infectiousAgentFindings$pathogen_key), 42L)
  expect_equal(nrow(validate(ds, rules = 49L)), 0L)
})

test_that("import_dhis2 with include_invalid_patients keeps every infection the pass would flag", {
  record <- two_stay_record()
  m <- new_dhis2_mock(pass_fixtures(record$enrolments, record$events))
  httr2::local_mocked_responses(m$mock)

  ds <- import_dhis2(test_conn(), import_test_opts(
    surveillance_end_from = as.Date("2024-01-01")))

  # No pass runs, so the period's infection stays; the earlier stay is the
  # period's to leave out regardless, and the repeat is a repeat only in
  # relation to it: on the dataset the period returns, rule 49 sees one
  # infection and nothing to compare it against.
  expect_equal(sum(ds$events$event_type_key == "bsi"), 1L)
  expect_equal(nrow(ds$validationResults), 0L)
  expect_equal(nrow(validate(ds, rules = 49L)), 0L)
})

test_that("import_dhis2 keeps a repeat under an exception that names it across the period boundary", {
  record <- two_stay_record()
  m <- new_dhis2_mock(pass_fixtures(record$enrolments, record$events))
  httr2::local_mocked_responses(m$mock)

  exceptions <- tibble::tibble(
    RULE_ID           = 49L,
    NEOIPC_PATIENT_ID = "PAT_1",
    ENROLMENT_DATE    = as.Date("2024-01-01"),
    EVENT_TYPE        = "bsi",
    EVENT_DATE        = as.Date("2024-01-05"))
  ds <- import_dhis2(test_conn(), pass_opts(
    include_invalid_patients = exceptions))

  expect_equal(sum(ds$events$event_type_key == "bsi"), 1L)
  expect_equal(nrow(ds$validationResults), 0L)
  per_rule <- ds$validationSummary[!is.na(ds$validationSummary$rule_id), ]
  expect_equal(per_rule$n_removed, 0L)
  expect_equal(per_rule$n_exempted, 1L)
})

test_that("import_dhis2 lets no not-yet-completed infection of an earlier stay base the repeat rule and never returns it", {
  record <- two_stay_record(
    earlier_bsi = pass_bsi("EVT_B0", "ENR_0", "TE_1", "2023-12-28",
                           status = "ACTIVE"))
  m <- new_dhis2_mock(pass_fixtures(record$enrolments, record$events))
  httr2::local_mocked_responses(m$mock)

  ds <- import_dhis2(test_conn(), pass_opts())

  # The draft form neither counts nor is a base: the period's infection
  # stands, unflagged, and the draft is nowhere in the dataset, which holds
  # only what the options select.
  expect_equal(sum(ds$events$event_type_key == "bsi"), 1L)
  expect_only_period_stay(ds)
  expect_equal(nrow(ds$validationResults), 0L)
  expect_false("status" %in% names(ds$events))
})

test_that("import_dhis2 without a period and a later validate() agree on the repeat rule", {
  # Rules 19 and 49 and warnings 70 to 72 judge and build on completed
  # forms of non-cancelled
  # stays alone, in the import's pass and in a later validate() alike. One
  # open stay (whose age rule 43 only warns of) holds a draft BSI of 01-10,
  # a completed BSI of 01-14 four days later, and a draft SSI no procedure
  # stands behind: the pass may judge completed forms only, so the later
  # BSI stands unflagged and no SSI is judged — and validate() over the
  # returned dataset, holding the very records, must find exactly what the
  # pass stored for those two rules: nothing. A read of every form
  # regardless of completion finds a repeat of the draft and a judged
  # draft SSI, which neither read here reports.
  record <- list(
    enrolments = list(
      pass_enrolment("ENR_1", "TE_1", "2024-01-01", status = "ACTIVE")),
    events = list(
      pass_admission("EVT_A1", "ENR_1", "TE_1", "2024-01-01", 1),
      pass_bsi("EVT_B1", "ENR_1", "TE_1", "2024-01-10", status = "ACTIVE"),
      pass_bsi("EVT_B2", "ENR_1", "TE_1", "2024-01-14", agent_code = "42"),
      pass_ssi("EVT_S1", "ENR_1", "TE_1", "2024-01-20", status = "ACTIVE")))
  m <- new_dhis2_mock(pass_fixtures(record$enrolments, record$events))
  httr2::local_mocked_responses(m$mock)

  ds <- import_dhis2(test_conn(), pass_opts(
    include_incomplete = c("enrollments", "events"),
    surveillance_end_from = NULL))

  stored <- ds$validationResults[ds$validationResults$rule_id %in% c(19L, 49L), ]
  later <- validate(ds, rules = c(19L, 49L))
  expect_equal(nrow(stored), 0L)
  expect_equal(nrow(later), nrow(stored))
  # The draft and the later completed BSI both stand, the draft SSI with
  # them: neither read condemned any of the three.
  expect_equal(sum(ds$events$event_type_key == "bsi"), 2L)
  expect_equal(sum(ds$events$event_type_key == "ssi"), 1L)
  expect_equal(as.character(ds$patients$patient_id), "PAT_1")
  expect_equal(nrow(ds$enrollments), 1L)
})

test_that("import_dhis2 judges no cancelled stay in its narrow pass", {
  # The patient's completed stay is valid; its other stay stands cancelled
  # with an admission form still open, which the options below return. The
  # narrow pass runs on a copy without that stay: rule 5's window over an
  # open admission form must not reach it and condemn the completed stay
  # with it.
  record <- list(
    enrolments = list(
      pass_enrolment("ENR_1", "TE_1", "2024-01-01"),
      pass_enrolment("ENR_0", "TE_1", "2023-12-15", status = "CANCELLED")),
    events = list(
      pass_admission("EVT_A1", "ENR_1", "TE_1", "2024-01-01", 1),
      pass_bsi("EVT_B1", "ENR_1", "TE_1", "2024-01-05"),
      pass_end("EVT_E1", "ENR_1", "TE_1", "2024-01-10"),
      pass_admission("EVT_A0", "ENR_0", "TE_1", "2023-12-15", 1,
                     status = "ACTIVE")))
  m <- new_dhis2_mock(pass_fixtures(record$enrolments, record$events))
  httr2::local_mocked_responses(m$mock)

  ds <- import_dhis2(test_conn(), pass_opts(
    include_incomplete = c("enrollments", "events"),
    include_cancelled_enrollments = TRUE,
    surveillance_end_from = NULL))

  # Both records of the cancelled stay return, as the options ask, and no
  # finding names them: the patient and its completed stay stay.
  expect_equal(nrow(ds$validationResults), 0L)
  expect_equal(as.character(ds$patients$patient_id), "PAT_1")
  expect_equal(nrow(ds$enrollments), 2L)
  expect_equal(sum(ds$events$event_type_key == "adm"), 2L)
})

test_that("import_dhis2 neither flags nor removes a patient whose only stay is cancelled", {
  record <- list(
    enrolments = list(
      pass_enrolment("ENR_0", "TE_1", "2023-12-15", status = "CANCELLED")),
    events = list(
      pass_admission("EVT_A0", "ENR_0", "TE_1", "2023-12-15", 1,
                     status = "ACTIVE")))
  m <- new_dhis2_mock(pass_fixtures(record$enrolments, record$events))
  httr2::local_mocked_responses(m$mock)

  ds <- import_dhis2(test_conn(), pass_opts(
    include_incomplete = c("enrollments", "events"),
    include_cancelled_enrollments = TRUE,
    surveillance_end_from = NULL))

  # The cancelled stay and its open form return as records the options
  # name; the pass copy holds no stay for this patient, so rule 5 judges
  # none and rule 1 reports no patient without an enrolment.
  expect_equal(nrow(ds$validationResults), 0L)
  expect_equal(as.character(ds$patients$patient_id), "PAT_1")
  expect_equal(nrow(ds$enrollments), 1L)
})

# A cancelled stay stands on its own under include_cancelled_enrollments
# and never rides in with include_incomplete "enrollments". These two
# lock that split: absent by default, present on request.
test_that("a cancelled stay stays out of the returned dataset unless include_cancelled_enrollments asks", {
  record <- list(
    enrolments = list(
      pass_enrolment("ENR_1", "TE_1", "2024-01-01"),
      pass_enrolment("ENR_0", "TE_1", "2023-12-15", status = "CANCELLED")),
    events = list(
      pass_admission("EVT_A1", "ENR_1", "TE_1", "2024-01-01", 1),
      pass_bsi("EVT_B1", "ENR_1", "TE_1", "2024-01-05"),
      pass_end("EVT_E1", "ENR_1", "TE_1", "2024-01-10"),
      pass_admission("EVT_A0", "ENR_0", "TE_1", "2023-12-15", 1,
                     status = "ACTIVE")))
  m <- new_dhis2_mock(pass_fixtures(record$enrolments, record$events))
  httr2::local_mocked_responses(m$mock)

  ds <- import_dhis2(test_conn(), pass_opts(
    include_incomplete = c("enrollments", "events"),
    surveillance_end_from = NULL))

  expect_equal(nrow(ds$enrollments), 1L)
  expect_false(any(as.character(ds$enrollments$status) == "CANCELLED"))
})

test_that("include_cancelled_enrollments = TRUE returns a cancelled stay and its open form", {
  record <- list(
    enrolments = list(
      pass_enrolment("ENR_1", "TE_1", "2024-01-01"),
      pass_enrolment("ENR_0", "TE_1", "2023-12-15", status = "CANCELLED")),
    events = list(
      pass_admission("EVT_A1", "ENR_1", "TE_1", "2024-01-01", 1),
      pass_bsi("EVT_B1", "ENR_1", "TE_1", "2024-01-05"),
      pass_end("EVT_E1", "ENR_1", "TE_1", "2024-01-10"),
      pass_admission("EVT_A0", "ENR_0", "TE_1", "2023-12-15", 1,
                     status = "ACTIVE")))
  m <- new_dhis2_mock(pass_fixtures(record$enrolments, record$events))
  httr2::local_mocked_responses(m$mock)

  ds <- import_dhis2(test_conn(), pass_opts(
    include_incomplete = c("enrollments", "events"),
    include_cancelled_enrollments = TRUE,
    surveillance_end_from = NULL))

  expect_equal(nrow(ds$enrollments), 2L)
  expect_true(any(as.character(ds$enrollments$status) == "CANCELLED"))
})

test_that("import_dhis2 runs its pass with include_cancelled_enrollments = TRUE alone", {
  # A cancelled stay is its own ask, so asking for it with the validation pass
  # on — and no `include_incomplete` — must complete, not abort. That shape
  # leaves the events completed-only with no status column, but no ACTIVE stay
  # stands among the completed and cancelled ones, so rule 43 has nothing to
  # misjudge: it runs and finds nothing rather than skipping, and the import's
  # check for a skipped rule stays silent.
  record <- list(
    enrolments = list(
      pass_enrolment("ENR_1", "TE_1", "2024-01-01"),
      pass_enrolment("ENR_0", "TE_1", "2023-12-15", status = "CANCELLED")),
    events = list(
      pass_admission("EVT_A1", "ENR_1", "TE_1", "2024-01-01", 1),
      pass_bsi("EVT_B1", "ENR_1", "TE_1", "2024-01-05"),
      pass_end("EVT_E1", "ENR_1", "TE_1", "2024-01-10"),
      pass_admission("EVT_A0", "ENR_0", "TE_1", "2023-12-15", 1)))
  m <- new_dhis2_mock(pass_fixtures(record$enrolments, record$events))
  httr2::local_mocked_responses(m$mock)

  ds <- import_dhis2(test_conn(), pass_opts(
    include_cancelled_enrollments = TRUE,
    surveillance_end_from = NULL))

  expect_equal(nrow(ds$enrollments), 2L)
  expect_true(any(as.character(ds$enrollments$status) == "CANCELLED"))
})

test_that("import_dhis2 without its pass returns no open stay when only cancelled ones are asked", {
  # The enrolment read fetches every program status whenever an open or a
  # cancelled stay is asked for, and the dataset drops what the caller did not
  # name on return. Under the pass that drop is the return-side filter; with
  # `include_invalid_patients = TRUE` it runs no pass, and without the same
  # drop on that path the open stay the read fetched would reach the caller
  # though only cancelled stays were asked. The URL-faithful mock serves every
  # enrolment here, as no program status is requested, so the dataset's shape
  # rests on the drop alone.
  record <- list(
    enrolments = list(
      pass_enrolment("ENR_1", "TE_1", "2024-01-01"),
      pass_enrolment("ENR_2", "TE_1", "2024-01-02", status = "ACTIVE"),
      pass_enrolment("ENR_0", "TE_1", "2023-12-15", status = "CANCELLED")),
    events = list(
      pass_admission("EVT_A1", "ENR_1", "TE_1", "2024-01-01", 1),
      pass_end("EVT_E1", "ENR_1", "TE_1", "2024-01-10"),
      pass_admission("EVT_A2", "ENR_2", "TE_1", "2024-01-02", 1,
                     status = "ACTIVE"),
      pass_admission("EVT_A0", "ENR_0", "TE_1", "2023-12-15", 1,
                     status = "ACTIVE")))
  m <- new_dhis2_mock(pass_fixtures(record$enrolments, record$events))
  httr2::local_mocked_responses(m$mock)

  ds <- import_dhis2(test_conn(), pass_opts(
    include_invalid_patients    = TRUE,
    include_cancelled_enrollments = TRUE,
    surveillance_end_from = NULL))

  expect_setequal(as.character(ds$enrollments$status),
                  c("COMPLETED", "CANCELLED"))
  expect_false(any(as.character(ds$enrollments$status) == "ACTIVE"))
})

test_that("import_dhis2 fetches a patient whose only stay is cancelled when cancelled stays are asked", {
  # The patient request narrows to a completed program status only where the
  # caller asked for no open and no cancelled stay. A cancelled stay is its own
  # ask, so asking for one must widen the patient request: a patient held by a
  # cancelled stay alone carries no completed stay, a completed-only query
  # answers with nothing for it, and the patient the options ask for never
  # reaches the dataset. The URL-faithful mock serves this patient only when no
  # completed program status is requested, so both the observed request and the
  # returned row show the widening; neither reads nor alters what the import
  # built.
  record <- list(
    enrolments = list(
      pass_enrolment("ENR_0", "TE_1", "2023-12-15", status = "CANCELLED")),
    events = list(
      pass_admission("EVT_A0", "ENR_0", "TE_1", "2023-12-15", 1,
                     status = "ACTIVE")))
  m <- new_dhis2_mock(pass_fixtures(record$enrolments, record$events))
  httr2::local_mocked_responses(m$mock)

  ds <- import_dhis2(test_conn(), pass_opts(
    include_invalid_patients    = TRUE,
    include_cancelled_enrollments = TRUE,
    surveillance_end_from = NULL))

  request <- tracked_entity_request(m$urls())
  expect_false("programStatus" %in% names(request$query))
  expect_equal(as.character(ds$patients$patient_id), "PAT_1")
})

test_that("import_dhis2 fetches a cancelled stay's events when cancelled stays are asked", {
  # The events endpoint filters an event by its ENROLMENT's program status, so
  # a cancelled stay's forms are only served when the events request carries no
  # completed-program-status pin. Asking for cancelled stays must widen the
  # events request the same way it widens the enrolment request, or the stay
  # returns with no events, forms, or notes while the option promises them. The
  # admission event is itself COMPLETED, so the completed-event filter still
  # serves it; only the enrolment-status pin can be what leaves it out. The
  # URL-faithful mock applies that pin as the server does (it keeps an event
  # only when its enrolment is COMPLETED), so the returned event and form show
  # the widening; nothing here reads or alters what the import built.
  record <- list(
    enrolments = list(
      pass_enrolment("ENR_0", "TE_1", "2023-12-15", status = "CANCELLED")),
    events = list(
      pass_admission("EVT_A0", "ENR_0", "TE_1", "2023-12-15", 1,
                     status = "COMPLETED")))
  m <- new_dhis2_mock(pass_fixtures(record$enrolments, record$events))
  httr2::local_mocked_responses(m$mock)

  ds <- import_dhis2(test_conn(), pass_opts(
    include_invalid_patients      = TRUE,
    include_cancelled_enrollments = TRUE,
    surveillance_end_from = NULL))

  expect_equal(nrow(ds$events), 1L)
  expect_equal(nrow(ds$admissionData), 1L)
})

# The pass fixtures with a second department: the organisation-unit
# response carries both units, so a stay or an event under either resolves
# to a department of its own. The served patient's record sits at OU_DEPT_1.
pass_fixtures_two_departments <- function(enrolments, events) {
  fx <- pass_fixtures(enrolments, events)
  fx$organisationUnits <- paste0(
    '{"organisationUnits": [{"id": "OU_DEPT_1",',
    ' "path": "/haxLFU9equr/OU_DEPT_1"},',
    ' {"id": "OU_DEPT_2",',
    ' "path": "/haxLFU9equr/OU_DEPT_1/OU_DEPT_2"}]}')
  fx
}

# One of the pass helpers' records moved under the other department: the
# import resolves a stay's and an event's department from the unit the
# record names.
at_other_department <- function(record)
  utils::modifyList(record, list(orgUnit = "OU_DEPT_2"))

# The period's completed stay, its forms and the stay itself under the
# other department than the record's.
period_stay_elsewhere <- function() {
  list(
    pass_enrolment("ENR_1", "TE_1", "2024-01-01"),
    pass_admission("EVT_A1", "ENR_1", "TE_1", "2024-01-01", 1),
    pass_bsi("EVT_B1", "ENR_1", "TE_1", "2024-01-05"),
    pass_end("EVT_E1", "ENR_1", "TE_1", "2024-01-10")) |>
    lapply(at_other_department)
}

test_that("import_dhis2 reports rule 65 where only a cancelled stay shares the record's department", {
  # The patient's record stands at its own department and the period's
  # completed stay under the other one; only the cancelled stay shares the
  # record's department. A cancelled stay leaves the pass with everything
  # it carries, so the snapshot rule 65 judges on holds the period's stay
  # alone and the patient's department matches no stay in it.
  stay <- period_stay_elsewhere()
  record <- list(
    enrolments = c(stay[1], list(pass_enrolment(
      "ENR_0", "TE_1", "2023-12-15", status = "CANCELLED"))),
    events = c(stay[2:4], list(pass_admission(
      "EVT_A0", "ENR_0", "TE_1", "2023-12-15", 1))))
  m <- new_dhis2_mock(pass_fixtures_two_departments(
    record$enrolments, record$events))
  httr2::local_mocked_responses(m$mock)

  ds <- import_dhis2(test_conn(), pass_opts())

  # One warning of rule 65 names the patient, and its context holds the
  # single row for the period's stay's department. The cancelled stay's
  # share of the record's department bases nothing.
  expect_equal(ds$validationResults$rule_id, 65L)
  finding <- ds$validationResults[ds$validationResults$rule_id == 65L, ]
  expect_equal(nrow(finding), 1L)
  context <- finding$context[[1L]]
  expect_equal(nrow(context), 1L)
  expect_equal(context$enrollment_department_key,
               ds$enrollments$department_key)
  expect_only_period_stay(ds)
})

test_that("import_dhis2 leaves rule 65 silent where an active stay shares the record's department", {
  # The same record with the cancelled stay made active: an active stay is
  # no cancelled one and stays in the snapshot, where it carries the
  # record's department, so rule 65 finds the record under one of the
  # patient's stays. The stay stands 38 days open on the fixture's server
  # date, below rule 43's 120, so it warns nothing else; the options ask no
  # incomplete records, and the dataset leaves it out with those.
  stay <- period_stay_elsewhere()
  record <- list(
    enrolments = c(stay[1], list(pass_enrolment(
      "ENR_0", "TE_1", "2024-10-01", status = "ACTIVE"))),
    events = c(stay[2:4], list(pass_admission(
      "EVT_A0", "ENR_0", "TE_1", "2024-10-01", 1))))
  m <- new_dhis2_mock(pass_fixtures_two_departments(
    record$enrolments, record$events))
  httr2::local_mocked_responses(m$mock)

  ds <- import_dhis2(test_conn(), pass_opts())

  expect_equal(nrow(ds$validationResults), 0L)
  expect_only_period_stay(ds)
})

test_that("validate() on a returned dataset that holds a cancelled stay reports rule 65 too", {
  # The same record as the pass test where only a cancelled stay shares
  # the record's department, imported without a period and with the
  # incomplete records the options keep: the returned dataset holds both
  # stays, and the import's pass names rule 65, for a cancelled stay
  # leaves the pass with everything it carries. The returned dataset
  # carries no snapshot, so validate() on it compares the record with the
  # stays of its own enrolments; there too a cancelled stay covers no
  # department, and validate() names rule 65 as the pass does.
  stay <- period_stay_elsewhere()
  record <- list(
    enrolments = c(stay[1], list(pass_enrolment(
      "ENR_0", "TE_1", "2023-12-15", status = "CANCELLED"))),
    events = c(stay[2:4], list(pass_admission(
      "EVT_A0", "ENR_0", "TE_1", "2023-12-15", 1))))
  m <- new_dhis2_mock(pass_fixtures_two_departments(
    record$enrolments, record$events))
  httr2::local_mocked_responses(m$mock)

  ds <- import_dhis2(test_conn(), pass_opts(
    include_incomplete = c("enrollments", "events"),
    include_cancelled_enrollments = TRUE,
    surveillance_end_from = NULL))

  # The premises: both stays stand in the dataset, and the pass reported
  # rule 65 on the record.
  expect_equal(nrow(ds$enrollments), 2L)
  expect_equal(ds$validationResults$rule_id, 65L)

  findings <- capture_neoipcr_log_warns(
    neoipcr::validate(ds),
    expected = function(valid) rule_skips_of(valid))$value
  expect_equal(nrow(findings[findings$rule_id == 65L, ]), 1L)
})

test_that("import_dhis2 lets no not-yet-completed infection of the period's stay base the repeat rule", {
  record <- two_stay_record()
  record$enrolments <- list(pass_enrolment("ENR_1", "TE_1", "2024-01-01"))
  record$events <- list(
    pass_admission("EVT_A1", "ENR_1", "TE_1", "2024-01-01", 1),
    pass_bsi("EVT_B1", "ENR_1", "TE_1", "2024-01-02", status = "ACTIVE"),
    pass_bsi("EVT_B2", "ENR_1", "TE_1", "2024-01-06"),
    pass_end("EVT_E1", "ENR_1", "TE_1", "2024-01-20", 20))
  m <- new_dhis2_mock(pass_fixtures(record$enrolments, record$events))
  httr2::local_mocked_responses(m$mock)

  ds <- import_dhis2(test_conn(), pass_opts())

  # The draft of 01-02 opens no 14 days: the completed infection of 01-06
  # stands, and the draft never enters the returned dataset.
  expect_equal(sum(ds$events$event_type_key == "bsi"), 1L)
  expect_only_period_stay(ds)
  expect_equal(nrow(ds$validationResults), 0L)
})

test_that("import_dhis2 lets an open earlier stay base the repeat rule without ever returning it", {
  record <- two_stay_record(
    earlier_bsi = pass_bsi("EVT_B0", "ENR_0", "TE_1", "2023-12-28"))
  record$enrolments[[1]] <- pass_enrolment(
    "ENR_0", "TE_1", "2023-12-20", status = "ACTIVE")
  # An open stay has no surveillance end to date in a period.
  record$events[[3]] <- NULL
  m <- new_dhis2_mock(pass_fixtures(record$enrolments, record$events))
  httr2::local_mocked_responses(m$mock)

  ds <- import_dhis2(test_conn(), pass_opts())

  expect_equal(sum(ds$events$event_type_key == "bsi"), 0L)
  expect_only_period_stay(ds)
  expect_equal(ds$validationResults$rule_id, 49L)
  expect_false("status" %in% names(ds$enrollments))
})

test_that("import_dhis2 stores no wide finding of a record the returned dataset does not hold", {
  # The earlier stay, out of the period, carries a base infection on 12-24
  # and its repeat on 12-28: the wide read flags the repeat, which the
  # period never returns; the period's own infection of 01-10 stands 17
  # days after the base and stays. Without the held-set filter the finding
  # of the absent record is stored and counted.
  record <- two_stay_record()
  record$events <- list(
    pass_admission("EVT_A0", "ENR_0", "TE_1", "2023-12-20", 1),
    pass_bsi("EVT_B0", "ENR_0", "TE_1", "2023-12-24"),
    pass_bsi("EVT_B0B", "ENR_0", "TE_1", "2023-12-28"),
    pass_end("EVT_E0", "ENR_0", "TE_1", "2023-12-30", 11),
    pass_admission("EVT_A1", "ENR_1", "TE_1", "2024-01-01", 1),
    pass_bsi("EVT_B1", "ENR_1", "TE_1", "2024-01-10"),
    pass_end("EVT_E1", "ENR_1", "TE_1", "2024-01-16", 16))
  m <- new_dhis2_mock(pass_fixtures(record$enrolments, record$events))
  httr2::local_mocked_responses(m$mock)

  ds <- import_dhis2(test_conn(), pass_opts())

  expect_equal(nrow(ds$validationResults), 0L)
  expect_equal(nrow(ds$validationSummary[
    !is.na(ds$validationSummary$rule_id), ]), 0L)
  totals <- ds$validationSummary[is.na(ds$validationSummary$rule_id), ]
  expect_equal(totals$n_removed, c(0L, 0L, 0L))
  expect_equal(sum(ds$events$event_type_key == "bsi"), 1L)
  expect_only_period_stay(ds)
})

test_that("import_dhis2 counts no wide exemption of a record the returned dataset does not hold", {
  # The exception names the absent repeat on 12-28 and exempts it in the
  # wide read; an exempted record becomes the walk's base there, so the
  # period's infection of 02-10 stands 44 days clear of it. Neither the
  # finding nor its exemption of a record the dataset drops reaches the
  # summary.
  record <- two_stay_record()
  record$events <- list(
    pass_admission("EVT_A0", "ENR_0", "TE_1", "2023-12-20", 1),
    pass_bsi("EVT_B0", "ENR_0", "TE_1", "2023-12-24"),
    pass_bsi("EVT_B0B", "ENR_0", "TE_1", "2023-12-28"),
    pass_end("EVT_E0", "ENR_0", "TE_1", "2023-12-30", 11),
    pass_admission("EVT_A1", "ENR_1", "TE_1", "2024-01-01", 1),
    pass_bsi("EVT_B1", "ENR_1", "TE_1", "2024-02-10"),
    pass_end("EVT_E1", "ENR_1", "TE_1", "2024-02-15", 46))
  m <- new_dhis2_mock(pass_fixtures(record$enrolments, record$events))
  httr2::local_mocked_responses(m$mock)

  exceptions <- tibble::tibble(
    RULE_ID           = 49L,
    NEOIPC_PATIENT_ID = "PAT_1",
    ENROLMENT_DATE    = as.Date("2023-12-20"),
    EVENT_TYPE        = "bsi",
    EVENT_DATE        = as.Date("2023-12-28"))
  ds <- import_dhis2(test_conn(), pass_opts(
    include_invalid_patients = exceptions))

  expect_equal(nrow(ds$validationResults), 0L)
  expect_equal(nrow(ds$validationSummary[
    !is.na(ds$validationSummary$rule_id), ]), 0L)
  totals <- ds$validationSummary[is.na(ds$validationSummary$rule_id), ]
  expect_equal(totals$n_removed, c(0L, 0L, 0L))
  expect_equal(totals$n_exempted, c(0L, 0L, 0L))
  expect_equal(sum(ds$events$event_type_key == "bsi"), 1L)
  expect_only_period_stay(ds)
})

test_that("import_dhis2 reads a not-yet-completed form that holds no data value as the valueless form it is", {
  # A draft sepsis form with no data value at all, the state of a form
  # nobody has touched: its unnests drop to no rows, and the readers for
  # the findings and the substance days return their compiled empties
  # rather than joining on a column the unnests consumed.
  record <- two_stay_record()
  record$enrolments <- list(pass_enrolment("ENR_1", "TE_1", "2024-01-01"))
  record$events <- list(
    pass_admission("EVT_A1", "ENR_1", "TE_1", "2024-01-01", 1),
    pass_event("EVT_B1", pass_stages$bsi, "ENR_1", "TE_1", "2024-01-05",
               status = "ACTIVE"),
    pass_end("EVT_E1", "ENR_1", "TE_1", "2024-01-20", 20))
  m <- new_dhis2_mock(pass_fixtures(record$enrolments, record$events))
  httr2::local_mocked_responses(m$mock)

  ds <- import_dhis2(test_conn(), pass_opts())

  expect_equal(nrow(ds$infectiousAgentFindings), 0L)
  expect_equal(nrow(ds$unknownPathogenNames), 0L)
  expect_equal(nrow(ds$substanceDays), 0L)
  expect_only_period_stay(ds)
})

test_that("import_dhis2 reads an event response whose forms all hold no data value", {
  # An enrolment nothing has been entered on: every event of the response
  # carries an empty `dataValues` array, which collapses that column away
  # unless the parse materializes it again; the import runs on it, and the
  # open stay is simply one the caller never asked the dataset to hold —
  # every tracker and form table returns empty.
  record <- two_stay_record()
  record$enrolments <- list(
    pass_enrolment("ENR_1", "TE_1", "2024-01-01", status = "ACTIVE"))
  record$events <- list(
    pass_event("EVT_B1", pass_stages$bsi, "ENR_1", "TE_1", "2024-01-05",
               status = "ACTIVE"),
    pass_event("EVT_S1", pass_stages$ssi, "ENR_1", "TE_1", "2024-01-06",
               status = "ACTIVE"))
  m <- new_dhis2_mock(pass_fixtures(record$enrolments, record$events))
  httr2::local_mocked_responses(m$mock)

  ds <- import_dhis2(test_conn(), pass_opts())

  expect_equal(nrow(ds$events), 0L)
  expect_equal(nrow(ds$infectiousAgentFindings), 0L)
  expect_equal(nrow(ds$ssiData), 0L)
  expect_equal(nrow(ds$admissionData), 0L)
  expect_equal(nrow(ds$substanceDays), 0L)
  # The patient whose every stay is open leaves with those stays and is no
  # invalid record: nothing names them, and nothing was removed.
  expect_equal(nrow(ds$validationResults), 0L)
  totals <- ds$validationSummary[is.na(ds$validationSummary$rule_id), ]
  expect_equal(totals$n_removed, c(0L, 0L, 0L))
})

test_that("import_dhis2 fetches the patients of every stay when it reads wide for the pass", {
  # The pass judges every stay, so its patient query must not filter by
  # program status: on a real server `programStatus=COMPLETED` answers only
  # with patients holding at least one completed enrolment, and the patient
  # whose every stay is open would never reach the walk the pass judges by.
  # An import without the pass still asks for the completed patients alone.
  record <- two_stay_record()
  record$enrolments <- list(
    pass_enrolment("ENR_1", "TE_1", "2024-01-01", status = "ACTIVE"))
  record$events <- list(
    pass_admission("EVT_A1", "ENR_1", "TE_1", "2024-01-01", 1),
    pass_bsi("EVT_B1", "ENR_1", "TE_1", "2024-01-05", status = "ACTIVE"))
  m <- new_dhis2_mock(pass_fixtures(record$enrolments, record$events))
  httr2::local_mocked_responses(m$mock)

  ds <- import_dhis2(test_conn(), pass_opts())
  # The patient whose only stay is open leaves with that stay: the pass
  # judges neither, and the wide read's record asks no rule reported them.
  expect_equal(nrow(ds$validationResults), 0L)
  totals <- ds$validationSummary[is.na(ds$validationSummary$rule_id), ]
  expect_equal(totals$n_removed, c(0L, 0L, 0L))
  te_urls <- Filter(
    function(u) grepl("/tracker/trackedEntities", u, fixed = TRUE), m$urls())
  expect_gt(length(te_urls), 0L)
  expect_false(any(grepl("programStatus=COMPLETED", te_urls, fixed = TRUE)))

  m2 <- new_dhis2_mock(pass_fixtures(record$enrolments, record$events))
  httr2::local_mocked_responses(m2$mock)
  import_dhis2(test_conn(), pass_opts(include_invalid_patients = TRUE))
  te_urls2 <- Filter(
    function(u) grepl("/tracker/trackedEntities", u, fixed = TRUE), m2$urls())
  expect_true(any(grepl("programStatus=COMPLETED", te_urls2, fixed = TRUE)))
})

test_that("import_dhis2 without a period judges no completed form of a stay the status filters leave out", {
  # With no reporting period the narrowing returns the read unchanged, so
  # the pass may only judge it after the filters' record-wise replay. The
  # open stay holds a completed SSI form whose depth no criterion confirms:
  # rule 61, which removes patients, would flag it there — and the patient,
  # whose completed stay is valid, would leave with it.
  record <- two_stay_record()
  record$enrolments <- list(
    pass_enrolment("ENR_1", "TE_1", "2024-01-01"),
    pass_enrolment("ENR_0", "TE_1", "2024-01-15", status = "ACTIVE"))
  record$events <- list(
    pass_admission("EVT_A1", "ENR_1", "TE_1", "2024-01-01", 1),
    pass_bsi("EVT_B1", "ENR_1", "TE_1", "2024-01-05"),
    pass_end("EVT_E1", "ENR_1", "TE_1", "2024-01-10"),
    pass_ssi_undefined("EVT_S0", "ENR_0", "TE_1", "2024-01-20"))
  m <- new_dhis2_mock(pass_fixtures(record$enrolments, record$events))
  httr2::local_mocked_responses(m$mock)

  ds <- import_dhis2(test_conn(), pass_opts(surveillance_end_from = NULL))

  # The patient and its completed stay stay; the open stay and its form
  # leave as records the caller never asked the dataset to hold, and no
  # finding names either.
  expect_equal(as.character(ds$patients$patient_id), "PAT_1")
  expect_equal(nrow(ds$enrollments), 1L)
  expect_equal(sum(ds$events$event_type_key == "end"), 1L)
  expect_equal(sum(ds$events$event_type_key == "ssi"), 0L)
  expect_equal(nrow(ds$ssiData), 0L)
  expect_equal(nrow(ds$validationResults), 0L)
  totals <- ds$validationSummary[is.na(ds$validationSummary$rule_id), ]
  expect_equal(totals$n_removed, c(0L, 0L, 0L))
})

test_that("import_dhis2 lets no cancelled stay base the repeat rule", {
  # The wide read fetches cancelled enrolments with the rest; they judge
  # nothing, so the cancelled stay's completed infection of 12-28 opens no
  # 14 days: the period's infection of 01-05 stands, unflagged.
  record <- two_stay_record()
  record$enrolments[[1]] <- pass_enrolment(
    "ENR_0", "TE_1", "2023-12-20", status = "CANCELLED")
  m <- new_dhis2_mock(pass_fixtures(record$enrolments, record$events))
  httr2::local_mocked_responses(m$mock)

  ds <- import_dhis2(test_conn(), pass_opts())

  expect_equal(sum(ds$events$event_type_key == "bsi"), 1L)
  expect_only_period_stay(ds)
  expect_equal(nrow(ds$validationResults), 0L)
})

# One import case per infection rule whose removal of the infection and
# keeping of the patient the tests above do not yet show: rules 30, 33, 34,
# 37, and 38. Each flags one infection on the period's only stay; the
# infection leaves with its finding and nothing else of the stay does.
# Rule 29's case stands above (with 49 and 19).

test_that("import_dhis2 removes an infection of rule 30 alone and keeps the patient", {
  record <- two_stay_record()
  # A type-3 admission with its recorded day of life 5: the sepsis of the
  # stay's second day fails rule 30 and, on day of life 6, clears rule 29.
  record$enrolments <- list(pass_enrolment("ENR_1", "TE_1", "2024-01-01"))
  record$events <- list(
    pass_admission("EVT_A1", "ENR_1", "TE_1", "2024-01-01", 5, type = 3),
    pass_bsi("EVT_B1", "ENR_1", "TE_1", "2024-01-02"),
    pass_end("EVT_E1", "ENR_1", "TE_1", "2024-01-20", 20))
  m <- new_dhis2_mock(pass_fixtures(record$enrolments, record$events))
  httr2::local_mocked_responses(m$mock)

  ds <- import_dhis2(test_conn(), pass_opts())

  expect_equal(sum(ds$events$event_type_key == "bsi"), 0L)
  expect_equal(nrow(ds$sepsisData), 0L)
  expect_equal(nrow(ds$infectiousAgentFindings), 0L)
  expect_equal(ds$validationResults$rule_id, 30L)
  expect_only_period_stay(ds)
  expect_equal(nrow(ds$admissionData), 1L)
  expect_equal(nrow(ds$surveillanceEndData), 1L)
})

test_that("import_dhis2 removes an infection of rule 33 alone and keeps the patient", {
  record <- two_stay_record()
  # The pneumonia of 01-03 stands on day of life 3, within rule 33's window,
  # and on the stay's third day, outside rule 34's.
  record$enrolments <- list(pass_enrolment("ENR_1", "TE_1", "2024-01-01"))
  record$events <- list(
    pass_admission("EVT_A1", "ENR_1", "TE_1", "2024-01-01", 1),
    pass_hap("EVT_H1", "ENR_1", "TE_1", "2024-01-03"),
    pass_end("EVT_E1", "ENR_1", "TE_1", "2024-01-20", 20))
  m <- new_dhis2_mock(
    pass_fixtures(record$enrolments, record$events, nec_hap = TRUE))
  httr2::local_mocked_responses(m$mock)

  ds <- import_dhis2(test_conn(), pass_opts())

  expect_equal(sum(ds$events$event_type_key == "hap"), 0L)
  expect_equal(ds$validationResults$rule_id, 33L)
  expect_only_period_stay(ds)
  expect_equal(nrow(ds$admissionData), 1L)
  expect_equal(nrow(ds$surveillanceEndData), 1L)
})

test_that("import_dhis2 removes an infection of rule 34 alone and keeps the patient", {
  record <- two_stay_record()
  # The type-3 admission's recorded day of life 5 clears rule 33 for the
  # pneumonia of the stay's first day; rule 34 does not clear.
  record$enrolments <- list(pass_enrolment("ENR_1", "TE_1", "2024-01-01"))
  record$events <- list(
    pass_admission("EVT_A1", "ENR_1", "TE_1", "2024-01-01", 5, type = 3),
    pass_hap("EVT_H1", "ENR_1", "TE_1", "2024-01-01"),
    pass_end("EVT_E1", "ENR_1", "TE_1", "2024-01-20", 20))
  m <- new_dhis2_mock(
    pass_fixtures(record$enrolments, record$events, nec_hap = TRUE))
  httr2::local_mocked_responses(m$mock)

  ds <- import_dhis2(test_conn(), pass_opts())

  expect_equal(sum(ds$events$event_type_key == "hap"), 0L)
  expect_equal(ds$validationResults$rule_id, 34L)
  expect_only_period_stay(ds)
  expect_equal(nrow(ds$admissionData), 1L)
  expect_equal(nrow(ds$surveillanceEndData), 1L)
})

test_that("import_dhis2 removes an infection of rule 37 alone and keeps the patient", {
  record <- two_stay_record()
  record$enrolments <- list(pass_enrolment("ENR_1", "TE_1", "2024-01-01"))
  record$events <- list(
    pass_admission("EVT_A1", "ENR_1", "TE_1", "2024-01-01", 1),
    pass_nec("EVT_N1", "ENR_1", "TE_1", "2024-01-03"),
    pass_end("EVT_E1", "ENR_1", "TE_1", "2024-01-20", 20))
  m <- new_dhis2_mock(
    pass_fixtures(record$enrolments, record$events, nec_hap = TRUE))
  httr2::local_mocked_responses(m$mock)

  ds <- import_dhis2(test_conn(), pass_opts())

  expect_equal(sum(ds$events$event_type_key == "nec"), 0L)
  expect_equal(ds$validationResults$rule_id, 37L)
  expect_only_period_stay(ds)
  expect_equal(nrow(ds$admissionData), 1L)
  expect_equal(nrow(ds$surveillanceEndData), 1L)
})

test_that("import_dhis2 removes an infection of rule 38 alone and keeps the patient", {
  record <- two_stay_record()
  record$enrolments <- list(pass_enrolment("ENR_1", "TE_1", "2024-01-01"))
  record$events <- list(
    pass_admission("EVT_A1", "ENR_1", "TE_1", "2024-01-01", 5, type = 3),
    pass_nec("EVT_N1", "ENR_1", "TE_1", "2024-01-01"),
    pass_end("EVT_E1", "ENR_1", "TE_1", "2024-01-20", 20))
  m <- new_dhis2_mock(
    pass_fixtures(record$enrolments, record$events, nec_hap = TRUE))
  httr2::local_mocked_responses(m$mock)

  ds <- import_dhis2(test_conn(), pass_opts())

  expect_equal(sum(ds$events$event_type_key == "nec"), 0L)
  expect_equal(ds$validationResults$rule_id, 38L)
  expect_only_period_stay(ds)
  expect_equal(nrow(ds$admissionData), 1L)
  expect_equal(nrow(ds$surveillanceEndData), 1L)
})

test_that("import_dhis2 and a later validate() break one same-instant pair alike without the id opt-in", {
  # The two sepsis forms of 01-04 carry one `createdAt` and distinct
  # infectious agents; no option lets the dataset show which is which, so
  # only the DHIS2 event id the import fetched for the rank can order them.
  # The import without the pass leaves both records and `validate()` names
  # one by its internal key; the pass on the same data must remove exactly
  # the form that key names.
  record <- two_stay_record()
  record$enrolments <- list(pass_enrolment("ENR_1", "TE_1", "2024-01-01"))
  record$events <- list(
    pass_admission("EVT_A1", "ENR_1", "TE_1", "2024-01-01", 1),
    pass_bsi("EVT_B1", "ENR_1", "TE_1", "2024-01-04", agent_code = "42"),
    pass_bsi("EVT_B2", "ENR_1", "TE_1", "2024-01-04", agent_code = "43"),
    pass_end("EVT_E1", "ENR_1", "TE_1", "2024-01-20", 20))
  m <- new_dhis2_mock(pass_fixtures(record$enrolments, record$events))
  httr2::local_mocked_responses(m$mock)
  ds <- import_dhis2(test_conn(), import_test_opts(
    surveillance_end_from  = as.Date("2024-01-01"),
    include_invalid_patients = TRUE,
    include_timestamps     = FALSE))
  flagged <- validate(ds, rules = 49L)
  expect_equal(nrow(flagged), 1L)
  # The internal keys one import assigns are random and name nothing in
  # another, so the two imports are matched through the distinct agents of
  # the two forms: the form the standalone rule flags is EVT_B2's, code 43.
  expect_equal(
    as.integer(ds$infectiousAgentFindings$pathogen_key[
      ds$infectiousAgentFindings$event_key %in% flagged$event_key]),
    43L)

  m2 <- new_dhis2_mock(pass_fixtures(record$enrolments, record$events))
  httr2::local_mocked_responses(m2$mock)
  ds2 <- import_dhis2(test_conn(), pass_opts(include_timestamps = FALSE))
  # The pass removed the same form from the same data: the survivor holds
  # EVT_B1's agent, code 42, and nothing is left to break.
  expect_equal(sum(ds2$events$event_type_key == "bsi"), 1L)
  expect_equal(as.integer(ds2$infectiousAgentFindings$pathogen_key), 42L)
  expect_equal(nrow(validate(ds2, rules = 49L)), 0L)
})

# ---------------------------------------------------------------------------
# Unpaged tracked-entity reads against the server's silent cap.
#
# An unpaged tracker query answers with at most the system setting
# `KeyTrackedEntityMaxLimit` (2.40's `KeyTrackedEntityInstanceMaxLimit`,
# 50,000 by default) and raises nothing for the entities left out: the store
# limit branch appends `LIMIT <setting>` (read at 2.40.12
# HibernateTrackedEntityInstanceStore.getFromSubQueryLimitAndOffset, at
# 2.41.11 HibernateTrackedEntityStore.addLimitAndOffset, at 2.42.7.1
# getFromSubQueryLimitAndOffset, and at 2.43.3
# JdbcTrackedEntityStore.addLimitAndOffset). A setting of zero or below
# disables that branch on all four lines. The total a paged answer carries
# with `totalPages=true` is not capped — its count query skips the limit
# clause (2.40.12 `if (!isCountQuery)`, 2.41.11 getTrackedEntityCount over
# getCountQuery, 2.42.7.1 and 2.43.3 the pager's total supplier) — so a
# one-item paged probe with the very criteria of the full read tells whether
# the scope holds more tracked entities than the read returned. The setting
# is read over `GET /api/systemSettings/{key}` with `Accept: text/plain`:
# every supported DHIS2 line answers a `*/*` (httr2's default) or JSON
# request to it with a JSON map and gives the bare number the check reads
# only to a request naming plain text. A 403 on this setting is not DHIS2's
# own answer on any supported line (the 2.40/2.41 GET carries no authority
# gate, and the 2.42/2.43 one answers 403 only for a confidential key read
# without superuser, which this setting is not), so where something in front
# of DHIS2 or a future build answers 403 the check takes it as settled and
# warns instead of failing or silently skipping the check; a check that
# cannot finish for any other reason — a settings or verification read that
# fails or an answer it cannot read — refuses the import, since a read that
# may be truncated is never imported and a retry settles these failures.
# ---------------------------------------------------------------------------

# A body answering GET /api/systemSettings/{key}: the plain number the
# setting holds, as the server answers it.
tracked_entity_limit_setting_fixture <- function(value) as.character(value)

# A body answering the limit probe: a paged one-item answer carrying `total`,
# in the line's pager shape — 2.40 unwraps the pager fields flat into the
# response (PagingWrapper's @JsonUnwrapped pager) and 2.41+ nests them under
# `pager` (the tracker view Page's Pager). A `total` of NULL answers without
# one, as a server that did not page as asked does.
tracked_entity_total_fixture <- function(total, version) {
  if (is.null(total))
    pager <- list(page = 1L, pageSize = 1L)
  else
    pager <- list(page = 1L, pageSize = 1L, total = total, pageCount = total)
  body <- list(trackedEntities = list(list(trackedEntity = "PAT_1")))
  if (as.numeric_version(version) >= "2.41") body$pager <- pager
  else body <- utils::modifyList(body, pager)
  as.character(jsonlite::toJSON(body, auto_unbox = TRUE, null = "null"))
}

# A trackedEntities fixture answering the unpaged read with the whole
# fixture and the limit probe — the one tracked-entity request naming
# `pageSize` — with `total`.
serve_tracked_entities_with_total <- function(full_json, total, version) {
  # force(): the callers rebind fx$trackedEntities to the returned function,
  # and R would otherwise force this promise when the function runs — after
  # the rebinding — handing it itself instead of the fixture text.
  force(full_json)
  force(total)
  force(version)
  function(req) {
    if ("pageSize" %in% names(httr2::url_parse(req$url)$query))
      tracked_entity_total_fixture(total, version)
    else
      full_json
  }
}

# The full-import fixtures with a server setting of `setting`, a scope of
# `total` tracked entities and the two-patient tracker fixture as the whole
# read.
tracked_entity_cap_fixtures <- function(version, setting, total) {
  fx <- import_test_fixtures(version, me_fixture_for(version))
  fx$systemSettings <- tracked_entity_limit_setting_fixture(setting)
  fx$trackedEntities <- serve_tracked_entities_with_total(
    fx$trackedEntities, total, version)
  fx
}

# The tracker tracked-entity requests, split: a probe pages with
# `pageSize`, the full read does not.
tracked_entity_probe_urls <- function(urls)
  Filter(function(u)
    grepl("/tracker/trackedEntities", u, fixed = TRUE) &&
      "pageSize" %in% names(httr2::url_parse(u)$query), urls)

tracked_entity_read_urls <- function(urls)
  Filter(function(u)
    grepl("/tracker/trackedEntities", u, fixed = TRUE) &&
      !"pageSize" %in% names(httr2::url_parse(u)$query), urls)

# The query a request carries apart from the paging parameters, so a probe
# can be compared to the full read it verifies.
tracked_entity_criteria_of <- function(url) {
  q <- httr2::url_parse(url)$query
  q[!names(q) %in%
      c("paging", "skipPaging", "page", "pageSize", "totalPages")]
}

tracked_entity_setting_url <- function(urls) {
  hit <- Filter(function(u) grepl("/systemSettings/", u, fixed = TRUE), urls)
  if (length(hit) == 0L) NA_character_ else hit[[1]]
}

test_that("import_dhis2 refuses a tracked-entity read truncated at the server limit", {
  # The mocked setting is 2, not the default 50,000: only reading the
  # server's setting fires the refusal on a two-patient read.
  m <- new_dhis2_mock(tracked_entity_cap_fixtures("2.41.9.0", setting = 2L, total = 3L))
  httr2::local_mocked_responses(m$mock)

  err <- expect_error(
    import_dhis2(test_conn(), import_test_opts()),
    class = "neoipcr_tracked_entity_limit_reached")
  # The refusal names the server's limit and the true count, so the reader
  # knows what to raise and how far the read falls short. Pinned as text: a
  # digit-only match would pass on a message that swapped the two.
  expect_match(conditionMessage(err), "limit of 2 rows")
  expect_match(conditionMessage(err), "counts 3 in the import's scope")
  # The >= 2.41 key, not 2.40's, on a 2.41 server.
  expect_match(tracked_entity_setting_url(m$urls()), "/KeyTrackedEntityMaxLimit$")
  probe <- tracked_entity_probe_urls(m$urls())
  expect_length(probe, 1L)
  q <- httr2::url_parse(probe[[1]])$query
  expect_equal(q$paging, "true")
  expect_equal(q$pageSize, "1")
  expect_equal(q$totalPages, "true")
  # The probe asks with the very criteria of the full read, which is what
  # makes its total comparable to the read's count.
  expect_equal(tracked_entity_criteria_of(probe[[1]]),
               tracked_entity_criteria_of(tracked_entity_read_urls(m$urls())[[1]]))
})

test_that("the tracked-entity limit check keeps the >= 2.41 shapes on 2.42 and 2.43", {
  # The check picks its settings key, the probe's paging flag, and where it
  # reads the probe's total by `version >= "2.41"`. The other cap tests pin
  # those branches on 2.41.9.0 and 2.40.12.0; on these two lines a branch
  # narrowed to 2.41 alone would stay green, and the pre-tag runs decide
  # support for these lines. The refusal is part of the pin: it comes only
  # when the check reads the total from the nested `pager` these fixtures
  # answer with — a check that looked for the flat 2.40 fields would find no
  # total and warn instead of refusing.
  for (v in c("2.42.5.1", "2.43.0.1")) {
    m <- new_dhis2_mock(
      tracked_entity_cap_fixtures(v, setting = 2L, total = 3L))
    httr2::local_mocked_responses(m$mock)

    expect_error(
      without_unsupported_warning(
        import_dhis2(test_conn(), import_test_opts())),
      "limit of 2 rows",
      class = "neoipcr_tracked_entity_limit_reached",
      info = v)
    # The >= 2.41 key, not 2.40's, on these lines.
    expect_match(tracked_entity_setting_url(m$urls()),
                 "/KeyTrackedEntityMaxLimit$", info = v)
    probe <- tracked_entity_probe_urls(m$urls())
    expect_equal(length(probe), 1L, info = v)
    q <- httr2::url_parse(probe[[1]])$query
    # The probe pages with `paging=true`, as 2.42 and 2.43 parse it; they do
    # not know `skipPaging` and would answer no total at all to it.
    expect_equal(q$paging, "true", info = v)
    expect_false("skipPaging" %in% names(q), info = v)
    expect_equal(q$pageSize, "1", info = v)
    expect_equal(q$totalPages, "true", info = v)
  }
})

test_that("import_dhis2 accepts a read of exactly the limit once the probe says the scope is that large", {
  m <- new_dhis2_mock(tracked_entity_cap_fixtures("2.41.9.0", setting = 2L, total = 2L))
  httr2::local_mocked_responses(m$mock)

  ds <- import_dhis2(test_conn(), import_test_opts())
  expect_s3_class(ds, "neoipcr_ds")
  expect_equal(nrow(ds$patients), 2L)
  # The probe is what settled the ambiguity: one paged read.
  expect_length(tracked_entity_probe_urls(m$urls()), 1L)
})

test_that("import_dhis2 neither probes nor refuses below the limit", {
  # Setting 3 over two patients: the read cannot have been truncated, so
  # no verification request is spent, whatever the scope really holds.
  # The test stands against a check that probed below the limit.
  m <- new_dhis2_mock(tracked_entity_cap_fixtures("2.41.9.0", setting = 3L, total = 99L))
  httr2::local_mocked_responses(m$mock)

  ds <- import_dhis2(test_conn(), import_test_opts())
  expect_s3_class(ds, "neoipcr_ds")
  expect_length(tracked_entity_probe_urls(m$urls()), 0L)
})

test_that("a server limit of zero disables the tracked-entity check", {
  # Every supported line disables the cap when the setting is zero or
  # below; the import must not refuse, and must not even probe.
  m <- new_dhis2_mock(tracked_entity_cap_fixtures("2.41.9.0", setting = 0L, total = 3L))
  httr2::local_mocked_responses(m$mock)

  ds <- import_dhis2(test_conn(), import_test_opts())
  expect_s3_class(ds, "neoipcr_ds")
  expect_length(tracked_entity_probe_urls(m$urls()), 0L)
  # The setting was still read: zero is known to mean "no cap" only
  # because the read answers what the server holds.
  expect_false(is.na(tracked_entity_setting_url(m$urls())))
})

test_that("a forbidden settings read warns and lets the import proceed", {
  # DHIS2 itself answers no 403 for this setting on the supported lines; a
  # 403 reaches the check from something in front of the server or from a
  # future build, and the check takes it as settled.
  fx <- tracked_entity_cap_fixtures("2.41.9.0", setting = 2L, total = 3L)
  m <- new_dhis2_mock(fx, status = list(systemSettings = 403L))
  httr2::local_mocked_responses(m$mock)

  w <- NULL
  n_w <- 0L
  ds <- withCallingHandlers(
    import_dhis2(test_conn(), import_test_opts()),
    neoipcr_tracked_entity_limit_unverified = function(cond) {
      w <<- cond
      n_w <<- n_w + 1L
      rlang::cnd_muffle(cond)
    })
  expect_false(is.null(w))
  # The documentation promises one warning per import, not one per layer.
  expect_equal(n_w, 1L)
  # The warning names the setting whose read met the 403 and says the
  # answer is not DHIS2's own, so the reader knows to look at what stands
  # in front of the server.
  expect_match(conditionMessage(w), "KeyTrackedEntityMaxLimit")
  expect_match(conditionMessage(w), "HTTP 403")
  expect_match(conditionMessage(w), "does not answer for this setting")
  expect_s3_class(ds, "neoipcr_ds")
  # Nothing was verified, so nothing was probed either.
  expect_length(tracked_entity_probe_urls(m$urls()), 0L)
})

test_that("the settings read asks the server for the plain value", {
  # A `*/*` or JSON request to `GET /api/systemSettings/{key}` is answered
  # with a JSON map on every supported line, and the bare number the check
  # reads only comes to a request naming `Accept: text/plain` (confirmed on
  # 2.40.12, 2.41.11, 2.42.7.1, and 2.43.3). The mock behaves like
  # those servers and answers the settings request only when the header is
  # there; without it the settings read fails and the import refuses. With
  # it, this read sits below the limit and the import proceeds unprobed.
  fx <- tracked_entity_cap_fixtures("2.41.9.0", setting = 3L, total = 99L)
  seen_accept <- NULL
  m <- new_dhis2_mock(
    fx,
    status = list(systemSettings = function(req) {
      acc <- req$headers[tolower(names(req$headers)) == "accept"]
      seen_accept <<- if (length(acc)) acc[[1]] else NULL
      if (identical(seen_accept, "text/plain")) 200L else 406L
    }))
  httr2::local_mocked_responses(m$mock)

  ds <- import_dhis2(test_conn(), import_test_opts())
  expect_s3_class(ds, "neoipcr_ds")
  expect_equal(seen_accept, "text/plain")
})

test_that("a settings read that fails for another reason refuses the import", {
  # A transient server error on the settings read leaves the check unable to
  # tell whether the read was cut off, and a read that may be truncated is
  # never imported: the import is refused, not warned through. The setting is
  # 2 and the scope 3 here, so the read really is truncated and only the
  # settings failure hides it.
  fx <- tracked_entity_cap_fixtures("2.41.9.0", setting = 2L, total = 3L)
  m <- new_dhis2_mock(fx, status = list(systemSettings = 500L))
  httr2::local_mocked_responses(m$mock)

  err <- expect_error(
    import_dhis2(test_conn(), import_test_opts()),
    class = "neoipcr_tracked_entity_limit_check_failed")
  # The refusal says what the settings read met, so the reader can tell a
  # server error from the settled 403, and what to do about it.
  expect_match(conditionMessage(err), "HTTP 500")
  expect_match(conditionMessage(err), "Retry the import")
  # Nothing was verified, so nothing was probed either.
  expect_length(tracked_entity_probe_urls(m$urls()), 0L)
})

test_that("a settings read that times out refuses the import", {
  fx <- tracked_entity_cap_fixtures("2.41.9.0", setting = 2L, total = 3L)
  # The shape a transport failure takes in the pinned httr2 (1.3.0): an
  # httr2_failure carrying no response, so the refusal quotes the message.
  fx$systemSettings <- function(req)
    rlang::abort("Timeout was reached [dhis2.example]: Operation timed out",
                 class = c("httr2_failure", "httr2_error"))
  m <- new_dhis2_mock(fx)
  httr2::local_mocked_responses(m$mock)

  err <- expect_error(
    import_dhis2(test_conn(), import_test_opts()),
    class = "neoipcr_tracked_entity_limit_check_failed")
  expect_match(conditionMessage(err), "Timeout")
  # The refusal names the setting it could not read and points at the retry
  # that settles this failure.
  expect_match(conditionMessage(err), "KeyTrackedEntityMaxLimit")
  expect_match(conditionMessage(err), "Retry the import")
  expect_length(tracked_entity_probe_urls(m$urls()), 0L)
})

test_that("a settings answer that holds no whole number refuses the import", {
  # Not an error, an answer the check cannot read: it holds neither a
  # ceiling to compare against nor a reason to assume one. The fraction
  # and the infinity parse as numbers but stand as no ceiling — neither
  # can ever equal a row count, and a value that says nothing about a
  # truncation is not an answer to read below.
  for (answer in c("unavailable", "2.5", "Inf"))
  {
    fx <- tracked_entity_cap_fixtures("2.41.9.0", setting = 2L, total = 3L)
    fx$systemSettings <- answer
    m <- new_dhis2_mock(fx)
    httr2::local_mocked_responses(m$mock)

    err <- expect_error(
      import_dhis2(test_conn(), import_test_opts()),
      class = "neoipcr_tracked_entity_limit_check_failed")
    expect_match(conditionMessage(err), "held no whole number")
    # The refusal names the setting whose answer it could not read and the
    # retry the reader should try next.
    expect_match(conditionMessage(err), "KeyTrackedEntityMaxLimit")
    expect_match(conditionMessage(err), "Retry the import")
    expect_length(tracked_entity_probe_urls(m$urls()), 0L)
  }
})

test_that("a zero-row read is not checked at all", {
  # Every limit that caps at all allows at least one row, so a read that
  # returned nothing cannot have been cut off: the check asks the server
  # nothing, not even where its answer would have warned (a 403). The
  # test stands against a check that probed even an empty read.
  fx <- import_test_fixtures("2.41.9.0", me_fixture_for("2.41.9.0"))
  fx$trackedEntities <- '{"trackedEntities":[]}'
  m <- new_dhis2_mock(fx, status = list(systemSettings = 403L))
  httr2::local_mocked_responses(m$mock)

  w <- 0L
  ds <- withCallingHandlers(
    import_dhis2(test_conn(), import_test_opts()),
    neoipcr_tracked_entity_limit_unverified = function(cond) {
      w <<- w + 1L
      rlang::cnd_muffle(cond)
    })
  expect_s3_class(ds, "neoipcr_ds")
  expect_equal(w, 0L)
  expect_identical(tracked_entity_setting_url(m$urls()), NA_character_)
})

test_that("an import that keeps no patients is not checked", {
  # Under `include_patient = "no"` nothing the tracked-entity read could
  # change is kept: the patients and their internal map come back empty,
  # the enrolments inner-join that empty map, the events return empty, and
  # the validation pass does not run — so the check asks the server
  # nothing. The setting here is 2 over a two-row read with a scope of 3:
  # were the check to run, it would refuse this import as truncated. If the
  # assertions below ever show records, the exemption is a hole.
  fx <- tracked_entity_cap_fixtures("2.41.9.0", setting = 2L, total = 3L)
  m <- new_dhis2_mock(fx)
  httr2::local_mocked_responses(m$mock)

  ds <- import_dhis2(
    test_conn(),
    import_test_opts(include_patient = "no", include_enrollment = "full"))
  expect_s3_class(ds, "neoipcr_ds")
  expect_equal(nrow(ds$patients), 0L)
  expect_equal(nrow(ds$enrollments), 0L)
  expect_equal(nrow(ds$events), 0L)
  expect_identical(tracked_entity_setting_url(m$urls()), NA_character_)
  expect_length(tracked_entity_probe_urls(m$urls()), 0L)
})

test_that("a probe answered without a total warns and lets the import proceed", {
  # The ceiling was read (2) and the read hit it, but the paged answer came
  # back with no count — a server that did not page as asked leaves the
  # verification unsettled, which is told, not swallowed.
  fx <- tracked_entity_cap_fixtures("2.41.9.0", setting = 2L, total = NULL)
  m <- new_dhis2_mock(fx)
  httr2::local_mocked_responses(m$mock)

  w <- NULL
  n_w <- 0L
  ds <- withCallingHandlers(
    import_dhis2(test_conn(), import_test_opts()),
    neoipcr_tracked_entity_limit_unverified = function(cond) {
      w <<- cond
      n_w <<- n_w + 1L
      rlang::cnd_muffle(cond)
    })
  expect_false(is.null(w))
  # The documentation promises one warning per import, not one per layer.
  expect_equal(n_w, 1L)
  expect_match(conditionMessage(w), "carried no usable total")
  expect_s3_class(ds, "neoipcr_ds")
  # The probe went out once — the refusal needs it, the warning follows it.
  expect_length(tracked_entity_probe_urls(m$urls()), 1L)
})

test_that("a probe total that is no countable number warns and lets the import proceed", {
  # The answer holds a total where the pager's total stands, but not one
  # the check can count. An uncountable total leaves the verification
  # unsettled like a missing one does: told once under the same class,
  # never refused — an unsettled check is not a failed read.
  fx <- tracked_entity_cap_fixtures("2.41.9.0", setting = 2L, total = "abc")
  m <- new_dhis2_mock(fx)
  httr2::local_mocked_responses(m$mock)

  w <- NULL
  n_w <- 0L
  ds <- withCallingHandlers(
    import_dhis2(test_conn(), import_test_opts()),
    neoipcr_tracked_entity_limit_unverified = function(cond) {
      w <<- cond
      n_w <<- n_w + 1L
      rlang::cnd_muffle(cond)
    })
  expect_false(is.null(w))
  # The documentation promises one warning per import, not one per layer.
  expect_equal(n_w, 1L)
  expect_s3_class(w, "neoipcr_tracked_entity_limit_unverified")
  expect_s3_class(ds, "neoipcr_ds")
  expect_length(tracked_entity_probe_urls(m$urls()), 1L)
})

test_that("a verification read that meets a server error refuses the import", {
  # The verification cannot read the scope, so whether the read was cut off
  # stays unsettled — and an unsettled read is never imported. The scope
  # holds a third patient here, so were the probe answered the refusal
  # would be the truncation one; the server error must surface as the
  # check's own refusal instead.
  fx <- tracked_entity_cap_fixtures("2.41.9.0", setting = 2L, total = 3L)
  m <- new_dhis2_mock(
    fx,
    status = list(trackedEntities = function(req)
      if ("pageSize" %in% names(httr2::url_parse(req$url)$query)) 500L else 200L))
  httr2::local_mocked_responses(m$mock)

  err <- expect_error(
    import_dhis2(test_conn(), import_test_opts()),
    class = "neoipcr_tracked_entity_limit_check_failed")
  # The refusal names the limit the read met and what the verification met,
  # so the reader can tell it from the truncation refusal and from the
  # settled 403.
  expect_match(conditionMessage(err), "limit of 2 rows")
  expect_match(conditionMessage(err), "HTTP 500")
  expect_match(conditionMessage(err), "Retry the import")
  expect_length(tracked_entity_probe_urls(m$urls()), 1L)
})

test_that("a verification read that times out refuses the import", {
  fx <- tracked_entity_cap_fixtures("2.41.9.0", setting = 2L, total = 3L)
  serve_full <- fx$trackedEntities
  # A timeout is no HTTP status, so the fixture fails the probe outright
  # and lets the full read through, in the class shape the pinned httr2
  # gives a transport failure.
  fx$trackedEntities <- function(req) {
    if ("pageSize" %in% names(httr2::url_parse(req$url)$query))
      rlang::abort("Timeout was reached [dhis2.example]: Operation timed out",
                   class = c("httr2_failure", "httr2_error"))
    serve_full(req)
  }
  m <- new_dhis2_mock(fx)
  httr2::local_mocked_responses(m$mock)

  err <- expect_error(
    import_dhis2(test_conn(), import_test_opts()),
    class = "neoipcr_tracked_entity_limit_check_failed")
  expect_match(conditionMessage(err), "limit of 2 rows")
  expect_match(conditionMessage(err), "Timeout")
  expect_match(conditionMessage(err), "Retry the import")
  expect_length(tracked_entity_probe_urls(m$urls()), 1L)
})

test_that("a verification answer the check cannot read refuses the import", {
  # A 2xx whose body is no JSON at all — an intermediate proxy's page —
  # leaves the verification unmet like a failed request, and the import is
  # refused with the check's own class, not a raw parser error.
  fx <- tracked_entity_cap_fixtures("2.41.9.0", setting = 2L, total = 3L)
  serve_full <- fx$trackedEntities
  fx$trackedEntities <- function(req) {
    if ("pageSize" %in% names(httr2::url_parse(req$url)$query))
      "<html>proxy error</html>"
    else
      serve_full(req)
  }
  m <- new_dhis2_mock(fx)
  httr2::local_mocked_responses(m$mock)

  err <- expect_error(
    import_dhis2(test_conn(), import_test_opts()),
    class = "neoipcr_tracked_entity_limit_check_failed")
  expect_match(conditionMessage(err), "limit of 2 rows")
  expect_match(conditionMessage(err), "body the check could not read")
  expect_match(conditionMessage(err), "Retry the import")
})

test_that("a total the server answers as a string still settles the check numerically", {
  # The server's total is a Java long, so JSON answers a number; should an
  # answer ever hand back a digit string, the comparison must not fall back
  # to the lexicographic one, where "10" below "2" would let a truncated
  # read through.
  m <- new_dhis2_mock(
    tracked_entity_cap_fixtures("2.41.9.0", setting = 2L, total = "10"))
  httr2::local_mocked_responses(m$mock)

  expect_error(
    import_dhis2(test_conn(), import_test_opts()),
    class = "neoipcr_tracked_entity_limit_reached")
})

test_that("import_dhis2 refuses a truncated 2.40 read through the 2.40 key and pager", {
  m <- new_dhis2_mock(tracked_entity_cap_fixtures("2.40.12.0", setting = 2L, total = 3L))
  httr2::local_mocked_responses(m$mock)

  expect_error(
    import_dhis2(test_conn(), import_test_opts()),
    class = "neoipcr_tracked_entity_limit_reached")
  expect_match(tracked_entity_setting_url(m$urls()),
               "/KeyTrackedEntityInstanceMaxLimit$")
  probe <- tracked_entity_probe_urls(m$urls())
  expect_length(probe, 1L)
  q <- httr2::url_parse(probe[[1]])$query
  # The 2.40 paging request must drop the full read's `skipPaging`: the
  # adapter treats it as the request for everything, and the probe needs a
  # paged answer with the total.
  expect_false("skipPaging" %in% names(q))
  expect_equal(q$totalPages, "true")
  expect_equal(q$pageSize, "1")
})

test_that("the refusals print a round ceiling and total as grouped digits", {
  # `format(1e5, big.mark = ",")` gives "1e+05" unless scientific notation is
  # switched off, so a deployment whose ceiling sits at a round hundred
  # thousand or above gets it printed as "1e+05" in the refusals that name
  # it. A read of 100,000 rows cannot be a fixture, so the check itself is
  # driven with the import's request shapes over the mocked endpoints — the
  # same function the import calls, a round ceiling, and all three of the
  # refusals' format calls.
  version <- as.numeric_version("2.41.9.0")
  base <- httr2::request("https://dhis2.example.org/api/")
  te_req <- httr2::request("https://dhis2.example.org/api/tracker/trackedEntities") |>
    httr2::req_url_query(orgUnits = "OU_DEPT_1", paging = "false")

  run_check <- function(probe_response)
    httr2::with_mocked_responses(function(req)
      if (grepl("/systemSettings/", req$url, fixed = TRUE))
        mock_json_response(req$url, "100000", 200L)
      else
        probe_response(req),
      neoipcr:::check_tracked_entity_limit(
        base, version, n_read = 100000L, te_req = te_req))

  # The truncation refusal carries both the ceiling and the server's count.
  err <- expect_error(
    run_check(function(req)
      mock_json_response(
        req$url,
        list(pager = list(page = 1L, pageSize = 1L, total = 200000L)), 200L)),
    class = "neoipcr_tracked_entity_limit_reached")
  msg <- conditionMessage(err)
  expect_match(msg, "limit of 100,000 rows")
  expect_match(msg, "counts 200,000 in the import's scope")
  expect_false(grepl("e+", msg, fixed = TRUE))

  # The failed-verification refusal prints the ceiling too.
  err <- expect_error(
    run_check(function(req) mock_json_response(req$url, "{}", 500L)),
    class = "neoipcr_tracked_entity_limit_check_failed")
  msg <- conditionMessage(err)
  expect_match(msg, "limit of 100,000 rows")
  expect_false(grepl("e+", msg, fixed = TRUE))

  # And so does the refusal of an unreadable verification answer.
  err <- expect_error(
    run_check(function(req)
      mock_json_response(req$url, "<html>no</html>", 200L)),
    class = "neoipcr_tracked_entity_limit_check_failed")
  msg <- conditionMessage(err)
  expect_match(msg, "limit of 100,000 rows")
  expect_false(grepl("e+", msg, fixed = TRUE))
})

# ---------------------------------------------------------------------------
# The lean import: a read whose answer the option tiers and the readers'
# joins already empty is not asked for. Each skip test asserts an endpoint
# absent from the requests sent; the wide rows are pinned to keep asking
# every read the validation pass judges.
# ---------------------------------------------------------------------------

tracker_endpoints_seen <- function(urls) {
  parsed <- Filter(function(u) grepl("/tracker/", u, fixed = TRUE), urls) |>
    lapply(httr2::url_parse)
  vapply(parsed, function(u) basename(u$path), character(1))
}

test_that("a metadata-only import asks no tracker endpoint", {
  m <- new_dhis2_mock(import_test_fixtures())
  httr2::local_mocked_responses(m$mock)

  ds <- import_dhis2(test_conn(), fanout_opts())

  # `include_patient = "no"` empties the patients read, the enrolments join
  # that map, and the events join the enrolments map, so the three tracker
  # reads answer nothing this import could hold.
  expect_length(tracker_endpoints_seen(m$urls()), 0L)
  expect_equal(nrow(ds$patients), 0L)
})

test_that("an import with the pass off that keeps no stay asks only the patients", {
  m <- new_dhis2_mock(import_test_fixtures())
  httr2::local_mocked_responses(m$mock)

  ds <- import_dhis2(test_conn(), import_test_opts(
    include_enrollment = "no", include_event = "no"))

  # The stay read answers a slot the "no" tier empties, and the events read
  # answers nothing without that map; the admission-form invariant and the
  # narrowing of the stays to the period read the events' links and are
  # skipped without them either way.
  expect_setequal(tracker_endpoints_seen(m$urls()), "trackedEntities")
  expect_equal(nrow(ds$enrollments), 0L)
  expect_equal(nrow(ds$events), 0L)
})

test_that("an import with the pass off that keeps no stay asks no events at an event tier above no", {
  m <- new_dhis2_mock(import_test_fixtures())
  httr2::local_mocked_responses(m$mock)

  ds <- import_dhis2(test_conn(), import_test_opts(
    include_enrollment = "no", include_event = "full"))

  # The events inner-join an empty stay map answers nothing whatever the
  # event tier asks; the form gates close on the same join's output.
  expect_setequal(tracker_endpoints_seen(m$urls()), "trackedEntities")
  expect_equal(nrow(ds$events), 0L)
  expect_equal(nrow(ds$admissionData), 0L)
})

test_that("an import with the pass off that keeps stays but no events asks no events", {
  m <- new_dhis2_mock(import_test_fixtures())
  httr2::local_mocked_responses(m$mock)

  ds <- import_dhis2(test_conn(), import_test_opts(include_event = "no"))

  # Every form table, the findings, the substance days, and the notes are
  # read off the events answer and gated to its absence; nothing else reads
  # it with the pass off.
  expect_setequal(tracker_endpoints_seen(m$urls()),
                  c("trackedEntities", "enrollments"))
  expect_equal(nrow(ds$events), 0L)
  expect_equal(nrow(ds$admissionData), 0L)
})

test_that("an import with the validation pass keeps asking all three tracker endpoints", {
  # The mirror of the skips: the pass judges rules over the full records,
  # so no read may go however the caller tiers them.
  m <- new_dhis2_mock(import_test_fixtures(patient_eligibility = TRUE))
  httr2::local_mocked_responses(m$mock)

  import_dhis2(test_conn(), import_test_opts(
    include_invalid_patients = FALSE))

  expect_setequal(tracker_endpoints_seen(m$urls()),
                  c("trackedEntities", "enrollments", "events"))
})

test_that("an import that keeps no patient asks no tracker endpoint at full tiers", {
  m <- new_dhis2_mock(import_test_fixtures())
  httr2::local_mocked_responses(m$mock)

  ds <- import_dhis2(test_conn(), import_test_opts(
    include_patient = "no", include_enrollment = "full",
    include_event = "full"))

  # The patients read gates the joins that map the stays and the events, so
  # with the patient tier "no" no tracker answer can reach the dataset at
  # whatever tier the caller names.
  expect_length(tracker_endpoints_seen(m$urls()), 0L)
  expect_equal(nrow(ds$patients), 0L)
  expect_equal(nrow(ds$enrollments), 0L)
  expect_equal(nrow(ds$events), 0L)
})

# The same skips across `include_cancelled_enrollments`,
# `include_unenrolled_patients`, and the surveillance period, each with the
# validation pass and without it.

test_that("a cancelled stay the import does not keep asks no extra read", {
  m <- new_dhis2_mock(import_test_fixtures())
  httr2::local_mocked_responses(m$mock)

  ds <- import_dhis2(test_conn(), import_test_opts(
    include_enrollment = "no", include_event = "full",
    include_cancelled_enrollments = TRUE))

  # The cancelled-stay option rides the stay read's fields and the filter
  # over the records it returns; the stay tier "no" closes that read's gate
  # before any answer is consumed, so widened content asks no read the lean
  # import sends. The patients stand: a stay the import does not keep was
  # never a stay that could leave one of them behind, since the return-side
  # filter of the stay kinds needs the status column the "no" tier leaves
  # out of the read.
  expect_setequal(tracker_endpoints_seen(m$urls()), "trackedEntities")
  expect_equal(nrow(ds$enrollments), 0L)
  expect_equal(nrow(ds$events), 0L)
  expect_gt(nrow(ds$patients), 0L)
})

test_that("patients asked without their stays still skip the stay reads", {
  m <- new_dhis2_mock(import_test_fixtures())
  httr2::local_mocked_responses(m$mock)

  ds <- import_dhis2(test_conn(), import_test_opts(
    include_enrollment = "no", include_event = "full",
    include_unenrolled_patients = TRUE))

  # The unenrolled ask widens the patients request itself — one tracked
  # entity type, no program — while the stay and event reads close on the
  # same gate and join as with the ask off.
  expect_setequal(tracker_endpoints_seen(m$urls()), "trackedEntities")
  te_urls <- Filter(
    function(u) grepl("/tracker/trackedEntities", u, fixed = TRUE), m$urls())
  te_query <- names(httr2::url_parse(te_urls[[1]])$query)
  expect_true("trackedEntityType" %in% te_query)
  expect_false("program" %in% te_query)
  expect_equal(nrow(ds$enrollments), 0L)
  expect_equal(nrow(ds$events), 0L)
  expect_gt(nrow(ds$patients), 0L)
})

test_that("the validation pass keeps asking all three reads with cancelled stays and a period", {
  m <- new_dhis2_mock(import_test_fixtures(patient_eligibility = TRUE))
  httr2::local_mocked_responses(m$mock)

  import_dhis2(test_conn(), import_test_opts(
    include_invalid_patients = FALSE,
    include_cancelled_enrollments = TRUE,
    surveillance_end_from = "2000-01-01", surveillance_end_to = "2100-01-01"))

  expect_setequal(tracker_endpoints_seen(m$urls()),
                  c("trackedEntities", "enrollments", "events"))
})

test_that("the validation pass keeps asking all three reads for patients without their stays", {
  m <- new_dhis2_mock(import_test_fixtures(patient_eligibility = TRUE))
  httr2::local_mocked_responses(m$mock)

  import_dhis2(test_conn(), import_test_opts(
    include_invalid_patients = FALSE,
    include_unenrolled_patients = TRUE))

  expect_setequal(tracker_endpoints_seen(m$urls()),
                  c("trackedEntities", "enrollments", "events"))
})

test_that("a reporting period changes none of the skips", {
  m <- new_dhis2_mock(import_test_fixtures())
  httr2::local_mocked_responses(m$mock)

  ds <- import_dhis2(test_conn(), import_test_opts(
    include_enrollment = "no", include_event = "full",
    surveillance_end_from = "2000-01-01", surveillance_end_to = "2100-01-01"))

  # The period narrows the tables the readers return; the empty stand-in of
  # a skipped read narrows to what the read's own answer would have
  # narrowed to, since the readers return that answer empty. And the
  # patients stand: the narrowing selects by the enrolment link, which the
  # skipped stay read does not put on any table, so there is nothing for
  # the period to drop them with — the same no-selecting shape the read's
  # own gate returns.
  expect_setequal(tracker_endpoints_seen(m$urls()), "trackedEntities")
  expect_equal(nrow(ds$enrollments), 0L)
  expect_equal(nrow(ds$events), 0L)
  expect_gt(nrow(ds$patients), 0L)

  m2 <- new_dhis2_mock(import_test_fixtures())
  httr2::local_mocked_responses(m2$mock)
  ds2 <- import_dhis2(test_conn(), import_test_opts(
    include_event = "no",
    surveillance_end_from = "2000-01-01", surveillance_end_to = "2100-01-01"))

  # With the stays read and the events skipped, the narrowing has no event
  # to read the surveillance end off, so it selects nothing: the stays the
  # import keeps, and the patients with them, stand as without a period.
  expect_setequal(tracker_endpoints_seen(m2$urls()),
                  c("trackedEntities", "enrollments"))
  expect_gt(nrow(ds2$enrollments), 0L)
  expect_equal(nrow(ds2$events), 0L)
  expect_gt(nrow(ds2$patients), 0L)
})

test_that("a cancelled stay keeps skipping the stay reads through a period", {
  m <- new_dhis2_mock(import_test_fixtures())
  httr2::local_mocked_responses(m$mock)

  ds <- import_dhis2(test_conn(), import_test_opts(
    include_enrollment = "no", include_event = "full",
    include_cancelled_enrollments = TRUE,
    surveillance_end_from = "2000-01-01", surveillance_end_to = "2100-01-01"))

  # The widened stay content and the period meet here off the validation
  # pass: the period narrows what a reader returns after the read, and the
  # stay tier "no" closes the read before either option is consulted, so
  # neither reopens a closed read. The patients stand as without them.
  expect_setequal(tracker_endpoints_seen(m$urls()), "trackedEntities")
  expect_equal(nrow(ds$enrollments), 0L)
  expect_equal(nrow(ds$events), 0L)
  expect_gt(nrow(ds$patients), 0L)
})

test_that("an import that asks no patients neither runs nor fails the tracked-entity limit check", {
  fx <- import_test_fixtures()
  # An answer no limit check could read: run against these fixtures, the
  # full-tier import is refused through it, so the patient-free import
  # passing shows the check stood aside rather than passing on a harmless
  # setting.
  fx$systemSettings <- "<html>no</html>"

  m <- new_dhis2_mock(fx)
  httr2::local_mocked_responses(m$mock)
  expect_error(
    import_dhis2(test_conn(), import_test_opts()),
    class = "neoipcr_tracked_entity_limit_check_failed")
  expect_true(any(grepl("/systemSettings/", m$urls(), fixed = TRUE)))

  m2 <- new_dhis2_mock(fx)
  httr2::local_mocked_responses(m2$mock)
  ds <- import_dhis2(test_conn(), import_test_opts(include_patient = "no"))

  expect_false(any(grepl("/systemSettings/", m2$urls(), fixed = TRUE)))
  expect_equal(nrow(ds$patients), 0L)
})

# ---------------------------------------------------------------------------
# The test flag of an ancestor: a unit flagged `IsTestunit` above a
# department marks the departments beneath it through the path that travels
# with every department read, and the follow-up request is no longer scoped
# to units the NEO_DEPARTMENT group names.
# ---------------------------------------------------------------------------

test_that("the IsTestunit follow-up asks every flagged unit of the capture unit's subtree, not only departments", {
  fx <- attribute_fixtures()
  m <- new_dhis2_mock(fx)
  httr2::local_mocked_responses(m$mock)

  import_dhis2(test_conn(), fanout_opts(
    include_department = "full", include_test_data = TRUE))

  follow_ups <- orgunit_requests(m$urls())$test_units
  expect_length(follow_ups, 1L)
  filters <- orgunit_request_filters(follow_ups[[1]])
  # A flagged hospital answers only if no group filter names departments:
  # the scope is the capture unit's path alone, plus the attribute value.
  expect_length(filters, 2L)
  expect_false(any(grepl("NEO_DEPARTMENT", filters, fixed = TRUE)))
  expect_true(any(grepl("^path:like:", filters)))
})

test_that("a hospital flagged IsTestunit marks every department beneath it as a test unit", {
  fx <- attribute_fixtures()
  # What the follow-up answers here: the hospital itself, since the request
  # names units of any level, with the flag riding on it.
  fx$testUnits <- paste0(
    '{"organisationUnits":[{"id":"OU_HOSP_1",',
    '"path":"/haxLFU9equr/OU_DEPT_1/OU_HOSP_1"}]}')
  m <- new_dhis2_mock(fx)
  httr2::local_mocked_responses(m$mock)

  kept <- import_dhis2(test_conn(), fanout_opts(include_department = "full"))

  # All three departments of the fixture stand under OU_HOSP_1, so the
  # exclusion leaves none of them in the metadata.
  expect_setequal(as.character(kept$metadata$departments$code), character())

  m2 <- new_dhis2_mock(fx)
  httr2::local_mocked_responses(m2$mock)
  flagged <- import_dhis2(test_conn(), fanout_opts(
    include_department = "full", include_test_data = TRUE))
  expect_setequal(
    as.character(flagged$metadata$departments$code),
    c("DEPT_01", "DEPT_02", "DEPT_03"))
  expect_true(all(flagged$metadata$departments$isTest))

  # With the test units left out again, the flagged hospital leaves with its
  # departments: assemble_metadata() keeps only hospitals that still have a
  # department, so the flagged unit never stands in the hospitals alone.
  m3 <- new_dhis2_mock(fx)
  httr2::local_mocked_responses(m3$mock)
  without <- import_dhis2(test_conn(), fanout_opts(
    include_department = "full", include_hospital = "full"))
  expect_equal(nrow(without$metadata$hospitals), 0L)
})

test_that("a department whose own unit and ancestors carry no flag stays test-free", {
  fx <- attribute_fixtures()
  # The provisioned follow-up answer names DEPT_03 alone, and propagation
  # adds no department whose path carries no flagged id: DEPT_01 and DEPT_02
  # stay out of every test set.
  m <- new_dhis2_mock(fx)
  httr2::local_mocked_responses(m$mock)

  ds <- import_dhis2(test_conn(), fanout_opts(include_department = "full"))

  expect_setequal(as.character(ds$metadata$departments$code),
                  c("DEPT_01", "DEPT_02"))
})

test_that("a record standing at a flagged hospital carries its own unit's flag", {
  fx <- attribute_fixtures()
  fx$testUnits <- paste0(
    '{"organisationUnits":[{"id":"OU_HOSP_1",',
    '"path":"/haxLFU9equr/OU_DEPT_1/OU_HOSP_1"}]}')
  # One patient of the attribute fixture is moved to the hospital itself,
  # standing as a record at a unit that is no department: the answer names
  # that unit, so its own flag marks it.
  bodies <- jsonlite::fromJSON(fx$trackedEntities, simplifyVector = FALSE)
  moved_key <- bodies$trackedEntities[[1]]$trackedEntity
  bodies$trackedEntities[[1]]$orgUnit <- "OU_HOSP_1"
  fx$trackedEntities <- jsonlite::toJSON(bodies, auto_unbox = TRUE)
  expect_true(is.character(moved_key))

  m <- new_dhis2_mock(fx)
  httr2::local_mocked_responses(m$mock)
  flagged <- import_dhis2(test_conn(), import_test_opts(
    include_department = "full", include_test_data = TRUE))
  # The fixture's departments all stand under the flagged hospital, so the
  # wide import keeps every patient and marks each one, the record at the
  # hospital among them.
  expect_gt(nrow(flagged$patients), 0L)
  expect_true(all(flagged$patients$isTest))
  # The record standing at the hospital unit is the patient without a
  # department link.
  expect_true(
    flagged$patients$isTest[is.na(flagged$patients$department_key)])

  m2 <- new_dhis2_mock(fx)
  httr2::local_mocked_responses(m2$mock)
  kept_out <- import_dhis2(test_conn(), import_test_opts(
    include_department = "full"))
  expect_equal(nrow(kept_out$patients), 0L)
})

test_that("a department filter whose departments all turn out test units is refused", {
  fx <- attribute_fixtures()
  fx$testUnits <- paste0(
    '{"organisationUnits":[{"id":"OU_HOSP_1",',
    '"path":"/haxLFU9equr/OU_DEPT_1/OU_HOSP_1"}]}')
  m <- new_dhis2_mock(fx)
  httr2::local_mocked_responses(m$mock)

  # The flag reaches DEPT_01 through its path, and test units fall out of
  # the departments before the filter runs: what remains is the refusal
  # naming the empty resolution, not an import of an empty scope.
  expect_error(
    import_dhis2(test_conn(), fanout_opts(
      include_department = "full", department_filter = "DEPT_01")),
    class = "neoipcr_empty_department_filter")

  m2 <- new_dhis2_mock(fx)
  httr2::local_mocked_responses(m2$mock)
  kept <- import_dhis2(test_conn(), fanout_opts(
    include_department = "full", include_test_data = TRUE,
    department_filter = "DEPT_01"))
  expect_equal(as.character(kept$metadata$departments$code), "DEPT_01")
})
