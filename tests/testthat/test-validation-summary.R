# Tests for the rows of the import's `validationSummary` for all rules together,
# those without a rule: what the validation pass took out of the dataset, and
# which exempted and warned records are still in it. The datasets come out of
# import_dhis2() on the mocked replies of helper-import-tiers.R.

# The rows for all rules, one column for each of the three counts, in the order
# patients, enrolments, events.
all_rules <- function(ds) {
  rows <- ds$validationSummary[is.na(ds$validationSummary$rule_id), ]
  expect_identical(as.character(rows$record_kind),
                   c("patients", "enrollments", "events"))
  as.list(rows[c("n_removed", "n_exempted", "n_warned")])
}

# The row of the rule `id`.
of_rule <- function(ds, id)
  ds$validationSummary[ds$validationSummary$rule_id %in% id, ]

import_stays <- function(stays, ..., tier = "full",
                         include_invalid_patients = FALSE, fixtures = NULL)
  import_tier(
    tier_opts(tier, include_invalid_patients = include_invalid_patients, ...),
    if (is.null(fixtures)) tier_fixtures(stays) else fixtures)

# A clinical sepsis with a recognized pathogen, on the day `day` of a stay whose
# first day is the day of life `from_dol`.
sepsis_on <- function(day, ..., from_dol = 1L)
  tier_form("bsi", day, los = day - 1L, dol = from_dol + day - 1L, dev_ass = "0",
            agents = list(list(1L, 9L), ...))

# The substances of a surveillance-end form that rule 52 flags, since one has no
# days, and of one that rule 54 warns of, since one stands in two slots.
without_days <- list(list(1L, "J01CA04", 5L), list(2L, "J01XA02", NA))
in_two_slots <- list(list(1L, "J01CA04", 2L), list(2L, "J01CA04", 3L))

# A patient without a finding, so that no import is left without a stay.
sound <- function() tier_stay("SOUND", 5L, "2024-01-03", 15L)

# The replies for `stays` in which `change` has been applied to every entry of
# `collection`; an entry for which it gives `NULL` is left out.
replies_with <- function(stays, collection, change) {
  fixtures <- tier_fixtures(stays)
  reply <- jsonlite::fromJSON(fixtures[[collection]], simplifyVector = FALSE)
  reply[[collection]] <- purrr::compact(lapply(reply[[collection]], change))
  fixtures[[collection]] <- as.character(jsonlite::toJSON(
    reply, auto_unbox = TRUE, null = "null"))
  fixtures
}

exception_for <- function(rule, patient, dept, from, type = NA_character_, date = NA)
  tibble::tibble(
    RULE_ID = rule, DEPARTMENT_CODE = sprintf("DEPT_%02d", dept),
    NEOIPC_PATIENT_ID = paste0("PAT_", patient), ENROLMENT_DATE = as.Date(from),
    EVENT_TYPE = type, EVENT_DATE = as.Date(date))

test_that("the rows for all rules count what an import with the pass lacks beside one without it", {
  # The network holds patients whom errors remove, a sepsis that leaves alone,
  # an exempted record, and warnings. Every admission in it has its form and is
  # eligible, so that nothing but the pass tells the two imports apart.
  for (tier in c("full", "pseudo")) {
    validated <- import_tier(tier_opts(tier))
    unvalidated <- import_tier(tier_opts(tier, include_invalid_patients = TRUE))
    lacking <- vapply(c("patients", "enrollments", "events"), \(table)
      nrow(unvalidated[[table]]) - nrow(validated[[table]]), 1L, USE.NAMES = FALSE)
    expect_true(all(lacking > 0L))
    expect_identical(all_rules(validated)$n_removed, lacking, label = tier)
    # More forms left with the patients than the errors name.
    named <- validated$validationResults |>
      dplyr::filter(!.data$rule_id %in% neoipcr:::.warning_rule_ids())
    expect_gt(lacking[[3]], dplyr::n_distinct(named$event_key, na.rm = TRUE))
  }
})

test_that("a removed patient counts with every admission and form, whichever a rule flagged", {
  stays <- list(
    sound(),
    # Two admissions, of which rule 52 flags the second; 3 forms and 2.
    tier_stay("TWO", 1L, "2024-01-02", 12L, sepsis_on(5L), label = "TWO_1"),
    tier_stay("TWO", 1L, "2024-01-20", 14L, readmitted_on = 19L,
              substances = without_days, label = "TWO_2"))
  ds <- import_stays(stays)
  expect_identical(of_rule(ds, 52L)$n_removed, 1L)
  expect_identical(all_rules(ds)$n_removed, c(1L, 2L, 5L))
  expect_equal(nrow(ds$patients), 1L)

  # A rule recorded on the patient, whose finding names no admission.
  fixtures <- replies_with(stays[c(1L, 2L)], "trackedEntities", \(entity) {
    if (entity$trackedEntity == "TE_TWO")
      entity$attributes <- lapply(entity$attributes, \(attribute) {
        # The gestational age, in a format that rule 58 flags.
        if (attribute$attribute == "qLGOhTzMVyY") attribute$value <- "30+7"
        attribute
      })
    entity
  })
  ds <- import_stays(fixtures = fixtures)
  expect_identical(ds$validationResults$rule_id, 58L)
  expect_identical(all_rules(ds)$n_removed, c(1L, 1L, 3L))
})

test_that("an infection that a rule removes alone counts as a form, beside those of the patients removed", {
  repeated <- tier_stay("AGAIN", 3L, "2024-01-02", 22L, sepsis_on(5L), sepsis_on(11L))
  ds <- import_stays(list(sound(), repeated))
  expect_identical(ds$validationResults$rule_id, 49L)
  expect_identical(all_rules(ds)$n_removed, c(0L, 0L, 1L))

  # The same infection on a patient whom another rule removes counts once.
  repeated <- tier_stay("AGAIN", 3L, "2024-01-02", 22L, sepsis_on(5L), sepsis_on(11L),
                        substances = without_days)
  ds <- import_stays(list(sound(), repeated))
  expect_setequal(ds$validationResults$rule_id, c(49L, 52L))
  expect_identical(all_rules(ds)$n_removed, c(1L, 1L, 4L))
})

test_that("only records inside the period and the filters count, none cancelled or deleted", {
  stays <- list(
    sound(),
    tier_stay("MANY", 1L, "2023-12-01", 12L, label = "MANY_BEFORE"),
    tier_stay("MANY", 1L, "2024-01-02", 12L, readmitted_on = 33L,
              substances = without_days, label = "MANY_IN"),
    tier_stay("MANY", 1L, "2024-01-20", 12L, readmitted_on = 51L,
              status = "CANCELLED", label = "MANY_CANCELLED"),
    tier_stay("MANY", 1L, "2024-02-02", 12L, readmitted_on = 64L,
              status = "ACTIVE", label = "MANY_OPEN"))
  ds <- import_stays(stays, include_cancelled_enrollments = TRUE)
  expect_identical(all_rules(ds)$n_removed, c(1L, 1L, 2L))
  # The open admission counts where the dataset was to hold it.
  ds <- import_stays(stays, include_incomplete = c("enrollments", "events"))
  expect_identical(all_rules(ds)$n_removed[1:2], c(1L, 2L))

  # An admission past the day of life of an eligible one is none of the
  # dataset's, unless an error names it.
  late <- function(...) list(
    sound(),
    tier_stay("LATE", 1L, "2024-01-02", 12L, substances = without_days,
              label = "LATE_1"),
    tier_stay("LATE", 1L, "2024-05-20", 12L, readmitted_on = 140L, ...,
              label = "LATE_2"))
  long <- as.Date("2024-06-30")
  ds <- import_stays(late(), surveillance_end_to = long)
  expect_identical(all_rules(ds)$n_removed, c(1L, 1L, 2L))
  ds <- import_stays(late(substances = without_days), surveillance_end_to = long)
  expect_identical(of_rule(ds, 52L)$n_removed, 2L)
  expect_identical(all_rules(ds)$n_removed[1:2], c(1L, 2L))
  # So it is with a form of that admission: rule 20 names the sepsis, and its
  # other forms count in no number.
  ds <- import_stays(
    late(sepsis_on(5L, list(3L, 0L, name = "An agent the list lacks"),
                   from_dol = 140L)),
    surveillance_end_to = long)
  expect_identical(of_rule(ds, 20L)$n_removed, 1L)
  expect_identical(all_rules(ds)$n_removed, c(1L, 2L, 3L))
})

test_that("an admission without its form counts as removed where a rule names it, and as exempted nowhere", {
  # The second admission has no admission form: rule 26 flags it, and without the
  # rule it would leave with the orphan removal, its other forms with it.
  stays <- list(
    sound(),
    tier_stay("NOFORM", 1L, "2024-01-02", 12L, sepsis_on(5L), label = "NOFORM_1"),
    tier_stay("NOFORM", 1L, "2024-01-20", 14L, readmitted_on = 19L,
              label = "NOFORM_2"))
  fixtures <- replies_with(stays, "events", \(event)
    if (event$event != "EVT_NOFORM_2_1") event)
  ds <- import_stays(fixtures = fixtures)
  expect_true(26L %in% ds$validationResults$rule_id)
  expect_identical(of_rule(ds, 26L)$n_removed, 1L)
  expect_identical(all_rules(ds)$n_removed, c(1L, 2L, 3L))

  # Exempted, the admission still leaves with the orphan removal: the rule's
  # row counts it, and the row for all rules, which tells what is in the
  # dataset, does not. Its patient stays with the other admission.
  flagged <- unique(ds$validationResults$rule_id)
  exceptions <- dplyr::bind_rows(lapply(flagged, \(rule)
    exception_for(rule, "NOFORM", 1L, "2024-01-20")))
  ds <- import_stays(fixtures = fixtures, include_invalid_patients = exceptions)
  expect_equal(nrow(ds$validationResults), 0L)
  expect_equal(nrow(ds$patients), 2L)
  expect_equal(nrow(ds$enrollments), 2L)
  expect_identical(of_rule(ds, 26L)$n_exempted, 1L)
  expect_identical(all_rules(ds)$n_exempted, c(0L, 0L, 0L))
  expect_identical(all_rules(ds)$n_removed, c(0L, 0L, 0L))
})

test_that("an exempted or warned record counts for all rules only while it is in the dataset", {
  unknown <- list(3L, 0L, name = "An agent the list lacks")
  reviewed <- exception_for(20L, "KEPT", 2L, "2024-01-02", "bsi", "2024-01-07")
  kept <- function(...)
    list(sound(), tier_stay("KEPT", 2L, "2024-01-02", 21L, sepsis_on(6L, unknown), ...))

  # The exempted form is there, with its stay and its patient.
  ds <- import_stays(kept(), include_invalid_patients = reviewed)
  expect_identical(all_rules(ds)[1:2], list(n_removed = c(0L, 0L, 0L),
                                            n_exempted = c(1L, 1L, 1L)))
  # Exempted from rule 20 and removed by rule 52.
  ds <- import_stays(kept(substances = without_days), include_invalid_patients = reviewed)
  expect_identical(of_rule(ds, 20L)$n_exempted, 1L)
  expect_identical(all_rules(ds)[1:2], list(n_removed = c(1L, 1L, 3L),
                                            n_exempted = c(0L, 0L, 0L)))

  # A warning of rule 54 on a patient who stays, and on one whom rule 20
  # removes.
  ds <- import_stays(list(sound(), tier_stay(
    "WARNED", 4L, "2024-01-02", 20L, substances = in_two_slots)))
  expect_identical(all_rules(ds)$n_warned, c(1L, 1L, 0L))
  ds <- import_stays(kept(substances = in_two_slots))
  expect_identical(of_rule(ds, 54L)$n_warned, 1L)
  expect_identical(all_rules(ds)$n_removed, c(1L, 1L, 3L))
  expect_identical(all_rules(ds)$n_warned, c(0L, 0L, 0L))
})

test_that("an exempted patient whom filter_for_calculation() drops counts for all rules no longer", {
  # A patient without an admission, whom the exception list keeps from rule 1
  # and whom the dataset was asked to hold.
  fixtures <- replies_with(
    list(sound(), tier_stay("NOSTAY", 1L, "2024-01-02", 12L)), "enrollments",
    \(enrolment) if (enrolment$enrollment != "ENR_NOSTAY") enrolment)
  events <- jsonlite::fromJSON(fixtures$events, simplifyVector = FALSE)
  events$events <- Filter(\(event) event$enrollment != "ENR_NOSTAY", events$events)
  fixtures$events <- as.character(jsonlite::toJSON(
    events, auto_unbox = TRUE, null = "null"))
  ds <- import_stays(
    fixtures = fixtures, include_unenrolled_patients = TRUE,
    include_invalid_patients = exception_for(1L, "NOSTAY", 1L, NA))
  expect_equal(nrow(ds$patients), 2L)
  expect_identical(all_rules(ds)$n_exempted, c(1L, 0L, 0L))

  filtered <- filter_for_calculation(ds)
  expect_equal(nrow(filtered$patients), 1L)
  expect_identical(all_rules(filtered)$n_exempted, c(0L, 0L, 0L))
  expect_identical(of_rule(filtered, 1L), of_rule(ds, 1L))
  # A dataset imported before the content was kept keeps its summary.
  ds$validationRemovals <- NULL
  expect_identical(filter_for_calculation(ds)$validationSummary, ds$validationSummary)
})

test_that("a finding counts by its own record, and an exempted infection by its form alone", {
  finding <- function(rule, patient, enrollment = NA_integer_, event = NA_integer_)
    tibble::tibble(rule_id = rule, patient_key = patient,
                   enrollment_key = enrollment, event_key = event)
  removals <- tibble::tibble(patient_key = 9L, n_enrollments = 0L, n_events = 1L)
  # Patient 1 with the stay 11 and the forms 111 and 112; the form 113 has left.
  ds <- list(patients = tibble::tibble(patient_key = 1L),
             enrollments = tibble::tibble(enrollment_key = 11L),
             events = tibble::tibble(event_key = c(111L, 112L)))
  count <- function(findings, exempted = findings[0L, ])
    neoipcr:::.pass_summary(findings, exempted, removals, ds) |>
      dplyr::filter(is.na(.data$rule_id))

  # Warning 71 on a form that rule 49 removes, whose stay and patient remain.
  summary <- count(dplyr::bind_rows(
    finding(49L, 1L, 11L, 113L), finding(71L, 1L, 11L, 113L)))
  expect_identical(summary$n_warned, c(0L, 0L, 0L))
  expect_identical(summary$n_removed, c(0L, 0L, 1L))
  # The same warning on a form that stays, and one on the stay with the form
  # that the rule compared, which is no record of its own.
  summary <- count(finding(71L, 1L, 11L, 111L))
  expect_identical(summary$n_warned, c(1L, 1L, 1L))
  summary <- count(finding(74L, 1L, 11L, 112L))
  expect_identical(summary$n_warned, c(1L, 1L, 0L))

  # Rule 49 would have removed the infection alone, and rule 20 the patient.
  summary <- count(finding(71L, 1L)[0L, ], finding(49L, 1L, 11L, 111L))
  expect_identical(summary$n_exempted, c(0L, 0L, 1L))
  summary <- count(finding(71L, 1L)[0L, ], finding(20L, 1L, 11L, 111L))
  expect_identical(summary$n_exempted, c(1L, 1L, 1L))
})

test_that("no rule removed more records than all rules together, in the network and in each of its parts", {
  larger_than_all <- function(ds) {
    rules <- ds$validationSummary[!is.na(ds$validationSummary$rule_id), ]
    total <- all_rules(ds)$n_removed[as.integer(rules$record_kind)]
    rules$rule_id[rules$n_removed > total]
  }
  whole <- import_tier(tier_opts("full"))
  expect_identical(larger_than_all(whole), integer())
  for (part in names(neoipcr:::.reference_editions)) {
    bounds <- as.list(neoipcr:::.reference_editions[[part]])
    narrowed <- neoipcr:::.narrow_edition_import(whole, bounds)
    bounded <- import_tier(rlang::exec(tier_opts, "full", !!!bounds))
    expect_identical(narrowed$validationSummary, bounded$validationSummary, label = part)
    expect_gt(nrow(narrowed$patients), 0L)
    expect_lt(all_rules(narrowed)$n_removed[[3]], all_rules(whole)$n_removed[[3]])
    expect_identical(larger_than_all(narrowed), integer(), label = part)
  }
})

test_that("the version of the summary goes with it into every calculated dataset", {
  ds <- import_stays(list(sound(), tier_stay("OTHER", 1L, "2024-01-02", 12L)))
  expect_identical(ds$metadata$validation_summary_version, 2L)
  own <- calculate_department_data(ds, use_cache = FALSE)
  ref <- calculate_reference_data(ds, use_cache = FALSE)
  part <- calculate_reference_data(
    ds, edition = "500\u2013999 g", use_cache = FALSE)
  for (calculated in list(own, ref, part))
    expect_identical(calculated$metadata$validation_summary_version, 2L)
  benchmark <- get_benchmark_data(own = own, ref = ref)
  expect_identical(benchmark$metadata$own$validation_summary_version, 2L)
  expect_identical(benchmark$metadata$ref$validation_summary_version, 2L)

  # NEOIPC-PERMANENT(dataset-format): see .validation_summary_stamp(). A
  # dataset imported before the number existed has none, and no calculation may
  # give it one.
  ds$metadata$validation_summary_version <- NULL
  for (calculate in list(calculate_department_data, calculate_reference_data))
    expect_false("validation_summary_version" %in%
                   names(calculate(ds, use_cache = FALSE)$metadata))
})
