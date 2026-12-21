# Tests for R/calc-api.R — calculate_department_data() integration test.
# Uses make_calc_test_ds() from helper-fixtures.R.

test_that("calculate_department_data produces neoipcr_rep_ds", {
  ds <- make_calc_test_ds()
  result <- calculate_department_data(ds, use_cache = FALSE)

  expect_s3_class(result, "neoipcr_rep_ds")

  # All expected slots present
  expected_slots <- c(
    "metadata", "birth_weight_figure", "gestational_age_figure",
    "n_departments", "n_patients", "n_enrollments", "n_patient_days",
    "n_infections", "n_patients_with_severe_infection",
    "n_surgical_departments",
    "n_surgical_procedures", "n_surgical_patients",
    "usage_density_rate_table", "patients_exposed_table",
    "antibiotic_utilization_table",
    "surgery_rate_table", "incidence_density_rate_table",
    "dev_ass_incidence_density_rate_table",
    "infectious_agent_detection_rate_per_agent_table",
    "infectious_agent_detection_rate_per_agent_ontology_table",
    "abr_infection_rate_table", "abr_infection_rate_ontology_table",
    "infectious_agent_resistance_rate_table",
    "infectious_agent_resistance_rate_ontology_table",
    "secondary_bsi_rate_table",
    "infectious_agent_detection_rate_per_inf_type_table",
    "resistance_test_rate_table")
  expect_true(all(expected_slots %in% names(result)))
})

test_that("calculate_reference_data carries the patients exposed and their days, stamped", {
  ds <- make_calc_test_ds()
  ref <- calculate_reference_data(ds, use_cache = FALSE)
  expect_s3_class(ref$patients_exposed_table, "tbl_df")
  # The table joins no other's unless its own stamps are carried: the
  # version of its rate definitions rides with it, because
  # `get_benchmark_data()` compares it for every table it joins.
  expect_true("patients_exposed_table" %in% ref$metadata$rate_definitions$table)
})

test_that("both calculation functions carry the count of patients with a severe infection", {
  # Severe infections are the sepsis and the pneumonias. Department 1 holds
  # nine sepsis, a pneumonia, and five NEC for one patient; department 2 a
  # second patient's pneumonia; departments 3 and 4 hold a stay but no
  # infection: the sepsis patient and the pneumonia patient count, two in
  # all. The fixture names code 999999, which the list lacks, to drive the
  # unclassified bsi count; its calculation warns of it, as it must.
  ds <- make_infection_kinds_test_ds()
  own <- NULL
  ref <- NULL
  expect_warning(
    own <- calculate_department_data(ds, use_cache = FALSE),
    class = "neoipcr_unknown_infectious_agent_code")
  expect_warning(
    ref <- calculate_reference_data(ds, use_cache = FALSE),
    class = "neoipcr_unknown_infectious_agent_code")
  expect_equal(own$n_patients_with_severe_infection, 2L)
  expect_equal(ref$n_patients_with_severe_infection, 2L)

  # The benchmark joins the count like the department count, one row with
  # the column `n` suffixed by each dataset's name.
  benchmark <- get_benchmark_data(own = own, ref = ref)
  joined <- benchmark$n_patients_with_severe_infection
  expect_s3_class(joined, "tbl_df")
  expect_equal(joined$n_own, 2L)
  expect_equal(joined$n_ref, 2L)
})

test_that("the unknown-code warning reads a code the stored attribution carries", {
  # The infectious-agent tables fold a carried SSI's findings back in
  # (`.counted_infectious_agent_findings()`), so a carried code the bundled
  # list lacks is counted in their Totals — and the warning that announces a
  # code counted in Totals only must see it too. The dataset's own findings
  # name no code the list lacks; the carried slot row alone names 99999999,
  # so the warning can fire only on the code the stored attribution carries.
  ds <- attrib_ds(procedures = list(attrib_procedure(day = 10L)))
  ds$ssiAttribution <- attrib_slot_row(event_key = 2L, day = 15L,
                                       attributed_key = 1L,
                                       named_agent_keys = 99999999L,
                                       named_agent_secondary = FALSE)
  cnd <- expect_warning(
    neoipcr:::.warn_unknown_infectious_agent_codes(ds),
    class = "neoipcr_unknown_infectious_agent_code")
  expect_true(99999999L %in% cnd$codes)
})

test_that("the benchmark keeps the unclassified count NA on the rows other than the sepsis", {
  # The table's `n_agent_unclassified` stands on the sepsis row alone by
  # documentation; the benchmark's zero fill of rows one side lacks must
  # leave that `NA` where the table has it.
  ds <- make_infection_kinds_test_ds()
  own <- NULL
  ref <- NULL
  expect_warning(
    own <- calculate_department_data(ds, use_cache = FALSE),
    class = "neoipcr_unknown_infectious_agent_code")
  expect_warning(
    ref <- calculate_reference_data(ds, use_cache = FALSE),
    class = "neoipcr_unknown_infectious_agent_code")
  joined <- get_benchmark_data(
    own = own, ref = ref)$incidence_density_rate_table
  expect_equal(joined$n_agent_unclassified_own[joined$inf == "bsi"], 4L)
  expect_equal(joined$n_agent_unclassified_ref[joined$inf == "bsi"], 4L)
  expect_true(all(is.na(joined$n_agent_unclassified_own[joined$inf != "bsi"])))
  expect_true(all(is.na(joined$n_agent_unclassified_ref[joined$inf != "bsi"])))
})

test_that("the incidence-density table is stamped at rate definitions version 1", {
  # The table's rate definitions stand at version 1; a later bump must be
  # decided here. The fixture names code 999999, which the list lacks, so
  # the calculation warns of it, as it must.
  ds <- make_infection_kinds_test_ds()
  own <- NULL
  expect_warning(
    own <- calculate_department_data(ds, use_cache = FALSE),
    class = "neoipcr_unknown_infectious_agent_code")
  expect_identical(own$metadata$rate_definitions$version[
    own$metadata$rate_definitions$table == "incidence_density_rate_table"], 1L)
})

test_that("both case-mix figures are stamped at rate definitions version 2", {
  # The figures' definitions stand at version 2: the counts are in
  # `location_parameters`, the reference dataset holds no `frequency` piece,
  # and both curves stand on the mass of their grid points; a dataset
  # calculated on either side of these must not join for a report to draw the
  # two curves side by side. Any further change to the figures' definitions
  # changes this test with it.
  ds <- make_calc_test_ds()
  own <- calculate_department_data(ds, use_cache = FALSE)
  for (figure in c("birth_weight_figure", "gestational_age_figure"))
    expect_identical(own$metadata$rate_definitions$version[
      own$metadata$rate_definitions$table == figure], 2L, label = figure)
})

test_that("both calculation functions carry both versions of the table of the infectious agents detected", {
  ds <- make_calc_test_ds()
  own <- calculate_department_data(ds, use_cache = FALSE)
  ref <- calculate_reference_data(ds, use_cache = FALSE)
  for (calculated in list(own, ref)) {
    groups <- calculated$infectious_agent_detection_rate_per_agent_table
    ontology <- calculated$infectious_agent_detection_rate_per_agent_ontology_table
    # The codes 1 and 503 are Azorhizobium caulinodans, a non-fermenting
    # Gram-negative bacillus, and the genus Enterococcus.
    expect_true(all(c("bacteria", "non-fermenting-gram-negative-bacilli",
                      "gram-positive-cocci") %in% groups$node_id))
    expect_true(all(c("LPSN|domain/bacteria", "LPSN|genus/enterococcus") %in%
                      ontology$node_id))
  }
  expect_true("q1" %in% names(
    ref$infectious_agent_detection_rate_per_agent_ontology_table))
  expect_false("q1" %in% names(
    own$infectious_agent_detection_rate_per_agent_ontology_table))

  # The benchmark joins each version on its own rows.
  benchmark <- get_benchmark_data(own = own, ref = ref)
  expect_equal(
    benchmark$infectious_agent_detection_rate_per_agent_ontology_table$node_id,
    own$infectious_agent_detection_rate_per_agent_ontology_table$node_id)
  expect_equal(
    benchmark$infectious_agent_detection_rate_per_agent_table$n_ref,
    ref$infectious_agent_detection_rate_per_agent_table$n)
})

test_that("both calculation functions carry both versions of the resistance tables, and the benchmark joins each on its rows", {
  # The fixture's findings hold a code the list lacks.
  ds <- make_resistance_calc_test_ds()
  expect_warning(own <- calculate_department_data(ds, use_cache = FALSE),
                 class = "neoipcr_unknown_infectious_agent_code")
  expect_warning(ref <- calculate_reference_data(ds, use_cache = FALSE),
                 class = "neoipcr_unknown_infectious_agent_code")
  slots <- c("abr_infection_rate_table", "abr_infection_rate_ontology_table",
             "infectious_agent_resistance_rate_table",
             "infectious_agent_resistance_rate_ontology_table")
  for (slot in slots) {
    expect_true(all(c("abr", "node_id", "group", "n", "pooled") %in%
                      names(own[[slot]])))
    expect_false("q1" %in% names(own[[slot]]))
    expect_true("q1" %in% names(ref[[slot]]))
  }
  expect_true("LPSN|genus/enterococcus~n.o.s." %in%
                own$abr_infection_rate_ontology_table$node_id)
  expect_false("organism_resistance_rate_table" %in% names(own))

  benchmark <- get_benchmark_data(own = own, ref = ref)
  for (slot in slots) {
    joined <- benchmark[[slot]]
    expect_equal(paste(joined$abr, joined$node_id),
                 paste(own[[slot]]$abr, own[[slot]]$node_id))
    expect_equal(joined$n_ref, ref[[slot]]$n)
    expect_equal(joined$pooled_own, own[[slot]]$pooled)
  }
})

test_that("calculate_department_data computes correct summary counts", {
  ds <- make_calc_test_ds()
  result <- calculate_department_data(ds, use_cache = FALSE)

  expect_equal(result$n_patients$total, 3L)
  expect_equal(result$n_enrollments$total, 3L)
  expect_equal(result$n_departments, 2L)
  # Patient days = sum of surveillance end patient_days: 15 + 16 + 16 = 47
  expect_equal(result$n_patient_days$total, 47L)
})

test_that("both calculation functions under use_cache = FALSE read nothing from the dataset's cache and write nothing to it", {
  for (calculate in list(calculate_department_data, calculate_reference_data)) {
    # An empty cache stays empty.
    ds <- make_calc_test_ds()
    calculate(ds, use_cache = FALSE)
    expect_length(ls(ds$.cache), 0L)

    # A default calculation caches its figures on the dataset. A copy changed
    # after it shares that cache, is calculated over its own rows, 25 + 26 +
    # 26 = 77 patient days, and the cache keeps what it held.
    ds <- make_calc_test_ds()
    calculate(ds)
    held <- mget(ls(ds$.cache), envir = ds$.cache)
    expect_gt(length(held), 0L)
    changed <- ds
    changed$surveillanceEndData$patient_days <- c(25L, 26L, 26L)
    expect_equal(calculate(changed, use_cache = FALSE)$n_patient_days$total, 77L)
    expect_identical(mget(ls(ds$.cache), envir = ds$.cache), held)
  }
})

test_that("calculate_department_data usage_density_rate_table has expected structure", {
  ds <- make_calc_test_ds()
  result <- calculate_department_data(ds, use_cache = FALSE)

  udr <- result$usage_density_rate_table
  expect_s3_class(udr, "tbl_df")
  expect_true("factor" %in% names(udr))
  expect_true("days" %in% names(udr))
  expect_true("rate" %in% names(udr))
  # The table holds fourteen factors: cvc, pvc, vs, inv, niv, ab, a, w, r,
  # nc, access_share, human_milk, probiotic, kangaroo_care.
  expect_equal(nrow(udr), 14L)
})


test_that("the department's usage density table holds the not-classified factor at 0 with its interval", {
  # The fixture's substances all carry an AWaRe category: the factor holds
  # 0 days over the fixture's 47 patient-days, and the row stands there with
  # the exact Poisson interval of that zero.
  ds <- make_calc_test_ds()
  udr <- calculate_department_data(ds, use_cache = FALSE)$usage_density_rate_table
  row <- udr[udr$factor == "nc", ]
  expect_equal(nrow(row), 1L)
  expect_equal(row$days, 0L)
  expect_equal(row$ci_lower, 0)
  expect_equal(row$ci_upper, qgamma(0.975, 1) / 47 * 100)
})

test_that("the department's usage density table and the reference's show the same factor for a risk time carrying a further days column", {
  # get_risk_time sums every `*_days` column the surveillance-end forms
  # carry, so a column the display levels name nothing for reaches both
  # tables' pivots: the two tables must treat that factor alike.
  ds <- make_split_department_calc_ds()
  ds$surveillanceEndData$surfactant_days <- 5L
  dept <- calculate_department_data(
    ds, use_cache = FALSE)$usage_density_rate_table
  ref <- get_usage_density_rate_table(ds, use_cache = FALSE)
  expect_true("surfactant" %in% as.character(dept$factor))
  expect_equal(as.character(ref$factor), as.character(dept$factor))
  expect_equal(ref$n[ref$factor == "surfactant"], 5L)
  expect_equal(dept$days[dept$factor == "surfactant"], 5L)
})

test_that("the department's usage density table gives the Access share with its interval on Kish's effective number", {
  # The department edition's copy of the reference row (API design
  # §13.6.1), over the fixture the reference's own share test uses: one
  # department of five infants, every stay 40 patient-days - two infants
  # given 10 days of the Access substance J01CA04 (20 Access days), two
  # given 20 days of J01CF04, for which the fixture's AWaRe metadata names
  # no category (40 not-classified days), and one given 40 days of the
  # Watch substance J01XA02: 20 of 100 substance-days, 20 per cent, with
  # the not-classified days in the share's denominator and never in its
  # numerator. The one department leaves no design effect to estimate, so
  # the interval is Clopper-Pearson on Kish's effective number of the
  # department's patients over their substance-days (API design §13.1.4
  # items 3 and 4): (10+10+20+20+40)^2 over
  # 10^2+10^2+20^2+20^2+40^2, on which the share's 20 days stand as 20
  # times that number over 100.
  ds <- make_patient_entry_test_ds(
    n_dep = 1L, patients_per_department = 5L, stay_days = 40L,
    entries = tibble::tibble(
      patient_key = 1:5,
      substance_code = c("J01CA04", "J01CA04", "J01CF04", "J01CF04",
                         "J01XA02"),
      days = c(10L, 10L, 20L, 20L, 40L)))
  udr <- calculate_department_data(
    ds, use_cache = FALSE)$usage_density_rate_table
  row <- udr[udr$factor == "access_share", ]
  expect_equal(nrow(row), 1L)
  # The row stands after Not classified, beside the categories whose days
  # it divides, as in the reference table.
  expect_equal(
    as.character(udr$factor)[udr$factor %in% c("nc", "access_share")],
    c("nc", "access_share"))
  expect_equal(row$days, 20L)
  expect_equal(row$rate, 20)
  expect_equal(udr$days[udr$factor == "nc"], 40L)
  kish <- (10 + 10 + 20 + 20 + 40)^2 / (10^2 + 10^2 + 20^2 + 20^2 + 40^2)
  effective <- 20 * kish / 100
  expect_equal(row$ci_lower,
               stats::qbeta(0.025, effective, kish - effective + 1) * 100)
  expect_equal(row$ci_upper,
               stats::qbeta(0.975, effective + 1, kish - effective) * 100)
})

test_that("the department's Access share shows 0 and 100 per cent with their Kish bounds and no substance-days without a rate", {
  # The zero rules of the row (API design §13.1.3, §13.6.1): a department
  # whose only substance carries no AWaRe category stands at a share of 0
  # and one treated throughout with the Access
  # substance J01CA04 at 100 per cent - each keeps its interval, taken on
  # Kish's effective number of the department's patients, the fallback
  # §13.1.4 item 4 gives a department's own figure at these states - and a
  # department without substance-days shows no rate at all.
  mk <- function(entries) {
    ds <- make_patient_entry_test_ds(
      n_dep = 1L, patients_per_department = 1L, stay_days = 100L,
      entries = entries)
    calc <- calculate_department_data(ds, use_cache = FALSE)
    udr <- calc$usage_density_rate_table
    list(row = udr[udr$factor == "access_share", ], ds = ds)
  }

  # Kish's effective number of the dataset's patients over their aware-days,
  # the fallback design effect the department edition's row divides by
  # (API design §13.1.4 item 3).
  kish_of <- function(ds) {
    neoipcr:::.kish_effective_number(rowSums(as.matrix(
      neoipcr:::get_risk_time(
        ds, group_cols = "patient_key", use_cache = FALSE)[,
        paste0(neoipcr:::aware_levels, "_days"), drop = FALSE])))
  }

  none <- mk(tibble::tibble(patient_key = 1L, substance_code = "J01CF04",
                            days = 20L))
  expect_equal(nrow(none$row), 1L)
  expect_equal(none$row$days, 0L)
  expect_equal(none$row$rate, 0)
  # On Kish's effective number of the patient's 20 aware-days, the share's
  # 0 days stand with [0, upper].
  kish <- kish_of(none$ds)
  expect_equal(none$row$ci_lower,
               neoipcr:::.clopper_pearson_ci(0, kish, scale = 100)$lower)
  expect_equal(none$row$ci_upper,
               neoipcr:::.clopper_pearson_ci(0, kish, scale = 100)$upper)
  expect_equal(none$row$ci_lower, 0)

  whole <- mk(tibble::tibble(patient_key = 1L, substance_code = "J01CA04",
                             days = 20L))
  expect_equal(nrow(whole$row), 1L)
  expect_equal(whole$row$days, 20L)
  expect_equal(whole$row$rate, 100)
  # The share fills its whole, so its interval stands on the same effective
  # days and keeps its upper bound at 100.
  kish_whole <- kish_of(whole$ds)
  expect_equal(whole$row$ci_lower,
               neoipcr:::.clopper_pearson_ci(
                 20 * kish_whole / 20, kish_whole, scale = 100)$lower)
  expect_equal(whole$row$ci_upper,
               neoipcr:::.clopper_pearson_ci(
                 20 * kish_whole / 20, kish_whole, scale = 100)$upper)
  expect_equal(whole$row$ci_upper, 100)

  empty <- mk(NULL)
  expect_equal(nrow(empty$row), 1L)
  expect_equal(empty$row$days, 0L)
  expect_true(is.na(empty$row$rate))
  expect_true(is.na(empty$row$ci_lower))
  expect_true(is.na(empty$row$ci_upper))
})

test_that("a department whose every substance-day is Access keeps its report at an aborting Kish number", {
  # One department of four patients with 19, 2, 1 and 1 substance-days, every
  # entry the Access substance J01CA04: the share fills its whole at 100 per
  # cent, no design effect stands to be estimated, and the interval is
  # Clopper-Pearson on Kish's effective number of the patients' substance-days
  # (API design §13.1.4 item 3). Scaling the days by that number and dividing
  # them by the whole rounds just above it here, where the interval aborts
  # on its own check that the count not exceed the effective number and takes
  # the whole department report down, denominators included; the share times
  # that number stands at the whole exactly, the interval keeps its bound at
  # it, and the report carries the department's denominators.
  ds <- make_patient_entry_test_ds(
    n_dep = 1L, patients_per_department = 4L, stay_days = 19L,
    entries = tibble::tibble(
      patient_key = 1:4,
      substance_code = rep("J01CA04", 4L),
      days = c(19L, 2L, 1L, 1L)))
  result <- calculate_department_data(ds, use_cache = FALSE)
  udr <- result$usage_density_rate_table
  row <- udr[udr$factor == "access_share", ]
  expect_equal(nrow(row), 1L)
  expect_equal(row$days, 23L)
  expect_equal(row$rate, 100)
  # Kish's effective number of the patients' substance-days, 529 over 367:
  # the full share reaches it exactly, so the interval stands on its whole.
  kish <- (19 + 2 + 1 + 1)^2 / (19^2 + 2^2 + 1^2 + 1^2)
  expect_equal(row$ci_lower,
               neoipcr:::.clopper_pearson_ci(kish, kish, scale = 100)$lower)
  expect_equal(row$ci_upper, 100)
  expect_true(all(is.finite(c(row$ci_lower, row$ci_upper))))
  # The denominators survive the share that fills its whole: the four stays
  # of 19 patient-days each, counted after the share's row.
  expect_equal(result$n_patient_days$total, 76L)
})

test_that("a substance given on every patient-day keeps its report at an aborting Kish number", {
  # Two patients with 9 and 3 patient-days, every day the substance
  # J01CA04: the substance's share of the patient-days fills its whole, no
  # design effect stands to be estimated, and the interval is
  # Clopper-Pearson on Kish's effective number, 144 over 90 (API design
  # §13.1.4 item 4). The days scaled by that number and divided by
  # themselves round just above it, where the interval aborts and takes the
  # report down; the share times that number stands at the whole exactly,
  # and the row keeps its interval with its upper bound at 1000 per mille.
  # The Access share of the same dataset carries the same rounding, so the
  # unfixed call dies there first.
  ds <- make_patient_entry_test_ds(
    n_dep = 1L, patients_per_department = 2L, stay_days = c(9L, 3L),
    entries = tibble::tibble(
      patient_key = c(1L, 2L),
      substance_code = c("J01CA04", "J01CA04"),
      days = c(9L, 3L)))
  result <- calculate_department_data(ds, use_cache = FALSE)
  audit <- result$antibiotic_utilization_table
  row <- audit[which(audit$row_id == "J01CA04"), ]
  expect_equal(nrow(row), 1L)
  expect_equal(row$n, 12L)
  expect_equal(row$pooled, 1000)
  kish <- (9 + 3)^2 / (9^2 + 3^2)
  expect_equal(row$ci_lower,
               neoipcr:::.clopper_pearson_ci(kish, kish, scale = 1000)$lower)
  expect_equal(row$ci_upper, 1000)
  # The denominators survive the share that fills its whole.
  expect_equal(result$n_patient_days$total, 12L)
})

test_that("calculate_department_data incidence_density_rate_table has structure", {
  ds <- make_calc_test_ds()
  result <- calculate_department_data(ds, use_cache = FALSE)

  idr <- result$incidence_density_rate_table
  expect_s3_class(idr, "tbl_df")
  expect_true(nrow(idr) > 0L)
  # Table has rate and count columns
  expect_true("rate" %in% names(idr) || "n" %in% names(idr))
})


# --- Precondition checks -------------------------------------------------
#
# The three-valued link-privacy gates default to "no". If a caller
# doesn't set them when importing, calculate_department_data() and
# calculate_reference_data() must abort early with an actionable
# message rather than crashing deep in the pipeline.

test_that("calculate_department_data aborts when include_patient = 'no'", {
  ds <- make_calc_test_ds()
  ds$metadata$dataset_options$include_patient <- "no"
  expect_error(
    calculate_department_data(ds),
    "include_patient")
})

test_that("calculate_department_data aborts when include_enrollment = 'no'", {
  ds <- make_calc_test_ds()
  ds$metadata$dataset_options$include_enrollment <- "no"
  expect_error(
    calculate_department_data(ds),
    "include_enrollment")
})

test_that("calculate_department_data aborts when include_event = 'no'", {
  ds <- make_calc_test_ds()
  ds$metadata$dataset_options$include_event <- "no"
  expect_error(
    calculate_department_data(ds),
    "include_event")
})

test_that("calculate_department_data aborts when include_department = 'no'", {
  ds <- make_calc_test_ds()
  ds$metadata$dataset_options$include_department <- "no"
  expect_error(
    calculate_department_data(ds),
    "include_department")
})

test_that("the calculation functions refuse pseudonymized events, naming the option and the reason", {
  # The findings carry `pathogen_key` and `secondary_bsi` only under the full
  # event tier; the fixture's tibbles are full, so only the precondition can
  # refuse the dataset.
  ds <- make_calc_test_ds()
  ds$metadata$dataset_options$include_event <- "pseudo"
  for (calculate in list(calculate_department_data, calculate_reference_data)) {
    cnd <- expect_error(calculate(ds), class = "neoipcr_unmet_import_options")
    expect_match(conditionMessage(cnd),
                 "`include_event` is \"pseudo\"; need one of \"full\".",
                 fixed = TRUE)
    expect_match(conditionMessage(cnd), "`pathogen_key`", fixed = TRUE)
    expect_match(conditionMessage(cnd),
                 "a rare infectious agent can single out a patient",
                 fixed = TRUE)
  }
})

test_that("calculate_department_data aborts when dataset_options is NULL", {
  ds <- make_calc_test_ds()
  ds$metadata$dataset_options <- NULL
  expect_error(
    calculate_department_data(ds),
    "import options")
})

test_that("the calculation functions abort on a dataset without a validation summary", {
  # A dataset saved before the slot existed: the calculation refuses it
  # rather than emitting `NULL` where a summary is promised.
  ds <- make_calc_test_ds()
  ds$validationSummary <- NULL
  expect_error(calculate_department_data(ds), "validationSummary")
  expect_error(calculate_reference_data(ds), "validationSummary")
})

test_that("the calculation functions abort on a dataset stored before the hierarchy pair", {
  # A dataset saved by an older neoipcr has no pair to calculate over:
  # its events hold the pre-pair keys, so the refusal names the
  # re-import from a live instance that recomputation needs.
  ds <- make_stale_import_ds()
  cnd <- expect_error(calculate_department_data(ds),
                     class = "neoipcr_missing_hierarchy_pair")
  expect_match(conditionMessage(cnd),
               "calculate_department_data() needs a dataset imported by",
               fixed = TRUE)
  cnd <- expect_error(calculate_reference_data(ds),
                     class = "neoipcr_missing_hierarchy_pair")
  expect_match(conditionMessage(cnd),
               "calculate_reference_data() needs a dataset imported by",
               fixed = TRUE)
})


# --- Validation summary and serializable options --------------------------

test_that("the calculated datasets carry the validation summary and options fit to leave the package", {
  ds <- make_calc_test_ds()
  ds$metadata$dataset_options$department_filter <- "DEPT_01"
  ds$metadata$dataset_options$trial_filter <- "TRIAL_A"
  ds$metadata$dataset_options$include_invalid_patients <- tibble::tibble(
    RULE_ID           = 3L,
    NEOIPC_PATIENT_ID = "PAT_X",
    ENROLMENT_DATE    = as.Date("2024-01-01"),
    EVENT_TYPE        = NA_character_,
    EVENT_DATE        = as.Date(NA))
  # The fixture's summary is the shape of a pass that found nothing, which
  # a list in the options leaves in place: the pass ran.
  expect_equal(nrow(ds$validationSummary), 3L)

  dept <- calculate_department_data(ds, use_cache = FALSE)
  expect_identical(dept$validationSummary, ds$validationSummary)
  expect_identical(
    dept$metadata$dataset_options$include_invalid_patients,
    "exception_list_applied")
  # A department dataset keeps its own filters.
  expect_identical(dept$metadata$dataset_options$department_filter, "DEPT_01")
  expect_identical(dept$metadata$dataset_options$trial_filter, "TRIAL_A")

  ref <- calculate_reference_data(ds, use_cache = FALSE)
  expect_identical(ref$validationSummary, ds$validationSummary)
  expect_identical(
    ref$metadata$dataset_options$include_invalid_patients,
    "exception_list_applied")
  expect_identical(ref$metadata$dataset_options$department_filter, "applied")
  # Every user can read a trial's member departments, so reference data does
  # not name the trial either.
  expect_identical(ref$metadata$dataset_options$trial_filter, "applied")
  expect_false(any(vapply(ref$metadata$dataset_options, is.data.frame, logical(1))))
})

test_that("the calculation functions refuse to emit a data frame the markers do not cover", {
  ds <- make_calc_test_ds()
  ds$metadata$dataset_options$extra <- tibble::tibble(id = "PAT_X")
  expect_error(calculate_department_data(ds, use_cache = FALSE), "data frame")
  expect_error(calculate_reference_data(ds, use_cache = FALSE), "data frame")
})

test_that("an empty department filter leaves reference data as unfiltered, not as applied", {
  ds <- make_calc_test_ds()
  ds$metadata$dataset_options$department_filter <- character()
  ref <- calculate_reference_data(ds, use_cache = FALSE)
  expect_true("department_filter" %in% names(ref$metadata$dataset_options))
  expect_null(ref$metadata$dataset_options$department_filter)
})

test_that("get_benchmark_data refuses a call without any dataset", {
  expect_error(get_benchmark_data(), class = "neoipcr_no_benchmark_datasets")
})

test_that("the benchmark of a department against the reference carries both shares of the table by infection type", {
  # Each of departments 1-5 has a sepsis naming an infectious agent and 20
  # pneumonias, `tested[d]` of department d tested and `positive[d]` of these
  # positive with an infectious agent in an own slot; department 1 is
  # benchmarked against all 5.
  tested   <- c(5L, 10L, 15L, 20L, 20L)
  positive <- c(2L, 0L, 9L, 5L, 20L)
  infections <- function(departments) {
    forms <- dplyr::bind_rows(lapply(departments, \(d) tibble::tibble(
      department_key              = d,
      event_type_key              = c(rep("hap", 20), "bsi"),
      microbiological_test_result = c(
        rep(c("1", "0", "-1"),
            c(positive[d], tested[d] - positive[d], 20L - tested[d])),
        NA))))
    make_infection_calc_test_ds(
      forms,
      findings = tibble::tibble(
        form          = which(forms$microbiological_test_result %in% "1" |
                                forms$event_type_key == "bsi"),
        secondary_bsi = FALSE,
        pathogen_key  = 1L))
  }
  ref <- calculate_reference_data(infections(1:5), use_cache = FALSE)
  own <- calculate_department_data(infections(1L), use_cache = FALSE)

  tbl <- get_benchmark_data(own = own, ref = ref)$
    infectious_agent_detection_rate_per_inf_type_table
  expect_equal(as.character(tbl$inf), c("bsi", "hap", "ssi"))
  hap <- tbl[tbl$inf == "hap", ]
  expect_equal(c(hap$n_own, hap$tested_own, hap$total_own), c(2L, 5L, 20L))
  expect_equal(c(hap$pooled_own, hap$tested_pooled_own), c(40, 25))
  expect_equal(c(hap$n_ref, hap$tested_ref, hap$total_ref), c(36L, 70L, 100L))
  expect_equal(c(hap$pooled_ref, hap$tested_pooled_ref), c(3600 / 70, 70))
  expect_equal(c(hap$q1_ref, hap$q2_ref, hap$q3_ref), c(25, 40, 60))
  expect_equal(c(hap$tested_q1_ref, hap$tested_q2_ref, hap$tested_q3_ref),
               c(50, 75, 100))
  expect_false(anyNA(unlist(hap[paste0(
    "tested_q", rep(1:3, each = 2), c("_ci_lower_ref", "_ci_upper_ref"))])))
  expect_equal(
    c(hap$quartile_departments_ref, hap$tested_quartile_departments_ref),
    c(5L, 5L))
  # The department's own table has no quartiles.
  expect_false(any(grepl("(q[123]|quartile_departments).*_own$", names(tbl))))
  bsi <- tbl[tbl$inf == "bsi", ]
  expect_equal(c(bsi$n_own, bsi$tested_own, bsi$total_own), c(1L, 1L, 1L))
  expect_equal(c(bsi$n_ref, bsi$tested_ref, bsi$total_ref), c(5L, 5L, 5L))
  expect_true(all(is.na(c(bsi$tested_pooled_own, bsi$tested_pooled_ref,
                          bsi$tested_q1_ref,
                          bsi$tested_quartile_departments_ref))))
  # 1 episode per department is below the minimum of 5.
  expect_equal(bsi$quartile_departments_ref, 0L)

  # The reference's table without quartiles leaves out both shares'.
  expect_false(any(grepl("q[123]|quartile_departments", names(
    get_infectious_agent_detection_rate_per_inf_type_table(
      ref, include_quartiles = FALSE)))))
})

test_that("get_benchmark_data carries each dataset's validation summary under its name", {
  ds <- make_calc_test_ds()
  own <- calculate_department_data(ds, use_cache = FALSE)
  ref <- calculate_reference_data(ds, use_cache = FALSE)
  benchmark <- get_benchmark_data(own = own, ref = ref)
  expect_named(benchmark$validationSummary, c("own", "ref"))
  expect_identical(benchmark$validationSummary$own, own$validationSummary)
  expect_identical(benchmark$validationSummary$ref, ref$validationSummary)
})

test_that("the calculated datasets carry the reconciliation summary, and get_benchmark_data carries it under each dataset's name", {
  ds <- make_calc_test_ds()
  expect_named(ds$reconciliationSummary,
               c("reconciliation_id", "record_kind", "n_repaired", "n_reported"))

  own <- calculate_department_data(ds, use_cache = FALSE)
  ref <- calculate_reference_data(ds, use_cache = FALSE)
  expect_identical(own$reconciliationSummary, ds$reconciliationSummary)
  expect_identical(ref$reconciliationSummary, ds$reconciliationSummary)
  expect_true(own$metadata$dataset_options$reconcile)
  expect_true(ref$metadata$dataset_options$reconcile)

  benchmark <- get_benchmark_data(own = own, ref = ref)
  expect_named(benchmark$reconciliationSummary, c("own", "ref"))
  expect_identical(benchmark$reconciliationSummary$own, own$reconciliationSummary)
  expect_identical(benchmark$reconciliationSummary$ref, ref$reconciliationSummary)
})

test_that("the calculation functions take a raw dataset written before the reconciliation summary existed", {
  # NEOIPC-PERMANENT(dataset-format): see assert_reconciliation_summary(). A
  # raw dataset kept as a backup outlives the code that wrote it, so the
  # calculations carry `NULL` for its summary rather than refuse it, and the
  # benchmark holds no entry for it.
  ds <- make_calc_test_ds()
  ds$reconciliationSummary <- NULL

  own <- calculate_department_data(ds, use_cache = FALSE)
  ref <- calculate_reference_data(ds, use_cache = FALSE)
  expect_null(own$reconciliationSummary)
  expect_null(ref$reconciliationSummary)

  benchmark <- get_benchmark_data(own = own, ref = ref)
  expect_length(benchmark$reconciliationSummary, 0L)
  expect_true("n_patients" %in% names(benchmark))
})

test_that("get_benchmark_data takes a calculated dataset serialized before the reconciliation summary existed", {
  # NEOIPC-PERMANENT(dataset-format): a calculated dataset serialized before
  # the slot existed outlives the code that wrote it; it contributes no entry
  # and is otherwise combined as before.
  ds <- make_calc_test_ds()
  own <- calculate_department_data(ds, use_cache = FALSE)
  ref <- calculate_reference_data(ds, use_cache = FALSE)
  ref$reconciliationSummary <- NULL
  expect_false("reconciliationSummary" %in% names(ref))

  benchmark <- get_benchmark_data(own = own, ref = ref)
  expect_named(benchmark$reconciliationSummary, "own")
})

test_that("the calculation functions refuse a reconciliation summary of another shape", {
  ds <- make_calc_test_ds()
  ds$reconciliationSummary <- tibble::tibble(reconciliation_id = 1L)
  expect_error(calculate_department_data(ds, use_cache = FALSE),
               "has the column `reconciliation_id`\\.",
               class = "neoipcr_malformed_reconciliation_summary")
  expect_error(calculate_reference_data(ds, use_cache = FALSE),
               class = "neoipcr_malformed_reconciliation_summary")
  ds$reconciliationSummary <- tibble::tibble(reconciliation_id = 1L, n = 1L)
  expect_error(calculate_department_data(ds, use_cache = FALSE),
               "has the columns `reconciliation_id`, `n`\\.",
               class = "neoipcr_malformed_reconciliation_summary")
  ds$reconciliationSummary <- list(n_repaired = 1L)
  expect_error(calculate_department_data(ds, use_cache = FALSE),
               "not a data frame", class = "neoipcr_malformed_reconciliation_summary")

  # The 0×0 slot of an import that reconciled nothing is the import's own.
  ds$reconciliationSummary <- tibble::tibble()
  own <- calculate_department_data(ds, use_cache = FALSE)
  expect_equal(dim(own$reconciliationSummary), c(0L, 0L))
})

test_that("get_benchmark_data takes a calculated dataset without a validation summary", {
  # NEOIPC-PERMANENT(dataset-format): a calculated dataset serialized before
  # the slot existed outlives the code that wrote it; it contributes no entry
  # and is otherwise combined as before.
  ds <- make_calc_test_ds()
  own <- calculate_department_data(ds, use_cache = FALSE)
  ref <- calculate_reference_data(ds, use_cache = FALSE)
  ref$validationSummary <- NULL
  benchmark <- get_benchmark_data(own = own, ref = ref)
  expect_named(benchmark$validationSummary, "own")
  expect_identical(benchmark$validationSummary$own, own$validationSummary)
  expect_true("n_patients" %in% names(benchmark))
})

test_that("the calculation pipeline leaves a split stay's infection and days in its stay's department", {
  # One stay spread over three departments: the patient record stands in
  # department 1, the stay, its admission, and its surveillance end in
  # department 2, and its one sepsis is recorded at department 3's desk.
  # The stay spans 100 patient-days.
  ds <- make_split_department_calc_ds()
  own <- calculate_department_data(ds, use_cache = FALSE)
  ref <- calculate_reference_data(ds, use_cache = FALSE)

  # The stay's department is the calculation's only department: the patient
  # record's unit and the recording desk's unit hold no stay, so neither
  # opens a departmental row.
  expect_equal(own$n_departments, 1L)
  expect_equal(ref$n_departments, 1L)

  # The stay's 100 patient-days enter the totals once and the reference
  # quartiles once, as one department's value.
  expect_equal(own$n_patient_days$total, 100L)
  expect_equal(ref$n_patient_days$total, 100L)
  expect_equal(ref$n_patient_days$quartile_departments, 1L)

  # The sepsis is counted once, as its stay's department's. The
  # department-level chain behind the tables sees only that department:
  # counts keyed by department 3 would say the recording desk won, and a
  # second department in the risk time would say the patient record did.
  expect_equal(ref$n_infections$total[ref$n_infections$inf_type == "bsi"], 1L)
  counts <- neoipcr:::get_infection_counts(
    ds, group_cols = "enrollment_department_key", use_cache = FALSE)
  expect_equal(counts$enrollment_department_key, 2L)
  expect_equal(counts$n, 1L)
  risk_time <- neoipcr:::get_risk_time(
    ds, group_cols = "enrollment_department_key", use_cache = FALSE)
  expect_equal(risk_time$enrollment_department_key, 2L)
  expect_equal(risk_time$patient_days, 100L)
})

test_that("a reference dataset on a range stores the totals of the overview counts alone", {
  # §13.2: with the few departments that survive a narrowing, the pooled mean
  # and the quartiles of the counts over the departments give the departments'
  # sizes back. Six departments of one stay each, every infant at 30+0 (210
  # days) and so all standing in the 24-to-31-week range: the narrowing drops
  # nothing and the totals agree across the runs; what stands or falls is the
  # distribution beside them. `quartile_departments` is a department count,
  # not a distribution over the departments, and stands; the surgical counts
  # store their totals alone as well (§13.9.4 beside §13.2). The manual path
  # decides from the dataset's own options and stores the same fields.
  ds <- make_patient_entry_test_ds(
    n_dep = 6L, patients_per_department = 1L,
    stay_days = c(60L, 90L, 100L, 110L, 120L, 150L))
  ga_range <- list(gestational_age_from = 24L, gestational_age_to = 31L)

  ref_range <- calculate_reference_data(ds, edition = ga_range, use_cache = FALSE)
  expect_identical(names(ref_range$n_patients), "total")
  expect_identical(names(ref_range$n_enrollments), "total")
  expect_identical(names(ref_range$n_patient_days),
                   c("total", "quartile_departments"))
  expect_equal(ref_range$n_patients$total, 6L)
  expect_identical(names(ref_range$n_surgical_patients), "total")
  expect_identical(names(ref_range$n_surgical_procedures), "total")

  ref_whole <- calculate_reference_data(ds, use_cache = FALSE)
  for (counts in c("n_patients", "n_enrollments", "n_patient_days",
                   "n_surgical_patients", "n_surgical_procedures"))
    expect_true(
      all(c("pooled_mean", "q1", "q2", "q3") %in% names(ref_whole[[counts]])),
      label = paste0("`", counts, "` keeps the distribution on the whole range"))
  expect_equal(ref_range$n_patients$total, ref_whole$n_patients$total)
  expect_equal(ref_range$n_patient_days$total, ref_whole$n_patient_days$total)

  bound <- ds
  bound$metadata$dataset_options$gestational_age_from <- 24L
  bound$metadata$dataset_options$gestational_age_to <- 31L
  ref_bound <- calculate_reference_data(bound, use_cache = FALSE)
  expect_identical(names(ref_bound$n_patients), "total")
  expect_identical(names(ref_bound$n_patient_days),
                   c("total", "quartile_departments"))
  expect_identical(names(ref_bound$n_surgical_patients), "total")
  expect_identical(names(ref_bound$n_surgical_procedures), "total")
})
