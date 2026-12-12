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
  # The fixture's substances all carry an AWaRe category: the factor holds 0
  # days over the fixture's patient-days, and the row stands there with an
  # exact interval. The department edition takes the Kish fallback for the
  # zero, so the exact gamma rate interval of the zero rests on the
  # department's Kish effective number of its patients' patient-days rather
  # than the raw patient-days (API design §13.1.4), printing flagged sparse,
  # with no degrees of freedom, and on few patients.
  ds <- make_calc_test_ds()
  udr <- calculate_department_data(ds, use_cache = FALSE)$usage_density_rate_table
  row <- udr[udr$factor == "nc", ]
  patient_days <- c(15, 16, 16)
  expect_equal(nrow(row), 1L)
  expect_equal(row$days, 0L)
  expect_equal(row$ci_lower, 0)
  expect_equal(row$ci_upper,
               stats::qgamma(0.975, 1) /
                 neoipcr:::.kish_effective_number(patient_days) * 100)
  expect_true(row$sparse_data)
  expect_true(is.na(row$ci_df))
  expect_true(row$few_patients)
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

test_that("the department's usage density table gives the Access share with its interval on the larger of its own design effect and the Kish fallback", {
  # The department edition's copy of the reference row (API design
  # §13.6.1), over the fixture the reference's own share test uses: one
  # department of five infants, every stay 40 patient-days - two infants
  # given 10 days of the Access substance J01CA04 (20 Access days), two
  # given 20 days of J01CF04, for which the fixture's AWaRe metadata names
  # no category (40 not-classified days), and one given 40 days of the
  # Watch substance J01XA02: 20 of 100 substance-days, 20 per cent, with
  # the not-classified days in the share's denominator and never in its
  # numerator. The five infants cluster the share over their substance-days,
  # so this is the department's own figure, not a pooled one over departments
  # (API design §13.1.4 items 3 and 4): it takes a design effect estimated
  # over the infants, widened for its own degrees of freedom. Those degrees
  # fall below 8, which would send it to the Kish fallback - the 100
  # substance-days divided by the effective number of its infants, that
  # number being 100^2 over the sums of squares of their substance-days; but
  # the figure stands on 2 or more infants and its own effect passes that
  # fallback, so it takes the larger - its own - effect, and no interval falls
  # below the figure's own estimate. The Clopper-Pearson bounds then rest on
  # the counts this effect leaves, a fifth of a day's worth of independent
  # information, so the interval runs from the floor to near the whole.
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
  access_days <- c(10, 10, 0, 0, 0)
  substance_days <- c(10, 10, 20, 20, 40)
  own <- neoipcr:::.design_effect(access_days, substance_days, family = "binomial")
  fallback <- sum(substance_days) / neoipcr:::.kish_effective_number(substance_days)
  effect <- if (neoipcr:::.df_below8(own$df)) max(own$effect, fallback) else own$effect
  effective <- 20 / effect
  denominator <- sum(substance_days) / effect
  # The share's flag tests its effective denominator, not its effective count
  # (§13.1.2): the substance-days it divides, divided by the same effect.
  effective_denom <- denominator
  # The taken effect is the figure's own, not the fallback: the own effect
  # exceeds the fallback here, so the effective denominator falls below what
  # the fallback would leave - a line the rule mirror above cannot itself show.
  expect_lt(row$effective_value, 100 / fallback)
  expect_equal(row$effective_value, effective_denom)
  expect_equal(row$ci_lower,
               stats::qbeta(0.025, effective, denominator - effective + 1) * 100)
  expect_equal(row$ci_upper,
               stats::qbeta(0.975, effective + 1, denominator - effective) * 100)
  # The figure rests on its own design effect, whose degrees of freedom fall
  # below 8, its effective denominator below the sparse threshold of 16, and
  # the department's 5 infants are fewer than 9.
  expect_equal(row$ci_df, own$df)
  expect_true(row$df_low)
  expect_true(row$sparse_data)
  expect_true(row$few_patients)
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
  # A dataset saved by an older neoipcr cannot be recalculated at all:
  # its events hold the pre-pair keys, so the refusal names the
  # re-import that replaces it.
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
  # An order-statistic interval stores no limit on the side that is open:
  # each limit is missing exactly where that side's flag says it opens.
  expect_equal(c(hap$tested_q1_ci_upper_ref, hap$tested_q3_ci_lower_ref),
               c(100, 50))
  expect_identical(
    unname(is.na(unlist(hap[paste0(
      "tested_q", rep(1:3, each = 2), c("_ci_lower_ref", "_ci_upper_ref"))]))),
    unname(as.logical(unlist(hap[paste0(
      "tested_q", rep(1:3, each = 2),
      c("_ci_lower_open_ref", "_ci_upper_open_ref"))]))))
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

# Interval wiring on the joined benchmark: the reference side keeps what the
# reference table stored about its intervals through the `_ref` suffix, and a
# pooled interval over one department says so instead of pretending to span
# departments.

test_that("a reference's pooled figure from one department prints no interval; the department's own figure keeps its own", {
  ds <- make_cluster_interval_test_ds(departments = 5)
  own <- calculate_department_data(ds, use_cache = FALSE)
  ref <- calculate_reference_data(ds, use_cache = FALSE)
  bm <- get_benchmark_data(own = own, ref = ref)
  udr <- bm$usage_density_rate_table
  ab <- udr[udr$factor == "ab", ]

  expect_true(ab$no_interval_ref)
  expect_true(all(is.na(c(ab$ci_lower_ref, ab$ci_upper_ref))))
  expect_true(ab$sparse_data_ref)
  expect_false(ab$no_interval_own)
  expect_false(is.na(ab$ci_upper_own))
})

test_that("the benchmark joins the open quartile bounds and the zero-department count through", {
  own <- calculate_department_data(
    make_cluster_interval_test_ds(departments = 4), use_cache = FALSE)
  ref <- calculate_reference_data(
    make_cluster_interval_test_ds(), use_cache = FALSE)
  bm <- get_benchmark_data(own = own, ref = ref)
  udr <- bm$usage_density_rate_table
  cvc <- udr[udr$factor == "cvc", ]

  expect_true("q2_ci_lower_open_ref" %in% names(udr))
  expect_true(cvc$q2_ci_lower_open_ref)
  expect_true(is.na(cvc$q2_ci_lower_ref))
  expect_equal(cvc$zero_departments_ref, 3L)
})

test_that("the benchmark prints no interval on a row its table printed without one, zero-event denominators notwithstanding", {
  ds <- make_calc_test_ds()
  own <- calculate_department_data(ds, use_cache = FALSE)
  ref <- calculate_reference_data(ds, use_cache = FALSE)
  bm <- get_benchmark_data(own = own, ref = ref)
  for (table in c("usage_density_rate_table", "incidence_density_rate_table")) {
    tbl <- bm[[table]]
    for (sfx in c("_own", "_ref")) {
      flag <- tbl[[paste0("no_interval", sfx)]]
      lower <- tbl[[paste0("ci_lower", sfx)]]
      upper <- tbl[[paste0("ci_upper", sfx)]]
      expect_false(any(flag & !is.na(lower) & !is.na(upper)),
                   label = paste(table, sfx))
    }
  }
  # The rows this settles are present: a pooled zero in the reference side
  # of both tables.
  expect_true(any(bm$usage_density_rate_table$no_interval_ref))
  expect_true(any(bm$incidence_density_rate_table$no_interval_ref))
})

test_that("the benchmark keeps no contributing-patient count for the reference side, which stored none", {
  ds <- make_calc_test_ds()
  own <- calculate_department_data(ds, use_cache = FALSE)
  ref <- calculate_reference_data(ds, use_cache = FALSE)
  bm <- get_benchmark_data(own = own, ref = ref)
  tables <- c("usage_density_rate_table", "antibiotic_utilization_table",
              "incidence_density_rate_table", "surgery_rate_table",
              "dev_ass_incidence_density_rate_table",
              "secondary_bsi_rate_table",
              "infectious_agent_detection_rate_per_inf_type_table",
              "resistance_test_rate_table",
              neoipcr:::infectious_agent_detection_table_names,
              neoipcr:::abr_infection_rate_table_names,
              neoipcr:::infectious_agent_resistance_rate_table_names)
  seen <- 0L
  for (table in tables) {
    tbl <- bm[[table]]
    if (!is.data.frame(tbl))
      next
    seen <- seen + 1L
    # A pooled figure has no count of contributing patients to lose: the
    # reference table stores NA, and the join must not turn that into a 0 -
    # under the type suffixes and the `tested_` prefix alike. A department's
    # own row holds its count, standing 0 where the row has no denominator
    # to divide; only a tested count over infection findings no test was
    # recorded against stays unknown, and one known tested count suffices
    # there.
    ref_cols <- grep("n_contributing_patients.*_ref$", names(tbl),
                     value = TRUE)
    own_cols <- grep("n_contributing_patients.*_own$", names(tbl),
                     value = TRUE)
    expect_gt(length(ref_cols), 0L, label = table)
    expect_gt(length(own_cols), 0L, label = table)
    for (col in own_cols)
      if (startsWith(col, "tested_"))
        expect_true(any(!is.na(tbl[[col]])), label = paste(table, col))
      else
        expect_true(all(!is.na(tbl[[col]])), label = paste(table, col))
    for (col in ref_cols)
      expect_true(all(is.na(tbl[[col]])), label = paste(table, col))
  }
  expect_gte(seen, 8L)
})

test_that("a benchmark's backfilled zero substance row takes the repair's Clopper-Pearson interval on the substance's share of the department's Kish effective patients", {
  # One department of two patient-days using no sparfloxacin: the
  # reference's substance row joins down to a 0 over those two days, and the
  # repair backfills it with the interval the builder would have printed for
  # that row. A substance's figure is a share of the department's Kish
  # effective patients per 1000, so the repair takes the exact
  # Clopper-Pearson bounds on 0 over that count at the per-1000 scale, whose
  # upper stands below the 1000 whole by construction (§13.1.3). A wired
  # share row computes its own 0 elsewhere, on its family: the builders'
  # tests in test-calc-tables.R pin that.
  own_ds <- make_clustered_calc_test_ds(tibble::tibble(
    patient_key = 1L, department_key = 1L, patient_days = 2L, ab_days = 0L))
  own <- calculate_department_data(own_ds, use_cache = FALSE)
  ref <- calculate_reference_data(
    make_cluster_interval_abx_test_ds(), use_cache = FALSE)
  bm <- get_benchmark_data(own = own, ref = ref)
  abx <- bm$antibiotic_utilization_table
  spar <- abx[abx$row_id == "J01MA09" & abx$row_type == "substance", ]

  expect_equal(spar$n_own, 0L)
  expect_equal(spar$ci_lower_own, 0)
  expect_equal(spar$ci_upper_own,
               neoipcr:::.clopper_pearson_ci(
                 0, own$metadata$kish_effective_patients, scale = 1000)$upper)
  # The row is backfilled, so its count of contributing patients stays
  # unknown: the join zero-fills the counts it can, never this one.
  expect_true(is.na(spar$n_contributing_patients_own))
})

test_that("a benchmark's backfilled zero ATC5 header takes the free gamma rate interval its substances do not, their zero substances staying inside the whole", {
  # The department used neither of two co-administered carbapenems, so the
  # reference's J01DH header row joins down to a 0 over its two patient-days.
  # The header aggregates substance-days, which count a shared day per
  # substance and so answer to no whole: it keeps the day-count family, the
  # gamma rate interval free to pass the 1000 whole. Its backfilled upper
  # stands above that whole. The substance rows behind it each answer to the
  # department's Kish effective patients as a share per 1000 and take the
  # Clopper-Pearson interval, whose upper stands inside the 1000 whole.
  ref_ds <- make_clustered_calc_test_ds(tibble::tribble(
    ~patient_key, ~department_key, ~patient_days, ~ab_days,
    1L, 1L, 2L, 2L,
    2L, 2L, 2L, 2L),
    substances = tibble::tribble(
      ~stay, ~substance_code, ~days,
      1L, "J01DH56", 2L,
      1L, "J01DH02", 2L,
      2L, "J01DH56", 2L,
      2L, "J01DH02", 2L))
  own_ds <- make_clustered_calc_test_ds(tibble::tribble(
    ~patient_key, ~department_key, ~patient_days, ~ab_days,
    1L, 1L, 2L, 1L),
    substances = tibble::tribble(
      ~stay, ~substance_code, ~days,
      1L, "J01CA04", 1L))
  own <- calculate_department_data(own_ds, use_cache = FALSE)
  bm <- get_benchmark_data(
    own = own, ref = calculate_reference_data(ref_ds, use_cache = FALSE))
  abx <- bm$antibiotic_utilization_table
  header <- dplyr::filter(abx, .data$row_id == "J01DH",
                          .data$row_type == "atc5")
  carb <- dplyr::filter(abx, .data$row_id == "J01DH56",
                        .data$row_type == "substance")

  expect_equal(header$n_own, 0L)
  expect_equal(header$ci_lower_own, 0)
  expect_gt(header$ci_upper_own, 1000)
  expect_equal(carb$n_own, 0L)
  expect_equal(carb$ci_upper_own,
               neoipcr:::.clopper_pearson_ci(
                 0, own$metadata$kish_effective_patients, scale = 1000)$upper)
  # Both rows are backfilled from the reference side, so neither knows a
  # count of contributing patients: the join zero-fills its counts around
  # this column, never it.
  expect_true(is.na(header$n_contributing_patients_own))
  expect_true(is.na(carb$n_contributing_patients_own))
})

test_that("a backfilled row the reference lacks prints no interval, its flags saying so", {
  # The department used sparfloxacin the reference never saw, so the
  # reference side of that row is backfilled at 0 events. A reference's
  # pooled 0 leaves no interval (§13.1.4, item 2): the row keeps its limits
  # `NA` and says so with `no_interval`, `sparse_data` included as always
  # flagged. The department's own row is real and keeps its interval.
  ref_ds <- make_clustered_calc_test_ds(tibble::tribble(
    ~patient_key, ~department_key, ~patient_days, ~ab_days,
    1L, 1L, 2L, 2L,
    2L, 2L, 2L, 2L),
    substances = tibble::tribble(
      ~stay, ~substance_code, ~days,
      1L, "J01CA04", 2L,
      2L, "J01CA04", 2L))
  own_ds <- make_clustered_calc_test_ds(tibble::tribble(
    ~patient_key, ~department_key, ~patient_days, ~ab_days,
    1L, 1L, 2L, 1L),
    substances = tibble::tribble(
      ~stay, ~substance_code, ~days,
      1L, "J01MA09", 1L))
  bm <- get_benchmark_data(
    own = calculate_department_data(own_ds, use_cache = FALSE),
    ref = calculate_reference_data(ref_ds, use_cache = FALSE))
  abx <- bm$antibiotic_utilization_table
  spar <- dplyr::filter(abx, .data$row_id == "J01MA09",
                        .data$row_type == "substance")

  expect_equal(spar$n_ref, 0L)
  expect_true(is.na(spar$ci_lower_ref))
  expect_true(is.na(spar$ci_upper_ref))
  expect_true(spar$no_interval_ref)
  expect_true(spar$sparse_data_ref)
  expect_false(is.na(spar$ci_lower_own))
})

test_that("a department's backfilled zero keeps its interval, its flag saying so", {
  # On the same fixture, the row the department lacks: its 0 keeps an interval
  # over the department's Kish effective number of its patients, the same
  # denominator its own 0-event row reads (§13.1.3) - the substance's share
  # over that number per 1000, inside the 1000 whole - and the flag says the
  # row prints one, as the builder would have left it. The lone patient of 2
  # patient-days gives a Kish effective number of 1; the raw 2 patient-days
  # would print a narrower bound than this row's own zero does.
  ref_ds <- make_clustered_calc_test_ds(tibble::tribble(
    ~patient_key, ~department_key, ~patient_days, ~ab_days,
    1L, 1L, 2L, 2L,
    2L, 2L, 2L, 2L),
    substances = tibble::tribble(
      ~stay, ~substance_code, ~days,
      1L, "J01CA04", 2L,
      2L, "J01CA04", 2L))
  own_ds <- make_clustered_calc_test_ds(tibble::tribble(
    ~patient_key, ~department_key, ~patient_days, ~ab_days,
    1L, 1L, 2L, 1L),
    substances = tibble::tribble(
      ~stay, ~substance_code, ~days,
      1L, "J01MA09", 1L))
  own <- calculate_department_data(own_ds, use_cache = FALSE)
  bm <- get_benchmark_data(
    own = own,
    ref = calculate_reference_data(ref_ds, use_cache = FALSE))
  amox <- dplyr::filter(
    bm$antibiotic_utilization_table,
    .data$row_id == "J01CA04", .data$row_type == "substance")

  expect_equal(amox$n_own, 0L)
  expect_equal(amox$ci_lower_own, 0)
  expect_gt(amox$ci_upper_own, 0)
  expect_equal(amox$ci_upper_own,
               neoipcr:::.clopper_pearson_ci(0, own$metadata$kish_effective_patients,
                                            scale = 1000)$upper)
  expect_false(amox$no_interval_own)
  # An interval prints with its flags: an effective count of 0, no degrees
  # of freedom, flagged sparse and on few patients, as the builder leaves a
  # zero row - only the contributing-patient count stays unknown.
  expect_equal(amox$effective_value_own, 0)
  expect_true(is.na(amox$ci_df_own))
  expect_true(amox$sparse_data_own)
  expect_true(amox$few_patients_own)
})

test_that("the zero-event backfill refuses a cap vector that stands to no row", {
  tbl <- tibble::tibble(n_own = 0L, ci_lower_own = NA_real_,
                        ci_upper_own = NA_real_)

  expect_error(
    neoipcr:::fix_zero_event_ci(
      tbl, "_own", tibble::tibble(total_own = 2),
      family = "rate", cap = c(100, 100)),
    "one whole per row")
})

test_that("a backfilled zero without a positive denominator flags itself instead of standing NA", {
  # A zero row the repair cannot figure over - its denominator is missing or
  # 0 - keeps no limits, and the flag says there is no interval rather than
  # standing `NA` beside limits that will never come. Like every repaired
  # row, it states its quartiles too: every side open, no zero-department
  # note, no degrees-of-freedom flag, and the department's role on the
  # few-patients flag.
  tbl <- tibble::tibble(
    n_own = 0L, ci_lower_own = NA_real_, ci_upper_own = NA_real_,
    no_interval_own = NA, sparse_data_own = NA, few_patients_own = NA,
    df_low_own = NA, q1_zero_note_own = NA,
    q1_ci_lower_open_own = NA, q1_ci_upper_open_own = NA,
    q2_ci_lower_open_own = NA, q2_ci_upper_open_own = NA,
    q3_ci_lower_open_own = NA, q3_ci_upper_open_own = NA)

  filled <- neoipcr:::fix_zero_event_ci(
    tbl, "_own", tibble::tibble(total_own = 0))

  expect_true(filled$no_interval_own)
  expect_true(filled$sparse_data_own)
  expect_true(is.na(filled$ci_lower_own))
  expect_true(is.na(filled$ci_upper_own))
  for (col in paste0("q", rep(1:3, each = 2L), "_ci_",
                     rep(c("lower", "upper"), 3L), "_open_own"))
    expect_true(isTRUE(filled[[col]]), label = col)
  expect_identical(filled$q1_zero_note_own, FALSE)
  expect_identical(filled$df_low_own, FALSE)
  expect_identical(filled$few_patients_own, TRUE)
})

test_that("every ci_lower slot of both calculated datasets carries the engine's columns", {
  # No interval in a calculated dataset may stand without the effective
  # number its flag tests, its degrees of freedom, and its flags beside it
  # (§13.1.2, §13.1.4): the contract holds at column granularity, so the
  # reference table's type-suffixed figures and the benchmark's second share
  # answer to it under their own suffix and prefix.
  engine_cols <- c("ci_upper", "effective_value", "ci_df", "no_interval",
                   "sparse_data", "df_low", "few_patients",
                   "n_contributing_patients")
  missing <- character()
  seen <- 0L
  check_table <- function(tbl, where) {
    limits <- names(tbl)[grepl("(^|_)ci_lower(_|$)", names(tbl)) &
                         !grepl("q[123]_ci_lower", names(tbl))]
    seen <<- seen + length(limits)
    for (col in limits) {
      tested <- grepl("^tested_ci_lower", col)
      suffix <- sub("^ci_lower", "", col)
      suffix <- sub("^tested_ci_lower", "", suffix)
      prefix <- if (tested) "tested_" else ""
      need <- paste0(prefix, engine_cols, suffix)
      lack <- setdiff(need, names(tbl))
      if (length(lack) > 0L)
        missing <<- c(missing,
                      paste(where, col, paste(lack, collapse = ", ")))
    }
  }
  check_slot <- function(obj, where) {
    if (is.data.frame(obj))
      check_table(obj, where)
    else if (is.list(obj))
      for (name in names(obj))
        check_slot(obj[[name]], paste0(where, "$", name))
  }
  ds <- make_calc_test_ds()
  own <- calculate_department_data(ds, use_cache = FALSE)
  ref <- calculate_reference_data(ds, use_cache = FALSE)
  bm <- get_benchmark_data(own = own, ref = ref)
  for (name in names(own))
    check_slot(own[[name]], paste("own", name))
  for (name in names(ref))
    check_slot(ref[[name]], paste("ref", name))
  for (name in names(bm))
    check_slot(bm[[name]], paste("benchmark", name))
  # The scan found intervals to visit: a scan that matched nothing would
  # pass the assertion above vacuously.
  expect_gte(seen, 50L)
  expect_equal(missing, character())
})

test_that("the benchmark's reference side carries the reference builder's own engine columns", {
  # The contract above only checks that the engine's columns stand beside
  # every figure; the reference side must further agree with the table the
  # reference builder itself produced, column by column, not merely alongside
  # it (§13.1.3). One table of each figure family: a density over days, a
  # share over detections, a density over device-days, and the mean days per
  # exposed patient.
  engine_cols <- c("ci_upper", "effective_value", "ci_df", "no_interval",
                   "sparse_data", "df_low", "few_patients",
                   "n_contributing_patients")
  ds <- make_calc_test_ds()
  own <- calculate_department_data(ds, use_cache = FALSE)
  ref <- calculate_reference_data(ds, use_cache = FALSE)
  bm <- get_benchmark_data(own = own, ref = ref)
  agree <- function(tbl) {
    reft <- ref[[tbl]]
    bmt <- bm[[tbl]]
    # The benchmark suffixes every figure column it joins from either side, so
    # the columns it shares unsuffixed with the reference table are a row's
    # identity; joining the `_ref` copies on those aligns each with the value
    # the builder stored in the reference table.
    key <- intersect(names(reft), names(bmt))
    m <- dplyr::left_join(
      bmt[, c(key, paste0(engine_cols, "_ref")), drop = FALSE],
      reft[, c(key, engine_cols), drop = FALSE], by = key)
    expect_equal(nrow(m), nrow(bmt))
    # Non-vacuous: the builder stored a real effective number on a row.
    expect_true(any(!is.na(m$effective_value)))
    for (col in engine_cols) {
      expect_equal(m[[paste0(col, "_ref")]], m[[col]],
                   info = paste(tbl, col))
    }
  }
  agree("usage_density_rate_table")
  agree("infectious_agent_detection_rate_per_agent_table")
  agree("dev_ass_incidence_density_rate_table")
  agree("patients_exposed_table")
})
