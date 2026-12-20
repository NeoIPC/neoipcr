# The department edition of the surgical site infection rate table: a
# department dataset carries its own `ssi_rate_table`, and when it is given
# the whole-range reference the row's design effect follows §13.1.4 item 4's
# ladder — a row keeps its own effect where it rests on 8 or more degrees of
# freedom, and below that widens its interval to at least the network effect the
# reference stored for the row, or takes that effect outright where its own
# cannot be estimated (as for a row a single patient stands behind), falling back
# to 1 where the reference stores none. Without a reference
# the table keeps its own effect or 1, exactly as the single-dataset edition.
# These tests pin the carriage, the ladder's effect on the department's own
# interval, the refusals the reference argument owes, and that the cache key
# carries the reference's identity. The ladder's arithmetic is pinned at the
# engine in test-calc-rates-ssi.R.

test_that("the department result carries its own surgical site infection rate table", {
  own <- calculate_department_data(make_ssi_department_ds(), use_cache = FALSE)
  expect_true("ssi_rate_table" %in% names(own))
  expect_s3_class(own$ssi_rate_table, "neoipcr_tbl_ssi")
  expect_false("design_effect" %in% names(own$ssi_rate_table))
  expect_identical(
    names(own$ssi_rate_table),
    names(get_ssi_rate_table(make_ssi_department_ds(), use_cache = FALSE)))
})

test_that("without a reference the department table is the own-or-1 single-dataset table", {
  # calculate_department_data() with `ref = NULL` routes to the plain
  # get_ssi_rate_table(), applying no network effect: the department table carries
  # no `design_effect` column and equals the single-dataset table it delegates to.
  # The ladder's arithmetic itself is pinned at the engine (test-calc-rates-ssi.R).
  ds <- make_ssi_network_ds()
  own <- calculate_department_data(ds, use_cache = FALSE)
  expect_false("design_effect" %in% names(own$ssi_rate_table))
  expect_equal(own$ssi_rate_table, get_ssi_rate_table(ds, use_cache = FALSE),
               ignore_attr = "class")
})

test_that("a reference takes effect on a department row whose own effect is not estimable", {
  dept_ds <- make_ssi_department_ds()
  ref <- calculate_reference_data(make_ssi_network_ds(), use_cache = FALSE)
  ref_de <- ref$ssi_rate_table$design_effect[ref$ssi_rate_table$row_kind == "overall"]
  # The reference must store a finite network effect for the overall row, or the
  # test would prove nothing about the ladder.
  expect_true(is.finite(ref_de))

  no_ref <- calculate_department_data(dept_ds, use_cache = FALSE)
  with_ref <- calculate_department_data(dept_ds, use_cache = FALSE, ref = ref)
  overall_no <- which(no_ref$ssi_rate_table$row_kind == "overall")
  overall_w <- which(with_ref$ssi_rate_table$row_kind == "overall")

  # Without a reference the single-patient row divides by 1; with the reference
  # it divides by the network effect §13.1.4 item 4 gives it.
  n_ssi <- no_ref$ssi_rate_table$n_ssi[overall_no]
  n_procedures <- no_ref$ssi_rate_table$n_procedures[overall_no]
  expect_equal(
    unname(with_ref$ssi_rate_table$ci_upper[overall_w]),
    neoipcr:::.gamma_rate_ci(n_ssi / ref_de, n_procedures / ref_de,
                             multiplier = 100)$upper)
  expect_equal(
    unname(no_ref$ssi_rate_table$ci_upper[overall_no]),
    neoipcr:::.gamma_rate_ci(n_ssi, n_procedures, multiplier = 100)$upper)
  expect_false(isTRUE(all.equal(
    unname(with_ref$ssi_rate_table$ci_upper[overall_w]),
    unname(no_ref$ssi_rate_table$ci_upper[overall_no]))))
})

test_that("a reference that is not a reference dataset is refused", {
  expect_error(
    calculate_department_data(make_ssi_department_ds(), use_cache = FALSE,
                              ref = make_ssi_department_ds()),
    "neoipcr_ref_ds")
})

test_that("a reference dataset without the surgical site infection table is refused, naming it", {
  ref <- calculate_reference_data(make_ssi_network_ds(), use_cache = FALSE)
  ref[["ssi_rate_table"]] <- NULL
  expect_error(
    calculate_department_data(make_ssi_department_ds(), use_cache = FALSE,
                              ref = ref),
    class = "neoipcr_table_not_in_dataset")
})

test_that("the department SSI cache carries the reference's identity", {
  dept_ds <- make_ssi_department_ds()
  ref <- calculate_reference_data(make_ssi_network_ds(), use_cache = TRUE)
  de_overall <- function(t) t$design_effect[t$row_kind == "overall"]

  first <- calculate_department_data(dept_ds, use_cache = TRUE, ref = ref)
  upper_a <- unname(first$ssi_rate_table$ci_upper[
    first$ssi_rate_table$row_kind == "overall"])

  # A reference whose stored network effect differs must not answer from the
  # cache keyed to the first: the department's interval moves with it. Were the
  # key to ignore the reference's identity, the cached first build would answer
  # here and the interval would stand at `upper_a`.
  ref_b <- ref
  ref_b[["ssi_rate_table"]]$design_effect <-
    ref_b[["ssi_rate_table"]]$design_effect + 0.5
  expect_true(de_overall(ref_b[["ssi_rate_table"]]) !=
                de_overall(ref$ssi_rate_table))
  moved <- calculate_department_data(dept_ds, use_cache = TRUE, ref = ref_b)
  expect_false(isTRUE(all.equal(
    unname(moved$ssi_rate_table$ci_upper[moved$ssi_rate_table$row_kind == "overall"]),
    upper_a)))
})

test_that("the department edition refuses an enrolment tier below full that kept an incomplete stay, naming itself", {
  # calculate_department_data() takes the pseudonymized enrolment tier at its own
  # gate, but the surgical site infection table it carries needs the full tier once
  # the import kept an incomplete enrolment: that stay reaches the denominator as
  # completed without the status the full tier supplies. The fixture's tibbles are
  # full, so only the option precondition refuses it. The refusal names this entry
  # point, not the single-dataset builder the no-reference path would delegate to:
  # the option check stands ahead of that delegation.
  ds <- make_ssi_department_ds()
  ds$metadata$dataset_options$include_enrollment <- "pseudo"
  if (!"enrollments" %in% ds$metadata$dataset_options$include_incomplete)
    ds$metadata$dataset_options$include_incomplete <-
      c(ds$metadata$dataset_options$include_incomplete, "enrollments")
  cnd <- expect_error(
    calculate_department_data(ds, use_cache = FALSE),
    class = "neoipcr_unmet_import_options")
  expect_match(conditionMessage(cnd), "calculate_department_data", fixed = TRUE)
  expect_match(conditionMessage(cnd),
               "`include_enrollment` is \"pseudo\"; need one of \"full\".",
               fixed = TRUE)
  expect_match(conditionMessage(cnd), "cancelled stay", fixed = TRUE)
})

test_that("the department edition checks the import tier before it reads the reference", {
  # The option check runs ahead of get_ref_ssi_rate_table(), so a below-tier
  # import is refused for its own tier even when the reference is also unusable:
  # the refusal is the unmet import option, not the missing table. Were the
  # reference read first, a reference predating the table would abort with
  # neoipcr_table_not_in_dataset before the tier could be reported.
  ds <- make_ssi_department_ds()
  ds$metadata$dataset_options$include_enrollment <- "pseudo"
  if (!"enrollments" %in% ds$metadata$dataset_options$include_incomplete)
    ds$metadata$dataset_options$include_incomplete <-
      c(ds$metadata$dataset_options$include_incomplete, "enrollments")
  ref <- calculate_reference_data(make_ssi_network_ds(), use_cache = FALSE)
  ref[["ssi_rate_table"]] <- NULL
  expect_error(
    calculate_department_data(ds, use_cache = FALSE, ref = ref),
    class = "neoipcr_unmet_import_options")
})

test_that("a reference whose import bounds a birth-weight range is refused, naming it", {
  # The §13.1.4 item 4 ladder reads the network design effect the reference
  # stores for a row over its whole range. A reference imported over one
  # birth-weight class stores that class's effect, not the whole-range one, so
  # the ladder would widen a department's row to the wrong figure silently. The
  # fixture's reference is whole-range, so only the bound triggers the refusal.
  ref <- calculate_reference_data(make_ssi_network_ds(), use_cache = FALSE)
  ref$metadata$dataset_options$birth_weight_from <- 1500L
  cnd <- expect_error(
    calculate_department_data(make_ssi_department_ds(), use_cache = FALSE,
                              ref = ref),
    class = "neoipcr_ref_not_whole_range")
  expect_match(conditionMessage(cnd), "`birth_weight_from` is `1500`.",
               fixed = TRUE)
  expect_match(conditionMessage(cnd), "whole range", fixed = TRUE)
})

test_that("a reference whose import bounds a gestational-age range is refused, naming it", {
  ref <- calculate_reference_data(make_ssi_network_ds(), use_cache = FALSE)
  ref$metadata$dataset_options$gestational_age_to <- 32L
  cnd <- expect_error(
    calculate_department_data(make_ssi_department_ds(), use_cache = FALSE,
                              ref = ref),
    class = "neoipcr_ref_not_whole_range")
  expect_match(conditionMessage(cnd), "`gestational_age_to` is `32`.",
               fixed = TRUE)
})

test_that("a whole-range reference is accepted for the ladder", {
  # The positive control: the same reference with no birth-weight or
  # gestational-age bound must reach the ladder, so the refusal keys on the
  # bound alone and not on every reference.
  ref <- calculate_reference_data(make_ssi_network_ds(), use_cache = FALSE)
  expect_no_error(calculate_department_data(make_ssi_department_ds(),
                                            use_cache = FALSE, ref = ref))
})

test_that("a department row takes the effect the reference stored for its own row", {
  # The reference below stores two different patient-clustering effects: its
  # overall row clusters ten patients' two SSIs each over a hundred procedures
  # of two groups, while its abdominal-surgery row clusters the same SSIs over
  # those patients' twenty procedures alone — and the two effects differ. The
  # department's overall and abdominal-surgery rows hold the same counts of one
  # patient, one SSI and three procedures, so their own effect is not estimable
  # in either and each falls back to the reference effect the join on its triple
  # gives it. The two limits can therefore differ only while the join hands each
  # row the effect of the reference's own row: were every row to take the
  # overall effect, the department's two rows would interval alike.
  # The patients stand in three departments, which passes the minimum cell of
  # §13.10.4 for both rows the assertions read: the hundred procedures of the
  # overall row divide 32, 34 and 34, and the twenty abdominal procedures of
  # the abdominal-surgery row divide 8, 6 and 6 — each cell at least 16
  # procedures from at least 3 departments, none holding more than half, and
  # the departments beyond the two largest reaching at least 10% of the
  # largest one's count — so both rows stand with their stored effect.
  dept30 <- rep(1:3, 10)
  ref_ds <- make_test_ds(
    patients = make_test_patients(30, department_key = dept30),
    enrollments = make_test_enrollments(30, department_key = dept30),
    events = make_test_events(
      n = 120,
      enrollment_keys = c(rep(1:10, times = 2L), rep(11:30, times = 4L),
                          rep(1:10, times = 2L)),
      patient_keys = c(rep(1:10, times = 2L), rep(11:30, times = 4L),
                       rep(1:10, times = 2L)),
      event_type_keys = c(rep("pro", 100L), rep("ssi", 20L)),
      occurredAt = as.Date("2024-01-01") +
        c(rep(0L, 10), rep(20L, 10), rep(0:3, each = 20),
          rep(5L, 10), rep(25L, 10)),
      enrollment_department_key =
        dept30[c(rep(1:10, times = 2L), rep(11:30, times = 4L),
                 rep(1:10, times = 2L))]),
    surgeryData = make_test_surgery_data(
      1:100,
      main_procedure_code = c(rep("PAK.FC.AA", 20L), rep("PAM.MK.AA", 80L))),
    ssiData = make_test_ssi_data(
      101:120, infection_type = attrib_ssi_type(rep("1", 20L)),
      infection_present = rep(FALSE, 20L)))
  ref <- calculate_reference_data(ref_ds, use_cache = FALSE)
  ref_tbl <- ref$ssi_rate_table
  de_overall <- ref_tbl$design_effect[ref_tbl$row_kind == "overall"]
  de_group <- ref_tbl$design_effect[ref_tbl$row_kind == "group" &
                                      ref_tbl$level == "abdominal_surgery"]
  # The fixture's premise, which the assertions below rest on: both effects
  # stand, and they differ enough for the two intervals to tell apart.
  expect_true(is.finite(de_overall),
              label = "the reference's overall stored effect")
  expect_true(is.finite(de_group),
              label = "the reference's abdominal-surgery row stored effect")
  expect_true(abs(de_overall - de_group) / de_group > 0.25,
              label = "the reference's overall and abdominal-surgery effects")

  tbl <- calculate_department_data(make_ssi_department_ds(), use_cache = FALSE,
                                   ref = ref)$ssi_rate_table
  group_row <- tbl[tbl$row_kind == "group" &
                     tbl$level == "abdominal_surgery", ]
  overall_row <- tbl[tbl$row_kind == "overall", ]
  # The two department rows hold the same counts, so their limits can differ
  # only through the reference effect each row's triple names.
  expect_equal(unname(group_row$n_ssi), unname(overall_row$n_ssi),
               label = "the department abdominal-surgery row's SSI count",
               expected.label = "the department overall row's SSI count")
  expect_equal(unname(group_row$n_procedures),
               unname(overall_row$n_procedures),
               label = "the department abdominal-surgery row's procedures",
               expected.label = "the department overall row's procedures")
  # The abdominal-surgery row rests on the effect stored for the abdominal
  # row, and not on the overall effect.
  expect_equal(
    unname(group_row$ci_upper),
    unname(neoipcr:::.gamma_rate_ci(group_row$n_ssi / de_group,
                                    group_row$n_procedures / de_group,
                                    multiplier = 100)$upper),
    label = "the abdominal-surgery row's upper limit at the row's effect",
    expected.label = "the gamma limit divided by the abdominal row's effect")
  expect_false(
    isTRUE(all.equal(
      unname(group_row$ci_upper),
      unname(neoipcr:::.gamma_rate_ci(group_row$n_ssi / de_overall,
                                      group_row$n_procedures / de_overall,
                                      multiplier = 100)$upper))),
    label = paste("the abdominal-surgery row's limit must not rest on the",
                  "reference's overall effect"))
  # The overall row of the same counts rests on the overall effect, and the
  # two rows therefore interval differently.
  expect_equal(
    unname(overall_row$ci_upper),
    unname(neoipcr:::.gamma_rate_ci(overall_row$n_ssi / de_overall,
                                    overall_row$n_procedures / de_overall,
                                    multiplier = 100)$upper),
    label = "the overall row's upper limit at the overall effect",
    expected.label = "the gamma limit divided by the overall effect")
  expect_false(
    isTRUE(all.equal(unname(group_row$ci_upper),
                     unname(overall_row$ci_upper))),
    label = paste("the two department rows, same counts on different reference",
                  "rows, must not interval alike"))
})
