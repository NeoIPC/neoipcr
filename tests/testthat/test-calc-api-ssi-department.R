# The department edition of the surgical site infection rate table: a
# department dataset carries its own `ssi_rate_table`, and when it is given
# the whole-range reference the row's design effect follows §13.1.4 item 4's
# ladder — a row keeps its own effect where it rests on 8 or more degrees of
# freedom, and below that widens its interval to at least the network effect the
# reference stored for the row, or takes that effect outright where its own
# cannot be estimated (as for a row a single patient stands behind), falling back
# to 1 where the reference stores none — or, where the reference withheld the
# row's own effect (§13.10.4), to the effect of the pooled row it went into or
# of its nearest standing ancestor. Without a reference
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

# The withheld-reference fixtures for the §13.10.4 fallback: the reference's
# abdominal cells stand below the minimum, so the abdominal group row and its
# remainder are withheld and blanked while the overall row stands behind a
# finite patient-clustering effect above 1; the department stands behind a
# single patient, whose own effect is never estimable.

# Eight patients with three neurosurgery procedures each over three departments,
# and three abdominal patients with one procedure each: the abdominal row falls
# below the §13.10.4 minimum and is withheld (its remainder with it), the
# neurosurgery cells carry the overall row over the minimum, and the SSIs
# concentrate on few patients so the stored overall patient-clustering effect
# stands finite above 1.
make_ssi_withheld_ref_ds <- function() {
  base <- as.Date("2024-01-01")
  # Patients 1..8: three neurosurgery procedures each, departments 1, 1, 1,
  # 2, 2, 2, 3, 3; patients 9..11: one abdominal procedure each, the three
  # departments.
  pat_dept <- c(rep(1L, 3L), rep(2L, 3L), rep(3L, 2L), 1L, 2L, 3L)
  neuro_events <- do.call(rbind, lapply(seq_len(8L), function(p) {
    data.frame(enroll = p, patient = p, type = "pro", at = base + 5L + 0L:2L,
               dept = pat_dept[p])
  }))
  abd_events <- data.frame(enroll = 9L:11L, patient = 9L:11L, type = "pro",
                           at = rep(base + 5L, 3L), dept = c(1L, 2L, 3L))
  n_pro <- 8L * 3L + 3L
  pro_key <- seq_len(n_pro)
  # SSIs on four patients, two of them twice: the clustering the stored effect
  # rests on.
  ssi_pat <- c(1L, 1L, 2L, 4L, 9L, 2L)
  ssi_key <- n_pro + seq_along(ssi_pat)
  ssi_events <- data.frame(enroll = ssi_pat, patient = ssi_pat, type = "ssi",
                           at = base + 10L, dept = pat_dept[ssi_pat])
  ev <- rbind(neuro_events, abd_events, ssi_events)
  make_test_ds(
    patients = make_test_patients(11L, department_key = pat_dept),
    enrollments = make_test_enrollments(11L, department_key = pat_dept),
    events = make_test_events(
      n = nrow(ev), enrollment_keys = ev$enroll, patient_keys = ev$patient,
      event_type_keys = ev$type, occurredAt = ev$at,
      enrollment_department_key = ev$dept),
    surgeryData = make_test_surgery_data(
      pro_key,
      main_procedure_code = c(rep("MAA.FA.AA", n_pro - 3L),
                              rep("PAK.FC.AA", 3L))),
    ssiData = make_test_ssi_data(
      ssi_key, infection_type = attrib_ssi_type(rep("1", length(ssi_pat))),
      infection_present = rep(FALSE, length(ssi_pat))))
}

# The department behind one patient: two abdominal procedures and one SSI on a
# single stay, so no row of it can estimate its own effect.
make_ssi_one_patient_dept_ds <- function() {
  make_test_ds(
    patients = make_test_patients(1),
    enrollments = make_test_enrollments(1, department_key = 1L),
    events = make_test_events(
      n = 3, enrollment_keys = rep(1L, 3), patient_keys = rep(1L, 3),
      event_type_keys = c("pro", "pro", "ssi"),
      occurredAt = as.Date("2024-01-01") + c(0L, 1L, 10L),
      enrollment_department_key = rep(1L, 3)),
    surgeryData = make_test_surgery_data(
      1:2, main_procedure_code = rep("PAK.FC.AA", 2L)),
    ssiData = make_test_ssi_data(
      3L, infection_type = attrib_ssi_type("1"), infection_present = FALSE))
}

test_that("a withheld reference row widens the department row to the standing network effect", {
  ref <- calculate_reference_data(make_ssi_withheld_ref_ds(), use_cache = FALSE)
  ref_tbl <- ref$ssi_rate_table
  held_row <- which(ref_tbl$row_kind == "group" &
                      ref_tbl$level == "abdominal_surgery")
  de_overall <- ref_tbl$design_effect[ref_tbl$row_kind == "overall"]
  # The fixtures' premises, which the assertions rest on: the abdominal row is
  # blanked and stands in the withheld index, and the overall effect stands
  # finite above 1, so its pair is not the plain d = 1 pair.
  expect_true(is.na(ref_tbl$design_effect[[held_row]]))
  expect_true(neoipcr:::withheld_is_withheld(
    ref$withheld, "ssi_rate_table", "",
    keys = c(row_kind = "group", level = "abdominal_surgery",
             parent_group = NA_character_)))
  rem_ref <- which(ref_tbl$row_kind == "remainder" &
                     ref_tbl$parent_group == "abdominal_surgery")
  expect_true(length(rem_ref) == 1L)
  expect_true(neoipcr:::withheld_is_withheld(
    ref$withheld, "ssi_rate_table", "",
    keys = c(row_kind = "remainder", level = ref_tbl$level[[rem_ref]],
             parent_group = "abdominal_surgery")))
  expect_true(is.finite(de_overall) && de_overall > 1)

  with_ref <- calculate_department_data(make_ssi_one_patient_dept_ds(),
                                        use_cache = FALSE, ref = ref)
  dept_tbl <- with_ref$ssi_rate_table
  abd <- which(dept_tbl$row_kind == "group" &
                 dept_tbl$level == "abdominal_surgery")
  rem <- which(dept_tbl$row_kind == "remainder" &
                 dept_tbl$parent_group == "abdominal_surgery")
  pin_wide <- function(row) {
    neoipcr:::.gamma_rate_ci(dept_tbl$n_ssi[[row]] / de_overall,
                             dept_tbl$n_procedures[[row]] / de_overall,
                             multiplier = 100)
  }
  pin_one <- function(row) {
    neoipcr:::.gamma_rate_ci(dept_tbl$n_ssi[[row]],
                             dept_tbl$n_procedures[[row]], multiplier = 100)
  }
  # The abdominal group row: the reference withheld its own stored effect, so
  # §13.10.4's small cell takes the nearest standing ancestor's — the overall
  # effect — and its remainder beneath the withheld group row walks to the same.
  # Neither falls to the independent-procedure 1.
  for (row in c(abd, rem)) {
    expect_equal(unname(dept_tbl$ci_upper[[row]]), pin_wide(row)$upper,
                 tolerance = 1e-6)
    expect_false(isTRUE(all.equal(unname(dept_tbl$ci_upper[[row]]),
                                  pin_one(row)$upper)))
  }
  # The cause distinction, end to end: the deep-incisional depth row the
  # reference never estimated but did not withhold keeps the 1 fallback it
  # always took.
  deep <- which(dept_tbl$row_kind == "depth" &
                  dept_tbl$level == "deep_incisional")
  expect_true(is.na(ref_tbl$design_effect[ref_tbl$row_kind == "depth" &
                                          ref_tbl$level == "deep_incisional"]))
  expect_false(neoipcr:::withheld_is_withheld(
    ref$withheld, "ssi_rate_table", "",
    keys = c(row_kind = "depth", level = "deep_incisional",
             parent_group = NA_character_)))
  expect_equal(unname(dept_tbl$ci_upper[[deep]]), pin_one(deep)$upper,
               tolerance = 1e-6)
})

# A pool does form here: the abdominal and inguinal groups fall below the
# minimum together and gain a pooled row of their own that publishes a finite
# effect, while the overall row publishes a different one. A department row
# whose reference row went into that pool takes the pooled row's effect
# (§13.1.4 item 4), not the overall row's and not the independent-procedure 1.
test_that("a department row whose reference row went into a pool takes the pooled effect", {
  ref <- calculate_reference_data(make_pool_ds(), use_cache = FALSE)
  ref_tbl <- ref$ssi_rate_table
  de_pooled <- ref_tbl$design_effect[ref_tbl$row_kind == "pooled"]
  de_overall <- ref_tbl$design_effect[ref_tbl$row_kind == "overall"]
  # The premises: the abdominal group row went into the pool and stands blanked
  # in the withheld index, and the pooled and overall effects are distinct and
  # each finite above 1 — so the three candidate effects are all observable and
  # the assertion can tell the pooled one apart from the other two.
  expect_true(neoipcr:::withheld_is_withheld(
    ref$withheld, "ssi_rate_table", "",
    keys = c(row_kind = "group", level = "abdominal_surgery",
             parent_group = NA_character_)))
  expect_equal(sum(ref_tbl$row_kind == "pooled"), 1L)
  expect_true(grepl("abdominal_surgery",
                    ref_tbl$pooled_groups[ref_tbl$row_kind == "pooled"],
                    fixed = TRUE))
  expect_true(is.finite(de_pooled) && de_pooled > 1)
  expect_true(is.finite(de_overall) && de_overall > 1)
  expect_false(isTRUE(all.equal(de_pooled, de_overall)))

  with_ref <- calculate_department_data(make_ssi_one_patient_dept_ds(),
                                        use_cache = FALSE, ref = ref)
  dept_tbl <- with_ref$ssi_rate_table
  abd <- which(dept_tbl$row_kind == "group" &
                 dept_tbl$level == "abdominal_surgery")
  pin_at <- function(row, d) {
    neoipcr:::.gamma_rate_ci(dept_tbl$n_ssi[[row]] / d,
                             dept_tbl$n_procedures[[row]] / d, multiplier = 100)
  }
  expect_length(abd, 1L)
  # The abdominal group row takes the pooled row's effect — neither the overall
  # row's effect nor the independent-procedure 1 the ladder takes where no
  # effect stands.
  expect_equal(unname(dept_tbl$ci_upper[[abd]]), pin_at(abd, de_pooled)$upper,
               tolerance = 1e-6)
  expect_false(isTRUE(all.equal(unname(dept_tbl$ci_upper[[abd]]),
                                pin_at(abd, 1)$upper)))
  expect_false(isTRUE(all.equal(unname(dept_tbl$ci_upper[[abd]]),
                                pin_at(abd, de_overall)$upper)))
  # And so does its remainder beneath the member group: the group's counts, and
  # with them the remainder's, went into the pool (§13.1.4 item 4). No stratum
  # row can turn up beside a pooled member here: the fixture's procedures are
  # class-I wounds not closed primarily, which place in no risk stratum, so a
  # member group's figures below the group row stand in its remainder alone.
  rem <- which(dept_tbl$row_kind == "remainder" &
                 dept_tbl$parent_group == "abdominal_surgery")
  rem_ref <- which(ref_tbl$row_kind == "remainder" &
                     ref_tbl$parent_group == "abdominal_surgery")
  expect_length(rem, 1L)
  expect_length(rem_ref, 1L)
  expect_true(is.na(ref_tbl$design_effect[[rem_ref]]))
  expect_true(neoipcr:::withheld_is_withheld(
    ref$withheld, "ssi_rate_table", "",
    keys = c(row_kind = "remainder", level = ref_tbl$level[[rem_ref]],
             parent_group = "abdominal_surgery")))
  expect_equal(unname(dept_tbl$ci_upper[[rem]]), pin_at(rem, de_pooled)$upper,
               tolerance = 1e-6)
  expect_false(isTRUE(all.equal(unname(dept_tbl$ci_upper[[rem]]),
                                pin_at(rem, de_overall)$upper)))
})

test_that("the department cache key does not answer for a reference that withheld other rows", {
  # Two references can publish the same stored effects while the §13.10.4
  # control withheld different rows, and the interval a department row then
  # takes differs: the withheld row walks to its fallback while an open row the
  # reference could not estimate stays at 1. The third reference below differs
  # from the first only in which groups the pooled row names. The pair and the
  # third are forced here — real §13.10.4 runs couple a table's effects, its
  # pool, and its withheld cells; what is pinned is that the cache key, not the
  # table, separates them. The build is cached on the department dataset, so
  # its key must carry the withheld coordinates and the pool members.
  ref <- calculate_reference_data(make_pool_ds(), use_cache = FALSE)
  ref_b <- ref
  ref_b$withheld <- ref$withheld[ref$withheld$table != "ssi_rate_table", ]
  expect_identical(ref_b$ssi_rate_table, ref$ssi_rate_table,
                   label = "the two references' published rate tables")

  dept <- make_ssi_one_patient_dept_ds()
  a <- calculate_department_data(dept, use_cache = TRUE, ref = ref)
  b <- calculate_department_data(dept, use_cache = TRUE, ref = ref_b)
  abd_a <- which(a$ssi_rate_table$row_kind == "group" &
                  a$ssi_rate_table$level == "abdominal_surgery")
  abd_b <- which(b$ssi_rate_table$row_kind == "group" &
                  b$ssi_rate_table$level == "abdominal_surgery")
  expect_length(abd_a, 1L)
  expect_length(abd_b, 1L)
  # The published tables are identical, yet the interval differs: in `ref` the
  # abdominal row is withheld and the department row takes its fallback, while
  # in `ref_b` the same published `NA` is a row nothing withheld and the
  # not-estimable rule keeps at 1. Both builds share the one department's one
  # cache store, so the second answers from the first's cached table unless the
  # key carries the withheld coordinates apart.
  expect_false(isTRUE(all.equal(unname(a$ssi_rate_table$ci_upper[[abd_a]]),
                                unname(b$ssi_rate_table$ci_upper[[abd_b]]))))
  # The pool members likewise: `ref_c` publishes the same effects, but its
  # pooled row names only the inguinal group, so the withheld abdominal row
  # stands outside the pool and walks to the overall effect — a different
  # interval again, which no build of this department may answer from cache.
  ref_c <- ref
  pooled_c <- which(ref_c$ssi_rate_table$row_kind == "pooled")
  expect_length(pooled_c, 1L)
  ref_c$ssi_rate_table$pooled_groups[[pooled_c]] <-
    "inguinal_umbilical_hernia_repair"
  tbl_c <- calculate_department_data(dept, use_cache = TRUE,
                                     ref = ref_c)$ssi_rate_table
  abd_c <- which(tbl_c$row_kind == "group" &
                   tbl_c$level == "abdominal_surgery")
  expect_length(abd_c, 1L)
  expect_false(isTRUE(all.equal(unname(a$ssi_rate_table$ci_upper[[abd_a]]),
                                unname(tbl_c$ci_upper[[abd_c]]))))
})

test_that("a reference dataset whose stored withheld index is malformed is refused", {
  # The department build reads the stored index to tell a withheld reference
  # row from a row never estimated; an index that is not the one the package
  # writes must be refused as for every other reader, not read as no
  # withholdings at all.
  ref <- calculate_reference_data(make_pool_ds(), use_cache = FALSE)
  ref$withheld <- data.frame(cell = "x")
  expect_error(
    calculate_department_data(make_ssi_one_patient_dept_ds(),
                              use_cache = FALSE, ref = ref),
    class = "neoipcr_malformed_withheld_index")
})

test_that("a reference dataset whose withheld slot carries marks in a foreign shape is refused", {
  # Only a slot holding nothing at all reads as none withheld; a non-empty
  # slot the package does not write could carry marks, and reading it as an
  # empty index would drop them and let a withheld reference row fall back to
  # the independent-procedure 1. The gate that guards every other reader of
  # the index refuses it, here as well.
  ref <- calculate_reference_data(make_pool_ds(), use_cache = FALSE)
  ref$withheld <- list(table = "ssi_rate_table", cell = "SSI")
  expect_error(
    calculate_department_data(make_ssi_one_patient_dept_ds(),
                              use_cache = FALSE, ref = ref),
    class = "neoipcr_malformed_withheld_index")
})

test_that("a stored withheld index of no marks in another shape reads as none withheld", {
  # A slot holding no marks at all is an index that withholds nothing, whether
  # it is the empty frame the package writes or an empty shape another writer
  # stored — the frame only exists once a mark was added. The abdominal row
  # then stands blanked in the published table yet withheld by no one, and the
  # not-estimated rule keeps it at the 1 fallback.
  ref <- calculate_reference_data(make_pool_ds(), use_cache = FALSE)
  expect_true(nrow(ref$withheld) > 0L)
  ref$withheld <- list()
  tbl <- calculate_department_data(make_ssi_one_patient_dept_ds(),
                                   use_cache = FALSE, ref = ref)$ssi_rate_table
  abd <- which(tbl$row_kind == "group" & tbl$level == "abdominal_surgery")
  expect_length(abd, 1L)
  expect_equal(unname(tbl$ci_upper[[abd]]),
               unname(neoipcr:::.gamma_rate_ci(
                 tbl$n_ssi[[abd]], tbl$n_procedures[[abd]],
                 multiplier = 100)$upper),
               tolerance = 1e-6)
})

test_that("a reference dataset stored without the pooled groups column builds as a table with no pool", {
  # A reference dataset calculated between the ladder's stored design effect
  # and the pooled rows has no `pooled_groups` column; such a table holds no
  # pool, so the build and the resolver read the absent column as no pool.
  # The real fixture pools the abdominal group and publishes a pooled effect
  # apart from the overall one: with the column gone the department's
  # withheld abdominal row stands outside any pool and walks to the overall
  # effect — neither the pooled effect the column would name nor the 1.
  ref <- calculate_reference_data(make_pool_ds(), use_cache = FALSE)
  ref_tbl <- ref$ssi_rate_table
  de_pooled <- ref_tbl$design_effect[ref_tbl$row_kind == "pooled"]
  de_overall <- ref_tbl$design_effect[ref_tbl$row_kind == "overall"]
  expect_true("pooled_groups" %in% names(ref_tbl))
  expect_true(is.finite(de_pooled) && de_pooled > 1)
  expect_true(is.finite(de_overall) && de_overall > 1)
  expect_false(isTRUE(all.equal(de_pooled, de_overall)))

  ref$ssi_rate_table$pooled_groups <- NULL
  tbl <- calculate_department_data(make_ssi_one_patient_dept_ds(),
                                   use_cache = FALSE, ref = ref)$ssi_rate_table
  abd <- which(tbl$row_kind == "group" & tbl$level == "abdominal_surgery")
  expect_length(abd, 1L)
  pin_at <- function(d)
    neoipcr:::.gamma_rate_ci(tbl$n_ssi[[abd]] / d,
                             tbl$n_procedures[[abd]] / d, multiplier = 100)
  expect_equal(unname(tbl$ci_upper[[abd]]), pin_at(de_overall)$upper,
               tolerance = 1e-6)
  expect_false(isTRUE(all.equal(unname(tbl$ci_upper[[abd]]),
                                pin_at(de_pooled)$upper)))
  expect_false(isTRUE(all.equal(unname(tbl$ci_upper[[abd]]),
                                pin_at(1)$upper)))
})

test_that("a part-level mark on the reference row's design_effect withholds the effect", {
  # A `withhold_cells()` mark naming the stored effect says the same about that
  # figure as the §13.10.4 control's whole-row mark: the row has no published
  # effect, and the department row takes the fallback. The fixture's
  # deep-incisional row is the one the reference never estimated without
  # withholding it — where nothing withheld it the not-estimated rule keeps
  # the department row at the 1 (pinned in the test above), so a mark on the
  # effect must move it to the standing overall effect.
  ref <- calculate_reference_data(make_ssi_withheld_ref_ds(),
                                  use_cache = FALSE)
  ref_tbl <- ref$ssi_rate_table
  de_overall <- ref_tbl$design_effect[ref_tbl$row_kind == "overall"]
  deep_key <- c(row_kind = "depth", level = "deep_incisional",
                parent_group = NA_character_)
  expect_true(is.na(ref_tbl$design_effect[ref_tbl$row_kind == "depth" &
                                            ref_tbl$level == "deep_incisional"]))
  expect_false(neoipcr:::withheld_is_withheld(ref$withheld, "ssi_rate_table",
                                              "design_effect", keys = deep_key))

  ref <- withhold_cells(ref, "ssi_rate_table", part = "design_effect",
                        keys = deep_key)
  expect_true(neoipcr:::withheld_is_withheld(ref$withheld, "ssi_rate_table",
                                             "design_effect", keys = deep_key))
  # The mark reaches the effect, not the row: the whole-row query stays false.
  expect_false(neoipcr:::withheld_is_withheld(ref$withheld, "ssi_rate_table",
                                              "", keys = deep_key))

  tbl <- calculate_department_data(make_ssi_one_patient_dept_ds(),
                                   use_cache = FALSE, ref = ref)$ssi_rate_table
  deep <- which(tbl$row_kind == "depth" & tbl$level == "deep_incisional")
  expect_length(deep, 1L)
  pin_at <- function(d)
    neoipcr:::.gamma_rate_ci(tbl$n_ssi[[deep]] / d,
                             tbl$n_procedures[[deep]] / d, multiplier = 100)
  expect_equal(unname(tbl$ci_upper[[deep]]), pin_at(de_overall)$upper,
               tolerance = 1e-6)
  expect_false(isTRUE(all.equal(unname(tbl$ci_upper[[deep]]),
                                pin_at(1)$upper)))
})
