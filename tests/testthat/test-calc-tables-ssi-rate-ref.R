# The reference edition of the SSI rate table: the dataset edition's rows, with
# each pooled figure intervalled on effective counts that carry the clustering
# in the departments (API design §13.1.4 item 2) and the patient-clustering
# design effect a department's own figure takes as its fallback added as
# `design_effect` (item 4), which stores none where none can be estimated.
# These tests pin the reference edition: the no-interval cases of item 2, the
# stored design effect of item 4, the overall row's quartiles over the
# departments, the cache keys naming both versions, and the read of a computed
# reference dataset back through its stored slot.

test_that("get_ref_ssi_rate_table returns the dataset rows plus design_effect and the overall quartiles", {
  # Sixteen procedures of one patient over three departments and their three
  # SSIs: the rows with procedures meet the minimum and pass the department
  # test (§13.10.4), so the table prints.
  ds <- make_test_ds(
    patients = make_test_patients(1),
    enrollments = make_test_enrollments(
      3, patient_keys = rep(1L, 3L), department_key = c(1L, 2L, 3L)),
    events = make_test_events(
      n = 19, enrollment_keys = rep(c(1L, 2L, 3L), length.out = 19L),
      patient_keys = rep(1L, 19),
      event_type_keys = c(rep("pro", 16), rep("ssi", 3)),
      occurredAt = as.Date("2024-01-01") + c(0:15, rep(10L, 3)),
      enrollment_department_key = rep(c(1L, 2L, 3L), length.out = 19L)),
    surgeryData = make_test_surgery_data(
      1:16, main_procedure_code = rep("PAK.FC.AA", 16L)),
    ssiData = make_test_ssi_data(
      17:19, infection_type = attrib_ssi_type(c("1", "1", "1")),
      infection_present = rep(FALSE, 3L)))

  dataset <- get_ssi_rate_table(ds)
  reference <- get_ref_ssi_rate_table(ds)

  # Same rows as the dataset edition: the keys line up row for row. Only the
  # class attribute is ignored, because the two tables carry different class
  # stacks (the reference edition's `_ref` on top); every other attribute, the
  # values, and the column names still compare, and the class itself is pinned
  # by the class test below.
  expect_equal(
    reference[c("row_kind", "level", "parent_group")],
    dataset[c("row_kind", "level", "parent_group")],
    ignore_attr = "class")
  # Every count and pooled figure is the dataset edition's, unchanged. The
  # two editions differ in how they interval a shared figure and in the flag
  # that tests its effective count: the reference edition pools it over the
  # departments (§13.1.4 item 2), the dataset edition clusters its patients
  # (item 4), so the intervals and the flag are not compared here and are
  # pinned by their own tests below. The wired columns of §13.1.2 back that
  # flag and ride the edition's own design effect — the no-interval marker
  # and its reason, which a reference row alone carries, and the
  # few-patients flag and contributing-patient count that belong to a
  # department's own figure alone — so they stand out of the parity too, as do
  # the effective count and the degrees of freedom, which the reference does
  # not store (§13.1.4 item 2).
  unstored <- c("effective_value", "ci_df")
  shared <- setdiff(names(dataset), c(
    "ci_lower", "ci_upper", "sparse_data", unstored, "no_interval",
    "few_departments", "df_low", "few_patients", "n_contributing_patients"))
  expect_equal(reference[shared], dataset[shared], ignore_attr = "class")
  # The pooled interval follows the edition's method: the dataset edition,
  # whose clusters are the patients, prints its interval on the fallback of a
  # design effect of 1 (§13.1.4 item 4). The three departments pass the
  # department test of the minimum cell (§13.10.4), so the reference row
  # prints its rate, but they are fewer than the 5 an interval needs, which
  # the row says (item 2).
  overall <- dataset$row_kind == "overall"
  expect_true(is.finite(unname(dataset$ci_upper[overall])))
  expect_true(is.finite(unname(reference$pooled[overall])))
  expect_true(is.na(reference$ci_upper[overall]))
  expect_true(reference$no_interval[overall])
  expect_true(reference$few_departments[overall])
  # The reference edition adds the design effects, then the overall row's
  # quartiles, and last the pooled row's member names, after the dataset
  # edition's columns, which stay first and in order. The quartile block
  # carries the order-statistic intervals with their per-side open flags, the
  # zero note, and the department counts (§13.1.2), not the closed intervals
  # alone. Three departments reach
  # the five-procedure minimum, but fewer than 15 enter, so the overall row
  # shows no quartile — and still counts the three that enter.
  expect_identical(
    names(reference),
    c(setdiff(names(dataset), unstored),
      "design_effect", "q1", "q2", "q3",
      "q1_ci_lower", "q1_ci_upper", "q2_ci_lower", "q2_ci_upper",
      "q3_ci_lower", "q3_ci_upper",
      "q1_ci_lower_open", "q1_ci_upper_open",
      "q2_ci_lower_open", "q2_ci_upper_open",
      "q3_ci_lower_open", "q3_ci_upper_open",
      "q1_zero_note", "zero_departments", "entering_departments",
      "quartile_departments",
      "pooled_groups"))
  overall_only <- reference$row_kind == "overall"
  expect_identical(reference$quartile_departments[overall_only], 3L)
  expect_type(reference$design_effect, "double")
  # The overall row holds procedures, but its one patient is its only cluster:
  # no variance stands to estimate, and item 4 stores none in the column — the
  # fallback is what a department's own figure silently takes, not a number the
  # reference prints where nothing was estimated.
  overall <- reference$row_kind == "overall"
  expect_true(is.na(unname(reference$design_effect[overall])))
})

test_that("the reference pooled interval rests on the departments as its clusters", {
  # §13.1.4 item 2: a reference dataset's pooled figure takes its interval on
  # effective counts that divide both the events and the denominator by the CR2
  # design effect of their clustering in the departments, as the surgery
  # table's reference edition does. The fixture: nine patients in five
  # departments, three procedures each, and 14 SSIs, 7 of them on department 1's
  # two patients and the others on one patient of each other department; three
  # more departments of one patient with 25 procedures and no SSI bring the row
  # to the 8 departments and 100 procedures that an interval needs.
  dept_pats <- c(2, 1, 2, 2, 2, 1, 1, 1)
  departments <- rep(seq_along(dept_pats), times = dept_pats)
  pro_patient <- rep(seq_along(departments), times = c(rep(3L, 9L), rep(25L, 3L)))
  pro_keys <- seq_along(pro_patient)
  ssi_keys <- seq(max(pro_keys) + 1L, length.out = 14L)
  ssi_patient <- rep(c(1L, 2L, 3L, 4L, 6L, 8L), times = c(4L, 3L, 1L, 2L, 2L, 2L))
  ds <- make_test_ds(
    patients = make_test_patients(12),
    enrollments = make_test_enrollments(12, department_key = departments),
    events = make_test_events(
      n = length(pro_keys) + length(ssi_keys),
      enrollment_keys = c(pro_patient, ssi_patient),
      patient_keys = c(pro_patient, ssi_patient),
      event_type_keys = c(rep("pro", length(pro_keys)),
                          rep("ssi", length(ssi_keys))),
      occurredAt = as.Date("2024-01-01") +
        c(rep(0L, length(pro_keys)), rep(10L, length(ssi_keys))),
      enrollment_department_key = departments[c(pro_patient, ssi_patient)]),
    surgeryData = make_test_surgery_data(
      pro_keys, main_procedure_code = rep("PAK.FC.AA", length(pro_keys))),
    ssiData = make_test_ssi_data(
      ssi_keys, infection_type = attrib_ssi_type(rep("1", 14L)),
      infection_present = rep(FALSE, 14L)))

  dataset <- get_ssi_rate_table(ds, use_cache = FALSE)
  reference <- get_ref_ssi_rate_table(ds, use_cache = FALSE)
  overall <- dataset$row_kind == "overall"
  expect_identical(unname(reference$n_ssi[overall]), 14L)

  # The department counts the interval rests on: 7 SSIs over 6 procedures in
  # department 1, 1, 2, 2, and 2 over the 3, 6, 6, and 6 procedures of the
  # next four, and none over the 25 of each other. The reference stores the
  # limits of this sparse row at 1 decimal below 10 and in whole tens above 100,
  # rounded outwards.
  de <- neoipcr:::.design_effect(c(7, 1, 2, 2, 2, 0, 0, 0),
                                 c(6, 3, 6, 6, 6, 25, 25, 25),
                                 family = "poisson")
  expect_identical(de$status, "ok")
  g <- neoipcr:::.pooled_limits(14, 102, de$effect, "poisson", multiplier = 100)
  expect_lt(g$lower, 10)
  expect_gt(g$upper, 100)
  expect_equal(unname(reference$ci_lower[overall]), floor(g$lower * 10) / 10)
  expect_equal(unname(reference$ci_upper[overall]), ceiling(g$upper / 10) * 10)

  # The design effect the table stores is not the one its own interval rests
  # on: it is the patient-clustering effect a department's own figure takes as
  # its fallback (§13.1.4 item 4), here the twelve patients' effect over the
  # row's procedures, stored up to the next 1 decimal.
  de_patients <- neoipcr:::.design_effect(
    c(4, 3, 1, 2, 0, 2, 0, 2, 0, 0, 0, 0), c(rep(3, 9), rep(25, 3)),
    family = "poisson")
  expect_identical(de_patients$status, "ok")
  stored <- unname(reference$design_effect[overall])
  expect_equal(stored * 10, ceiling(de_patients$effect * 10))
  expect_gt(stored, de_patients$effect)

  # The dataset edition keeps the patient method: the same counts intervalled
  # over the patients, which is a narrower interval than the departments'.
  expect_equal(unname(dataset$ci_lower[overall]),
               neoipcr:::.gamma_rate_ci(14 / de_patients$effect,
                                        102 / de_patients$effect,
                                        multiplier = 100)$lower)
  expect_lt(unname(reference$ci_lower[overall]),
            unname(dataset$ci_lower[overall]))
})

test_that("a reference pooled 0 prints no interval, where the dataset edition prints its upper limit", {
  # §13.1.4 item 2: a reference pooled figure with no interval prints none —
  # a pooled 0 leaves a design effect nothing can estimate. Both fixtures
  # spread 16 procedures over five departments, enough for an interval, and
  # reach the rule through the
  # events. The dataset edition's own method answers a 0 with its
  # upper limit (§13.1.3), which the reference does not print. Fixture 1
  # reaches zero through the follow-up window: its one SSI lies beyond every
  # follow-up window, so the rate counts no SSI over its 16 procedures.
  ds <- make_test_ds(
    patients = make_test_patients(1),
    enrollments = make_test_enrollments(
      5, patient_keys = rep(1L, 5L), department_key = 1:5),
    events = make_test_events(
      n = 17, enrollment_keys = rep(1:5, length.out = 17L),
      patient_keys = rep(1L, 17),
      event_type_keys = c(rep("pro", 16), "ssi"),
      occurredAt = as.Date("2024-01-01") + c(0:15, 200L),
      enrollment_department_key = rep(1:5, length.out = 17L)),
    surgeryData = make_test_surgery_data(
      1:16, main_procedure_code = rep("PAK.FC.AA", 16L)),
    ssiData = make_test_ssi_data(
      17L, infection_type = attrib_ssi_type("1"),
      infection_present = FALSE))

  dataset <- get_ssi_rate_table(ds, use_cache = FALSE)
  reference <- get_ref_ssi_rate_table(ds, use_cache = FALSE)
  overall <- dataset$row_kind == "overall"
  expect_identical(unname(dataset$n_ssi[overall]), 0L)
  expect_equal(unname(dataset$pooled[overall]), 0)
  # The dataset edition: the 0's upper limit over the sixteen procedures.
  g <- neoipcr:::.gamma_rate_ci(0, 16, multiplier = 100)
  expect_equal(unname(dataset$ci_upper[overall]), g$upper)
  expect_true(is.finite(unname(dataset$ci_upper[overall])))
  # The reference edition: no interval at all, and not for its few departments.
  expect_true(is.na(unname(reference$ci_lower[overall])))
  expect_true(is.na(unname(reference$ci_upper[overall])))
  expect_true(reference$no_interval[overall])
  expect_false(reference$few_departments[overall])
  # Item 4: a pooled 0 leaves no effect to estimate, and the reference stores
  # none — not the 1 the dataset edition's interval silently rests on.
  expect_true(is.na(unname(reference$design_effect[overall])))

  # Fixture 2 reaches zero outright: five departments hold the 16 procedures
  # between them, and no SSI stands anywhere.
  ds2 <- make_test_ds(
    patients = make_test_patients(5),
    enrollments = make_test_enrollments(5, department_key = 1:5),
    events = make_test_events(
      n = 16, enrollment_keys = rep(1:5, length.out = 16L),
      patient_keys = rep(1:5, length.out = 16L),
      event_type_keys = rep("pro", 16),
      occurredAt = as.Date("2024-01-01") + rep(0L, 16),
      enrollment_department_key = rep(1:5, length.out = 16L)),
    surgeryData = make_test_surgery_data(
      1:16, main_procedure_code = rep("PAK.FC.AA", 16L)))
  dataset2 <- get_ssi_rate_table(ds2, use_cache = FALSE)
  reference2 <- get_ref_ssi_rate_table(ds2, use_cache = FALSE)
  overall2 <- dataset2$row_kind == "overall"
  expect_identical(unname(reference2$n_ssi[overall2]), 0L)
  expect_true(is.na(unname(reference2$ci_lower[overall2])))
  expect_true(is.na(unname(reference2$ci_upper[overall2])))
  expect_true(is.na(unname(reference2$design_effect[overall2])))
  g2 <- neoipcr:::.gamma_rate_ci(0, 16, multiplier = 100)
  expect_equal(unname(dataset2$ci_upper[overall2]), g2$upper)
})

test_that("a reference row without an interval is flagged", {
  # §13.1.2: a figure with no interval is always flagged. Over five
  # departments a no-interval row is one of zero events, whose effective count
  # is 0: this fixture is one, 16 procedures and no SSI anywhere. Both editions
  # flag the row — the reference edition for printing no interval, the dataset
  # edition for its own count below the threshold.
  ds <- make_test_ds(
    patients = make_test_patients(5),
    enrollments = make_test_enrollments(5, department_key = 1:5),
    events = make_test_events(
      n = 16, enrollment_keys = rep(1:5, length.out = 16L),
      patient_keys = rep(1:5, length.out = 16L),
      event_type_keys = rep("pro", 16),
      occurredAt = as.Date("2024-01-01") + rep(0L, 16),
      enrollment_department_key = rep(1:5, length.out = 16L)),
    surgeryData = make_test_surgery_data(
      1:16, main_procedure_code = rep("PAK.FC.AA", 16L)))

  dataset <- get_ssi_rate_table(ds, use_cache = FALSE)
  reference <- get_ref_ssi_rate_table(ds, use_cache = FALSE)
  overall <- dataset$row_kind == "overall"
  expect_identical(unname(reference$n_ssi[overall]), 0L)
  expect_true(is.na(unname(reference$ci_lower[overall])))
  expect_true(unname(reference$sparse_data[overall]))
  expect_true(unname(dataset$sparse_data[overall]))
})

test_that("the reference flag tests the SSI count divided by the departmental effect", {
  # §13.1.2 tests the effective count, the count divided by the figure's own
  # design effect (§13.1.4): for the reference row that is the departmental
  # effect its interval rests on, not the patient effect it stores as the
  # department's fallback. Fixture: twenty patients, each with a first
  # procedure in department 1 followed by its SSI, and a second procedure in
  # department 2 after the SSI, plus 32 patients with two uninfected
  # procedures in departments 3 to 8, whose 6, 6, 4, 16, 16, and 16 procedures
  # bring the row to the 8 departments and 100 procedures an interval needs.
  # Between the patients no variance stands to estimate —
  # each infected patient carries one SSI over two procedures, the other 32
  # none over two — and their effect is barely widened, while between the
  # departments the twenty SSIs sit on one department's twenty procedures
  # against the others' 84, an effect large enough to bring the
  # effective count below 16.
  ds <- make_test_ds(
    patients = make_test_patients(52),
    enrollments = make_test_enrollments(52, department_key = rep(1L, 52)),
    events = make_test_events(
      n = 124,
      enrollment_keys = c(seq_len(20), seq_len(20), rep(21:52, each = 2L),
                          seq_len(20)),
      patient_keys = c(seq_len(20), seq_len(20), rep(21:52, each = 2L),
                       seq_len(20)),
      event_type_keys = c(rep("pro", 104), rep("ssi", 20)),
      occurredAt = as.Date("2024-01-01") +
        c(rep(0L, 20), rep(20L, 20), rep(0L, 64), rep(10L, 20)),
      enrollment_department_key = c(
        rep(1L, 20), rep(2L, 20),
        rep(3:8, c(6L, 6L, 4L, 16L, 16L, 16L)),
        rep(1L, 20))),
    surgeryData = make_test_surgery_data(
      1:104, main_procedure_code = rep("PAK.FC.AA", 104L)),
    ssiData = make_test_ssi_data(
      105:124, infection_type = attrib_ssi_type(rep("1", 20L)),
      infection_present = rep(FALSE, 20L)))

  dataset <- get_ssi_rate_table(ds, use_cache = FALSE)
  reference <- get_ref_ssi_rate_table(ds, use_cache = FALSE)
  overall <- dataset$row_kind == "overall"
  expect_identical(unname(reference$n_ssi[overall]), 20L)

  de <- neoipcr:::.design_effect(c(20, rep(0, 7)),
                                 c(20, 20, 6, 6, 4, 16, 16, 16),
                                 family = "poisson")
  expect_identical(de$status, "ok")
  expect_gt(de$effect, 20 / 16)
  g <- neoipcr:::.pooled_limits(20, 104, de$effect, "poisson", multiplier = 100)
  # The upper limit of this sparse row passes 100 and stands in whole tens.
  expect_gt(g$upper, 100)
  expect_equal(unname(reference$ci_lower[overall]), floor(g$lower * 10) / 10)
  expect_equal(unname(reference$ci_upper[overall]), ceiling(g$upper / 10) * 10)
  expect_true(unname(reference$sparse_data[overall]))
  expect_false(unname(dataset$sparse_data[overall]))
})

test_that("an SSI seen in another department than its procedure's joins the procedure's cluster", {
  # §13.10.1 places the SSI in the cell of the stay holding the procedure it is
  # attributed to, so a readmission to another department within the follow-up
  # window does not move it: the reference grid counts the SSI in its
  # attributed procedure's department. Fixture: patient 1 with thirty procedures
  # in department 1 and an SSI ten days later on a readmission in department 2
  # — the SSI event stands on that stay's own enrolment, as the import places
  # it; patients 2 to 8 with ten procedures each in departments 2 to 8, so
  # that 8 departments and 100 procedures carry the row's interval. The right
  # grid is one SSI over department 1's thirty procedures against the others'
  # ten each; the SSI's own stay would give one over department 2's ten
  # instead — a different design effect, as the self-check below shows.
  ds <- make_test_ds(
    patients = make_test_patients(8),
    enrollments = make_test_enrollments(
      9, patient_keys = c(1L, 1:8), department_key = c(1L, 2L, 2:8)),
    events = make_test_events(
      n = 101, enrollment_keys = c(rep(1L, 30), rep(3:9, each = 10L), 2L),
      patient_keys = c(rep(1L, 30), rep(2:8, each = 10L), 1L),
      event_type_keys = c(rep("pro", 100), "ssi"),
      occurredAt = as.Date("2024-01-01") +
        c(rep(0:9, each = 3L), rep(0L, 70), 10L),
      enrollment_department_key = c(rep(1L, 30), rep(2:8, each = 10L), 2L)),
    surgeryData = make_test_surgery_data(
      1:100, main_procedure_code = rep("PAK.FC.AA", 100L)),
    ssiData = make_test_ssi_data(
      101L, infection_type = attrib_ssi_type("1"), infection_present = FALSE))

  reference <- get_ref_ssi_rate_table(ds, use_cache = FALSE)
  overall <- reference$row_kind == "overall"
  expect_identical(unname(reference$n_ssi[overall]), 1L)
  expect_identical(unname(reference$n_procedures[overall]), 100L)

  de <- neoipcr:::.design_effect(c(1, rep(0, 7)), c(30, rep(10, 7)),
                                 family = "poisson")
  expect_identical(de$status, "ok")
  g <- neoipcr:::.pooled_limits(1, 100, de$effect, "poisson", multiplier = 100)
  # 10.44 in a sparse row.
  expect_equal(unname(reference$ci_upper[overall]), ceiling(g$upper))

  # The fixture distinguishes the two clusterings: the SSI over department 2's
  # ten procedures against department 1's thirty and the others' ten leaves
  # another upper limit at the precision the reference stores, so the
  # assertion above is not one of two readings the estimate cannot tell.
  de_stay <- neoipcr:::.design_effect(c(0, 1, rep(0, 6)), c(30, rep(10, 7)),
                                      family = "poisson")
  expect_identical(de_stay$status, "ok")
  g_stay <- neoipcr:::.pooled_limits(1, 100, de_stay$effect, "poisson",
                                     multiplier = 100)
  expect_false(ceiling(g$upper) == ceiling(g_stay$upper))
})

test_that("calculate_reference_data carries the ssi_rate_table slot", {
  ref <- calculate_reference_data(make_calc_test_ds(), use_cache = FALSE)
  expect_true("ssi_rate_table" %in% names(ref))
  expect_true("design_effect" %in% names(ref$ssi_rate_table))
  expect_type(ref$ssi_rate_table$design_effect, "double")
})

test_that("the reference design effect stores none wherever nothing stands to estimate", {
  # 16 procedures over five departments pass the minimum cell's department
  # test (§13.10.4), so the rows below stand and print, and hold departments
  # enough for an effect to be stored.
  ds <- make_test_ds(
    patients = make_test_patients(1),
    enrollments = make_test_enrollments(
      5, patient_keys = rep(1L, 5L), department_key = 1:5),
    events = make_test_events(
      n = 19, enrollment_keys = rep(1:5, length.out = 19L),
      patient_keys = rep(1L, 19),
      event_type_keys = c(rep("pro", 16), rep("ssi", 3)),
      occurredAt = as.Date("2024-01-01") + c(0:15, rep(10L, 3)),
      enrollment_department_key = rep(1:5, length.out = 19L)),
    surgeryData = make_test_surgery_data(
      1:16, main_procedure_code = rep("PAK.FC.AA", 16L)),
    ssiData = make_test_ssi_data(
      17:19, infection_type = attrib_ssi_type(c("1", "1", "1")),
      infection_present = rep(FALSE, 3L)))

  reference <- get_ref_ssi_rate_table(ds)
  # `pooled` is NA exactly where a row has no procedures, and every surgical
  # group stands in the table (§13.10.2); these procedures fill one group's code
  # alone, so groups without a procedure of theirs are present at zero — there
  # the design effect has nothing to rest on. The rows that hold procedures
  # carry this fixture's one patient: a lone cluster leaves no variance to
  # estimate, and item 4 stores none rather than the silent fallback the
  # interval alone may rest on. Where an effect does stand, the column holds
  # it — pinned by the department-cluster test.
  no_procedures <- is.na(reference$pooled)
  expect_gt(sum(no_procedures), 0L)
  expect_true(all(is.na(reference$design_effect)))
})

test_that("the reference accessor reads its slot from a calculated reference dataset", {
  ref <- calculate_reference_data(make_calc_test_ds(), use_cache = FALSE)
  stored <- ref$ssi_rate_table
  got <- get_ref_ssi_rate_table(ref)
  # A classed reference dataset is answered from its stored slot: the accessor
  # returns that table verbatim, its `design_effect` included, without recomputing.
  expect_true("design_effect" %in% names(got))
  expect_identical(got, stored)
})

test_that("the reference accessor refuses a calculated dataset that lacks its table", {
  # NEOIPC-PERMANENT(dataset-format): see `.abort_reference_table_not_stored()`. A
  # reference dataset written before the ssi_rate_table existed has no slot for
  # it, and holds nothing the accessor could compute the table from.
  ref <- calculate_reference_data(make_calc_test_ds(), use_cache = FALSE)
  ref$ssi_rate_table <- NULL
  cnd <- expect_error(
    get_ref_ssi_rate_table(ref),
    class = "neoipcr_table_not_in_dataset")
  expect_match(conditionMessage(cnd), "ssi_rate_table", fixed = TRUE)
  expect_match(conditionMessage(cnd), "did not compute this table", fixed = TRUE)
})

test_that("the reference accessors say that a class or range edition stores no such table", {
  # A class or range edition stores none of the tables its report leaves out
  # (§13.2), and recomputing from its raw dataset yields `NULL` again: a
  # dataset that is one must not be misdiagnosed as predating the table. The
  # refusal names the reason the slot is empty, and keeps its class.
  ref <- calculate_reference_data(
    make_calc_test_ds(),
    edition = list(birth_weight_from = 1000L, birth_weight_to = 1499L),
    use_cache = FALSE)
  expect_null(ref$ssi_rate_table)
  for (accessor in list(get_ref_ssi_rate_table,
                        get_antibiotic_utilization_table,
                        get_secondary_bsi_rate_table)) {
    cnd <- expect_error(accessor(ref),
                        class = "neoipcr_table_not_in_dataset")
    expect_match(conditionMessage(cnd), "class or range", fixed = TRUE)
  }
})

test_that("a department dataset carrying a range bound is not called a class or range edition", {
  # NEOIPC-PERMANENT(dataset-format): see `.abort_reference_table_not_stored()`. A
  # department dataset keeps that refusal's message, asserted below.
  # Only a reference dataset can be a class or range edition: the department
  # route runs no edition narrowing, so a bound a department import happens to
  # carry says nothing about why one of its tables is absent. A department
  # dataset missing a table predates it, and a recalculation from its raw
  # dataset would give the table — so it keeps the recalculation message, not
  # the edition message. The bound rides on the calculated dataset's own options,
  # where `.import_has_range_bound()` reads it.
  ds <- make_calc_test_ds()
  ds$metadata$dataset_options$birth_weight_from <- 1000L
  ds$metadata$dataset_options$birth_weight_to <- 1499L
  dept <- calculate_department_data(ds, use_cache = FALSE)
  dept$usage_density_rate_table <- NULL
  cnd <- expect_error(
    get_usage_density_rate_table(
      dept, use_cache = FALSE, include_quartiles = FALSE),
    class = "neoipcr_table_not_in_dataset")
  expect_match(conditionMessage(cnd), "did not compute this table",
               fixed = TRUE)
  expect_no_match(conditionMessage(cnd), "class or range", fixed = TRUE)
})

test_that("the SSI rate cache keys name the surgical tag and the rate-definitions version", {
  # The cached tables must retire when the SSI rate definitions bump, so the
  # version joins the surgical tag in the key of the table and of the numerator
  # cells it rebuilds from, beside the layout part every key takes
  # (`.cache_key()`). The keys are asserted whole: a key that
  # dropped the version must not pass a suffix match for one that carries it,
  # and these exact keys go red the moment either part is missing or rises. The
  # reference entry carries the builder's ".pair" shape mark, so its key names
  # the pair it stores.
  ds <- make_calc_test_ds()
  invisible(get_ssi_rate_table(ds, use_cache = TRUE))
  invisible(get_ref_ssi_rate_table(ds, use_cache = TRUE))
  keys <- grep("^ssi_rate_table|^ref_ssi_rate_table|^ssi_numerator_cells",
               ls(ds$.cache), value = TRUE)
  versions <- paste0(".v", neoipcr:::.surgical_definitions_version(), ".",
                     neoipcr:::rate_definition_versions[["ssi_rate_table"]])
  expected <- neoipcr:::.cache_key(ds, paste0(
    c("ssi_rate_table", "ssi_numerator_cells", "ref_ssi_rate_table.pair"),
    versions))
  expect_identical(sort(keys), sort(expected))

  # A department's table made with a reference is a third edition, whose key
  # names the reference after the versions.
  own <- make_ssi_department_ds()
  ref <- calculate_reference_data(make_ssi_network_ds(), use_cache = FALSE)
  invisible(calculate_department_data(own, use_cache = TRUE, ref = ref))
  key <- grep("^ssi_rate_table\\.dept", ls(own$.cache), value = TRUE)
  expect_length(key, 1L)
  expect_true(startsWith(key, paste0("ssi_rate_table.dept", versions, ".")))
})

test_that("a second get_ref_ssi_rate_table call is served from the dataset's cache", {
  # The public accessor caches no table of its own: reuse across calls comes
  # from the pair builder, which stores the assembled pair on the dataset and
  # answers a later call from that entry. A served call hands back the very
  # table stored there, so the second call computes nothing afresh. The check is
  # on object identity, not value: a rebuilt table is equal to the cached one, so
  # only the shared address tells a cache hit from a recomputation. Dropping the
  # pair builder's cache call makes the second call build a fresh pair and hand
  # back a new table, which turns this red.
  ds <- make_calc_test_ds()
  first <- get_ref_ssi_rate_table(ds, use_cache = TRUE)
  second <- get_ref_ssi_rate_table(ds, use_cache = TRUE)
  expect_true(rlang::is_reference(first, second))
})

test_that("a table cached under an earlier version of its definitions answers nothing", {
  # A raw dataset outlives the build that filled its cache, and version 1 of the
  # SSI rate table's definitions had no quartile block. An entry under that
  # version, planted here in the shape the pair builder reads, must not answer,
  # so the accessor returns the table with the block.
  ds <- make_calc_test_ds()
  full <- get_ref_ssi_rate_table(ds, use_cache = FALSE)
  stale <- full[, setdiff(names(full), c(
    "q1", "q2", "q3", "q1_ci_lower", "q1_ci_upper", "q2_ci_lower",
    "q2_ci_upper", "q3_ci_lower", "q3_ci_upper", "quartile_departments"))]
  ds$.cache[[neoipcr:::.cache_key(ds, paste0(
    "ref_ssi_rate_table.pair.v", neoipcr:::.surgical_definitions_version(),
    ".1"))]] <- list(table = stale, withheld = NULL)
  returned <- get_ref_ssi_rate_table(ds, use_cache = TRUE)
  expect_false(identical(returned, stale))
  expect_true(all(c("q1", "quartile_departments") %in% names(returned)))
  expect_identical(returned, full)
})

test_that("the SSI rate editions carry their classes: ref stacked on the base", {
  # The reference edition is its own table: it stacks neoipcr_tbl_ssi_ref on the
  # base class, so a consumer can select it alone while every reader of the base
  # class still sees it, the way the usage density rate does. The dataset
  # edition keeps the base class alone: the stack belongs to the reference
  # edition, never to the dataset table.
  ds <- make_test_ds(
    patients = make_test_patients(1),
    enrollments = make_test_enrollments(1),
    events = make_test_events(
      n = 6, enrollment_keys = rep(1L, 6), patient_keys = rep(1L, 6),
      event_type_keys = c("pro", "pro", "pro", "ssi", "ssi", "ssi"),
      occurredAt = as.Date("2024-01-01") + c(0L, 1L, 2L, 10L, 10L, 10L),
      enrollment_department_key = rep(1L, 6)),
    surgeryData = make_test_surgery_data(
      1:3, main_procedure_code = rep("PAK.FC.AA", 3L)),
    ssiData = make_test_ssi_data(
      4:6, infection_type = attrib_ssi_type(c("1", "1", "1")),
      infection_present = rep(FALSE, 3L)))

  dataset <- get_ssi_rate_table(ds)
  expect_true("neoipcr_tbl_ssi" %in% class(dataset))
  expect_false("neoipcr_tbl_ssi_ref" %in% class(dataset))

  reference <- get_ref_ssi_rate_table(ds)
  expect_true("neoipcr_tbl_ssi" %in% class(reference))
  expect_true("neoipcr_tbl_ssi_ref" %in% class(reference))
  # `_ref` stands first, as every stacked table class does: a test on the
  # edition's own class has to match before the base's.
  expect_lt(which(class(reference) == "neoipcr_tbl_ssi_ref"),
            which(class(reference) == "neoipcr_tbl_ssi"))

  # A calculated reference dataset is answered from its stored slot, and that
  # table carries the stack too: the slot stores the edition's table itself.
  ref <- calculate_reference_data(make_calc_test_ds(), use_cache = FALSE)
  stored <- get_ref_ssi_rate_table(ref)
  expect_true("neoipcr_tbl_ssi_ref" %in% class(stored))
})

test_that("the reference edition carries the wired figure columns of its own rows", {
  # §13.1.2 on the pooled side: the flags test the row's own clustering in the
  # departments, the effect its interval rests on (§13.1.4 item 2), never the
  # stored patient effect, whose effective count and degrees of freedom the
  # reference does not store. The
  # few-patients flag and the contributing-patient count belong to a
  # department's own figure alone: FALSE and `NA` here, as in every other
  # reference table. The fixture is the department fixture above: nine
  # patients of three procedures each in five departments, three departments
  # of one patient with 25 each, ten SSIs on department 1's two patients.
  dept_pats <- c(2, 1, 2, 2, 2, 1, 1, 1)
  departments <- rep(seq_along(dept_pats), times = dept_pats)
  pro_patient <- rep(seq_along(departments), times = c(rep(3L, 9L), rep(25L, 3L)))
  pro_keys <- seq_along(pro_patient)
  ssi_keys <- seq(max(pro_keys) + 1L, length.out = 10L)
  ssi_patient <- rep(c(1L, 2L), each = 5L)
  ds <- make_test_ds(
    patients = make_test_patients(12),
    enrollments = make_test_enrollments(12, department_key = departments),
    events = make_test_events(
      n = length(pro_keys) + length(ssi_keys),
      enrollment_keys = c(pro_patient, ssi_patient),
      patient_keys = c(pro_patient, ssi_patient),
      event_type_keys = c(rep("pro", length(pro_keys)),
                          rep("ssi", length(ssi_keys))),
      occurredAt = as.Date("2024-01-01") +
        c(rep(0L, length(pro_keys)), rep(10L, length(ssi_keys))),
      enrollment_department_key = c(departments[pro_patient],
                                    rep(1L, length(ssi_keys)))),
    surgeryData = make_test_surgery_data(
      pro_keys, main_procedure_code = rep("PAK.FC.AA", length(pro_keys))),
    ssiData = make_test_ssi_data(
      ssi_keys, infection_type = attrib_ssi_type(rep("1", 10L)),
      infection_present = rep(FALSE, 10L)))

  reference <- get_ref_ssi_rate_table(ds, use_cache = FALSE)
  expect_true(all(c("no_interval", "few_departments", "sparse_data", "df_low",
                    "few_patients", "n_contributing_patients") %in%
                    names(reference)))
  expect_false(any(c("effective_value", "ci_df") %in% names(reference)))
  overall <- reference$row_kind == "overall"
  de <- neoipcr:::.design_effect(c(10, rep(0, 7)),
                                 c(6, 3, 6, 6, 6, 25, 25, 25),
                                 family = "poisson")
  expect_identical(de$status, "ok")
  # The fixture's degrees of freedom stand below the eight the flag tests,
  # the fact that makes the df_low expectation below discriminating.
  expect_lt(round(de$df, 6), 8)
  expect_false(unname(reference$no_interval[overall]))
  expect_false(unname(reference$few_departments[overall]))
  expect_true(unname(reference$sparse_data[overall]))
  expect_true(unname(reference$df_low[overall]))
  expect_false(unname(reference$few_patients[overall]))
  expect_identical(unname(reference$n_contributing_patients[overall]),
                   NA_integer_)
})

test_that("the no-interval rows print where they stand, and a thin row stands suppressed", {
  # §13.10.4's minimum cell leaves no printed reference row on fewer than 16
  # procedures, so the overall row of this fixture, 1 in each of three
  # departments, stands suppressed: every column but those that name the
  # row is missing, the flags, open sides, and department counts of its
  # quartiles included.
  # The rows without any procedure - §13.1.2's always-flagged zero rows, which
  # divide nothing - say the no-interval state in their own columns:
  # no interval, flagged sparse (§13.1.2), and on the reference side no
  # few-departments flag, which speaks of a figure, no few-patients flag, no
  # low-degrees flag, and no contributing-patient count.
  ds <- make_test_ds(
    patients = make_test_patients(3, department_key = 1:3),
    enrollments = make_test_enrollments(3, department_key = 1:3),
    events = make_test_events(
      n = 6, enrollment_keys = rep(1:3, 2), patient_keys = rep(1:3, 2),
      event_type_keys = c("pro", "pro", "pro", "ssi", "ssi", "ssi"),
      occurredAt = as.Date("2024-01-01") + c(0L, 1L, 2L, 10L, 10L, 10L),
      enrollment_department_key = rep(1:3, 2)),
    surgeryData = make_test_surgery_data(
      1:3, main_procedure_code = rep("PAK.FC.AA", 3L)),
    ssiData = make_test_ssi_data(
      4:6, infection_type = attrib_ssi_type(c("1", "1", "1")),
      infection_present = rep(FALSE, 3L)))

  reference <- get_ref_ssi_rate_table(ds, use_cache = FALSE)
  overall <- reference$row_kind == "overall"
  # The accessor on the raw dataset leaves the row as the stored reference
  # dataset does.
  identity <- c("row_kind", "level", "parent_group", "row_id")
  stored <- calculate_reference_data(ds, use_cache = FALSE)$ssi_rate_table
  for (tbl in list(reference, stored)) {
    row <- tbl[tbl$row_kind == "overall", setdiff(names(tbl), identity)]
    left <- names(row)[!vapply(row, is.na, logical(1))]
    expect_equal(left, character())
  }
  empty <- !is.na(reference$n_procedures) & reference$n_procedures == 0L
  expect_gt(sum(empty), 0L)
  expect_true(all(reference$no_interval[empty]))
  expect_false(any(reference$few_departments[empty]))
  expect_true(all(reference$sparse_data[empty]))
  expect_false(any(reference$df_low[empty]))
  expect_false(any(reference$few_patients[empty]))
  expect_true(all(is.na(reference$n_contributing_patients[empty])))
})

# A surgical reference fixture of eight departments of two patients each,
# three procedures and two SSIs per patient: the uniform department totals
# leave the pooled design effect the CR2 widening over eight departments
# alone, so the overall row's effective count — the 32 SSIs divided by it —
# stands above the default threshold of sixteen and below the forty these
# tests raise it to.
ssi_thr_ds <- function() {
  md <- read_test_metadata(
    dataset_options = dhis2_dataset_options(
      include_department = "full",
      include_country    = "full"))
  md$departments      <- make_test_metadata_departments(8)
  md$hospitals        <- make_test_metadata_hospitals(8)
  md$countries        <- make_test_metadata_countries(8)
  md$worldBankClasses <- make_test_metadata_wb_classes(8)
  md$eventTypes       <- make_test_metadata_event_types()
  md$dataset_options  <- dhis2_dataset_options(
    include_department = "full",
    include_country    = "full",
    include_patient    = "full",
    include_enrollment = "full",
    include_event      = "full")

  dep_of_stay <- rep(1:8, each = 2L)
  pro_keys <- 33L + seq_len(112L) - 1L
  ssi_keys <- 145L + seq_len(32L) - 1L
  make_test_ds(
    metadata = md,
    patients = make_test_patients(16, department_key = dep_of_stay),
    enrollments = make_test_enrollments(16, department_key = dep_of_stay,
                                        country_key = dep_of_stay),
    events = make_test_events(
      n = 176L,
      enrollment_keys = c(seq_len(16L), seq_len(16L),
                          rep(seq_len(16L), each = 7L),
                          rep(seq_len(16L), each = 2L)),
      patient_keys = c(seq_len(16L), seq_len(16L),
                       rep(seq_len(16L), each = 7L),
                       rep(seq_len(16L), each = 2L)),
      event_type_keys = c(rep("adm", 16L), rep("end", 16L),
                          rep("pro", 112L), rep("ssi", 32L)),
      occurredAt = as.Date("2024-01-01") +
        c(rep(0L, 16L), rep(20L, 16L), rep(4L, 112L), rep(9L, 32L)),
      enrollment_department_key = c(dep_of_stay, dep_of_stay,
                                    rep(dep_of_stay, each = 7L),
                                    rep(dep_of_stay, each = 2L))),
    admissionData = make_test_admission_data(seq_len(16L)),
    surveillanceEndData = make_test_surveillance_end_data(
      16L + seq_len(16L), patient_days = rep(20L, 16L)),
    surgeryData = make_test_surgery_data(
      pro_keys, main_procedure_code = rep("PAK.FC.AA", 112L)),
    ssiData = make_test_ssi_data(
      ssi_keys, infection_type = attrib_ssi_type(rep("1", 32L)),
      infection_present = rep(FALSE, 32L)))
}

test_that("a sparse-data threshold moves the reference SSI rate row's flag", {
  # The threshold is a `calculate_*_data()` argument the pipeline records in
  # the dataset's metadata and every figure of that dataset tests against;
  # the SSI rate's wired flag must read it, not a count baked into the
  # builder (§13.1.2). The uniform fixture leaves the effective count the
  # 32 SSIs over the widening effect of eight uniform departments: above
  # the default sixteen, below the raised forty, so the flag is the only
  # thing the argument can move.
  de <- neoipcr:::.design_effect(rep(4, 8), rep(14, 8), family = "poisson")
  expect_identical(de$status, "ok")
  eff <- 32 / de$effect
  expect_gte(eff, 16)
  expect_lt(eff, 40)

  default <- calculate_reference_data(ssi_thr_ds(), use_cache = FALSE)
  raised <- calculate_reference_data(
    ssi_thr_ds(), sparse_threshold = 40L, use_cache = FALSE)
  tbl_default <- default$ssi_rate_table
  tbl_raised <- raised$ssi_rate_table
  overall <- tbl_default$row_kind == "overall"
  expect_false(unname(tbl_default$sparse_data[overall]))
  expect_true(unname(tbl_raised$sparse_data[overall]))
})

test_that("get_ref_ssi_rate_table refuses an import below each tier its cells read, naming it", {
  # The reference edition computes through the same cells as the dataset edition
  # and reads the same four tiers, so it must refuse the same lowered imports
  # with the same actionable refusal — under its own name, since the message
  # names the function the caller has to fix. The stored-slot path of a classed
  # reference dataset needs no tiers and is unaffected.
  lowered <- list(
    include_patient    = "no",
    include_enrollment = "no",
    include_event      = "no",
    include_department = "no")
  for (option in names(lowered)) {
    ds <- ssi_guard_ds()
    ds$metadata$dataset_options[[option]] <- lowered[[option]]
    cnd <- expect_error(
      get_ref_ssi_rate_table(ds, use_cache = FALSE),
      class = "neoipcr_unmet_import_options")
    expect_match(conditionMessage(cnd), option, fixed = TRUE)
    expect_match(conditionMessage(cnd), "get_ref_ssi_rate_table", fixed = TRUE)
  }
})

test_that("get_ref_ssi_rate_table refuses a dataset that carries a deleted record", {
  # The reference edition reads the same cells as the dataset edition, so the
  # same fit gate stands here: a full-tier import that still carries a deleted
  # patient is refused rather than divided, a deleted record standing in no
  # numerator and no denominator. `ssi_guard_ds()` is full-tier, so the refusal
  # is the fit gate, not the tier guard. The stored-slot path of a classed
  # reference dataset returns a table already computed and stays ungated.
  ds <- ssi_guard_ds()
  ds$metadata$dataset_options$include_deleted <- TRUE
  ds$patients$deleted <- seq_len(nrow(ds$patients)) == 1L
  cnd <- expect_error(
    get_ref_ssi_rate_table(ds, use_cache = FALSE),
    class = "neoipcr_unmet_import_options")
  expect_match(conditionMessage(cnd), "get_ref_ssi_rate_table", fixed = TRUE)
  expect_match(conditionMessage(cnd), "include_deleted", fixed = TRUE)
  expect_match(conditionMessage(cnd), "filter_for_calculation", fixed = TRUE)
})

test_that("the reference overall row takes quartiles over the departments that reach the minimum", {
  # Six departments, five procedures each and 0 to 2 site infections apiece,
  # four times over: every department reaches the five-procedure minimum, so
  # all 24 enter and the overall row shows their quartiles. The third of the six
  # holds two patients, its procedures and site infections shared between them,
  # so its rate stands over two patients and a quartile taken over the patients
  # rather than the departments would move the median below. The intervals are
  # recomputed with the order-statistic engine the builder calls (§13.1.4
  # item 1), on the same entering departments; that engine is closed-form, so
  # the recomputation reproduces exactly.
  ds <- make_ssi_rate_quartiles_test_ds(
    procs_per_department = rep(5L, 24L),
    ssi_per_department = rep(c(0L, 1L, 2L, 2L, 2L, 1L), 4),
    patients_per_department = rep(c(1L, 1L, 2L, 1L, 1L, 1L), 4))
  reference <- get_ref_ssi_rate_table(ds)
  overall <- reference$row_kind == "overall"
  # The attribution stands: 120 procedures and 32 site infections in the overall
  # row, the 24 departments' five procedures each and their site infections.
  expect_equal(reference$n_procedures[overall], 120L)
  expect_equal(reference$n_ssi[overall], 32L)
  expect_identical(reference$quartile_departments[overall], 24L)
  events <- rep(c(0L, 1L, 2L, 2L, 2L, 1L), 4)
  exposure <- rep(5L, 24L)
  q <- stats::quantile(events / exposure * 100,
                       probs = c(0.25, 0.5, 0.75), names = FALSE)
  expect_equal(reference$q1[overall], q[1])
  expect_equal(reference$q2[overall], q[2])
  expect_equal(reference$q3[overall], q[3])
  ci <- neoipcr:::.order_statistic_quartile_ci(events, exposure,
                                               multiplier = 100)
  expect_equal(reference$q1_ci_lower[overall], ci$q1_ci_lower)
  expect_equal(reference$q1_ci_upper[overall], ci$q1_ci_upper)
  expect_equal(reference$q2_ci_lower[overall], ci$q2_ci_lower)
  expect_equal(reference$q2_ci_upper[overall], ci$q2_ci_upper)
  expect_equal(reference$q3_ci_lower[overall], ci$q3_ci_lower)
  expect_equal(reference$q3_ci_upper[overall], ci$q3_ci_upper)
  # The quartiles stand for the overall rate alone: every other row carries no
  # quartile, its columns NA, and no department count.
  other <- !overall
  quartile_columns <- c("q1", "q2", "q3", "q1_ci_lower", "q1_ci_upper",
                        "q2_ci_lower", "q2_ci_upper", "q3_ci_lower",
                        "q3_ci_upper", "quartile_departments")
  expect_true(all(is.na(reference[other, quartile_columns])))
})

test_that("a department below the five-procedure minimum leaves the overall quartiles", {
  # Seven departments four times over. The seventh holds three procedures and
  # one site infection, below the minimum: it enters neither the quartiles nor
  # their intervals nor is counted among them, though its own procedures and
  # site infection stand in the overall row. The sixth department holds five
  # procedures and no site infection and enters both. The spread is shaped so
  # that the minimum bites in the points and in the intervals: the four
  # below-minimum departments, at 33.3 per 100, let into the 24 would move the
  # median from 30 onto 33.3, the first quartile's upper limit from 20 onto
  # 33.3, and the third quartile's lower limit from 40 onto 33.3.
  ds <- make_ssi_rate_quartiles_test_ds(
    procs_per_department = rep(c(5L, 5L, 5L, 5L, 5L, 5L, 3L), 4),
    ssi_per_department = rep(c(0L, 1L, 2L, 2L, 2L, 0L, 1L), 4),
    patients_per_department = rep(c(1L, 1L, 2L, 1L, 1L, 1L, 1L), 4))
  reference <- get_ref_ssi_rate_table(ds)
  overall <- reference$row_kind == "overall"
  expect_equal(reference$n_procedures[overall], 132L)
  expect_equal(reference$n_ssi[overall], 32L)
  expect_identical(reference$quartile_departments[overall], 24L)
  events <- rep(c(0L, 1L, 2L, 2L, 2L, 0L), 4)
  exposure <- rep(5L, 24L)
  q <- stats::quantile(events / exposure * 100,
                       probs = c(0.25, 0.5, 0.75), names = FALSE)
  expect_equal(reference$q1[overall], q[1])
  expect_equal(reference$q2[overall], q[2])
  expect_equal(reference$q3[overall], q[3])
  ci <- neoipcr:::.order_statistic_quartile_ci(events, exposure,
                                               multiplier = 100)
  expect_equal(reference$q1_ci_lower[overall], ci$q1_ci_lower)
  expect_equal(reference$q1_ci_upper[overall], ci$q1_ci_upper)
  expect_equal(reference$q2_ci_lower[overall], ci$q2_ci_lower)
  expect_equal(reference$q2_ci_upper[overall], ci$q2_ci_upper)
  expect_equal(reference$q3_ci_lower[overall], ci$q3_ci_lower)
  expect_equal(reference$q3_ci_upper[overall], ci$q3_ci_upper)
})

test_that("§13.1.1's display test hides the overall quartiles of a thin pooled rate", {
  # All 18 departments reach the five-procedure minimum and enter, more than
  # the 15 that quartiles need, and the
  # overall cell stands open under §13.10.4 — no department holds more than
  # half of the 240 procedures — so the display test alone keeps the
  # quartiles down: one site infection each, three departments standing over
  # thirty procedures and pulling the mean well above the median. The
  # denominator in which the pooled rate gives an event then exceeds the
  # median denominator, so the row shows no quartile while the entering
  # departments still stand counted.
  ds <- make_ssi_rate_quartiles_test_ds(
    procs_per_department = rep(c(30L, 10L, 10L, 10L, 10L, 10L), 3L),
    ssi_per_department = rep(1L, 18L),
    patients_per_department = rep(1L, 18L))
  reference <- get_ref_ssi_rate_table(ds)
  overall <- reference$row_kind == "overall"
  expect_identical(reference$quartile_departments[overall], 18L)
  expect_true(all(is.na(reference[overall, c(
    "q1", "q2", "q3", "q1_ci_lower", "q1_ci_upper", "q2_ci_lower",
    "q2_ci_upper", "q3_ci_lower", "q3_ci_upper")])))
})

test_that("the quartile fixture keeps its legs in step when a department has no procedure", {
  # The helper's procedure key range needs the same guard the site-infection
  # range carries: base `:` counts down on an empty range, which would hand a
  # procedure-less department two surgery rows — one repeating the previous
  # department's last key — where it records no procedure event at all.
  ds <- make_ssi_rate_quartiles_test_ds(
    procs_per_department = c(5L, 0L, 5L, 5L, 5L, 5L),
    ssi_per_department = c(0L, 0L, 2L, 2L, 2L, 1L))
  expect_equal(nrow(ds$surgeryData), 25L)
  expect_equal(anyDuplicated(ds$surgeryData$event_key), 0L)
})

test_that("the reference SSI rate table counts a carried SSI from the stored attribution", {
  # The SSI's own event left with its readmission stay and survives only in the
  # stored slot, attributed to the procedure the period kept. The reference
  # edition places the SSI by the slot's verdict, as the dataset edition and
  # every other SSI figure do; recomputing the attribution over the dataset's
  # events would miss it, since the SSI's own event is no longer there.
  # The reference edition withholds every figure of a cell below §13.10.4's
  # minimum cell, and a withheld cell cannot tell a counted SSI from a missed
  # one, so the fixture holds what the minimum asks of the overall cell: 16
  # procedures over three departments, no department above half of them, and
  # the departments beyond the two largest together at a tenth of the
  # largest. All 16 procedures stand in that code's group at wound class I
  # not closed primarily, so its row and its remainder ride the same open
  # cell and no other group holds procedures.
  ds <- make_ssi_min_ds(
    code = rep("PAK.FC.AA", 16L),
    department = c(rep(1L, 6L), rep(2L, 5L), rep(3L, 5L)))
  # The dataset's own events run over keys 1 to 48 - the admission, surgery
  # and end form of each case - so key 49 names the SSI form that left with
  # the readmission stay of case 1, attributed to that case's procedure.
  ds$ssiAttribution <- attrib_slot_row(
    event_key = 49L, day = 10L, attributed_key = 17L, attributed_day = 5L)

  ref <- get_ref_ssi_rate_table(ds, use_cache = FALSE)
  expect_identical(unname(ref$n_ssi[ref$row_kind == "overall"]), 1L)

  # The two editions agree: the reference counts the same SSI the dataset does.
  dataset <- get_ssi_rate_table(ds, use_cache = FALSE)
  expect_identical(unname(dataset$n_ssi[dataset$row_kind == "overall"]), 1L)
})

test_that("get_ref_ssi_rate_table takes the pseudonymized tiers as the option alone", {
  # Same cells as the dataset edition, so this pins only that its guard accepts
  # the pseudonymized tiers: `ssi_guard_ds()`'s tibbles are full and just the
  # recorded option is set to "pseudo". The genuinely narrowed import is computed
  # in the next test; the stored-slot path of a classed reference dataset stays
  # unaffected by tiers either way.
  ds <- ssi_guard_ds()
  for (option in c("include_patient", "include_enrollment", "include_event",
                   "include_department"))
    ds$metadata$dataset_options[[option]] <- "pseudo"
  expect_no_error(get_ref_ssi_rate_table(ds, use_cache = FALSE))
})

test_that("get_ref_ssi_rate_table reads a narrowed pseudonymized import but withholds its overall row below the minimum cell", {
  # The reference edition takes the pseudonymized tiers and reads the narrowed
  # import's procedures, but §13.10.4 withholds an overall row whose cell falls
  # under the minimum: `make_pseudo_ssi_ds()`'s two procedures in two departments
  # do, so the overall row's counts and pooled rate read NA and its coordinate is
  # recorded as withheld. The import holds no birth weights, which the network's
  # design effect does not need. The pooled rate is NA both here and for a row
  # that read
  # nothing, so this pins the withholding on the counts and the withheld
  # coordinate, never on the pooled rate alone. The dataset edition's test of the
  # same import keeps its narrowed figures pinned (its overall row is not gated).
  ds <- make_pseudo_ssi_ds()
  tbl <- get_ref_ssi_rate_table(ds, use_cache = FALSE)
  overall <- tbl[tbl$row_kind == "overall", ]
  expect_identical(unname(overall$n_procedures), NA_integer_)
  expect_identical(unname(overall$n_ssi), NA_integer_)
  expect_identical(unname(overall$pooled), NA_real_)
  expect_identical(grep("design_effect", names(tbl), value = TRUE),
                   "design_effect")

  # The whole-reference calculation additionally needs the birth-weight and
  # gestation columns this import does not carry, so the withheld coordinate is
  # read from the reference pair it records them from.
  withheld <- neoipcr:::.ref_ssi_rate_pair(ds, use_cache = FALSE)$withheld
  withheld_overall <- withheld[withheld$row_kind == "overall", ]
  expect_identical(nrow(withheld_overall), 1L)
  expect_true(all(is.na(withheld_overall$level)))
  expect_true(all(is.na(withheld_overall$parent_group)))
})

# One procedure of each infant, `per_department` of them in each department,
# with an SSI at each of the cases `ssi_cases`; `code` gives the procedures'
# codes.
make_ssi_minimum_ds <- function(per_department, ssi_cases = c(1L, 30L, 60L),
                                code = "MAA.FA.AA")
  make_ssi_min_ds(
    code = rep_len(code, sum(per_department)),
    department = rep(seq_along(per_department), per_department),
    ssi_cases = ssi_cases)

test_that("a reference's rate has an interval only from 8 departments and 100 procedures", {
  overall <- function(per_department, ...) {
    tbl <- get_ref_ssi_rate_table(make_ssi_minimum_ds(per_department, ...))
    row <- tbl[tbl$row_kind == "overall", ]
    # The counts and the rate stand whether or not the interval does.
    expect_identical(row$n_procedures, as.integer(sum(per_department)))
    expect_equal(row$pooled, row$n_ssi / row$n_procedures * 100)
    row
  }
  reasons <- c("no_interval", "few_departments", "below_interval_minimum")
  at_minimum <- c(rep(12L, 4L), rep(13L, 4L))

  row <- overall(at_minimum)
  expect_identical(unlist(row[reasons], use.names = FALSE), c(FALSE, FALSE, FALSE))
  expect_true(is.finite(row$ci_lower) && is.finite(row$ci_upper))

  missed <- list(
    "a procedure less"                    = replace(at_minimum, 1L, 11L),
    "a department less"                   = rep(20L, 7L),
    "a department and many procedures less" = rep(8L, 6L))
  for (of in names(missed)) {
    row <- overall(missed[[of]], ssi_cases = c(1L, 20L, 40L))
    expect_identical(unlist(row[reasons], use.names = FALSE), c(TRUE, FALSE, TRUE), label = of)
    expect_identical(c(row$ci_lower, row$ci_upper), c(NA_real_, NA_real_), label = of)
    # As every pooled figure without an interval (§13.1.2).
    expect_identical(c(row$sparse_data, row$df_low), c(TRUE, FALSE), label = of)
  }

  # From fewer than 5 departments, that alone is the reason a row gives.
  row <- overall(rep(30L, 4L))
  expect_identical(unlist(row[reasons], use.names = FALSE), c(TRUE, TRUE, FALSE))

  # A rate of 0 has no interval, below the minimum for that reason.
  row <- overall(at_minimum, ssi_cases = integer())
  expect_identical(unlist(row[reasons], use.names = FALSE), c(TRUE, FALSE, FALSE))
  row <- overall(rep(8L, 6L), ssi_cases = integer())
  expect_identical(unlist(row[reasons], use.names = FALSE), c(TRUE, FALSE, TRUE))
})

test_that("the overall rate shows its quartiles only where it has an interval by the minimum", {
  # 15 departments, enough for the quartiles, whose median department has more
  # procedures than the rate needs for 1 SSI (§13.1.1): 90 and 105 procedures.
  overall <- function(procedures) {
    of_department <- rep(seq_len(15L), each = procedures)
    # Every second procedure of a department has an SSI.
    tbl <- get_ref_ssi_rate_table(make_ssi_minimum_ds(
      rep(procedures, 15L), ssi_cases = which(seq_along(of_department) %% 2L == 0L)))
    tbl[tbl$row_kind == "overall", ]
  }
  quartiles <- c("q1", "q2", "q3")
  below <- overall(6L)
  expect_true(below$below_interval_minimum)
  expect_true(all(is.na(below[quartiles])))
  expect_true(all(is.na(below[c("q1_ci_lower", "q2_ci_upper", "q3_ci_upper")])))
  # The number of departments that enter tells why the quartiles are missing.
  expect_identical(below$quartile_departments, 15L)
  above <- overall(7L)
  expect_false(above$below_interval_minimum)
  expect_false(anyNA(above[quartiles]))
})

test_that("each row of a reference's rate table is judged by its own departments and procedures", {
  # 150 procedures of 10 departments, 2 of each 3 of one group and the third of
  # another: 100 and 50.
  tbl <- get_ref_ssi_rate_table(make_ssi_minimum_ds(
    rep(15L, 10L), ssi_cases = c(1L, 32L, 63L, 94L), code = c("MAA.FA.AA", "MAA.FA.AA", "PAK.FC.AA")))
  with_figure <- tbl[!is.na(tbl$pooled) & tbl$n_procedures > 0L, ]
  expect_setequal(with_figure$n_procedures, c(150L, 100L, 50L))
  expect_identical(with_figure$below_interval_minimum, with_figure$n_procedures == 50L)
  expect_true(all(is.na(with_figure$ci_upper[with_figure$n_procedures == 50L])))
  with_ssi <- with_figure$n_ssi > 0L & with_figure$n_procedures >= 100L
  expect_true(any(with_ssi & with_figure$row_kind == "depth"))
  expect_true(all(is.finite(with_figure$ci_upper[with_ssi])))
  # A row that prints nothing, for want of a procedure or of enough of them
  # (§13.10.4), says nothing of an interval.
  expect_false(any(tbl$below_interval_minimum[is.na(tbl$pooled)] %in% TRUE))

  # A dataset's own table keeps every interval, in full (§13.1.4 item 4).
  own <- get_ssi_rate_table(make_ssi_minimum_ds(rep(8L, 6L), ssi_cases = c(1L, 20L, 40L)))
  expect_true(is.finite(own$ci_upper[own$row_kind == "overall"]))
  expect_false(any(own$below_interval_minimum))
})

test_that("the limits of a sparse row of a reference's rate have at most 2 digits", {
  tbl <- get_ref_ssi_rate_table(make_ssi_minimum_ds(
    c(rep(12L, 4L), rep(13L, 4L)), ssi_cases = c(1L, 2L, 3L, 30L, 60L, 90L)))
  row <- tbl[tbl$row_kind == "overall", ]
  expect_true(row$sparse_data)
  expect_gt(row$ci_upper, 10)
  for (limit in c(row$ci_lower, row$ci_upper))
    expect_equal(limit, signif(limit, 2))
  expect_lt(row$ci_lower, row$pooled)
  expect_gt(row$ci_upper, row$pooled)

  # The lower limit too from 10 on: 12.3 stands as 12.
  tbl <- get_ref_ssi_rate_table(make_ssi_minimum_ds(
    c(rep(12L, 4L), rep(13L, 4L)), ssi_cases = seq(4L, 88L, by = 4L)))
  row <- tbl[tbl$row_kind == "overall", ]
  expect_true(row$sparse_data)
  expect_identical(row$n_ssi, 22L)
  expect_equal(row$ci_lower, 12)
})

test_that("a reference dataset states the minimum that its rate table's intervals need", {
  ds <- make_ssi_minimum_ds(rep(20L, 6L))
  minimum <- list(departments = 8L, procedures = 100L, infections = 20L)
  ref <- calculate_reference_data(ds, use_cache = FALSE)
  expect_true(ref$ssi_rate_table$below_interval_minimum[ref$ssi_rate_table$row_kind == "overall"])
  expect_identical(ref$metadata$ssi_rate_interval_minimum, minimum)
  own <- calculate_department_data(ds, use_cache = FALSE, ref = ref)
  bench <- get_benchmark_data(own = own, ref = ref)
  expect_identical(bench$metadata$ref$ssi_rate_interval_minimum, minimum)
  overall <- bench$ssi_rate_table[bench$ssi_rate_table$row_kind == "overall", ]
  expect_identical(c(overall$below_interval_minimum_own, overall$below_interval_minimum_ref), c(FALSE, TRUE))
  # The report of a class has no such table, and so no such minimum.
  expect_null(calculate_reference_data(
    ds, edition = "1000–1499 g", use_cache = FALSE)$metadata$ssi_rate_interval_minimum)
})
