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
  # pinned by their own tests below.
  shared <- setdiff(names(dataset), c("ci_lower", "ci_upper", "sparse_data"))
  expect_equal(reference[shared], dataset[shared], ignore_attr = "class")
  # The pooled interval follows the edition's method: the dataset edition,
  # whose clusters are the patients, prints its interval on the fallback of a
  # design effect of 1 (§13.1.4 item 4). The department test of the minimum
  # cell (§13.10.4) leaves no printed reference row with procedures on fewer
  # than three departments — an empty group still prints, at 0 procedures and
  # no rate — so item 2's no-interval output shows on a row of zero events
  # only; the pooled 0 test below pins that.
  overall <- dataset$row_kind == "overall"
  expect_true(is.finite(unname(dataset$ci_upper[overall])))
  # The reference edition adds the design effect, then the overall row's
  # quartiles, and last the pooled row's member names, after the dataset
  # edition's columns, which stay first and in order. Three departments reach
  # the five-procedure minimum, but fewer than five enter, so the overall row
  # shows no quartile — and still counts the three that enter.
  expect_identical(
    names(reference),
    c(names(dataset), "design_effect", "q1", "q2", "q3",
      "q1_ci_lower", "q1_ci_upper", "q2_ci_lower", "q2_ci_upper",
      "q3_ci_lower", "q3_ci_upper", "quartile_departments",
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
  # table's reference edition does. The fixture: eight patients in four
  # departments, three procedures each, and the ten SSIs of department 1's two
  # patients over that department's six procedures.
  dept_pats <- c(2, 1, 2, 3)
  departments <- rep(seq_along(dept_pats), times = dept_pats)
  pro_keys <- seq_len(sum(dept_pats) * 3L)
  ssi_keys <- seq(max(pro_keys) + 1L, length.out = 10L)
  ssi_patient <- rep(c(1L, 2L), each = 5L)
  pro_patient <- rep(seq_along(departments), each = 3L)
  ds <- make_test_ds(
    patients = make_test_patients(8),
    enrollments = make_test_enrollments(8, department_key = departments),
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

  dataset <- get_ssi_rate_table(ds, use_cache = FALSE)
  reference <- get_ref_ssi_rate_table(ds, use_cache = FALSE)
  overall <- dataset$row_kind == "overall"
  expect_identical(unname(reference$n_ssi[overall]), 10L)

  # The department counts the interval rests on: 10 SSIs over 6 procedures in
  # department 1, none over the 3, 6, and 9 procedures of the others.
  de <- neoipcr:::.design_effect(c(10, 0, 0, 0), c(6, 3, 6, 9),
                                 family = "poisson")
  expect_identical(de$status, "ok")
  g <- neoipcr:::.gamma_rate_ci(10 / de$effect, 24 / de$effect,
                               multiplier = 100)
  expect_equal(unname(reference$ci_lower[overall]), g$lower)
  expect_equal(unname(reference$ci_upper[overall]), g$upper)

  # The design effect the table stores is not the one its own interval rests
  # on: it is the patient-clustering effect a department's own figure takes as
  # its fallback (§13.1.4 item 4), here the eight patients' effect over the
  # row's procedures.
  de_patients <- neoipcr:::.design_effect(
    c(5, 5, 0, 0, 0, 0, 0, 0), rep(3, 8), family = "poisson")
  expect_identical(de_patients$status, "ok")
  expect_equal(unname(reference$design_effect[overall]), de_patients$effect)

  # The dataset edition keeps the patient method: the same counts intervalled
  # over the patients, which is a narrower interval than the departments'.
  expect_equal(unname(dataset$ci_lower[overall]),
               neoipcr:::.gamma_rate_ci(10 / de_patients$effect,
                                        24 / de_patients$effect,
                                        multiplier = 100)$lower)
  expect_lt(unname(reference$ci_lower[overall]),
            unname(dataset$ci_lower[overall]))
})

test_that("a reference pooled 0 prints no interval, where the dataset edition prints its upper limit", {
  # §13.1.4 item 2: a reference pooled figure with no interval prints none —
  # a pooled 0 leaves a design effect nothing can estimate. A row must pass
  # the minimum cell's department test (§13.10.4) to stand, so both fixtures
  # spread 16 procedures over three departments and reach the rule through the
  # events. The dataset edition's own method answers a 0 with its
  # upper limit (§13.1.3), which the reference does not print. Fixture 1
  # reaches zero through the follow-up window: its one SSI lies beyond every
  # follow-up window, so the rate counts no SSI over its 16 procedures.
  ds <- make_test_ds(
    patients = make_test_patients(1),
    enrollments = make_test_enrollments(
      3, patient_keys = rep(1L, 3L), department_key = c(1L, 2L, 3L)),
    events = make_test_events(
      n = 17, enrollment_keys = rep(c(1L, 2L, 3L), length.out = 17L),
      patient_keys = rep(1L, 17),
      event_type_keys = c(rep("pro", 16), "ssi"),
      occurredAt = as.Date("2024-01-01") + c(0:15, 200L),
      enrollment_department_key = rep(c(1L, 2L, 3L), length.out = 17L)),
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
  # The reference edition: no interval at all.
  expect_true(is.na(unname(reference$ci_lower[overall])))
  expect_true(is.na(unname(reference$ci_upper[overall])))
  # Item 4: a pooled 0 leaves no effect to estimate, and the reference stores
  # none — not the 1 the dataset edition's interval silently rests on.
  expect_true(is.na(unname(reference$design_effect[overall])))

  # Fixture 2 reaches zero outright: three departments hold the 16 procedures
  # between them, and no SSI stands anywhere.
  ds2 <- make_test_ds(
    patients = make_test_patients(3),
    enrollments = make_test_enrollments(3, department_key = c(1L, 2L, 3L)),
    events = make_test_events(
      n = 16, enrollment_keys = rep(c(1L, 2L, 3L), length.out = 16L),
      patient_keys = rep(c(1L, 2L, 3L), length.out = 16L),
      event_type_keys = rep("pro", 16),
      occurredAt = as.Date("2024-01-01") + rep(0L, 16),
      enrollment_department_key = rep(c(1L, 2L, 3L), length.out = 16L)),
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
  # §13.1.2: a figure with no interval is always flagged. The department test
  # of the minimum cell (§13.10.4) keeps a printed reference row to cells over
  # three departments, so the no-interval rows the reference edition prints
  # are rows of zero events, whose effective count is 0: this fixture is one,
  # 16 procedures over three departments and no SSI anywhere. Both editions
  # flag the row — the reference edition for printing no interval, the dataset
  # edition for its own count below the threshold.
  ds <- make_test_ds(
    patients = make_test_patients(3),
    enrollments = make_test_enrollments(3, department_key = c(1L, 2L, 3L)),
    events = make_test_events(
      n = 16, enrollment_keys = rep(c(1L, 2L, 3L), length.out = 16L),
      patient_keys = rep(c(1L, 2L, 3L), length.out = 16L),
      event_type_keys = rep("pro", 16),
      occurredAt = as.Date("2024-01-01") + rep(0L, 16),
      enrollment_department_key = rep(c(1L, 2L, 3L), length.out = 16L)),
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
  # department 2 after the SSI, plus eight patients with two uninfected
  # procedures in department 3 — the minimum cell (§13.10.4) keeps a row only
  # where it spans the department test, and these 56 procedures over three
  # departments pass it. Between the patients no variance stands to estimate —
  # each infected patient carries one SSI over two procedures, the other eight
  # none over two — and their effect is barely widened, while between the
  # departments the twenty SSIs sit on one department's twenty procedures
  # against the other two's thirty-six, an effect large enough to bring the
  # effective count below 16.
  ds <- make_test_ds(
    patients = make_test_patients(28),
    enrollments = make_test_enrollments(28, department_key = rep(1L, 28)),
    events = make_test_events(
      n = 76,
      enrollment_keys = c(seq_len(20), seq_len(20), rep(21:28, each = 2L),
                          seq_len(20)),
      patient_keys = c(seq_len(20), seq_len(20), rep(21:28, each = 2L),
                       seq_len(20)),
      event_type_keys = c(rep("pro", 56), rep("ssi", 20)),
      occurredAt = as.Date("2024-01-01") +
        c(rep(0L, 20), rep(20L, 20), rep(0L, 16), rep(10L, 20)),
      enrollment_department_key = c(rep(1L, 20), rep(2L, 20), rep(3L, 16),
                                    rep(1L, 20))),
    surgeryData = make_test_surgery_data(
      1:56, main_procedure_code = rep("PAK.FC.AA", 56L)),
    ssiData = make_test_ssi_data(
      57:76, infection_type = attrib_ssi_type(rep("1", 20L)),
      infection_present = rep(FALSE, 20L)))

  dataset <- get_ssi_rate_table(ds, use_cache = FALSE)
  reference <- get_ref_ssi_rate_table(ds, use_cache = FALSE)
  overall <- dataset$row_kind == "overall"
  expect_identical(unname(reference$n_ssi[overall]), 20L)

  de <- neoipcr:::.design_effect(c(20, 0, 0), c(20, 20, 16),
                                 family = "poisson")
  expect_identical(de$status, "ok")
  expect_gt(de$effect, 20 / 16)
  g <- neoipcr:::.gamma_rate_ci(20 / de$effect, 56 / de$effect,
                               multiplier = 100)
  expect_equal(unname(reference$ci_lower[overall]), g$lower)
  expect_equal(unname(reference$ci_upper[overall]), g$upper)
  expect_true(unname(reference$sparse_data[overall]))
  expect_false(unname(dataset$sparse_data[overall]))
})

test_that("an SSI seen in another department than its procedure's joins the procedure's cluster", {
  # §13.10.1 places the SSI in the cell of the stay holding the procedure it is
  # attributed to, so a readmission to another department within the follow-up
  # window does not move it: the reference grid counts the SSI in its
  # attributed procedure's department. Fixture: patient 1 with eight procedures
  # in department 1 and an SSI ten days later on a readmission in department 2
  # — the SSI event stands on that stay's own enrolment, as the import places
  # it; patient 2 with six procedures in department 2; patient 3 with six in
  # department 3 — the minimum cell (§13.10.4) keeps the row only over the
  # three departments and their 20 procedures. The right grid is one SSI over
  # department 1's eight procedures against the other two's six and six; the
  # SSI's own stay would give one over department 2's six instead — a
  # different design effect, as the self-check below shows.
  ds <- make_test_ds(
    patients = make_test_patients(3),
    enrollments = make_test_enrollments(
      4, patient_keys = c(1L, 1L, 2L, 3L), department_key = c(1L, 2L, 2L, 3L)),
    events = make_test_events(
      n = 21, enrollment_keys = c(rep(1L, 8), rep(3L, 6), rep(4L, 6), 2L),
      patient_keys = c(rep(1L, 8), rep(2L, 6), rep(3L, 6), 1L),
      event_type_keys = c(rep("pro", 20), "ssi"),
      occurredAt = as.Date("2024-01-01") + c(0:7, rep(0L, 12), 10L),
      enrollment_department_key = c(rep(1L, 8), rep(2L, 6), rep(3L, 6), 2L)),
    surgeryData = make_test_surgery_data(
      1:20, main_procedure_code = rep("PAK.FC.AA", 20L)),
    ssiData = make_test_ssi_data(
      21L, infection_type = attrib_ssi_type("1"), infection_present = FALSE))

  reference <- get_ref_ssi_rate_table(ds, use_cache = FALSE)
  overall <- reference$row_kind == "overall"
  expect_identical(unname(reference$n_ssi[overall]), 1L)
  expect_identical(unname(reference$n_procedures[overall]), 20L)

  de <- neoipcr:::.design_effect(c(1, 0, 0), c(8, 6, 6), family = "poisson")
  expect_identical(de$status, "ok")
  g <- neoipcr:::.gamma_rate_ci(1 / de$effect, 20 / de$effect,
                               multiplier = 100)
  expect_equal(unname(reference$ci_lower[overall]), g$lower)
  expect_equal(unname(reference$ci_upper[overall]), g$upper)

  # The fixture distinguishes the two clusterings: the SSI over department 2's
  # six procedures against department 1's eight and department 3's six leaves
  # a different interval, so the assertion above is not one of two readings
  # the estimate cannot tell.
  de_stay <- neoipcr:::.design_effect(c(0, 1, 0), c(8, 6, 6),
                                      family = "poisson")
  expect_identical(de_stay$status, "ok")
  expect_false(isTRUE(all.equal(de$effect, de_stay$effect)))
})

test_that("calculate_reference_data carries the ssi_rate_table slot", {
  ref <- calculate_reference_data(make_calc_test_ds(), use_cache = FALSE)
  expect_true("ssi_rate_table" %in% names(ref))
  expect_true("design_effect" %in% names(ref$ssi_rate_table))
  expect_type(ref$ssi_rate_table$design_effect, "double")
})

test_that("the reference design effect stores none wherever nothing stands to estimate", {
  # 16 procedures over three departments pass the minimum cell's department
  # test (§13.10.4), so the rows below stand and print.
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
  # NEOIPC-PERMANENT(dataset-format): see check_ds_and_try_get_table(). A
  # reference dataset written before the ssi_rate_table existed has no slot for
  # it, and holds nothing the accessor could compute the table from.
  ref <- calculate_reference_data(make_calc_test_ds(), use_cache = FALSE)
  ref$ssi_rate_table <- NULL
  cnd <- expect_error(
    get_ref_ssi_rate_table(ref),
    class = "neoipcr_table_not_in_dataset")
  expect_match(conditionMessage(cnd), "ssi_rate_table", fixed = TRUE)
})

test_that("the SSI rate cache keys name the surgical tag, the rate-definitions version and the layout", {
  # The cached tables must retire when the SSI rate definitions bump, so the
  # version joins the surgical tag in the key of the table and of the numerator
  # cells it rebuilds from. The stored shape rides `.ssi_table_cache_layout`,
  # which the shape-marked table keys carry: the numerator cells keep their own
  # shape and keep no layout part. The keys are asserted whole: a key that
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
  layout <- paste0(".", neoipcr:::.ssi_table_cache_layout)
  expected <- c(paste0("ssi_rate_table", versions, layout),
                paste0("ssi_numerator_cells", versions),
                paste0("ref_ssi_rate_table.pair", versions, layout))
  expect_identical(sort(keys), sort(expected))
})

test_that("a quartile-less table cached before the block is retired by the version", {
  # A raw dataset serialized from a build that predates the quartile block
  # carries the block-less table under the key its version named: the
  # block-less shape is what version 1 of the SSI rate table's definitions
  # cached, and the live version is higher. An entry under a retired key
  # must answer nothing, so the accessor returns the table with the block
  # instead of the stale shape the dataset still carries.
  ds <- make_calc_test_ds()
  full <- get_ref_ssi_rate_table(ds, use_cache = FALSE)
  stale <- full[, setdiff(names(full), c(
    "q1", "q2", "q3", "q1_ci_lower", "q1_ci_upper", "q2_ci_lower",
    "q2_ci_upper", "q3_ci_lower", "q3_ci_upper", "quartile_departments"))]
  ds$.cache[[paste0("ref_ssi_rate_table.v",
                    neoipcr:::.surgical_definitions_version(), ".1")]] <- stale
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

test_that("get_ref_ssi_rate_table refuses an import below each tier its cells read, naming it", {
  # The reference edition computes through the same cells as the dataset edition
  # and reads the same four tiers, so it must refuse the same lowered imports
  # with the same actionable refusal — under its own name, since the message
  # names the function the caller has to fix. The enrolment tier stands only where
  # the import kept an incomplete enrolment, so it lowers together with
  # `include_incomplete` naming `"enrollments"`, its refusal naming the cancelled
  # stay. The stored-slot path of a classed reference dataset needs no tiers and is
  # unaffected.
  lowered <- list(
    include_patient    = "no",
    include_enrollment = "pseudo",
    include_event      = "pseudo",
    include_department = "no")
  for (option in names(lowered)) {
    ds <- ssi_guard_ds()
    ds$metadata$dataset_options[[option]] <- lowered[[option]]
    if (option == "include_enrollment")
      ds$metadata$dataset_options$include_incomplete <- "enrollments"
    cnd <- expect_error(
      get_ref_ssi_rate_table(ds, use_cache = FALSE),
      class = "neoipcr_unmet_import_options")
    expect_match(conditionMessage(cnd), option, fixed = TRUE)
    expect_match(conditionMessage(cnd), "get_ref_ssi_rate_table", fixed = TRUE)
    if (option == "include_enrollment")
      expect_match(conditionMessage(cnd), "cancelled stay", fixed = TRUE)
  }
})

test_that("the reference overall row takes quartiles over the departments that reach the minimum", {
  # Six departments, five procedures each and 0 to 2 site infections apiece: every
  # department reaches the five-procedure minimum, so all six enter and the
  # overall row shows their quartiles. The third department holds two patients,
  # its procedures and site infections shared between them, so its rate stands
  # over two patients and a quartile taken over the patients rather than the
  # departments would move the figures below. The intervals are recomputed with
  # the order-statistic engine the builder calls (§13.1.4 item 1), on the same
  # entering departments; that engine is closed-form, so the recomputation
  # reproduces exactly.
  ds <- make_ssi_rate_quartiles_test_ds()
  reference <- get_ref_ssi_rate_table(ds)
  overall <- reference$row_kind == "overall"
  # The attribution stands: 30 procedures and 8 site infections in the overall
  # row, the six departments' five procedures each and their site infections.
  expect_equal(reference$n_procedures[overall], 30L)
  expect_equal(reference$n_ssi[overall], 8L)
  expect_identical(reference$quartile_departments[overall], 6L)
  events <- c(0L, 1L, 2L, 2L, 2L, 1L)
  exposure <- rep(5L, 6L)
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
  # The seventh department holds three procedures and one site infection, below
  # the minimum: it enters neither the quartiles nor their intervals nor is
  # counted among them, though its own procedures and site infection stand in
  # the overall row. The sixth department holds five procedures and no site
  # infection and enters both. The builder picks the intervals' departments a
  # second time, beside the engine's own rule; this spread is shaped so that
  # the pick bites: a below-minimum department let into the intervals moves the
  # third quartile's lower limit from 0 onto 20, where every other limit sits
  # on a plateau or stays open.
  ds <- make_ssi_rate_quartiles_test_ds(
    procs_per_department = c(5L, 5L, 5L, 5L, 5L, 5L, 3L),
    ssi_per_department = c(0L, 1L, 2L, 2L, 2L, 0L, 1L))
  reference <- get_ref_ssi_rate_table(ds)
  overall <- reference$row_kind == "overall"
  expect_equal(reference$n_procedures[overall], 33L)
  expect_equal(reference$n_ssi[overall], 8L)
  expect_identical(reference$quartile_departments[overall], 6L)
  events <- c(0L, 1L, 2L, 2L, 2L, 0L)
  exposure <- rep(5L, 6L)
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
  # All six departments reach the five-procedure minimum and enter, and the
  # overall cell stands open under §13.10.4 — no department holds more than
  # half of the 80 procedures — so the display test alone keeps the
  # quartiles down: one site infection each, one department standing over
  # thirty procedures and pulling the mean well above the median. The
  # denominator in which the pooled rate gives an event then exceeds the
  # median denominator, so the row shows no quartile while the entering
  # departments still stand counted.
  ds <- make_ssi_rate_quartiles_test_ds(
    procs_per_department = c(30L, 10L, 10L, 10L, 10L, 10L),
    ssi_per_department = rep(1L, 6L),
    patients_per_department = rep(1L, 6L))
  reference <- get_ref_ssi_rate_table(ds)
  overall <- reference$row_kind == "overall"
  expect_identical(reference$quartile_departments[overall], 6L)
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
