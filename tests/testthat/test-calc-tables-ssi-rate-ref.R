# The reference edition of the SSI rate table: the dataset edition's rows, with
# each pooled figure intervalled on effective counts that carry the clustering
# in the departments (API design §13.1.4 item 2) and the patient-clustering
# design effect a department's own figure takes as its fallback added as
# `design_effect` (item 4), which stores none where none can be estimated.
# These tests pin the reference edition: the no-interval cases of item 2, the
# stored design effect of item 4, the cache keys naming both versions, and the
# read of a computed reference dataset back through its stored slot.

test_that("get_ref_ssi_rate_table returns the dataset rows plus design_effect", {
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
  # flag and ride the edition's own design effect — the effective count and
  # the degrees of freedom of the interval's effect, the no-interval marker
  # a reference row without an estimable department effect carries, and the
  # few-patients flag and contributing-patient count that belong to a
  # department's own figure alone — so they stand out of the parity too.
  shared <- setdiff(names(dataset), c(
    "ci_lower", "ci_upper", "sparse_data", "effective_value", "ci_df",
    "no_interval", "df_low", "few_patients", "n_contributing_patients"))
  expect_equal(reference[shared], dataset[shared], ignore_attr = "class")
  # The pooled interval follows the edition's method: this fixture stands in
  # one department, so the reference edition has no clustering in the
  # departments to estimate and prints no interval at all, while the dataset
  # edition, whose clusters are the patients, prints its interval on the
  # fallback of a design effect of 1 (§13.1.4 items 2 and 4).
  overall <- dataset$row_kind == "overall"
  expect_true(is.finite(unname(dataset$ci_upper[overall])))
  expect_true(is.na(unname(reference$ci_lower[overall])))
  expect_true(is.na(unname(reference$ci_upper[overall])))
  # The design effect is the only column the reference edition adds, kept last:
  # this pins both that it drops no dataset column and that it appends the design
  # effect at the end, so the two editions stay aligned column for column.
  expect_identical(names(reference), c(names(dataset), "design_effect"))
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
  # neither a pooled 0 nor a figure from fewer than two contributing
  # departments leaves a design effect to estimate. The dataset edition's own
  # method answers a 0 with its upper limit (§13.1.3), which the reference
  # does not print. Fixture 1 reaches the rule through the departments: its
  # one SSI lies beyond every follow-up window, so the rate counts no SSI over
  # its three procedures, in a single department.
  ds <- make_test_ds(
    patients = make_test_patients(1),
    enrollments = make_test_enrollments(1),
    events = make_test_events(
      n = 4, enrollment_keys = rep(1L, 4), patient_keys = rep(1L, 4),
      event_type_keys = c("pro", "pro", "pro", "ssi"),
      occurredAt = as.Date("2024-01-01") + c(0L, 1L, 2L, 200L),
      enrollment_department_key = rep(1L, 4)),
    surgeryData = make_test_surgery_data(
      1:3, main_procedure_code = rep("PAK.FC.AA", 3L)),
    ssiData = make_test_ssi_data(
      4L, infection_type = attrib_ssi_type("1"),
      infection_present = FALSE))

  dataset <- get_ssi_rate_table(ds, use_cache = FALSE)
  reference <- get_ref_ssi_rate_table(ds, use_cache = FALSE)
  overall <- dataset$row_kind == "overall"
  expect_identical(unname(dataset$n_ssi[overall]), 0L)
  expect_equal(unname(dataset$pooled[overall]), 0)
  # The dataset edition: the 0's upper limit over the three procedures.
  g <- neoipcr:::.gamma_rate_ci(0, 3, multiplier = 100)
  expect_equal(unname(dataset$ci_upper[overall]), g$upper)
  expect_true(is.finite(unname(dataset$ci_upper[overall])))
  # The reference edition: no interval at all.
  expect_true(is.na(unname(reference$ci_lower[overall])))
  expect_true(is.na(unname(reference$ci_upper[overall])))
  # Item 4: a pooled 0 leaves no effect to estimate, and the reference stores
  # none — not the 1 the dataset edition's interval silently rests on.
  expect_true(is.na(unname(reference$design_effect[overall])))

  # Fixture 2 reaches the rule through the events: two contributing
  # departments, so the cluster count is met and the estimate meets the zero
  # events instead.
  ds2 <- make_test_ds(
    patients = make_test_patients(2),
    enrollments = make_test_enrollments(2, department_key = c(1L, 2L)),
    events = make_test_events(
      n = 6, enrollment_keys = rep(c(1L, 2L), each = 3L),
      patient_keys = rep(c(1L, 2L), each = 3L),
      event_type_keys = rep("pro", 6),
      occurredAt = as.Date("2024-01-01") + rep(0L, 6),
      enrollment_department_key = rep(c(1L, 2L), each = 3L)),
    surgeryData = make_test_surgery_data(
      1:6, main_procedure_code = rep("PAK.FC.AA", 6L)))
  dataset2 <- get_ssi_rate_table(ds2, use_cache = FALSE)
  reference2 <- get_ref_ssi_rate_table(ds2, use_cache = FALSE)
  overall2 <- dataset2$row_kind == "overall"
  expect_identical(unname(reference2$n_ssi[overall2]), 0L)
  expect_true(is.na(unname(reference2$ci_lower[overall2])))
  expect_true(is.na(unname(reference2$ci_upper[overall2])))
  expect_true(is.na(unname(reference2$design_effect[overall2])))
  g2 <- neoipcr:::.gamma_rate_ci(0, 6, multiplier = 100)
  expect_equal(unname(dataset2$ci_upper[overall2]), g2$upper)
})

test_that("a reference row without an interval is flagged, even at 16 or more effective SSIs", {
  # §13.1.2: a figure that has no interval is always flagged. Twenty patients
  # of one procedure each, every procedure with its SSI, in one department:
  # the reference row rests on a single department, so it prints no interval
  # (§13.1.4 item 2) and must carry the flag even though its 20 SSIs clear
  # the threshold; the dataset edition rests on the patients' effect, which
  # one procedure per patient barely widens, so its effective count stays
  # above 16 and the row stays unflagged.
  ds <- make_test_ds(
    patients = make_test_patients(20),
    enrollments = make_test_enrollments(20, department_key = rep(1L, 20)),
    events = make_test_events(
      n = 40, enrollment_keys = c(seq_len(20), seq_len(20)),
      patient_keys = c(seq_len(20), seq_len(20)),
      event_type_keys = c(rep("pro", 20), rep("ssi", 20)),
      occurredAt = as.Date("2024-01-01") +
        c(rep(0L, 20), rep(10L, 20)),
      enrollment_department_key = rep(1L, 40)),
    surgeryData = make_test_surgery_data(
      1:20, main_procedure_code = rep("PAK.FC.AA", 20L)),
    ssiData = make_test_ssi_data(
      21:40, infection_type = attrib_ssi_type(rep("1", 20L)),
      infection_present = rep(FALSE, 20L)))

  dataset <- get_ssi_rate_table(ds, use_cache = FALSE)
  reference <- get_ref_ssi_rate_table(ds, use_cache = FALSE)
  overall <- dataset$row_kind == "overall"
  expect_identical(unname(reference$n_ssi[overall]), 20L)
  expect_true(is.na(unname(reference$ci_lower[overall])))
  expect_true(unname(reference$sparse_data[overall]))
  expect_false(unname(dataset$sparse_data[overall]))
})

test_that("the reference flag tests the SSI count divided by the departmental effect", {
  # §13.1.2 tests the effective count, the count divided by the figure's own
  # design effect (§13.1.4): for the reference row that is the departmental
  # effect its interval rests on, not the patient effect it stores as the
  # department's fallback. Fixture: twenty patients, each with a first
  # procedure in department 1 followed by its SSI, and a second procedure in
  # department 2 after the SSI. Between the patients no variance stands to
  # estimate — each carries one SSI over two procedures — and their effect is
  # barely widened, while between the departments the twenty SSIs sit on one
  # department's twenty procedures against the other's twenty, an effect
  # large enough to bring the effective count below 16.
  ds <- make_test_ds(
    patients = make_test_patients(20),
    enrollments = make_test_enrollments(20, department_key = rep(1L, 20)),
    events = make_test_events(
      n = 60, enrollment_keys = rep(seq_len(20), times = 3L),
      patient_keys = rep(seq_len(20), times = 3L),
      event_type_keys = c(rep("pro", 20), rep("pro", 20), rep("ssi", 20)),
      occurredAt = as.Date("2024-01-01") +
        c(rep(0L, 20), rep(20L, 20), rep(10L, 20)),
      enrollment_department_key = c(rep(1L, 20), rep(2L, 20), rep(1L, 20))),
    surgeryData = make_test_surgery_data(
      1:40, main_procedure_code = rep("PAK.FC.AA", 40L)),
    ssiData = make_test_ssi_data(
      41:60, infection_type = attrib_ssi_type(rep("1", 20L)),
      infection_present = rep(FALSE, 20L)))

  dataset <- get_ssi_rate_table(ds, use_cache = FALSE)
  reference <- get_ref_ssi_rate_table(ds, use_cache = FALSE)
  overall <- dataset$row_kind == "overall"
  expect_identical(unname(reference$n_ssi[overall]), 20L)

  de <- neoipcr:::.design_effect(c(20, 0), c(20, 20), family = "poisson")
  expect_identical(de$status, "ok")
  expect_gt(de$effect, 20 / 16)
  g <- neoipcr:::.gamma_rate_ci(20 / de$effect, 40 / de$effect,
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
  # attributed procedure's department. Fixture: patient 1 with two procedures
  # in department 1 and an SSI ten days later on a readmission in department 2
  # - the SSI event stands on that stay's own enrolment, as the import places
  # it; patient 2 with one procedure in department 2 and none. The right grid
  # is one SSI over department 1's two procedures against department 2's one;
  # the SSI's own stay would give one over department 2's one instead — a
  # different design effect, as the self-check below shows.
  ds <- make_test_ds(
    patients = make_test_patients(2),
    enrollments = make_test_enrollments(
      3, patient_keys = c(1L, 1L, 2L), department_key = c(1L, 2L, 2L)),
    events = make_test_events(
      n = 4, enrollment_keys = c(1L, 1L, 3L, 2L),
      patient_keys = c(1L, 1L, 2L, 1L),
      event_type_keys = c("pro", "pro", "pro", "ssi"),
      occurredAt = as.Date("2024-01-01") + c(0L, 1L, 0L, 10L),
      enrollment_department_key = c(1L, 1L, 2L, 2L)),
    surgeryData = make_test_surgery_data(
      1:3, main_procedure_code = rep("PAK.FC.AA", 3L)),
    ssiData = make_test_ssi_data(
      4L, infection_type = attrib_ssi_type("1"), infection_present = FALSE))

  reference <- get_ref_ssi_rate_table(ds, use_cache = FALSE)
  overall <- reference$row_kind == "overall"
  expect_identical(unname(reference$n_ssi[overall]), 1L)
  expect_identical(unname(reference$n_procedures[overall]), 3L)

  de <- neoipcr:::.design_effect(c(1, 0), c(2, 1), family = "poisson")
  expect_identical(de$status, "ok")
  g <- neoipcr:::.gamma_rate_ci(1 / de$effect, 3 / de$effect,
                               multiplier = 100)
  expect_equal(unname(reference$ci_lower[overall]), g$lower)
  expect_equal(unname(reference$ci_upper[overall]), g$upper)

  # The fixture distinguishes the two clusterings: the SSI over department 2's
  # single procedure against department 1's two leaves a different interval,
  # so the assertion above is not one of two readings the estimate cannot tell.
  de_stay <- neoipcr:::.design_effect(c(0, 1), c(2, 1), family = "poisson")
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

test_that("the SSI rate cache keys name the surgical tag and the rate-definitions version", {
  # The cached tables must retire when the SSI rate definitions bump, so the
  # version joins the surgical tag in the key of the table and of the numerator
  # cells it rebuilds from. The keys are asserted whole: the surgical tag ends
  # in ".1" and the version reads "1", so a suffix match cannot tell a key
  # that dropped the version from one that carries it, while these exact keys
  # go red the moment either part is missing.
  ds <- make_calc_test_ds()
  invisible(get_ssi_rate_table(ds, use_cache = TRUE))
  invisible(get_ref_ssi_rate_table(ds, use_cache = TRUE))
  keys <- grep("^ssi_rate_table|^ref_ssi_rate_table|^ssi_numerator_cells",
               ls(ds$.cache), value = TRUE)
  expected <- paste0(
    c("ssi_rate_table", "ref_ssi_rate_table", "ssi_numerator_cells"),
    ".v", neoipcr:::.surgical_definitions_version(), ".",
    neoipcr:::rate_definition_versions[["ssi_rate_table"]])
  expect_identical(sort(keys), sort(expected))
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
  # §13.1.2 on the pooled side: the row's effective count divides the count
  # by the design effect of the row's own clustering in the departments —
  # the effect its interval rests on (§13.1.4 item 2), never the stored
  # patient effect — and its degrees of freedom are that effect's own. The
  # few-patients flag and the contributing-patient count belong to a
  # department's own figure alone: FALSE and `NA` here, as in every other
  # reference table. The fixture is the department fixture above: eight
  # patients of three procedures each in four departments, ten SSIs on
  # department 1's two patients.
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

  reference <- get_ref_ssi_rate_table(ds, use_cache = FALSE)
  expect_true(all(c("effective_value", "ci_df", "no_interval", "df_low",
                    "few_patients", "n_contributing_patients") %in%
                    names(reference)))
  overall <- reference$row_kind == "overall"
  de <- neoipcr:::.design_effect(c(10, 0, 0, 0), c(6, 3, 6, 9),
                                 family = "poisson")
  expect_identical(de$status, "ok")
  # The fixture's degrees of freedom stand below the eight the flag tests,
  # the fact that makes the df_low expectation below discriminating.
  expect_lt(round(de$df, 6), 8)
  expect_equal(unname(reference$effective_value[overall]),
               unname(10 / de$effect))
  expect_equal(unname(reference$ci_df[overall]), unname(de$df))
  expect_false(unname(reference$no_interval[overall]))
  expect_identical(unname(reference$df_low[overall]), round(de$df, 6) < 8)
  expect_false(unname(reference$few_patients[overall]))
  expect_identical(unname(reference$n_contributing_patients[overall]),
                   NA_integer_)
})

test_that("a reference row whose departments estimate nothing stands flagged", {
  # §13.1.4 item 2 leaves a pooled figure without an interval where the
  # departments hold no clustering to estimate — here the one department
  # of this fixture. The wired row says so in its own columns: no interval,
  # no effective count to test, no degrees of freedom, and flagged sparse
  # (§13.1.2). The zero-procedure group rows answer the same on the
  # reference side: no few-patients flag and no contributing-patient count.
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

  reference <- get_ref_ssi_rate_table(ds, use_cache = FALSE)
  overall <- reference$row_kind == "overall"
  expect_true(unname(reference$no_interval[overall]))
  expect_true(is.na(unname(reference$effective_value[overall])))
  expect_true(is.na(unname(reference$ci_df[overall])))
  expect_true(unname(reference$sparse_data[overall]))
  expect_false(unname(reference$df_low[overall]))
  expect_false(unname(reference$few_patients[overall]))
  expect_identical(unname(reference$n_contributing_patients[overall]),
                   NA_integer_)
  empty <- reference$n_procedures == 0L
  expect_gt(sum(empty), 0L)
  expect_true(all(reference$no_interval[empty]))
  expect_true(all(is.na(reference$effective_value[empty])))
  expect_true(all(is.na(reference$ci_df[empty])))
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
  pro_keys <- 33L + seq_len(48L) - 1L
  ssi_keys <- 81L + seq_len(32L) - 1L
  make_test_ds(
    metadata = md,
    patients = make_test_patients(16, department_key = dep_of_stay),
    enrollments = make_test_enrollments(16, department_key = dep_of_stay,
                                        country_key = dep_of_stay),
    events = make_test_events(
      n = 112L,
      enrollment_keys = c(seq_len(16L), seq_len(16L),
                          rep(seq_len(16L), each = 3L),
                          rep(seq_len(16L), each = 2L)),
      patient_keys = c(seq_len(16L), seq_len(16L),
                       rep(seq_len(16L), each = 3L),
                       rep(seq_len(16L), each = 2L)),
      event_type_keys = c(rep("adm", 16L), rep("end", 16L),
                          rep("pro", 48L), rep("ssi", 32L)),
      occurredAt = as.Date("2024-01-01") +
        c(rep(0L, 16L), rep(20L, 16L), rep(4L, 48L), rep(9L, 32L)),
      enrollment_department_key = c(dep_of_stay, dep_of_stay,
                                    rep(dep_of_stay, each = 3L),
                                    rep(dep_of_stay, each = 2L))),
    admissionData = make_test_admission_data(seq_len(16L)),
    surveillanceEndData = make_test_surveillance_end_data(
      16L + seq_len(16L), patient_days = rep(20L, 16L)),
    surgeryData = make_test_surgery_data(
      pro_keys, main_procedure_code = rep("PAK.FC.AA", 48L)),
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
  de <- neoipcr:::.design_effect(rep(4, 8), rep(6, 8), family = "poisson")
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
  expect_equal(unname(tbl_default$effective_value[overall]), unname(eff))
  expect_equal(unname(tbl_raised$effective_value[overall]), unname(eff))
  expect_false(unname(tbl_default$sparse_data[overall]))
  expect_true(unname(tbl_raised$sparse_data[overall]))
})

test_that("get_ref_ssi_rate_table refuses an import below each tier its cells read, naming it", {
  # The reference edition computes through the same cells as the dataset edition
  # and reads the same four tiers, so it must refuse the same lowered imports
  # with the same actionable refusal — under its own name, since the message
  # names the function the caller has to fix. The stored-slot path of a
  # classed reference dataset needs no tiers and is unaffected.
  lowered <- list(
    include_patient    = "no",
    include_enrollment = "pseudo",
    include_event      = "pseudo",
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
