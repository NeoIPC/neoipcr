# The reference edition of the SSI rate table: the dataset edition's rows plus a
# per-row CR2 design effect, added as `design_effect` (API design §13.1.4 item
# 4). These tests pin the reference edition: the design effect is NA only where a
# row has no procedures, a computed reference dataset is read back through its
# stored slot, and a reference dataset that lacks the slot is refused.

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
  # Every measure is the dataset edition's, unchanged: the reference edition only
  # adds the design effect, so it can never alter a shared row's counts or interval.
  expect_equal(
    reference[names(dataset)],
    dataset,
    ignore_attr = "class")
  # The design effect is the only column the reference edition adds, kept last:
  # this pins both that it drops no dataset column and that it appends the design
  # effect at the end, so the two editions stay aligned column for column.
  expect_identical(names(reference), c(names(dataset), "design_effect"))
  expect_type(reference$design_effect, "double")
  # The overall row holds procedures, so its design effect is a finite number of
  # at least 1 (the fallback where none can be estimated).
  overall <- reference$row_kind == "overall"
  expect_true(all(is.finite(reference$design_effect[overall])))
  expect_true(all(reference$design_effect[overall] >= 1))
})

test_that("calculate_reference_data carries the ssi_rate_table slot", {
  ref <- calculate_reference_data(make_calc_test_ds(), use_cache = FALSE)
  expect_true("ssi_rate_table" %in% names(ref))
  expect_true("design_effect" %in% names(ref$ssi_rate_table))
  expect_type(ref$ssi_rate_table$design_effect, "double")
})

test_that("the reference design effect is NA exactly where a row has no procedures", {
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
  # alone, so groups without a procedure of theirs are present at zero. There the
  # design effect has nothing to rest on.
  no_procedures <- is.na(reference$pooled)
  expect_gt(sum(no_procedures), 0L)
  # The NA marks a row with no procedures, never a row that holds procedures.
  expect_true(all(is.na(reference$design_effect[no_procedures])))
  with_procedures <- !is.na(reference$pooled)
  expect_true(all(is.finite(reference$design_effect[with_procedures])))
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

test_that("the SSI rate cache keys carry the rate-definitions version", {
  # The cached table must retire when its rate-definitions version bumps, so the
  # version is part of the cache key: the dataset and reference editions' cache
  # entries each end with it. Dropping the version from a key leaves an entry a
  # later version would wrongly answer from.
  ds <- make_calc_test_ds()
  invisible(get_ssi_rate_table(ds, use_cache = TRUE))
  invisible(get_ref_ssi_rate_table(ds, use_cache = TRUE))
  suffix <- paste0("\\.", neoipcr:::rate_definition_versions[["ssi_rate_table"]], "$")
  keys <- ls(ds$.cache)
  ssi_keys <- keys[grepl("^(ref_)?ssi_rate_table", keys)]
  expect_length(ssi_keys, 2L)
  expect_true(all(grepl(suffix, ssi_keys)))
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
