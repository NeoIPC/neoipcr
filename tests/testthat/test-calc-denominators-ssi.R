test_that("the SSI procedure denominator places each procedure in its group, stratum, and department", {
  wc <- \(v) factor(v, levels = c("1", "2", "3", "4"))
  ds <- make_test_ds(
    patients = make_test_patients(2),
    enrollments = make_test_enrollments(2, patient_keys = c(1L, 2L)),
    events = make_test_events(
      n = 5,
      enrollment_keys = c(1L, 1L, 1L, 2L, 2L),
      patient_keys    = c(1L, 1L, 1L, 2L, 2L),
      event_type_keys = rep("pro", 5),
      enrollment_department_key = c(1L, 1L, 1L, 2L, 2L)),
    surgeryData = make_test_surgery_data(
      1:5,
      main_procedure_code = c("PAM.MK.AA", "PAK.FC.AA", "PAK.FC.AA",
                              "PAK.FC.AA", "PAK.FC.AA"),
      wound_class       = wc(c("1", "1", "1", "2", "3")),
      primary_closure   = c(FALSE, FALSE, TRUE, TRUE, FALSE),
      implant           = c(FALSE, FALSE, TRUE, FALSE, FALSE)))

  cells <- neoipcr:::.surgery_procedure_cells(ds)

  expect_named(cells,
               c("event_key", "patient_key", "department_key",
                 "pro_cat", "pro_stratum"))
  expect_identical(
    cells$pro_cat,
    factor(c("inguinal_umbilical_hernia_repair",
             rep("abdominal_surgery", 4)),
           levels = c(.procedure_group_levels, "not_surgery", "no_group")))
  # event 1: class I, not closed primarily, no tract of its group opens: the
  # group's remainder (no stratum).  event 2: class I, not closed primarily:
  # remainder again.  event 3: class I closed primarily with an implant.
  # event 4: class II.  event 5: class III.
  expect_identical(
    as.character(cells$pro_stratum),
    c(NA, NA, "clean_with_implant", "clean_contaminated",
      "contaminated_or_dirty"))
  expect_identical(cells$department_key, c(1L, 1L, 1L, 2L, 2L))
})

# An SSI the candidates of one date share counts once: in the overall row, in
# the group's row only where those candidates share the group, and in the
# stratum's row only where they also share the stratum (§13.10.1).
test_that("an SSI attributed to one procedure falls in its group and stratum", {
  wc <- \(v) factor(v, levels = c("1", "2", "3", "4"))
  ds <- make_test_ds(
    patients = make_test_patients(1),
    enrollments = make_test_enrollments(1),
    events = make_test_events(
      n = 2, enrollment_keys = c(1L, 1L), patient_keys = c(1L, 1L),
      event_type_keys = c("pro", "ssi"),
      occurredAt = as.Date("2024-01-01") + c(10L, 15L),
      enrollment_department_key = c(1L, 1L)),
    surgeryData = make_test_surgery_data(
      1L, main_procedure_code = "PAK.FC.AA", wound_class = wc("2")),
    ssiData = make_test_ssi_data(
      2L, infection_type = attrib_ssi_type("1"), infection_present = FALSE))

  num <- neoipcr:::.ssi_numerator_cells(ds)

  expect_identical(nrow(num), 1L)
  expect_identical(num$department_key, 1L)
  expect_identical(as.character(num$shared_group), "abdominal_surgery")
  expect_identical(as.character(num$shared_stratum), "clean_contaminated")
})

test_that("an SSI two candidates of different groups share names no shared group or stratum", {
  ds <- attrib_ds(
    procedures = list(
      attrib_procedure(day = 10L, main = "PAK.FC.AA"),
      attrib_procedure(day = 10L, main = "PAM.MK.AA")),
    ssis = list(attrib_ssi(day = 15L, type = "1", present = FALSE)))

  num <- neoipcr:::.ssi_numerator_cells(ds)

  expect_identical(nrow(num), 1L)
  # No group and no stratum: it rides the overall row alone.
  expect_identical(num$shared_group, factor(NA, levels = .procedure_group_levels))
  expect_identical(as.character(num$shared_stratum), NA_character_)
  # Both attributed procedures are default surgery forms (wound class I, not
  # closed primarily) that stand in no stratum, yet the candidates span two
  # groups and share none, so it reaches no group's remainder — it rides the
  # overall row. Reading the remainder from every candidate, not the attributed
  # procedure, is what keeps it out of a remainder it cannot reach.
  expect_false(num$all_in_remainder)
})

test_that("two SSIs two same-group candidates share land in the shared group and stratum at their depths", {
  wc <- \(v) factor(v, levels = c("1", "2", "3", "4"))
  ds <- make_test_ds(
    patients = make_test_patients(1),
    enrollments = make_test_enrollments(1),
    events = make_test_events(
      n = 4, enrollment_keys = rep(1L, 4), patient_keys = rep(1L, 4),
      event_type_keys = c("pro", "pro", "ssi", "ssi"),
      occurredAt = as.Date("2024-01-01") + c(10L, 10L, 15L, 20L),
      enrollment_department_key = rep(1L, 4)),
    surgeryData = make_test_surgery_data(
      1:2, main_procedure_code = c("PAK.FC.AA", "PAK.FC.AA"),
      wound_class = wc(c("2", "2"))),
    ssiData = make_test_ssi_data(
      3:4, infection_type = attrib_ssi_type(c("1", "2")),
      infection_present = c(FALSE, FALSE)))

  num <- neoipcr:::.ssi_numerator_cells(ds)

  expect_identical(nrow(num), 2L)
  expect_identical(as.character(num$shared_group),
                   c("abdominal_surgery", "abdominal_surgery"))
  expect_identical(as.character(num$shared_stratum),
                   c("clean_contaminated", "clean_contaminated"))
  expect_identical(as.character(num$infection_type), c("1", "2"))
})

test_that("an SSI dated on a stay of another department takes its attributed procedure's department", {
  # One patient, two stays: a clean-contaminated procedure in department 1, and an
  # SSI five days later dated on a stay in department 2. The attribution reaches
  # the procedure by patient, so the SSI's cell stands in the procedure's
  # department (§13.10.1): the rate counts the infection against the surgery it
  # follows, not against wherever its own form was filed. Reading the department
  # from the SSI's dated stay would give department 2 here, unseen by any test
  # whose SSI sits in the same department as its procedure.
  wc <- \(v) factor(v, levels = c("1", "2", "3", "4"))
  ds <- make_test_ds(
    patients = make_test_patients(1),
    enrollments = make_test_enrollments(2, patient_keys = c(1L, 1L)),
    events = make_test_events(
      n = 2, enrollment_keys = c(1L, 2L), patient_keys = c(1L, 1L),
      event_type_keys = c("pro", "ssi"),
      occurredAt = as.Date("2024-01-01") + c(10L, 15L),
      enrollment_department_key = c(1L, 2L)),
    surgeryData = make_test_surgery_data(
      1L, main_procedure_code = "PAK.FC.AA", wound_class = wc("2")),
    ssiData = make_test_ssi_data(
      2L, infection_type = attrib_ssi_type("1"), infection_present = FALSE))

  num <- neoipcr:::.ssi_numerator_cells(ds)

  expect_identical(nrow(num), 1L)
  # The attributed procedure, not the SSI's stay, decides the department.
  expect_identical(unname(num$department_key), 1L)
})

# --- The stored attribution slot ---------------------------------------------

test_that("the SSI numerator attributes over what a dataset without the stored attribution holds", {
  # A persisted dataset predating the slot is attributed as it always was,
  # on what it holds.
  # NEOIPC-PERMANENT(dataset-format): the fallback it pins is the reader
  # `.ssi_attribution_source()` in R/ssi-attribution.R.
  ds <- attrib_ds(procedures = list(attrib_procedure(day = 10L)),
                  ssis = list(attrib_ssi(day = 15L)))
  expect_null(ds$ssiAttribution)

  num <- neoipcr:::.ssi_numerator_cells(ds)
  expect_identical(nrow(num), 1L)
})

test_that("the SSI numerator counts the stored attribution's rows the events do not carry", {
  # The SSI stands on a stay outside the dataset: only the slot row names it,
  # attributed to the one procedure the dataset holds.
  ds <- attrib_ds(procedures = list(attrib_procedure(day = 10L)))
  ds$ssiAttribution <- attrib_slot_row(event_key = 2L, day = 15L,
                                       attributed_key = 1L)

  num <- neoipcr:::.ssi_numerator_cells(ds)
  expect_identical(nrow(num), 1L)
  expect_identical(unname(num$department_key), 1L)
  expect_identical(as.character(num$shared_group),
                   "inguinal_umbilical_hernia_repair")
})

test_that("the SSI numerator leaves out the stored attribution's ineligible and flagged rows", {
  ds <- attrib_ds(procedures = list(attrib_procedure(day = 10L)))
  ds$ssiAttribution <- dplyr::bind_rows(
    # Voided, so ineligible: attributed but out of the rate.
    attrib_slot_row(event_key = 2L, day = 15L, attributed_key = 1L,
                    eligible = FALSE, voided = TRUE),
    # A repeat the import's pass flagged: out of the tables and the rate.
    attrib_slot_row(event_key = 3L, day = 40L, attributed_key = 1L,
                    flagged = 49L),
    # The plain row beside them: the two above leave this single one.
    attrib_slot_row(event_key = 4L, day = 20L, attributed_key = 1L))

  num <- neoipcr:::.ssi_numerator_cells(ds)
  expect_identical(nrow(num), 1L)
  expect_identical(num$event_key[[1L]], 4L)
})
