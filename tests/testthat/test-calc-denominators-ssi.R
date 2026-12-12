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

test_that("an ACTIVE surgery form stands in no procedure cell of the SSI denominator", {
  # The attribution the rate's numerator rests on reads only completed forms, so
  # §13.10.1 holds the denominator to the same procedures: a surgery form not yet
  # completed, which no SSI can be attributed to, leaves the denominator rather
  # than dividing the rate by a procedure that can never carry an SSI.
  ds <- attrib_ds(
    procedures = list(
      attrib_procedure(day = 10L, main = "PAK.FC.AA"),
      attrib_procedure(day = 11L, main = "PAK.FC.AA")),
    event_st = c("COMPLETED", "ACTIVE"))

  cells <- neoipcr:::.surgery_procedure_cells(ds)

  # Only the completed form's procedure stands; the active one leaves.
  expect_identical(cells$event_key, 1L)
})
