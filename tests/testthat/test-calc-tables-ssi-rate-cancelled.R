test_that("a surgical procedure on a cancelled stay leaves the SSI rate denominator", {
  # §13.10.1: a cancelled stay bases and judges nothing and covers no window.
  # The attribution (the numerator) already skips a cancelled stay's procedure,
  # so the denominator must skip it too: the rate holds the same procedures on
  # both sides. Here two abdominal procedures, one on an uncancelled stay and
  # one on a cancelled stay; the cancelled one leaves, and the two eligible SSIs
  # that follow the uncancelled stay stand over that one procedure.
  wc <- \(v) factor(v, levels = c("1", "2", "3", "4"))
  enst <- attrib_enrollment_status(c("COMPLETED", "CANCELLED"))
  ds <- make_test_ds(
    patients = make_test_patients(2),
    enrollments = make_test_enrollments(2, patient_keys = c(1L, 2L),
                                       status = enst),
    events = make_test_events(
      n = 4, enrollment_keys = c(1L, 2L, 1L, 1L), patient_keys = c(1L, 2L, 1L, 1L),
      event_type_keys = c("pro", "pro", "ssi", "ssi"),
      occurredAt = as.Date("2024-01-01") + c(5L, 5L, 10L, 10L),
      enrollment_department_key = c(1L, 2L, 1L, 1L)),
    surgeryData = make_test_surgery_data(
      1:2, main_procedure_code = c("PAK.FC.AA", "PAK.FC.AA"),
      wound_class = wc(c("2", "2")), primary_closure = c(TRUE, TRUE)),
    ssiData = make_test_ssi_data(
      3:4, infection_type = attrib_ssi_type(c("1", "1")),
      infection_present = c(FALSE, FALSE)))

  tbl <- get_ssi_rate_table(ds)
  overall <- tbl[tbl$row_kind == "overall", ]

  # The patient-1 procedure and its two eligible SSIs stand; the cancelled
  # patient-2 procedure leaves the denominator, and with it nothing of the rate:
  # the numerator and denominator hold the same one procedure.
  expect_identical(unname(overall$n_procedures), 1L)
  expect_identical(unname(overall$n_ssi), 2L)
  expect_equal(unname(overall$pooled), 200)
})
