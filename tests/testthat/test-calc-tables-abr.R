test_that("a department's own ABR row keeps every patient's days when it tested the category, and gives no figure to a row it tested nowhere", {
  # One department of four patients on 100 patient-days each: patient 1's
  # Escherichia coli is 3GCR-resistant and tested, patient 2's Klebsiella
  # pneumoniae is applicable but untested, patients 3 and 4 hold no infection.
  # The department tested the 3GCR category (patient 1), so every 3GCR row it
  # applies to keeps all four patients' 400 days, the patients standing as the
  # figure's clusters. The Klebsiella pneumoniae row, whose only detection the
  # department left untested, gets no figure rather than a reassuring zero over
  # a shrunken denominator.
  own <- calculate_department_data(
    make_abr_leave_out_test_ds(), use_cache = FALSE)
  for (table in c("abr_infection_rate_table",
                  "abr_infection_rate_ontology_table")) {
    t <- dplyr::filter(own[[table]], .data$abr == "3gcr", .data$group == "Total")
    expect_equal(nrow(t), 1L, info = table)
    expect_equal(t$total, 400L, info = table)
    expect_equal(t$n, 1L, info = table)
    expect_equal(t$n_contributing_patients, 4L, info = table)
  }
  leaf <- dplyr::filter(
    own$abr_infection_rate_ontology_table,
    .data$abr == "3gcr",
    .data$node_id == "LPSN|species/klebsiella-pneumoniae")
  expect_equal(nrow(leaf), 1L)
  expect_equal(leaf$total, 0L)
  expect_equal(leaf$n, 0L)
  expect_true(is.na(leaf$pooled))
  expect_true(is.na(leaf$ci_upper))
})

test_that("a reference's ABR row leaves a department it tested nowhere out, and the department's own table agrees on the denominator", {
  # The reference table already stood at the department, and the leave-out fix
  # must not over-apply there: the department keeps all 400 days for the rows it
  # tested and drops out of the Klebsiella pneumoniae row it tested nowhere,
  # matching the department's own table on the total. It stands 3 times, since a
  # reference shows a row from 3 departments on.
  ds <- repeat_departments(make_abr_leave_out_test_ds())
  ref <- calculate_reference_data(ds, use_cache = FALSE)
  total <- dplyr::filter(
    ref$abr_infection_rate_table, .data$abr == "3gcr", .data$group == "Total")
  expect_equal(nrow(total), 1L)
  expect_equal(total$total, 1200L)
  leaf <- dplyr::filter(
    ref$abr_infection_rate_ontology_table,
    .data$abr == "3gcr",
    .data$node_id == "LPSN|species/klebsiella-pneumoniae")
  expect_equal(nrow(leaf), 1L)
  expect_equal(leaf$total, 0L)
  expect_true(is.na(leaf$pooled))
})

test_that("a department that tested a row's infectious agent keeps all its days even at a zero count", {
  # The same department, with a second K. pneumoniae on patient 3 tested and
  # susceptible. The department now tests the Klebsiella pneumoniae row, which
  # keeps all 400 days at 0 over 400 with an interval, rather than losing a
  # figure to the leave-out.
  own <- calculate_department_data(
    make_abr_leave_out_test_ds(test_klebsiella = TRUE), use_cache = FALSE)
  leaf <- dplyr::filter(
    own$abr_infection_rate_ontology_table,
    .data$abr == "3gcr",
    .data$node_id == "LPSN|species/klebsiella-pneumoniae")
  expect_equal(nrow(leaf), 1L)
  expect_equal(leaf$total, 400L)
  expect_equal(leaf$n, 0L)
  expect_equal(leaf$pooled, 0)
  expect_false(is.na(leaf$ci_upper))
  expect_equal(leaf$n_contributing_patients, 4L)
})

test_that("a patient who spans a left-out and a testing department keeps the testing department's days and stays one cluster", {
  # Patient 1 stays in department 1, which tests none of the 3GCR row and
  # leaves it, and in department 2, which tests its own detection and keeps it.
  # The leave-out stands at the department, so only department 1's days leave
  # the row: patient 1 keeps their department 2 stay's days and stands as one
  # cluster, and every 3GCR row the infectious agent lies beneath divides the two
  # department-2 stays' 200 patient-days over patients 1 and 3 - not the 100
  # over 1 that removing the patient whole would give. The leave-out's join
  # stays silent, too.
  expect_no_warning(
    own <- calculate_department_data(
      make_abr_two_departments_leave_out_test_ds(), use_cache = FALSE))
  ontology <- dplyr::filter(
    own$abr_infection_rate_ontology_table, .data$abr == "3gcr")
  expect_gt(nrow(ontology), 1L)
  expect_equal(ontology$total, rep(200L, nrow(ontology)))
  expect_equal(ontology$n, rep(0L, nrow(ontology)))
  expect_equal(ontology$n_contributing_patients, rep(2L, nrow(ontology)))
  total <- dplyr::filter(
    own$abr_infection_rate_table, .data$abr == "3gcr", .data$group == "Total")
  expect_equal(nrow(total), 1L)
  expect_equal(total$total, 200L)
  expect_equal(total$n, 0L)
  expect_equal(total$n_contributing_patients, 2L)
})

test_that("a resistant infection in a left-out department leaves the department's own figure even where its patient is kept", {
  # Patient 1's department 1 stay holds a 3GCR-resistant Staphylococcus aureus
  # and department 1 leaves the 3GCR row (its only applicable detection is
  # untested). Patient 1 is kept for their department 2 stay, so taking the
  # numerator at the patient would carry that left-out department's resistance
  # onto the rows S. aureus lies beneath and the Total. The leave-out stands at
  # the department, so the infection leaves with it: the kept department 2 holds
  # no 3GCR resistance, and every 3GCR row divides its 200 patient-days over
  # patients 1 and 3 at zero infections.
  expect_no_warning(
    own <- calculate_department_data(
      make_abr_two_departments_leave_out_resistant_test_ds(), use_cache = FALSE))
  ontology <- dplyr::filter(
    own$abr_infection_rate_ontology_table, .data$abr == "3gcr")
  expect_gt(nrow(ontology), 1L)
  # The row S. aureus stands beneath is present, so the zero asserted on it below
  # is a statement about that row, not an absent one. That a resistance recorded
  # for a category the list does not apply still counts there is pinned by the
  # resistance-rate table's golden in test-calc-tables.R.
  expect_true("LPSN|domain/bacteria" %in% ontology$node_id)
  expect_equal(ontology$total, rep(200L, nrow(ontology)))
  expect_equal(ontology$n, rep(0L, nrow(ontology)))
  expect_equal(ontology$n_contributing_patients, rep(2L, nrow(ontology)))
  total <- dplyr::filter(
    own$abr_infection_rate_table, .data$abr == "3gcr", .data$group == "Total")
  expect_equal(nrow(total), 1L)
  expect_equal(total$total, 200L)
  expect_equal(total$n, 0L)
  expect_equal(total$n_total_only, 0L)
  expect_equal(total$n_contributing_patients, 2L)
})
