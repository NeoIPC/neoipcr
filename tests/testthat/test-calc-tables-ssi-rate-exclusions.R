test_that("a procedure with an SSI present at surgery leaves the denominator with it", {
  # One procedure, one SSI recorded present at its surgery: the SSI and its
  # procedure leave, so nothing is left to take a rate.
  ds <- attrib_ds(
    procedures = list(attrib_procedure(day = 5L, main = "PAK.FC.AA")),
    ssis = list(attrib_ssi(day = 10L, type = "1", present = TRUE)))

  tbl <- get_ssi_rate_table(ds)
  overall <- tbl[tbl$row_kind == "overall", ]

  expect_identical(unname(overall$n_procedures), 0L)
  expect_identical(unname(overall$n_ssi), 0L)
  expect_true(is.na(overall$pooled))
  # The SSI present at surgery leaves the rate with its procedure but stands in
  # the table's count of them (§13.10.3).
  expect_identical(unname(overall$n_present_at_surgery), 1L)
})

test_that("only the present-at-surgery procedure leaves, its eligible peer stands", {
  # The day-5 procedure carries an eligible SSI; the day-20 one carries a
  # present-at-surgery SSI. The second leaves with its SSI; the first stays, so
  # the rate is the one eligible SSI over that one procedure.
  wc <- \(v) factor(v, levels = c("1", "2", "3", "4"))
  ds <- make_test_ds(
    patients = make_test_patients(1),
    enrollments = make_test_enrollments(1),
    events = make_test_events(
      n = 4, enrollment_keys = rep(1L, 4), patient_keys = rep(1L, 4),
      event_type_keys = c("pro", "pro", "ssi", "ssi"),
      occurredAt = as.Date("2024-01-01") + c(5L, 20L, 10L, 25L),
      enrollment_department_key = rep(1L, 4)),
    surgeryData = make_test_surgery_data(
      1:2, main_procedure_code = c("PAK.FC.AA", "PAK.FC.AA"),
      wound_class = wc(c("2", "2")), primary_closure = c(TRUE, TRUE)),
    ssiData = make_test_ssi_data(
      3:4, infection_type = attrib_ssi_type(c("1", "1")),
      infection_present = c(FALSE, TRUE)))

  tbl <- get_ssi_rate_table(ds)
  overall <- tbl[tbl$row_kind == "overall", ]

  expect_identical(unname(overall$n_procedures), 1L)
  expect_identical(unname(overall$n_ssi), 1L)
  expect_equal(unname(overall$pooled), 100)
  # The eligible SSI's rate stands; the present-at-surgery one leaves but is
  # counted, so the row holds one SSI of each kind.
  expect_identical(unname(overall$n_present_at_surgery), 1L)
})

test_that("a same-date candidate of a present-at-surgery procedure leaves too", {
  # Two procedures of one date; the SSI present at surgery is shared by both,
  # so both candidates leave and their eligible SSI leaves with them.
  wc <- \(v) factor(v, levels = c("1", "2", "3", "4"))
  ds <- make_test_ds(
    patients = make_test_patients(1),
    enrollments = make_test_enrollments(1),
    events = make_test_events(
      n = 4, enrollment_keys = rep(1L, 4), patient_keys = rep(1L, 4),
      event_type_keys = c("pro", "pro", "ssi", "ssi"),
      occurredAt = as.Date("2024-01-01") + c(5L, 5L, 10L, 10L),
      enrollment_department_key = rep(1L, 4)),
    surgeryData = make_test_surgery_data(
      1:2, main_procedure_code = c("PAK.FC.AA", "PAK.FC.AA"),
      wound_class = wc(c("2", "2")), primary_closure = c(TRUE, TRUE)),
    ssiData = make_test_ssi_data(
      3:4, infection_type = attrib_ssi_type(c("1", "1")),
      infection_present = c(FALSE, TRUE)))

  tbl <- get_ssi_rate_table(ds)
  overall <- tbl[tbl$row_kind == "overall", ]

  expect_identical(unname(overall$n_procedures), 0L)
  expect_identical(unname(overall$n_ssi), 0L)
  # Only the SSI present at surgery counts here; the eligible one leaves with
  # its removed procedure but was never present at surgery, so the count is 1.
  expect_identical(unname(overall$n_present_at_surgery), 1L)
})

test_that("an unpaired procedure on the date of a death-form end leaves the denominator", {
  # §13.10.1: a procedure on the date of a completed surveillance-end
  # form recording death leaves the rate. Here one such procedure carries no SSI
  # (unpaired to the attribution) and still leaves the denominator, while an
  # earlier procedure with its own eligible SSI stands.
  ds <- attrib_ds(
    procedures = list(
      attrib_procedure(day = 5L, main = "PAK.FC.AA"),
      attrib_procedure(day = 30L, main = "PAK.FC.AA")),
    ssis = list(attrib_ssi(day = 15L, type = "1", present = FALSE)),
    death = 30L)

  tbl <- get_ssi_rate_table(ds)
  overall <- tbl[tbl$row_kind == "overall", ]

  # The death-date procedure leaves and the earlier one stands with its SSI, so
  # the rate is the one eligible SSI over the one remaining procedure.
  expect_identical(unname(overall$n_procedures), 1L)
  expect_identical(unname(overall$n_ssi), 1L)
  expect_equal(unname(overall$pooled), 100)
})

# The present-at-surgery placement and the leaving set (§13.10.1, §13.10.3). A
# present-at-surgery SSI attributed to a procedure that left stands in the rows
# its same-date candidates reach: its stratum and group when they share one, the
# overall and depth rows alone when they share no group. A voided present-at-
# surgery SSI counts nowhere. An SSI the rate counts lets every same-date
# candidate leave together, and the outcome is the same in either key order.

test_that("a present-at-surgery SSI on the date of death places on its stratum", {
  # A clean-contaminated procedure, a present-at-surgery SSI, and a death form,
  # all on day 30: the SSI pairs the death-date procedure, and its
  # present-at-surgery count follows the sharing rule the rate uses onto the
  # clean-contaminated stratum and the abdominal group, not the overall row alone.
  wc <- \(v) factor(v, levels = c("1", "2", "3", "4"))
  ds <- make_test_ds(
    patients = make_test_patients(1), enrollments = make_test_enrollments(1),
    events = make_test_events(n = 3L, enrollment_keys = rep(1L, 3L),
      patient_keys = rep(1L, 3L), event_type_keys = c("pro", "ssi", "end"),
      occurredAt = as.Date("2024-01-01") + c(30L, 30L, 30L),
      enrollment_department_key = rep(1L, 3L)),
    surgeryData = make_test_surgery_data(1L, main_procedure_code = "PAK.FC.AA",
      wound_class = wc("2"), primary_closure = TRUE),
    ssiData = make_test_ssi_data(2L, infection_type = attrib_ssi_type("1"),
      infection_present = TRUE),
    surveillanceEndData = make_test_surveillance_end_data(3L,
      reason = factor("2", levels = c("1", "2"))))
  tbl <- get_ssi_rate_table(ds)
  group <- tbl[tbl$row_kind == "group" & tbl$level == "abdominal_surgery", ]
  stratum <- tbl[tbl$row_kind == "stratum" &
                   tbl$parent_group == "abdominal_surgery" &
                   tbl$level == "clean_contaminated", ]
  overall <- tbl[tbl$row_kind == "overall", ]
  expect_identical(unname(overall$n_present_at_surgery), 1L)
  expect_identical(unname(group$n_present_at_surgery), 1L)
  expect_identical(unname(stratum$n_present_at_surgery), 1L)
})

test_that("the present-at-surgery placement reads the shared verdict the slot stored", {
  # A stored slot row places its present-at-surgery SSI by the shared group the
  # import left in the slot, not a verdict re-derived from the dataset's cells.
  # Recomputed, this SSI stands on the abdominal clean-contaminated stratum (the
  # test above); a stored verdict naming the inguinal hernia group sends the count
  # there instead, off the abdominal rows, so the count follows the slot.
  wc <- \(v) factor(v, levels = c("1", "2", "3", "4"))
  ds <- make_test_ds(
    patients = make_test_patients(1), enrollments = make_test_enrollments(1),
    events = make_test_events(n = 3L, enrollment_keys = rep(1L, 3L),
      patient_keys = rep(1L, 3L), event_type_keys = c("pro", "ssi", "end"),
      occurredAt = as.Date("2024-01-01") + c(30L, 30L, 30L),
      enrollment_department_key = rep(1L, 3L)),
    surgeryData = make_test_surgery_data(1L, main_procedure_code = "PAK.FC.AA",
      wound_class = wc("2"), primary_closure = TRUE),
    ssiData = make_test_ssi_data(2L, infection_type = attrib_ssi_type("1"),
      infection_present = TRUE),
    surveillanceEndData = make_test_surveillance_end_data(3L,
      reason = factor("2", levels = c("1", "2"))))
  ds$ssiAttribution <-
    attrib_slot_row(event_key = 2L, day = 30L, attributed_key = 1L,
                    present = TRUE, eligible = TRUE,
                    from_other_period = FALSE) |>
    dplyr::mutate(
      shared_group = factor("inguinal_umbilical_hernia_repair",
                            levels = .procedure_group_levels),
      shared_stratum = factor(NA_character_, levels = .ssi_stratum_levels),
      all_in_remainder = FALSE)
  tbl <- get_ssi_rate_table(ds)
  overall <- tbl[tbl$row_kind == "overall", ]
  inguinal <- tbl[tbl$row_kind == "group" &
                    tbl$level == "inguinal_umbilical_hernia_repair", ]
  abdominal <- tbl[tbl$row_kind == "group" &
                     tbl$level == "abdominal_surgery", ]
  expect_identical(unname(overall$n_present_at_surgery), 1L)
  expect_identical(unname(inguinal$n_present_at_surgery), 1L)
  expect_identical(unname(abdominal$n_present_at_surgery), 0L)
})

test_that("a present-at-surgery SSI on the date of death places on the remainder", {
  # The death-date pair is a procedure in no stratum (not closed): its
  # present-at-surgery count stands on the abdominal group and its remainder.
  wc <- \(v) factor(v, levels = c("1", "2", "3", "4"))
  ds <- make_test_ds(
    patients = make_test_patients(1), enrollments = make_test_enrollments(1),
    events = make_test_events(n = 3L, enrollment_keys = rep(1L, 3L),
      patient_keys = rep(1L, 3L), event_type_keys = c("pro", "ssi", "end"),
      occurredAt = as.Date("2024-01-01") + c(30L, 30L, 30L),
      enrollment_department_key = rep(1L, 3L)),
    surgeryData = make_test_surgery_data(1L, main_procedure_code = "PAK.FC.AA",
      wound_class = wc("1"), primary_closure = FALSE),
    ssiData = make_test_ssi_data(2L, infection_type = attrib_ssi_type("1"),
      infection_present = TRUE),
    surveillanceEndData = make_test_surveillance_end_data(3L,
      reason = factor("2", levels = c("1", "2"))))
  tbl <- get_ssi_rate_table(ds)
  group <- tbl[tbl$row_kind == "group" & tbl$level == "abdominal_surgery", ]
  remainder <- tbl[tbl$row_kind == "remainder" &
                     tbl$parent_group == "abdominal_surgery", ]
  expect_identical(unname(group$n_present_at_surgery), 1L)
  expect_identical(unname(remainder$n_present_at_surgery), 1L)
})

test_that("a death pair beside a procedure no group takes rides the overall row", {
  # Two procedures on the death date, one abdominal and one that takes no group:
  # the pair shares no group, so its present-at-surgery count stands only in the
  # overall and depth rows, not in any group, stratum, or remainder row.
  wc <- \(v) factor(v, levels = c("1", "2", "3", "4"))
  ds <- make_test_ds(
    patients = make_test_patients(1), enrollments = make_test_enrollments(1),
    events = make_test_events(n = 4L, enrollment_keys = rep(1L, 4L),
      patient_keys = rep(1L, 4L), event_type_keys = c("pro", "pro", "ssi", "end"),
      occurredAt = as.Date("2024-01-01") + c(30L, 30L, 30L, 30L),
      enrollment_department_key = rep(1L, 4L)),
    surgeryData = make_test_surgery_data(1:2,
      main_procedure_code = c("PAK.FC.AA", "ZZZ.ZZ.ZZ"),
      wound_class = wc(c("2", "2")), primary_closure = c(TRUE, TRUE)),
    ssiData = make_test_ssi_data(3L, infection_type = attrib_ssi_type("1"),
      infection_present = TRUE),
    surveillanceEndData = make_test_surveillance_end_data(4L,
      reason = factor("2", levels = c("1", "2"))))
  tbl <- get_ssi_rate_table(ds)
  overall <- tbl[tbl$row_kind == "overall", ]
  depth <- tbl[tbl$row_kind == "depth" & tbl$level == "superficial_incisional", ]
  group <- tbl[tbl$row_kind == "group" & tbl$level == "abdominal_surgery", ]
  expect_identical(unname(overall$n_present_at_surgery), 1L)
  expect_identical(unname(depth$n_present_at_surgery), 1L)
  expect_identical(unname(group$n_present_at_surgery), 0L)
})

test_that("a death pair across two groups rides the overall row alone", {
  # The death-date pair spans abdominal and inguinal surgery: no shared group, so
  # the present-at-surgery count stands only in the overall and depth rows.
  wc <- \(v) factor(v, levels = c("1", "2", "3", "4"))
  ds <- make_test_ds(
    patients = make_test_patients(1), enrollments = make_test_enrollments(1),
    events = make_test_events(n = 4L, enrollment_keys = rep(1L, 4L),
      patient_keys = rep(1L, 4L), event_type_keys = c("pro", "pro", "ssi", "end"),
      occurredAt = as.Date("2024-01-01") + c(30L, 30L, 30L, 30L),
      enrollment_department_key = rep(1L, 4L)),
    surgeryData = make_test_surgery_data(1:2,
      main_procedure_code = c("PAK.FC.AA", "PAM.MK.AA"),
      wound_class = wc(c("2", "2")), primary_closure = c(TRUE, TRUE)),
    ssiData = make_test_ssi_data(3L, infection_type = attrib_ssi_type("1"),
      infection_present = TRUE),
    surveillanceEndData = make_test_surveillance_end_data(4L,
      reason = factor("2", levels = c("1", "2"))))
  tbl <- get_ssi_rate_table(ds)
  abdominal <- tbl[tbl$row_kind == "group" & tbl$level == "abdominal_surgery", ]
  inguinal <- tbl[tbl$row_kind == "group" &
                    tbl$level == "inguinal_umbilical_hernia_repair", ]
  overall <- tbl[tbl$row_kind == "overall", ]
  expect_identical(unname(overall$n_present_at_surgery), 1L)
  expect_identical(unname(abdominal$n_present_at_surgery), 0L)
  expect_identical(unname(inguinal$n_present_at_surgery), 0L)
})

test_that("a death pair split across a stratum and the remainder rides the group alone", {
  # Two death-date procedures, one clean-contaminated and one in no stratum (not
  # closed): the pair shares the abdominal group but no stratum, so its
  # present-at-surgery count rides the group total alone, not the stratum or the
  # remainder. The count is the same in either key order, read from the
  # candidates' shared levels rather than the lower attributed key.
  wc <- \(v) factor(v, levels = c("1", "2", "3", "4"))
  build <- function(closed_first) {
    classes <- if (closed_first) c("2", "1") else c("1", "2")
    closed <- if (closed_first) c(TRUE, FALSE) else c(FALSE, TRUE)
    make_test_ds(
      patients = make_test_patients(1), enrollments = make_test_enrollments(1),
      events = make_test_events(n = 4L, enrollment_keys = rep(1L, 4L),
        patient_keys = rep(1L, 4L), event_type_keys = c("pro", "pro", "ssi", "end"),
        occurredAt = as.Date("2024-01-01") + c(30L, 30L, 30L, 30L),
        enrollment_department_key = rep(1L, 4L)),
      surgeryData = make_test_surgery_data(1:2,
        main_procedure_code = rep("PAK.FC.AA", 2L),
        wound_class = wc(classes), primary_closure = closed),
      ssiData = make_test_ssi_data(3L, infection_type = attrib_ssi_type("1"),
        infection_present = TRUE),
      surveillanceEndData = make_test_surveillance_end_data(4L,
        reason = factor("2", levels = c("1", "2"))))
  }
  for (closed_first in c(TRUE, FALSE)) {
    tbl <- get_ssi_rate_table(build(closed_first))
    group <- tbl[tbl$row_kind == "group" & tbl$level == "abdominal_surgery", ]
    stratum <- tbl[tbl$row_kind == "stratum" &
                     tbl$parent_group == "abdominal_surgery" &
                     tbl$level == "clean_contaminated", ]
    remainder <- tbl[tbl$row_kind == "remainder" &
                       tbl$parent_group == "abdominal_surgery", ]
    expect_identical(unname(group$n_present_at_surgery), 1L)
    expect_identical(unname(stratum$n_present_at_surgery), 0L)
    expect_identical(unname(remainder$n_present_at_surgery), 0L)
  }
})

test_that("a present-at-surgery count stands above 0 on a stratum and a remainder", {
  # A group keeps a standing remainder procedure; a present-at-surgery SSI's
  # candidates all stand in the clean-contaminated stratum and another's all in
  # the remainder. Both counts stand above 0 on their row; both SSIs are
  # superficial, so the depth rows carry both on superficial incisional, matching
  # the overall row's 2.
  wc <- \(v) factor(v, levels = c("1", "2", "3", "4"))
  ds <- make_test_ds(
    patients = make_test_patients(1), enrollments = make_test_enrollments(1),
    events = make_test_events(
      n = 5L, enrollment_keys = rep(1L, 5L), patient_keys = rep(1L, 5L),
      event_type_keys = c("pro", "pro", "pro", "ssi", "ssi"),
      occurredAt = as.Date("2024-01-01") + c(5L, 20L, 25L, 20L, 25L),
      enrollment_department_key = rep(1L, 5L)),
    surgeryData = make_test_surgery_data(1:3,
      main_procedure_code = rep("PAK.FC.AA", 3L),
      wound_class = wc(c("1", "2", "1")),
      primary_closure = c(FALSE, TRUE, FALSE)),
    ssiData = make_test_ssi_data(4:5,
      infection_type = attrib_ssi_type(c("1", "1")),
      infection_present = c(TRUE, TRUE)))
  tbl <- get_ssi_rate_table(ds)
  stratum <- tbl[tbl$row_kind == "stratum" &
                   tbl$parent_group == "abdominal_surgery" &
                   tbl$level == "clean_contaminated", ]
  remainder <- tbl[tbl$row_kind == "remainder" &
                     tbl$parent_group == "abdominal_surgery", ]
  depths <- tbl[tbl$row_kind == "depth", ]
  overall <- tbl[tbl$row_kind == "overall", ]
  expect_identical(unname(stratum$n_present_at_surgery), 1L)
  expect_identical(unname(remainder$n_present_at_surgery), 1L)
  expect_identical(unname(overall$n_present_at_surgery), 2L)
  expect_identical(unname(depths$n_present_at_surgery[depths$level == "superficial_incisional"]), 2L)
  expect_identical(unname(depths$n_present_at_surgery[depths$level != "superficial_incisional"]),
                   c(0L, 0L))
})

test_that("same-date procedures leave together once one leaves for a present-at-surgery SSI", {
  # An implant procedure A and a plain procedure B on one day; a deep SSI present
  # at surgery that only A's implant window holds (so A leaves as present at
  # surgery), and a superficial SSI held by both. The record cannot tell which of
  # them the shared SSI belongs to, so once A leaves B leaves with it: the row has
  # 0 procedures, and only the present-at-surgery SSI is counted. The outcome is
  # the same in either key order.
  wc <- \(v) factor(v, levels = c("1", "2", "3", "4"))
  build <- function(deep_first) {
    # deep_first picks which SSI holds the lower event key; both orders agree.
    types <- if (deep_first) c("2", "1") else c("1", "2")
    present <- if (deep_first) c(TRUE, FALSE) else c(FALSE, TRUE)
    # day 65 for the deep SSI (implant window), day 30 for the superficial one;
    # the keys run over the two procedures, then the two SSIs.
    days <- if (deep_first) c(65L, 30L) else c(30L, 65L)
    make_test_ds(
      patients = make_test_patients(1), enrollments = make_test_enrollments(1),
      events = make_test_events(
        n = 4L, enrollment_keys = rep(1L, 4L), patient_keys = rep(1L, 4L),
        event_type_keys = c("pro", "pro", "ssi", "ssi"),
        occurredAt = as.Date("2024-01-01") + c(5L, 5L, days),
        enrollment_department_key = rep(1L, 4L)),
      surgeryData = make_test_surgery_data(1:2,
        main_procedure_code = rep("PAK.FC.AA", 2L),
        wound_class = wc(c("2", "2")),
        implant = c(TRUE, FALSE)),
      ssiData = make_test_ssi_data(3:4,
        infection_type = attrib_ssi_type(types),
        infection_present = present))
  }
  for (deep_first in c(TRUE, FALSE)) {
    tbl <- get_ssi_rate_table(build(deep_first))
    overall <- tbl[tbl$row_kind == "overall", ]
    expect_identical(unname(overall$n_procedures), 0L)
    expect_identical(unname(overall$n_ssi), 0L)
    expect_identical(unname(overall$n_present_at_surgery), 1L)
  }
})

test_that("a voided present-at-surgery SSI leaves no peer and is not counted", {
  # A present-at-surgery SSI that the attribution voids was never in the rate, so it
  # seeds no removal and `n_present_at_surgery` does not count it (§13.10.1: a voided
  # SSI removes nothing). Procedure A (day 5, grouped) carries the eligible
  # present-at-surgery SSI X (day 10) and leaves. Procedure C (day 15, a code no group
  # takes) and grouped procedure D (also day 15) are the same-date candidates of the
  # later present-at-surgery SSI P (day 25); C's date voids P, so P is not one the
   # rate counts. D is a grouped candidate of P that nothing else removes, and the only
   # same-date candidate the denominator holds (procedure C takes no group, so it stands
   # in no cell): seeding the leaving set from the voided P would drop D and take the
   # overall row to 0 procedures; because P seeds nothing, D stands at 1. Only the eligible
  # present-at-surgery SSIs seed the removal, and X alone counts present, so every row
  # holds one present-at-surgery SSI, not two.
  wc <- \(v) factor(v, levels = c("1", "2", "3", "4"))
  ds <- make_test_ds(
    patients = make_test_patients(1), enrollments = make_test_enrollments(1),
    events = make_test_events(n = 5L, enrollment_keys = rep(1L, 5L),
      patient_keys = rep(1L, 5L),
      event_type_keys = c("pro", "pro", "pro", "ssi", "ssi"),
      occurredAt = as.Date("2024-01-01") + c(5L, 15L, 15L, 10L, 25L),
      enrollment_department_key = rep(1L, 5L)),
    surgeryData = make_test_surgery_data(1:3,
      main_procedure_code = c("PAK.FC.AA", "ZZZ.ZZ.ZZ", "PAK.FC.AA"),
      wound_class = wc(c("2", "2", "2")), primary_closure = c(TRUE, TRUE, TRUE)),
    ssiData = make_test_ssi_data(4:5, infection_type = attrib_ssi_type(c("1", "1")),
      infection_present = c(TRUE, TRUE)))
  tbl <- get_ssi_rate_table(ds)
  group <- tbl[tbl$row_kind == "group" & tbl$level == "abdominal_surgery", ]
  stratum <- tbl[tbl$row_kind == "stratum" &
                   tbl$parent_group == "abdominal_surgery" &
                   tbl$level == "clean_contaminated", ]
  overall <- tbl[tbl$row_kind == "overall", ]
  # D stands: the voided P seeds no removal, so the grouped candidate it would have
  # pulled in is kept. Dropping the eligibility guard on the leaving-set seed drops
  # grouped D, taking both rows to 0 procedures (procedure C takes no group, so it
  # stands in no cell and its removal would change nothing).
  expect_identical(unname(overall$n_procedures), 1L)
  expect_identical(unname(group$n_procedures), 1L)
  expect_identical(unname(overall$n_present_at_surgery), 1L)
  expect_identical(unname(group$n_present_at_surgery), 1L)
  expect_identical(unname(stratum$n_present_at_surgery), 1L)
})

test_that("a voided present-at-surgery SSI attributed to a leaving procedure is not counted", {
  # The eligibility filter of the present-at-surgery count is pinned here: a
  # voided present-at-surgery SSI must place no count even when it is attributed
  # to a procedure that left. Procedure A (day 5, grouped) carries the eligible
  # present-at-surgery SSI X (day 10) and leaves; ungrouped procedure C (day 15)
  # voids the later present-at-surgery SSI P (day 25), which the attribution
  # attributes to A. A's leaving puts P's attributed procedure in the removed set,
  # so only the eligible-or-death-procedure filter keeps the voided P out of the
  # count. Replacing that filter with TRUE counts P too, taking the overall
  # n_present_at_surgery to 2 (§13.10.1: a voided SSI is not one the rate counts).
  ds <- attrib_ds(
    procedures = list(
      attrib_procedure(day = 5L, main = "PAK.FC.AA"),
      attrib_procedure(day = 15L, main = "ZZZ.ZZ.ZZ")),
    ssis = list(
      attrib_ssi(day = 10L, type = "1", present = TRUE),
      attrib_ssi(day = 25L, type = "1", present = TRUE)))
  tbl <- get_ssi_rate_table(ds)
  overall <- tbl[tbl$row_kind == "overall", ]
  expect_identical(unname(overall$n_present_at_surgery), 1L)
})

test_that("a voided non-present SSI does not pull its co-holder into the leaving set", {
  # The leaving set closes only over the SSIs the rate counts. Implant procedure A
  # and plain procedure B are both abdominal on day 5, and an ungrouped procedure C
  # stands on day 10. A deep SSI on day 45, present at surgery, lies in A's implant
  # window alone (B's 30-day window holds only to day 34) and is voided by no one
  # (C's 30-day window reaches only to day 39), so it seeds A. A superficial SSI on
  # day 15 is held by
  # both A and B but is voided by C and is not present at surgery, so it is not one
  # the rate counts and must not carry B into the removal. B therefore stands: the
  # overall row holds 1 procedure, not 0. §13.10.1.
  wc <- \(v) factor(v, levels = c("1", "2", "3", "4"))
  build <- function(deep_first) {
    # deep_first gives the deep present-at-surgery SSI the lower event key.
    days <- if (deep_first) c(45L, 15L) else c(15L, 45L)
    types <- if (deep_first) c("2", "1") else c("1", "2")
    present <- if (deep_first) c(TRUE, FALSE) else c(FALSE, TRUE)
    make_test_ds(
      patients = make_test_patients(1), enrollments = make_test_enrollments(1),
      events = make_test_events(n = 5L, enrollment_keys = rep(1L, 5L),
        patient_keys = rep(1L, 5L), event_type_keys = c("pro", "pro", "pro", "ssi", "ssi"),
        occurredAt = as.Date("2024-01-01") + c(5L, 5L, 10L, days),
        enrollment_department_key = rep(1L, 5L)),
      surgeryData = make_test_surgery_data(1:3,
        main_procedure_code = c("PAK.FC.AA", "PAK.FC.AA", "ZZZ.ZZ.ZZ"),
        wound_class = wc(c("2", "2", "2")), implant = c(TRUE, FALSE, FALSE),
        primary_closure = c(TRUE, TRUE, TRUE)),
      ssiData = make_test_ssi_data(4:5, infection_type = attrib_ssi_type(types),
        infection_present = present))
  }
  for (deep_first in c(TRUE, FALSE)) {
    tbl <- get_ssi_rate_table(build(deep_first))
    overall <- tbl[tbl$row_kind == "overall", ]
    expect_identical(unname(overall$n_procedures), 1L)
    expect_identical(unname(overall$n_present_at_surgery), 1L)
  }
})
