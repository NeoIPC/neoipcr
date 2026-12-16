test_that("get_ssi_rate_table builds the overall, depth, group, stratum and remainder rows", {
  wc <- \(v) factor(v, levels = c("1", "2", "3", "4"))
  # Five surgical procedures and four SSIs, all one patient and department.
  # P1-P3 are abdominal clean-contaminated procedures on day 5; P4 is an
  # abdominal remainder (wound class I, not closed primarily) on day 20; P5 is
  # an inguinal remainder on day 60. The two superficial SSIs on day 10 each
  # reach the day-5 procedures as their same-date candidates (P1-P3 share each,
  # counted once per SSI); the deep SSI on day 25 follows P4; the organ/space
  # SSI on day 65 follows P5. The clean-contaminated stratum therefore holds the
  # two day-10 SSIs, the abdominal remainder one, the inguinal remainder one.
  # Each SSI's attributed candidates share one group, so each reaches exactly
  # one group row.
  ds <- make_test_ds(
    patients = make_test_patients(1),
    enrollments = make_test_enrollments(1),
    events = make_test_events(
      n = 9, enrollment_keys = rep(1L, 9), patient_keys = rep(1L, 9),
      event_type_keys = c(rep("pro", 5), rep("ssi", 4)),
      occurredAt = as.Date("2024-01-01") +
        c(5L, 5L, 5L, 20L, 60L, 10L, 10L, 25L, 65L),
      enrollment_department_key = rep(1L, 9)),
    surgeryData = make_test_surgery_data(
      1:5,
      main_procedure_code = c("PAK.FC.AA", "PAK.FC.AA", "PAK.FC.AA",
                              "PAK.FC.AA", "PAM.MK.AA"),
      wound_class       = wc(c("2", "2", "2", "1", "1")),
      primary_closure   = c(TRUE, TRUE, TRUE, FALSE, FALSE),
      implant           = rep(FALSE, 5)),
    ssiData = make_test_ssi_data(
      6:9, infection_type = attrib_ssi_type(c("1", "1", "2", "3")),
      infection_present = rep(FALSE, 4)))

  tbl <- get_ssi_rate_table(ds)

  # Every procedure group stands, in .procedure_group_levels order, the empty
  # ones at 0 procedures and no rate; only abdominal and inguinal carry a
  # stratum or remainder beneath them (§13.10.2, §13.10.4).
  expect_identical(
    tbl$row_kind,
    c("overall", "depth", "depth", "depth",
      "group", "group", "group",
      "group", "stratum", "remainder",
      "group",
      "group", "remainder",
      "group", "group"))
  expect_identical(
    as.character(tbl$level),
    c(NA_character_, "superficial_incisional", "deep_incisional", "organ_space",
      "neurosurgery", "cardiac_great_vessel_surgery", "non_cardiac_thoracic_surgery",
      "abdominal_surgery", "clean_contaminated", NA_character_,
      "abdominal_wall_surgery",
      "inguinal_umbilical_hernia_repair", NA_character_,
      "head_neck_upper_airway_surgery", "skin_soft_tissue_urogenital_surgery"))
  # Every row here is overall, a depth, a group, or a stratum/remainder whose
  # parent is its group; only a stratum or remainder names a parent group, and
  # both of those sit under abdominal and inguinal, already checked by level.
  expect_identical(
    as.character(tbl$parent_group),
    c(NA_character_, NA_character_, NA_character_, NA_character_,
      NA_character_, NA_character_, NA_character_,
      NA_character_, "abdominal_surgery", "abdominal_surgery",
      NA_character_,
      NA_character_, "inguinal_umbilical_hernia_repair",
      NA_character_, NA_character_))
  # overall: 5 procedures; depths ride them; abdominal 4 (3 clean-contaminated
  # + 1 remainder); inguinal 1 (a remainder); the other six groups empty.
  expect_identical(
    tbl$n_procedures,
    c(5L, 5L, 5L, 5L,
      0L, 0L, 0L,
      4L, 3L, 1L,
      0L,
      1L, 1L,
      0L, 0L))
  # 4 eligible SSIs: 2 superficial in the clean-contaminated stratum (the day-10
  # pair, each shared by the three day-5 procedures and counted once), 1 deep in
  # the abdominal remainder (the day-20 procedure), 1 organ/space in the
  # inguinal remainder (the day-60 procedure).
  expect_identical(
    tbl$n_ssi,
    c(4L, 2L, 1L, 1L,
      0L, 0L, 0L,
      3L, 2L, 1L,
      0L,
      1L, 1L,
      0L, 0L))
  # No SSI is present at surgery, so every row's present-at-surgery count is 0
  # (§13.10.3).
  expect_identical(tbl$n_present_at_surgery, rep(0L, 15L))
  # The overall rate is 4 SSIs per 5 procedures, per 100 (§13.10.3).
  expect_equal(tbl$pooled[[1]], 80)
  # A row the effective SSI count leaves below 16 carries the flag.
  expect_true(all(tbl$sparse_data))
})

test_that("a group with no procedure shows 0 procedures and no rate", {
  ds <- make_test_ds(
    patients = make_test_patients(1),
    enrollments = make_test_enrollments(1),
    events = make_test_events(
      n = 1, enrollment_keys = 1L, patient_keys = 1L,
      event_type_keys = "pro", occurredAt = as.Date("2024-01-01"),
      enrollment_department_key = 1L),
    surgeryData = make_test_surgery_data(1L, main_procedure_code = "PAM.MK.AA"))

  tbl <- get_ssi_rate_table(ds)
  # The one inguinal procedure stands; a group with no procedure stands at 0
  # procedures, no SSI, and no rate: the pooled rate is NA, not 0, so no
  # interval prints for it (§13.10.4).
  empty <- tbl[tbl$row_kind == "group" & tbl$level == "neurosurgery", ]
  expect_identical(unname(empty$n_procedures), 0L)
  expect_identical(unname(empty$n_ssi), 0L)
  expect_true(is.na(empty$pooled))
  expect_true(is.na(empty$ci_lower) && is.na(empty$ci_upper))
})

test_that("an SSI whose candidates split across a group's strata reaches the group row alone", {
  # Two abdominal procedures on one day: one clean-contaminated (class II,
  # closed primarily), one in the remainder (class I, not closed primarily). A
  # superficial SSI ten days later reaches both as its same-date candidates, so
  # the candidates share the group but fall in two different levels: a stratum
  # and the remainder. The SSI counts in the abdominal group total and neither
  # of those rows: an SSI shared across strata rides the group row alone, and an
  # SSI reaches the remainder row only when every candidate of its date stands in
  # no stratum (§13.10.1).
  wc <- \(v) factor(v, levels = c("1", "2", "3", "4"))
  ds <- make_test_ds(
    patients = make_test_patients(1),
    enrollments = make_test_enrollments(1),
    events = make_test_events(
      n = 3, enrollment_keys = rep(1L, 3), patient_keys = rep(1L, 3),
      event_type_keys = c("pro", "pro", "ssi"),
      occurredAt = as.Date("2024-01-01") + c(5L, 5L, 15L),
      enrollment_department_key = rep(1L, 3)),
    surgeryData = make_test_surgery_data(
      1:2, main_procedure_code = c("PAK.FC.AA", "PAK.FC.AA"),
      wound_class = wc(c("2", "1")), primary_closure = c(TRUE, FALSE),
      implant = c(FALSE, FALSE)),
    ssiData = make_test_ssi_data(
      3L, infection_type = attrib_ssi_type("1"),
      infection_present = FALSE))

  tbl <- get_ssi_rate_table(ds)
  group <- tbl[tbl$row_kind == "group" &
                 tbl$level == "abdominal_surgery", ]
  stratum <- tbl[tbl$row_kind == "stratum" &
                   tbl$parent_group == "abdominal_surgery", ]
  remainder <- tbl[tbl$row_kind == "remainder" &
                     tbl$parent_group == "abdominal_surgery", ]

  expect_identical(unname(group$n_procedures), 2L)
  expect_identical(unname(group$n_ssi), 1L)
  # The shared SSI reaches neither the clean-contaminated stratum it touches by
  # one candidate nor the remainder it touches by the other.
  expect_identical(unname(stratum$n_ssi), 0L)
  expect_identical(unname(remainder$n_ssi), 0L)
})

test_that("a remainder's interval rests on its own patients, not its group's", {
  # Nine patients each hold an abdominal remainder procedure; four of them also a
  # clean-contaminated one. The remainder SSIs cluster in four patients, so the
  # remainder's own design effect (nine patient clusters, df 8) exceeds 1. Its
  # interval must be the gamma interval of the remainder's counts divided by that
  # effect — not the group's wider-clustered effect, and not the d = 1 fallback.
  # Relabelling the remainder onto its group, or falling back to a design effect
  # of 1, moves the bounds off the pair pinned below (§13.1.4 item 4, §13.10.1).
  wc <- \(v) factor(v, levels = c("1", "2", "3", "4"))
  # events: 9 remainder procs (day 5) + 4 stratum procs (day 20), then SSIs.
  pk <- c(1:9, 1:4,                              # procedures
          rep(1:4, each = 3), 1, 2)              # 12 remainder + 2 stratum SSIs
  et <- c(rep("pro", 13), rep("ssi", 14))
  day <- c(rep(5L, 9), rep(20L, 4),
           rep(12:14, 4), 26L, 27L)
  ds <- make_test_ds(
    patients = make_test_patients(9),
    enrollments = make_test_enrollments(9, patient_keys = 1:9),
    events = make_test_events(
      n = length(pk), enrollment_keys = pk,
      patient_keys = pk, event_type_keys = et,
      occurredAt = as.Date("2024-01-01") + day,
      enrollment_department_key = rep(1L, length(pk))),
    surgeryData = make_test_surgery_data(
      1:13, main_procedure_code = rep("PAK.FC.AA", 13),
      wound_class = wc(c(rep("1", 9), rep("2", 4))),
      primary_closure = c(rep(FALSE, 9), rep(TRUE, 4)),
      implant = rep(FALSE, 13)),
    ssiData = make_test_ssi_data(
      14:27, infection_type = attrib_ssi_type(rep("1", 14)),
      infection_present = rep(FALSE, 14)))

  tbl <- get_ssi_rate_table(ds)
  remainder <- tbl[tbl$row_kind == "remainder" &
                     tbl$parent_group == "abdominal_surgery", ]

  expect_identical(unname(remainder$n_procedures), 9L)
  expect_identical(unname(remainder$n_ssi), 12L)
  # The remainder's own clustered interval; the group's differs (its stratum
  # procedures and their SSIs change the clustering), so a borrowed group effect
  # could not print this pair.
  expect_equal(unname(remainder$ci_lower), 40.85031, tolerance = 1e-4)
  expect_equal(unname(remainder$ci_upper), 321.1426, tolerance = 1e-4)
})

test_that("a present-at-surgery SSI split across a stratum and the remainder reaches the group total alone", {
  # A present-at-surgery SSI reaches a clean-contaminated procedure and a
  # remainder procedure on one day. Its candidates share the group but fall in two
  # levels, so by the sharing rule it rides the group total alone — exactly as the
  # rate's own counts do. Placing the present-at-surgery count by "shares the group
  # and names no stratum" (a shared stratum is NA too) would drop it into the
  # remainder as well, counting it twice and in a row it cannot reach (§13.10.3,
  # §13.10.1). Both procedures leave with the SSI, so the group keeps no procedure.
  wc <- \(v) factor(v, levels = c("1", "2", "3", "4"))
  ds <- make_test_ds(
    patients = make_test_patients(1),
    enrollments = make_test_enrollments(1),
    events = make_test_events(
      n = 3, enrollment_keys = rep(1L, 3), patient_keys = rep(1L, 3),
      event_type_keys = c("pro", "pro", "ssi"),
      occurredAt = as.Date("2024-01-01") + c(5L, 5L, 5L),
      enrollment_department_key = rep(1L, 3)),
    surgeryData = make_test_surgery_data(
      1:2, main_procedure_code = c("PAK.FC.AA", "PAK.FC.AA"),
      wound_class = wc(c("2", "1")), primary_closure = c(TRUE, FALSE),
      implant = c(FALSE, FALSE)),
    ssiData = make_test_ssi_data(
      3L, infection_type = attrib_ssi_type("1"), infection_present = TRUE))

  tbl <- get_ssi_rate_table(ds)
  group <- tbl[tbl$row_kind == "group" & tbl$level == "abdominal_surgery", ]
  remainder <- tbl[tbl$row_kind == "remainder" &
                     tbl$parent_group == "abdominal_surgery", ]

  expect_identical(unname(group$n_present_at_surgery), 1L)
  # The candidates split across a stratum and no stratum, so the SSI reaches no
  # remainder: reading the present remainder from that split (NA stratum) would
  # wrongly give it a count here.
  expect_identical(unname(remainder$n_present_at_surgery), 0L)
})

test_that("a stratum whose only procedure leaves keeps its row at 0 procedures with no rate", {
  # One clean-contaminated procedure on day 5 carries a present-at-surgery SSI,
  # and a same-day contaminated procedure rides out with it as its candidate; a
  # contaminated procedure on day 6 stands. After the exclusions the clean-
  # contaminated stratum has no procedure left, yet §13.10.4 counts a cell empty
  # only before the exclusions, so its row stands at 0 procedures and no rate
  # rather than vanishing. Deciding the rows after the exclusions, as a
  # denominator built from the surviving procedures alone would, drops the row.
  # The present-at-surgery SSI reaches the group total (its candidates share the
  # group but, spanning two strata, no stratum), which stands as one procedure.
  wc <- \(v) factor(v, levels = c("1", "2", "3", "4"))
  ds <- make_test_ds(
    patients = make_test_patients(1),
    enrollments = make_test_enrollments(1),
    events = make_test_events(
      n = 4, enrollment_keys = rep(1L, 4), patient_keys = rep(1L, 4),
      event_type_keys = c("pro", "pro", "pro", "ssi"),
      occurredAt = as.Date("2024-01-01") + c(5L, 5L, 6L, 5L),
      enrollment_department_key = rep(1L, 4)),
    surgeryData = make_test_surgery_data(
      1:3, main_procedure_code = c("PAK.FC.AA", "PAK.FC.AA", "PAK.FC.AA"),
      wound_class = wc(c("2", "3", "3")), primary_closure = rep(TRUE, 3),
      implant = rep(FALSE, 3)),
    ssiData = make_test_ssi_data(
      4L, infection_type = attrib_ssi_type("1"), infection_present = TRUE))

  tbl <- get_ssi_rate_table(ds)
  cc <- tbl[tbl$row_kind == "stratum" & tbl$level == "clean_contaminated", ]
  dirty <- tbl[tbl$row_kind == "stratum" & tbl$level == "contaminated_or_dirty", ]
  group <- tbl[tbl$row_kind == "group" & tbl$level == "abdominal_surgery", ]

  # The stratum whose procedures all left stands at 0 procedures, no rate: it
  # would be gone had the rows been decided after the exclusions. The stratum
  # with the standing day-6 procedure keeps its one procedure.
  expect_identical(nrow(cc), 1L)
  expect_identical(unname(cc$n_procedures), 0L)
  expect_true(is.na(cc$pooled))
  expect_identical(unname(dirty$n_procedures), 1L)
  # The present-at-surgery SSI rides the group total, which keeps its standing
  # day-6 procedure and the one count it lost to the leaving pair.
  expect_identical(unname(group$n_procedures), 1L)
  expect_identical(unname(group$n_present_at_surgery), 1L)
})

test_that("a present-at-surgery SSI whose candidates share no group rides the overall row alone", {
  # A present-at-surgery SSI reaches an abdominal procedure and an inguinal one on
  # the same day, so its candidates share no group. Placing the count by the
  # attributed procedure would drop it into the abdominal group row (its
  # attributed procedure); placing it by the shared levels, as the rate does, keeps
  # it in the overall row alone, where no group row holds it (§13.10.3, §13.10.1).
  wc <- \(v) factor(v, levels = c("1", "2", "3", "4"))
  ds <- make_test_ds(
    patients = make_test_patients(1),
    enrollments = make_test_enrollments(1),
    events = make_test_events(
      n = 3, enrollment_keys = rep(1L, 3), patient_keys = rep(1L, 3),
      event_type_keys = c("pro", "pro", "ssi"),
      occurredAt = as.Date("2024-01-01") + c(5L, 5L, 5L),
      enrollment_department_key = rep(1L, 3)),
    surgeryData = make_test_surgery_data(
      1:2, main_procedure_code = c("PAK.FC.AA", "PAM.MK.AA"),
      wound_class = wc(c("2", "2")), primary_closure = rep(TRUE, 2),
      implant = rep(FALSE, 2)),
    ssiData = make_test_ssi_data(
      3L, infection_type = attrib_ssi_type("1"), infection_present = TRUE))

  tbl <- get_ssi_rate_table(ds)
  overall <- tbl[tbl$row_kind == "overall", ]
  abdominal <- tbl[tbl$row_kind == "group" &
                     tbl$level == "abdominal_surgery", ]
  inguinal <- tbl[tbl$row_kind == "group" &
                    tbl$level == "inguinal_umbilical_hernia_repair", ]

  expect_identical(unname(overall$n_present_at_surgery), 1L)
  expect_identical(unname(abdominal$n_present_at_surgery), 0L)
  expect_identical(unname(inguinal$n_present_at_surgery), 0L)
})

test_that("a split across strata reaches the group row alone when the remainder procedure has the lower key", {
  # The mirror of the split above, with the two same-day procedures in the other
  # key order: the remainder procedure (class I) is 1, the clean-contaminated one
  # (class II) is 2. The attribution takes the lower key, so this SSI is now
  # attributed to the remainder procedure. Reading the remainder from that one
  # attributed procedure would count the SSI in the remainder row here and not in
  # the other order — the count would follow the keys. Reading it from every
  # candidate keeps it out of the remainder both ways: it shares the group but
  # not a stratum, so it rides the group row alone (§13.10.1).
  wc <- \(v) factor(v, levels = c("1", "2", "3", "4"))
  ds <- make_test_ds(
    patients = make_test_patients(1),
    enrollments = make_test_enrollments(1),
    events = make_test_events(
      n = 3, enrollment_keys = rep(1L, 3), patient_keys = rep(1L, 3),
      event_type_keys = c("pro", "pro", "ssi"),
      occurredAt = as.Date("2024-01-01") + c(5L, 5L, 15L),
      enrollment_department_key = rep(1L, 3)),
    surgeryData = make_test_surgery_data(
      1:2, main_procedure_code = c("PAK.FC.AA", "PAK.FC.AA"),
      wound_class = wc(c("1", "2")), primary_closure = c(FALSE, TRUE),
      implant = c(FALSE, FALSE)),
    ssiData = make_test_ssi_data(
      3L, infection_type = attrib_ssi_type("1"),
      infection_present = FALSE))

  tbl <- get_ssi_rate_table(ds)
  group <- tbl[tbl$row_kind == "group" &
                 tbl$level == "abdominal_surgery", ]
  stratum <- tbl[tbl$row_kind == "stratum" &
                   tbl$parent_group == "abdominal_surgery", ]
  remainder <- tbl[tbl$row_kind == "remainder" &
                     tbl$parent_group == "abdominal_surgery", ]

  expect_identical(unname(group$n_procedures), 2L)
  expect_identical(unname(group$n_ssi), 1L)
  # The attributed procedure is the remainder one here, yet the SSI reaches no
  # remainder row: the other candidate is in a stratum, so the candidates share
  # no stratum and it rides the group total.
  expect_identical(unname(stratum$n_ssi), 0L)
  expect_identical(unname(remainder$n_ssi), 0L)
})

test_that("an SSI shared across two groups rides the overall row alone, not either group", {
  # One day holds two procedures of different groups: an abdominal
  # clean-contaminated one and an inguinal one in its remainder. A superficial
  # SSI nine days later reaches both as its same-date candidates, so its
  # candidates share no group: it rides the overall row and neither group row.
  # The group rows therefore need not sum to the overall, and dropping the
  # overall SSI whose shared group is absent would go unseen without this test
  # (§13.10.1, §13.10.2).
  wc <- \(v) factor(v, levels = c("1", "2", "3", "4"))
  ds <- make_test_ds(
    patients = make_test_patients(1),
    enrollments = make_test_enrollments(1),
    events = make_test_events(
      n = 3, enrollment_keys = rep(1L, 3), patient_keys = rep(1L, 3),
      event_type_keys = c("pro", "pro", "ssi"),
      occurredAt = as.Date("2024-01-01") + c(5L, 5L, 14L),
      enrollment_department_key = rep(1L, 3)),
    surgeryData = make_test_surgery_data(
      1:2, main_procedure_code = c("PAK.FC.AA", "PAM.MK.AA"),
      wound_class = wc(c("2", "1")), primary_closure = c(TRUE, FALSE),
      implant = c(FALSE, FALSE)),
    ssiData = make_test_ssi_data(
      3L, infection_type = attrib_ssi_type("1"),
      infection_present = FALSE))

  tbl <- get_ssi_rate_table(ds)
  overall <- tbl[tbl$row_kind == "overall", ]
  abdominal <- tbl[tbl$row_kind == "group" &
                     tbl$level == "abdominal_surgery", ]
  inguinal <- tbl[tbl$row_kind == "group" &
                    tbl$level == "inguinal_umbilical_hernia_repair", ]

  # The SSI counts once in the overall row and nowhere in the two group rows
  # whose shared group it lacks.
  expect_identical(unname(overall$n_ssi), 1L)
  expect_identical(unname(abdominal$n_ssi), 0L)
  expect_identical(unname(inguinal$n_ssi), 0L)
})

test_that("the dataset edition keeps its interval on the fallback of a design effect of 1", {
  # One department, one patient. Three clean-contaminated procedures on day 5;
  # a superficial SSI on day 10 and a deep SSI on day 15, each reaching all
  # three day-5 procedures as its same-date candidates (counted once per SSI).
  # Three procedures, two SSIs, in one patient: the patient is the only cluster,
  # so the design effect cannot be estimated and the figure falls back to a
  # design effect of 1 (§13.1.4 item 4) — the gamma interval stands, it is not
  # dropped.
  wc <- \(v) factor(v, levels = c("1", "2", "3", "4"))
  ds <- make_test_ds(
    patients = make_test_patients(1),
    enrollments = make_test_enrollments(1),
    events = make_test_events(
      n = 5, enrollment_keys = rep(1L, 5), patient_keys = rep(1L, 5),
      event_type_keys = c(rep("pro", 3), rep("ssi", 2)),
      occurredAt = as.Date("2024-01-01") + c(5L, 5L, 5L, 10L, 15L),
      enrollment_department_key = rep(1L, 5)),
    surgeryData = make_test_surgery_data(
      1:3, main_procedure_code = rep("PAK.FC.AA", 3),
      wound_class = wc(rep("2", 3)), primary_closure = rep(TRUE, 3),
      implant = rep(FALSE, 3)),
    ssiData = make_test_ssi_data(
      4:5, infection_type = attrib_ssi_type(c("1", "2")),
      infection_present = rep(FALSE, 2)))

  tbl <- get_ssi_rate_table(ds)
  overall <- tbl[tbl$row_kind == "overall", ]

  expect_identical(unname(overall$n_procedures), 3L)
  expect_identical(unname(overall$n_ssi), 2L)
  pooled <- unname(overall$pooled)
  expect_equal(pooled, 2 / 3 * 100)
  # The design effect cannot be estimated (one patient), so the figure stands on
  # the fallback of a design effect of 1: the interval is exactly the gamma
  # interval of 2 SSIs over 3 procedures per 100, not one widened by any effect
  # (§13.1.4 item 4). An effect above 1 would divide both the SSI and the
  # procedure count, widening the gamma interval by moving the lower bound down
  # and the upper bound up; the exact 2-over-3 bounds pinned below therefore
  # stand for the fallback effect of 1, not a widened one.
  expect_equal(unname(overall$ci_lower), 8.073642618, tolerance = 1e-6)
  expect_equal(unname(overall$ci_upper), 240.8229223, tolerance = 1e-6)
})

# ssi_guard_ds, the full-tier dataset this file's guard test lowers one import
# option of, stands in helper-ssi-attribution.R, shared with the reference
# edition's guard test.

test_that("the dataset edition carries the wired figure columns of its own rows", {
  # §13.1.2: every row of the wired table stores the effective count its
  # flags test, the degrees of freedom of the design effect its interval
  # rests on, the marker for a figure without one, the low-degrees-of-
  # freedom and few-patients flags, and the count of patients standing
  # behind its denominator. Here the clusters are the row's patients
  # (§13.1.4 item 4). The fixture is the reference edition's department
  # fixture: eight patients of three procedures each in four departments,
  # ten SSIs on department 1's two patients.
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

  tbl <- get_ssi_rate_table(ds, use_cache = FALSE)
  expect_true(all(c("effective_value", "ci_df", "no_interval", "df_low",
                    "few_patients", "n_contributing_patients") %in%
                    names(tbl)))
  overall <- tbl[tbl$row_kind == "overall", ]
  de <- neoipcr:::.design_effect(c(5, 5, 0, 0, 0, 0, 0, 0), rep(3, 8),
                                 family = "poisson")
  expect_identical(de$status, "ok")
  # The fixture's degrees of freedom stand below the eight the flag tests,
  # the fact that makes the df_low expectation below discriminating.
  expect_lt(round(de$df, 6), 8)
  # The effective count divides the row's ten SSIs by the very patient
  # effect its interval divides by, and its degrees of freedom are that
  # effect's own.
  expect_equal(unname(overall$effective_value), unname(10 / de$effect))
  expect_equal(unname(overall$ci_df), unname(de$df))
  expect_false(unname(overall$no_interval))
  expect_identical(unname(overall$n_contributing_patients), 8L)
  expect_true(unname(overall$few_patients))
  expect_identical(unname(overall$df_low), round(de$df, 6) < 8)
  # A depth row that holds no SSI keeps its zero as an effective count:
  # the flag tests the count, not the procedures (§13.1.2), so the row is
  # sparse on its zero while the eight patients of the overall row's
  # procedures stand behind its denominator. With no SSI the patient
  # effect estimates nothing, so the row carries no degrees of freedom
  # and keeps the interval of the plain zero over 24 procedures.
  deep <- tbl[tbl$row_kind == "depth" & tbl$level == "deep_incisional", ]
  expect_equal(unname(deep$effective_value), 0)
  expect_true(unname(deep$sparse_data))
  expect_false(unname(deep$no_interval))
  expect_identical(unname(deep$n_contributing_patients), 8L)
  expect_true(is.na(unname(deep$ci_df)))
  expect_false(unname(deep$df_low))
  # A group the dataset holds no procedure of estimates nothing: the wired
  # no-cluster row, flagged sparse, the department side few-patient at
  # zero patients, and nothing behind its denominator.
  empty <- tbl[tbl$row_kind == "group" & tbl$n_procedures == 0L, ]
  expect_gt(nrow(empty), 0L)
  expect_true(all(empty$no_interval))
  expect_true(all(is.na(empty$effective_value)))
  expect_true(all(is.na(empty$ci_df)))
  expect_true(all(empty$sparse_data))
  expect_false(any(empty$df_low))
  expect_true(all(empty$few_patients))
  expect_true(all(empty$n_contributing_patients == 0L))
})

test_that("get_ssi_rate_table refuses an import below each tier its cells read, naming it", {
  # The cells read four tiers: the full event tier for the events columns, whose
  # `patient_key` and `enrollment_department_key` additionally need the patient
  # and department tiers not `"no"`, and the full enrolment tier for the `status`
  # the cancelled-stay exclusion reads (§13.10.1). Each import below its tier
  # must abort with the actionable import-options refusal naming the option, not
  # a tidyselect error deep in the cells or a miscounted cancelled stay. Enrolment
  # lowers to "pseudo" rather than "no": the exclusion's `status` stands only at
  # the full tier, so a pseudonymized import sits below it and must be refused,
  # exactly as the below-"no" tiers are.
  lowered <- list(
    include_patient    = "no",
    include_enrollment = "pseudo",
    include_event      = "pseudo",
    include_department = "no")
  for (option in names(lowered)) {
    ds <- ssi_guard_ds()
    ds$metadata$dataset_options[[option]] <- lowered[[option]]
    cnd <- expect_error(
      get_ssi_rate_table(ds, use_cache = FALSE),
      class = "neoipcr_unmet_import_options")
    expect_match(conditionMessage(cnd), option, fixed = TRUE)
  }
})
