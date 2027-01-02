# Tests for R/validation-rules-surgical.R — rules 19, 22-24, 66-69, 70-72.
# The attribution the warnings 70 to 72 report rests on R/ssi-attribution.R,
# whose own tests are in test-ssi-attribution.R; the builders they share are
# in helper-ssi-attribution.R.

# --- Rule 19: SSI outside the follow-up window of every surgery ---

ssi_type <- function(x)
  factor(x, levels = c("1", "2", "3"))

event_status <- function(x)
  factor(x, levels = c("ACTIVE", "COMPLETED", "VISITED", "SCHEDULE",
                       "OVERDUE", "SKIPPED"))

# One patient, one enrolment; a surgery on 2024-01-01 (event key 1) and an
# SSI `offset` days later (event key 2). `surgery = FALSE` leaves the patient
# without any procedure; `surgery_dated = FALSE` leaves the procedure without
# a date.
rule_19_ds <- function(offset, infection_type = "1", implant = FALSE,
                       surgery = TRUE, surgery_dated = TRUE) {
  types <- c(if (surgery) "pro", "ssi")
  dates <- as.Date("2024-01-01") + c(if (surgery) 0L, offset)
  if (surgery && !surgery_dated) dates[1] <- NA
  n <- length(types)
  make_test_ds(
    patients    = make_test_patients(1),
    enrollments = make_test_enrollments(1, patient_keys = 1L),
    events = make_test_events(n,
      enrollment_keys = rep(1L, n),
      patient_keys    = rep(1L, n),
      event_type_keys = types,
      occurredAt = dates),
    surgeryData = if (surgery)
      make_test_surgery_data(1L, implant = implant)
    else
      make_test_surgery_data(integer(0)),
    ssiData = make_test_ssi_data(n, infection_type = ssi_type(infection_type)))
}

test_that("rule 19 detects a superficial SSI after the 30-day window", {
  result <- neoipcr:::validation_rule_19(rule_19_ds(35L), NULL)
  expect_equal(nrow(result), 1L)
  expect_declared_context(result)
  expect_equal(result$rule_id, 19L)
  expect_equal(result$event_key, 2L)
  expect_named(result$context[[1]], "infection_type")
  expect_equal(as.character(result$context[[1]]$infection_type), "1")
})

test_that("rule 19 counts the procedure date as day 1 of the window", {
  # The protocol's 30 days run from the procedure date, so the window covers
  # the offsets 0 to 29: an infection on the procedure day is inside it and
  # one 30 days later is the first outside.
  expect_equal(nrow(neoipcr:::validation_rule_19(rule_19_ds(0L), NULL)), 0L)
  expect_equal(nrow(neoipcr:::validation_rule_19(rule_19_ds(20L), NULL)), 0L)
  expect_equal(nrow(neoipcr:::validation_rule_19(rule_19_ds(29L), NULL)), 0L)
  expect_equal(nrow(neoipcr:::validation_rule_19(rule_19_ds(30L), NULL)), 1L)
})

test_that("rule 19 reports an SSI a procedure event without its form row could cover", {
  # A completed, dated surgery event carrying no surgery form row is no form:
  # nothing stands to hold the SSI, and the event must not save the rule's
  # error the way a form's window would.
  ds <- rule_19_ds(10L)
  ds$surgeryData <- ds$surgeryData[0, , drop = FALSE]
  expect_equal(nrow(neoipcr:::validation_rule_19(ds, NULL)), 1L)
})

test_that("rule 19 detects an SSI dated before its only surgery", {
  expect_equal(nrow(neoipcr:::validation_rule_19(rule_19_ds(-1L), NULL)), 1L)
})

# One patient on two enrolments: a surgery on the first (event key 1) and
# an SSI on the second (event key 2) `offset` days after it. The four
# statuses are those of the two forms and the two enrolments; all four
# stand completed by default.
rule_19_status_ds <- function(offset, first_status = "COMPLETED",
                              second_status = "COMPLETED",
                              surgery_status = "COMPLETED",
                              ssi_status = "COMPLETED") {
  enrollment_status <- function(x)
    factor(x, levels = c("ACTIVE", "COMPLETED", "CANCELLED"))
  make_test_ds(
    patients    = make_test_patients(1),
    enrollments = make_test_enrollments(2, patient_keys = c(1L, 1L),
      status = enrollment_status(c(first_status, second_status))),
    events = make_test_events(2,
      enrollment_keys = c(1L, 2L),
      patient_keys    = c(1L, 1L),
      event_type_keys = c("pro", "ssi"),
      occurredAt = as.Date("2024-01-01") + c(0L, offset),
      status = event_status(c(surgery_status, ssi_status))),
    surgeryData = make_test_surgery_data(1L),
    ssiData = make_test_ssi_data(2L, infection_type = ssi_type("1")))
}

test_that("rule 19 reads a not-yet-completed form as neither judgment nor window", {
  # The only procedure is a draft: it opens no window, so the SSI of its
  # stay's twentieth day falls outside every window.
  expect_equal(nrow(neoipcr:::validation_rule_19(
    rule_19_status_ds(20L, surgery_status = "ACTIVE"), NULL)), 1L)
  # The SSI is a draft: no rule judges it, window or none.
  expect_equal(nrow(neoipcr:::validation_rule_19(
    rule_19_status_ds(35L, ssi_status = "ACTIVE"), NULL)), 0L)
})

test_that("rule 19 reads a cancelled stay as neither judgment nor window", {
  # The only procedure stands on a cancelled stay: no window, so the SSI
  # twenty days after it is flagged.
  expect_equal(nrow(neoipcr:::validation_rule_19(
    rule_19_status_ds(20L, first_status = "CANCELLED"), NULL)), 1L)
  # The SSI stands on a cancelled stay: it is judged by no rule.
  expect_equal(nrow(neoipcr:::validation_rule_19(
    rule_19_status_ds(35L, second_status = "CANCELLED"), NULL)), 0L)
})

test_that("rule 19 extends the window to 90 days for a deep infection after an implant", {
  expect_equal(nrow(neoipcr:::validation_rule_19(
    rule_19_ds(60L, infection_type = "2", implant = TRUE), NULL)), 0L)
  expect_equal(nrow(neoipcr:::validation_rule_19(
    rule_19_ds(89L, infection_type = "2", implant = TRUE), NULL)), 0L)
  expect_equal(nrow(neoipcr:::validation_rule_19(
    rule_19_ds(90L, infection_type = "2", implant = TRUE), NULL)), 1L)
  # Without an implant a deep infection keeps the 30-day window.
  expect_equal(nrow(neoipcr:::validation_rule_19(
    rule_19_ds(60L, infection_type = "2", implant = FALSE), NULL)), 1L)
})

test_that("rule 19 reads an implant flag that was not recorded as no implant", {
  expect_equal(nrow(neoipcr:::validation_rule_19(
    rule_19_ds(20L, infection_type = "2", implant = NA), NULL)), 0L)
  expect_equal(nrow(neoipcr:::validation_rule_19(
    rule_19_ds(60L, infection_type = "2", implant = NA), NULL)), 1L)
})

test_that("rule 19 detects an SSI of a patient without any surgery", {
  result <- neoipcr:::validation_rule_19(rule_19_ds(10L, surgery = FALSE), NULL)
  expect_equal(nrow(result), 1L)
})

# One patient, one enrolment; a surgery on each of `surgery_dates` (event
# keys 1..k) and an SSI on `ssi_date` (event key k + 1).
rule_19_multi_ds <- function(surgery_dates, ssi_date) {
  k <- length(surgery_dates)
  make_test_ds(
    patients    = make_test_patients(1),
    enrollments = make_test_enrollments(1, patient_keys = 1L),
    events = make_test_events(k + 1L,
      enrollment_keys = rep(1L, k + 1L),
      patient_keys    = rep(1L, k + 1L),
      event_type_keys = c(rep("pro", k), "ssi"),
      occurredAt = as.Date(c(surgery_dates, ssi_date))),
    surgeryData = make_test_surgery_data(seq_len(k)),
    ssiData     = make_test_ssi_data(k + 1L))
}

test_that("rule 19 accepts an SSI covered by any one of several surgeries", {
  # The first surgery's window has closed, the second's has not.
  expect_equal(nrow(neoipcr:::validation_rule_19(
    rule_19_multi_ds(c("2024-01-01", "2024-02-15"), "2024-03-01"), NULL)), 0L)
  # Both windows have closed: one finding for the infection, not one per
  # surgery.
  result <- neoipcr:::validation_rule_19(
    rule_19_multi_ds(c("2024-01-01", "2024-01-10"), "2024-03-01"), NULL)
  expect_equal(nrow(result), 1L)
  expect_equal(result$event_key, 3L)
})

test_that("rule 19 matches surgeries to the patient they belong to", {
  # The second patient's SSI follows the first patient's surgery in time,
  # but not in person.
  ds <- make_test_ds(
    patients    = make_test_patients(2),
    enrollments = make_test_enrollments(2, patient_keys = c(1L, 2L)),
    events = make_test_events(2,
      enrollment_keys = c(1L, 2L),
      patient_keys    = c(1L, 2L),
      event_type_keys = c("pro", "ssi"),
      occurredAt = as.Date(c("2024-01-01", "2024-01-10"))),
    surgeryData = make_test_surgery_data(1L),
    ssiData     = make_test_ssi_data(2L))
  result <- neoipcr:::validation_rule_19(ds, NULL)
  expect_equal(nrow(result), 1L)
  expect_equal(result$patient_key, 2L)
})

test_that("rule 19 accepts a surgery from another enrolment of the same patient", {
  ds <- make_test_ds(
    patients    = make_test_patients(1),
    enrollments = make_test_enrollments(2,
      patient_keys = c(1L, 1L),
      enrolledAt = as.Date(c("2024-01-01", "2024-01-20"))),
    events = make_test_events(2,
      enrollment_keys = c(1L, 2L),
      patient_keys    = c(1L, 1L),
      event_type_keys = c("pro", "ssi"),
      occurredAt = as.Date(c("2024-01-05", "2024-01-25"))),
    surgeryData = make_test_surgery_data(1L),
    ssiData     = make_test_ssi_data(2L))
  expect_equal(nrow(neoipcr:::validation_rule_19(ds, NULL)), 0L)
})

test_that("rule 19 leaves an SSI without a date alone", {
  expect_equal(nrow(neoipcr:::validation_rule_19(
    rule_19_ds(NA_integer_), NULL)), 0L)
})

test_that("rule 19 places an SSI of unknown type by the windows its implant flag allows", {
  # Inside 30 days every window covers it, whatever the type would be.
  expect_equal(nrow(neoipcr:::validation_rule_19(
    rule_19_ds(10L, infection_type = NA), NULL)), 0L)
  # Beyond 30 days only the implant window can, and only with an implant.
  expect_equal(nrow(neoipcr:::validation_rule_19(
    rule_19_ds(40L, infection_type = NA, implant = FALSE), NULL)), 1L)
  expect_equal(nrow(neoipcr:::validation_rule_19(
    rule_19_ds(40L, infection_type = NA, implant = TRUE), NULL)), 0L)
  expect_equal(nrow(neoipcr:::validation_rule_19(
    rule_19_ds(100L, infection_type = NA, implant = TRUE), NULL)), 1L)
})

test_that("rule 19 treats a surgery without a date as covering nothing", {
  expect_equal(nrow(neoipcr:::validation_rule_19(
    rule_19_ds(10L, surgery_dated = FALSE), NULL)), 1L)
})

test_that("rule 19 honours exceptions", {
  result <- neoipcr:::validation_rule_19(rule_19_ds(35L), make_test_exceptions(19L, event_key = 2L))
  expect_equal(nrow(result), 0L)
})

test_that("rule 19 skips without a warning when the implant flag is absent", {
  ds <- rule_19_ds(35L)
  ds$surgeryData$implant <- NULL
  captured <- capture_neoipcr_log_warns(
    expect_no_warning(neoipcr:::validation_rule_19(ds, NULL)),
    expected = rule_skip_pattern(19L))
  expect_null(captured$value)
})

test_that("rule 19 skips without a warning when the infection type is absent", {
  ds <- rule_19_ds(35L)
  ds$ssiData$infection_type <- NULL
  captured <- capture_neoipcr_log_warns(
    expect_no_warning(neoipcr:::validation_rule_19(ds, NULL)),
    expected = rule_skip_pattern(19L))
  expect_null(captured$value)
})

# --- Rules 22-24: procedure codes that are not valid ICHI codes ---
# Rule 22 = main code, 23 = first side code, 24 = second side code.

surgery_ds <- function(...)
  make_test_ds(
    patients    = make_test_patients(1),
    enrollments = make_test_enrollments(1, patient_keys = 1L),
    events = make_test_events(1,
      enrollment_keys = 1L,
      patient_keys    = 1L,
      event_type_keys = "pro"),
    surgeryData = make_test_surgery_data(1L, ...))

ichi_rules <- list(
  list(rule = 22L, col = "main_procedure_code",   fun = neoipcr:::validation_rule_22),
  list(rule = 23L, col = "side_procedure_code_1", fun = neoipcr:::validation_rule_23),
  list(rule = 24L, col = "side_procedure_code_2", fun = neoipcr:::validation_rule_24)
)

for (entry in ichi_rules) {
  local({
    r   <- entry$rule
    col <- entry$col
    f   <- entry$fun
    with_code <- function(code) do.call(surgery_ds, stats::setNames(list(code), col))

    test_that(paste0("rule ", r, " detects an invalid code in ", col), {
      result <- f(with_code("NOT A CODE"), NULL)
      expect_equal(nrow(result), 1L)
      expect_declared_context(result)
      expect_equal(result$rule_id, r)
      expect_equal(result$event_key, 1L)
      expect_named(result$context[[1]], c("procedure_description", "procedure_code"))
      expect_equal(result$context[[1]]$procedure_code, "NOT A CODE")
    })

    test_that(paste0("rule ", r, " returns no rows for a valid or absent code in ", col), {
      expect_equal(nrow(f(with_code("PZX.AA.JA"), NULL)), 0L)
      expect_equal(nrow(f(with_code(NA_character_), NULL)), 0L)
    })

    test_that(paste0("rule ", r, " honours exceptions"), {
      result <- f(with_code("NOT A CODE"), make_test_exceptions(r, event_key = 1L))
      expect_equal(nrow(result), 0L)
    })

    test_that(paste0("rule ", r, " skips without a warning when ", col, " is absent"), {
      ds <- with_code("NOT A CODE")
      ds$surgeryData[[col]] <- NULL
      captured <- capture_neoipcr_log_warns(
        expect_no_warning(f(ds, NULL)),
        expected = rule_skip_pattern(r))
      expect_null(captured$value)
      # The procedure description travels in the context, so it is read too.
      ds <- with_code("NOT A CODE")
      ds$surgeryData$procedure_description <- NULL
      captured <- capture_neoipcr_log_warns(
        expect_no_warning(f(ds, NULL)),
        expected = rule_skip_pattern(r))
      expect_null(captured$value)
    })
  })
}

# --- Rules 66–69: the placement of a procedure among the groups ---
# Rule 66 = class I with a tract-opening code of its own group, 67 = an
# approach code is all that places the procedure, 68 = a code no group takes
# or the conditional peritoneum code, 69 = a percutaneous abdominal drain
# that asks whether the operation was in fact open.

# One procedure with these codes and this wound class, on one patient and
# enrolment.
procedure_ds <- function(main = NA_character_, side1 = NA_character_,
                         side2 = NA_character_, wound_class = "1") {
  surgery_ds(
    main_procedure_code   = main,
    side_procedure_code_1 = side1,
    side_procedure_code_2 = side2,
    wound_class = factor(wound_class, levels = c("1", "2", "3", "4")))
}

test_that("rule 66 detects a class I procedure whose own group opens a tract", {
  # The alimentary tract through an abdominal code, and the urinary tract
  # through a urogenital one: a class I dressing of the closure does not
  # make them clean.
  result <- neoipcr:::validation_rule_66(procedure_ds("KBF.LI.AA"), NULL)
  expect_equal(nrow(result), 1L)
  expect_declared_context(result)
  expect_equal(result$rule_id, 66L)
  expect_equal(result$event_key, 1L)
  expect_named(result$context[[1]], c("wound_class", "procedure_code"))
  expect_equal(as.character(result$context[[1]]$wound_class), "1")
  expect_equal(result$context[[1]]$procedure_code, "KBF.LI.AA")
  expect_equal(nrow(neoipcr:::validation_rule_66(
    procedure_ds("NAM.MK.AA"), NULL)), 1L)
  expect_equal(nrow(neoipcr:::validation_rule_66(
    procedure_ds("JBA.MK.AA"), NULL)), 1L)
  # A recorded tract-opening stem inside an expression is found as the bare
  # code is, and reported by its stem.
  result <- neoipcr:::validation_rule_66(procedure_ds("KBF.LI.AA&XK9K"), NULL)
  expect_equal(nrow(result), 1L)
  expect_equal(result$context[[1]]$procedure_code, "KBF.LI.AA")
})

test_that("rule 66 leaves a class I procedure alone when nothing of its group opens a tract", {
  # A hernia repair opens no tract.
  expect_equal(nrow(neoipcr:::validation_rule_66(
    procedure_ds("PAM.MK.AA"), NULL)), 0L)
  # A wound class higher than I is already placed with the classed wounds.
  expect_equal(nrow(neoipcr:::validation_rule_66(
    procedure_ds("KBF.LI.AA", wound_class = "2"), NULL)), 0L)
  expect_equal(nrow(neoipcr:::validation_rule_66(
    procedure_ds("KBF.LI.AA", wound_class = "3"), NULL)), 0L)
  # A code whose tract is unclear raises nothing.
  expect_equal(nrow(neoipcr:::validation_rule_66(
    procedure_ds("KBF.FA.AA"), NULL)), 0L)
  # A tract opened by a code of another group is no code of this procedure's
  # own group: the procedure joins the thoracic group, whose own code opens
  # no tract.
  expect_equal(nrow(neoipcr:::validation_rule_66(
    procedure_ds("MCX.MK.AA", "KBF.LI.AA"), NULL)), 0L)
  # A procedure no group takes is left to rule 68.
  expect_equal(nrow(neoipcr:::validation_rule_66(
    procedure_ds("ZZZ.ZZ.ZZ"), NULL)), 0L)
  # A held pending code holds the procedure out of every group, so it has
  # no own group whose tract could open: rule 68 asks about it.
  expect_equal(nrow(neoipcr:::validation_rule_66(
    procedure_ds("NMR.MK.AB", "KBF.LI.AA"), NULL)), 0L)
  # A wound class that was not recorded decides nothing.
  expect_equal(nrow(neoipcr:::validation_rule_66(
    procedure_ds("KBF.LI.AA", wound_class = NA_character_), NULL)), 0L)
})

test_that("rule 66 honours exceptions", {
  result <- neoipcr:::validation_rule_66(
    procedure_ds("KBF.LI.AA"), make_test_exceptions(66L, event_key = 1L))
  expect_equal(nrow(result), 0L)
})

test_that("rule 66 skips without a warning when the wound class or a code column is absent", {
  ds <- procedure_ds("KBF.LI.AA")
  ds$surgeryData$wound_class <- NULL
  captured <- capture_neoipcr_log_warns(
    expect_no_warning(neoipcr:::validation_rule_66(ds, NULL)),
    expected = rule_skip_pattern(66L))
  expect_null(captured$value)
  ds <- procedure_ds("KBF.LI.AA")
  ds$surgeryData$main_procedure_code <- NULL
  captured <- capture_neoipcr_log_warns(
    expect_no_warning(neoipcr:::validation_rule_66(ds, NULL)),
    expected = rule_skip_pattern(66L))
  expect_null(captured$value)
})

test_that("rule 67 detects a procedure an approach code alone places", {
  # Only the approach was coded: the operation done through it is missing.
  result <- neoipcr:::validation_rule_67(procedure_ds("PAK.FA.AA"), NULL)
  expect_equal(nrow(result), 1L)
  expect_declared_context(result)
  expect_equal(result$rule_id, 67L)
  expect_equal(result$event_key, 1L)
  expect_named(result$context[[1]], "procedure_code")
  expect_equal(result$context[[1]]$procedure_code, "PAK.FA.AA")
  # Codes that are no surgical procedure drop out first, so this procedure
  # holds nothing but its approach code.
  expect_equal(nrow(neoipcr:::validation_rule_67(
    procedure_ds("PAK.JB.AE", "PAK.AE.AA"), NULL)), 1L)
  # The approach stem inside an expression is found as the bare code is.
  expect_equal(nrow(neoipcr:::validation_rule_67(
    procedure_ds("PAK.FA.AA&XK9K"), NULL)), 1L)
  # A pending code that places nothing holds nothing back: the operation
  # behind the approach is still uncoded.
  expect_equal(nrow(neoipcr:::validation_rule_67(
    procedure_ds("PAK.FA.AA", "LZZ.DK.AH"), NULL)), 1L)
  # An approach code entered for the first time is asked about as its
  # recorded stems are.
  expect_equal(nrow(neoipcr:::validation_rule_67(
    procedure_ds("JCH.AE.AB"), NULL)), 1L)
  expect_equal(nrow(neoipcr:::validation_rule_67(
    procedure_ds("PAK.FA.AB"), NULL)), 1L)
})

test_that("rule 67 leaves alone a procedure its operation places", {
  expect_equal(nrow(neoipcr:::validation_rule_67(
    procedure_ds("PAK.FA.AA", "KBF.LI.AA"), NULL)), 0L)
  expect_equal(nrow(neoipcr:::validation_rule_67(
    procedure_ds("KBF.LI.AA"), NULL)), 0L)
  # An operation entered for the first time stands beside the recorded
  # approach: the operation behind the approach is coded.
  expect_equal(nrow(neoipcr:::validation_rule_67(
    procedure_ds("MAA.FA.AA", "KBF.MK.AB"), NULL)), 0L)
  # A procedure of no surgical procedure is placed by nothing, and one no
  # group takes is rule 68's.
  expect_equal(nrow(neoipcr:::validation_rule_67(
    procedure_ds("BCC.GA.AA"), NULL)), 0L)
  expect_equal(nrow(neoipcr:::validation_rule_67(
    procedure_ds("ZZZ.ZZ.ZZ"), NULL)), 0L)
  # A held pending code holds the procedure out of every group, so it is
  # no approach code's alone: the classifier places it in no group and
  # rule 68 asks what was done.
  expect_equal(nrow(neoipcr:::validation_rule_67(
    procedure_ds("PAK.FA.AA", "NMR.MK.AB"), NULL)), 0L)
  expect_equal(nrow(neoipcr:::validation_rule_68(
    procedure_ds("PAK.FA.AA", "NMR.MK.AB"), NULL)), 1L)
})

test_that("rule 67 honours exceptions", {
  result <- neoipcr:::validation_rule_67(
    procedure_ds("PAK.FA.AA"), make_test_exceptions(67L, event_key = 1L))
  expect_equal(nrow(result), 0L)
})

test_that("rule 67 skips without a warning when no code column is present", {
  ds <- procedure_ds("PAK.FA.AA")
  ds$surgeryData$main_procedure_code <- NULL
  captured <- capture_neoipcr_log_warns(
    expect_no_warning(neoipcr:::validation_rule_67(ds, NULL)),
    expected = rule_skip_pattern(67L))
  expect_null(captured$value)
})

test_that("rules 66 to 69 take a surgery form without the side codes", {
  # An absent side-code column stands in as a missing value in every row,
  # as in the surgical counts: a dataset from a form version without them
  # is counted and asked about alike.
  ds <- procedure_ds("PAK.FA.AA")
  ds$surgeryData$side_procedure_code_1 <- NULL
  ds$surgeryData$side_procedure_code_2 <- NULL
  expect_equal(nrow(neoipcr:::validation_rule_67(ds, NULL)), 1L)
  ds <- procedure_ds("NMR.MK.AB", "KBF.LI.AA")
  ds$surgeryData$side_procedure_code_2 <- NULL
  result <- neoipcr:::validation_rule_68(ds, NULL)
  expect_equal(nrow(result), 1L)
  expect_equal(result$context[[1]]$procedure_code, "NMR.MK.AB")
})

test_that("rule 68 detects a code no group takes", {
  # A code pending an answer, a valid code no rule places, and a held-pending
  # code: each needs the partners to say what was done.
  result <- neoipcr:::validation_rule_68(procedure_ds("KZZ.AD.AA"), NULL)
  expect_equal(nrow(result), 1L)
  expect_declared_context(result)
  expect_equal(result$rule_id, 68L)
  expect_equal(result$event_key, 1L)
  expect_named(result$context[[1]], "procedure_code")
  expect_equal(result$context[[1]]$procedure_code, "KZZ.AD.AA")
  expect_equal(nrow(neoipcr:::validation_rule_68(
    procedure_ds("PZX.AA.JA"), NULL)), 1L)
  expect_equal(nrow(neoipcr:::validation_rule_68(
    procedure_ds("NMR.MK.AB"), NULL)), 1L)
  # The pending code is asked about even where the procedure's other code
  # places the procedure.
  result <- neoipcr:::validation_rule_68(
    procedure_ds("KBF.LI.AA", "LZZ.DK.AH"), NULL)
  expect_equal(nrow(result), 1L)
  expect_equal(result$context[[1]]$procedure_code, "LZZ.DK.AH")
  # The grammar composes expressions of stems, and it is the stem that
  # places: a stem no rule takes is asked about beside the stems that do
  # place.
  result <- neoipcr:::validation_rule_68(
    procedure_ds("KBF.LI.AA&XK9K/ZZZ.ZZ.ZZ"), NULL)
  expect_equal(nrow(result), 1L)
  expect_equal(result$context[[1]]$procedure_code, "ZZZ.ZZ.ZZ")
  # A value no grammar reads is left to rules 22 to 24, which report it as
  # an error on the same form: this warning asks of valid codes only, and
  # beside a valid ungrouped code it asks of that code.
  expect_equal(nrow(neoipcr:::validation_rule_68(
    procedure_ds("KBF.LI.AAA"), NULL)), 0L)
  result <- neoipcr:::validation_rule_68(
    procedure_ds("KBF.LI.AAA", "ZZZ.ZZ.ZZ"), NULL)
  expect_equal(nrow(result), 1L)
  expect_equal(result$context[[1]]$procedure_code, "ZZZ.ZZ.ZZ")
})

test_that("rule 68 detects the peritoneum code whose group turns on a shunt", {
  # `KMA.FA.AA` counts as abdominal unless the procedure holds a shunt code,
  # in which case it follows the shunt: the coding is asked about unless a
  # shunt code settles it.
  result <- neoipcr:::validation_rule_68(procedure_ds("KMA.FA.AA"), NULL)
  expect_equal(nrow(result), 1L)
  expect_equal(result$context[[1]]$procedure_code, "KMA.FA.AA")
  # Beside a shunt code the placement is settled and nothing is asked.
  expect_equal(nrow(neoipcr:::validation_rule_68(
    procedure_ds("KMA.FA.AA", "AAE.LI.AA"), NULL)), 0L)
  # Only a shunt settles it: a code of another group that wins the
  # procedure says nothing about what was done at the peritoneum.
  result <- neoipcr:::validation_rule_68(
    procedure_ds("KMA.FA.AA", "HIK.MK.AA"), NULL)
  expect_equal(nrow(result), 1L)
  expect_equal(result$context[[1]]$procedure_code, "KMA.FA.AA")
  # The umbilical vein repair was recorded only with an implant and is
  # probably a patch closure: the same warning asks about it, whatever
  # else the procedure holds and whether or not it places the procedure.
  expect_equal(nrow(neoipcr:::validation_rule_68(
    procedure_ds("KMA.MK.AA"), NULL)), 1L)
  result <- neoipcr:::validation_rule_68(procedure_ds("KMA.MK.AA"), NULL)
  expect_equal(result$context[[1]]$procedure_code, "KMA.MK.AA")
  expect_equal(nrow(neoipcr:::validation_rule_68(
    procedure_ds("KMA.MK.AA", "HIK.MK.AA"), NULL)), 1L)
  # Beside a shunt the access is settled yet the repair keeps its query.
  result <- neoipcr:::validation_rule_68(
    procedure_ds("KMA.FA.AA", "AAE.LI.AA", "KMA.MK.AA"), NULL)
  expect_equal(nrow(result), 1L)
  expect_equal(result$context[[1]]$procedure_code, "KMA.MK.AA")
})

test_that("rule 68 leaves a procedure its codes place alone", {
  expect_equal(nrow(neoipcr:::validation_rule_68(
    procedure_ds("KBF.LI.AA"), NULL)), 0L)
  expect_equal(nrow(neoipcr:::validation_rule_68(
    procedure_ds("KBF.LI.AA", "PAM.MK.AA", "BCC.GA.AA"), NULL)), 0L)
  # A code that is no surgical procedure is not a code no group takes.
  expect_equal(nrow(neoipcr:::validation_rule_68(
    procedure_ds("BCC.GA.AA"), NULL)), 0L)
})

test_that("rule 68 honours exceptions", {
  result <- neoipcr:::validation_rule_68(
    procedure_ds("KZZ.AD.AA"), make_test_exceptions(68L, event_key = 1L))
  expect_equal(nrow(result), 0L)
})

test_that("rule 68 skips without a warning when no code column is present", {
  ds <- procedure_ds("KZZ.AD.AA")
  ds$surgeryData$main_procedure_code <- NULL
  captured <- capture_neoipcr_log_warns(
    expect_no_warning(neoipcr:::validation_rule_68(ds, NULL)),
    expected = rule_skip_pattern(68L))
  expect_null(captured$value)
})

test_that("rule 69 detects a percutaneous abdominal drain among the codes", {
  # The percutaneous drainages of the abdomen are no surgical procedure: a
  # procedure carrying one is asked about, since an open drainage coded as
  # percutaneous would belong among the abdominal procedures.
  result <- neoipcr:::validation_rule_69(procedure_ds("KMA.JB.AE"), NULL)
  expect_equal(nrow(result), 1L)
  expect_declared_context(result)
  expect_equal(result$rule_id, 69L)
  expect_equal(result$event_key, 1L)
  expect_named(result$context[[1]], c("procedure_description", "procedure_code"))
  expect_equal(result$context[[1]]$procedure_code, "KMA.JB.AE")
  expect_equal(result$context[[1]]$procedure_description, "Test procedure")
  expect_equal(nrow(neoipcr:::validation_rule_69(
    procedure_ds("KBF.LI.AA", "PAK.JB.AE"), NULL)), 1L)
  # The drain stem inside an expression is found as the bare code is.
  expect_equal(nrow(neoipcr:::validation_rule_69(
    procedure_ds("KMA.JB.AE&XK9K"), NULL)), 1L)
})

test_that("rule 69 leaves the other drains and the procedures without them alone", {
  # The pleural drainage counts as surgery wherever it is coded.
  expect_equal(nrow(neoipcr:::validation_rule_69(
    procedure_ds("JCB.JB.AE"), NULL)), 0L)
  expect_equal(nrow(neoipcr:::validation_rule_69(
    procedure_ds("KBF.LI.AA"), NULL)), 0L)
})

test_that("rule 69 honours exceptions", {
  result <- neoipcr:::validation_rule_69(
    procedure_ds("KMA.JB.AE"), make_test_exceptions(69L, event_key = 1L))
  expect_equal(nrow(result), 0L)
})

test_that("rule 69 skips without a warning when the description or a code column is absent", {
  ds <- procedure_ds("KMA.JB.AE")
  ds$surgeryData$procedure_description <- NULL
  captured <- capture_neoipcr_log_warns(
    expect_no_warning(neoipcr:::validation_rule_69(ds, NULL)),
    expected = rule_skip_pattern(69L))
  expect_null(captured$value)
  ds <- procedure_ds("KMA.JB.AE")
  ds$surgeryData$main_procedure_code <- NULL
  captured <- capture_neoipcr_log_warns(
    expect_no_warning(neoipcr:::validation_rule_69(ds, NULL)),
    expected = rule_skip_pattern(69L))
  expect_null(captured$value)
})

# --- Warnings 70 to 72: what the SSI attribution decides ---

test_that("warning 70 names every other procedure whose window holds the SSI", {
  # The SSI of the revision's own date still lies in the earlier window
  # through that date: the finding names the earlier procedure, the SSI
  # going to the revision as the most recent.
  result <- neoipcr:::validation_rule_70(attrib_ds(
    procedures = list(
      attrib_procedure(day = 0L, description = "First procedure"),
      attrib_procedure(day = 20L, main = "KBF.LI.AA", revision = TRUE,
                       description = "Revision")),
    ssis = list(attrib_ssi(day = 20L))), NULL)
  expect_equal(nrow(result), 1L)
  expect_declared_context(result)
  expect_equal(result$rule_id, 70L)
  expect_equal(result$patient_key, 1L)
  expect_equal(result$enrollment_key, 1L)
  expect_equal(result$event_key, 3L)
  expect_named(result$context[[1]], c("procedure_description", "procedure_code"))
  expect_equal(nrow(result$context[[1]]), 1L)
  expect_equal(result$context[[1]]$procedure_description, "First procedure")
  expect_equal(result$context[[1]]$procedure_code, "PAM.MK.AA")
})

test_that("warning 70 stays silent where nothing else holds the SSI", {
  # One window holding the SSI: the attribution has no other holder to ask
  # about, though the SSI of one date with several procedures is warning
  # 71's to report.
  expect_equal(nrow(neoipcr:::validation_rule_70(attrib_ds(
    procedures = list(attrib_procedure(day = 0L)),
    ssis = list(attrib_ssi(day = 10L))), NULL)), 0L)
  expect_equal(nrow(neoipcr:::validation_rule_70(attrib_ds(
    procedures = list(attrib_procedure(day = 10L, main = "KBF.LI.AA"),
                      attrib_procedure(day = 10L, main = "PAM.MK.AA")),
    ssis = list(attrib_ssi(day = 20L))), NULL)), 0L)
})

test_that("warning 71 names the procedures of the most recent date that hold the SSI", {
  # Two procedures of one date hold it: counted once, the finding names
  # both. The most recent date's holders stand beside an earlier window
  # all the same.
  result <- neoipcr:::validation_rule_71(attrib_ds(
    procedures = list(
      attrib_procedure(day = 10L, main = "KBF.LI.AA"),
      attrib_procedure(day = 10L, main = "PAM.MK.AA",
                       description = "Second procedure")),
    ssis = list(attrib_ssi(day = 20L))), NULL)
  expect_equal(nrow(result), 1L)
  expect_declared_context(result)
  expect_equal(result$rule_id, 71L)
  expect_equal(result$event_key, 3L)
  expect_equal(nrow(result$context[[1]]), 2L)
  expect_equal(result$context[[1]]$procedure_description,
               c("Test procedure", "Second procedure"))
  expect_equal(result$context[[1]]$procedure_code,
               c("KBF.LI.AA", "PAM.MK.AA"))
  result <- neoipcr:::validation_rule_71(attrib_ds(
    procedures = list(
      attrib_procedure(day = 0L, main = "JBA.MK.AA"),
      attrib_procedure(day = 10L, main = "KBF.LI.AA"),
      attrib_procedure(day = 10L, main = "PAM.MK.AA",
                       description = "Second procedure")),
    ssis = list(attrib_ssi(day = 20L))), NULL)
  expect_equal(nrow(result$context[[1]]), 2L)
  expect_equal(result$context[[1]]$procedure_code,
               c("KBF.LI.AA", "PAM.MK.AA"))
})

test_that("warning 71 names each SSI its own procedures where two forms carry no event key", {
  # Three SSI forms, each held by a same-date pair of procedures: the first
  # two forms' event keys are set to `NA_integer_` by the caller, the third
  # keeps its key. A stay recorded under no key cannot be identified by one,
  # so each finding names the two procedures that hold its own SSI and none
  # of another stay's.
  ds <- attrib_ds(
    procedures = list(
      attrib_procedure(day = 10L, main = "KBF.LI.AA",
                       description = "First holder"),
      attrib_procedure(day = 10L, main = "PAM.MK.AA",
                       description = "Second holder"),
      attrib_procedure(day = 40L, main = "KBF.LI.AA",
                       description = "Third holder"),
      attrib_procedure(day = 40L, main = "PAM.MK.AA",
                       description = "Fourth holder"),
      attrib_procedure(day = 70L, main = "KBF.LI.AA",
                       description = "Fifth holder"),
      attrib_procedure(day = 70L, main = "PAM.MK.AA",
                       description = "Sixth holder")),
    ssis = list(attrib_ssi(day = 20L), attrib_ssi(day = 50L),
                attrib_ssi(day = 80L)))
  ds$events$event_key[c(7L, 8L)] <- NA_integer_
  ds$ssiData$event_key[c(1L, 2L)] <- NA_integer_
  expect_warning(
    result <- neoipcr:::validation_rule_71(ds, NULL), "many-to-many")
  # Each keyless SSI form shows under both keyless event rows as well, as
  # the attribution itself reads the forms: four keyless findings stand
  # beside the keyed one. Each finding still names only the two procedures
  # that hold its own SSI.
  expect_equal(nrow(result), 5L)
  expect_declared_context(result)
  keyed <- result$context[[which(!is.na(result$event_key))]]
  expect_equal(keyed$procedure_description,
               c("Fifth holder", "Sixth holder"))
  keyless <- result$context[is.na(result$event_key)]
  expect_equal(length(keyless), 4L)
  named <- vapply(keyless, function(ctx)
    paste(unique(ctx$procedure_description), collapse = " + "),
    character(1))
  expect_equal(sort(named),
               sort(rep(c("First holder + Second holder",
                          "Third holder + Fourth holder"), 2L)))
})

test_that("warning 71 stays silent for one procedure of the most recent date", {
  expect_equal(nrow(neoipcr:::validation_rule_71(attrib_ds(
    procedures = list(attrib_procedure(day = 0L, main = "JBA.MK.AA"),
                      attrib_procedure(day = 10L, main = "KBF.LI.AA")),
    ssis = list(attrib_ssi(day = 20L))), NULL)), 0L)
})

test_that("warning 72 reports the SSI no eligible procedure receives", {
  # A puncture's window holds the SSI: rule 19's error stands down, and
  # the finding names the form whose window holds it.
  result <- neoipcr:::validation_rule_72(attrib_ds(
    procedures = list(attrib_procedure(day = 20L, main = "PAK.JB.AE",
                                       description = "Drain")),
    ssis = list(attrib_ssi(day = 25L))), NULL)
  expect_equal(nrow(result), 1L)
  expect_declared_context(result)
  expect_equal(result$rule_id, 72L)
  expect_equal(result$event_key, 2L)
  expect_named(result$context[[1]],
               c("procedure_description", "procedure_code", "reason"))
  expect_equal(nrow(result$context[[1]]), 1L)
  expect_equal(result$context[[1]]$procedure_description, "Drain")
  expect_equal(result$context[[1]]$procedure_code, "PAK.JB.AE")
  expect_equal(result$context[[1]]$reason[[1]], "puncture")
  # The ungrouped revision of the SSI's own date: the earlier procedure
  # still holds it through the date and the revision voids it.
  expect_equal(nrow(neoipcr:::validation_rule_72(attrib_ds(
    procedures = list(attrib_procedure(day = 0L),
                      attrib_procedure(day = 20L, main = "ZZZ.ZZ.ZZ",
                                       revision = TRUE)),
    ssis = list(attrib_ssi(day = 20L))), NULL)), 1L)
  # An attribution voided while an earlier window holds the SSI too: the
  # SSI goes without an eligible procedure, so warning 70 and 71 stand
  # silent and this one reports.
  ds <- attrib_ds(
    procedures = list(attrib_procedure(day = 0L),
                      attrib_procedure(day = 10L),
                      attrib_procedure(day = 12L, main = "ZZZ.ZZ.ZZ")),
    ssis = list(attrib_ssi(day = 15L)))
  expect_equal(nrow(neoipcr:::validation_rule_72(ds, NULL)), 1L)
  expect_equal(nrow(neoipcr:::validation_rule_70(ds, NULL)), 0L)
  expect_equal(nrow(neoipcr:::validation_rule_71(ds, NULL)), 0L)
  # The voided attribution of two procedures standing together on one
  # date: warning 71 names a date's holders only where the attribution
  # stands, so it keeps silent on the voided one and this warning reports.
  ds2 <- attrib_ds(
    procedures = list(attrib_procedure(day = 10L, main = "KBF.LI.AA"),
                      attrib_procedure(day = 10L),
                      attrib_procedure(day = 12L, main = "ZZZ.ZZ.ZZ")),
    ssis = list(attrib_ssi(day = 15L)))
  expect_equal(nrow(neoipcr:::validation_rule_72(ds2, NULL)), 1L)
  expect_equal(nrow(neoipcr:::validation_rule_71(ds2, NULL)), 0L)
  # The procedure on the date of death holds the SSI in its form's window
  # yet takes nothing: the date's other SSI is this warning's.
  expect_equal(nrow(neoipcr:::validation_rule_72(attrib_ds(
    procedures = list(attrib_procedure(day = 20L, main = "KBF.LI.AA")),
    ssis = list(attrib_ssi(day = 20L)), death = 20L), NULL)), 1L)
  # A needle puncture on the date of death is no surgery at the pair's
  # centre and no window: the SSI present at a surgery of that date is held
  # by the puncture's form yet received by nothing — this warning's, not a
  # silent pair.
  expect_equal(nrow(neoipcr:::validation_rule_72(attrib_ds(
    procedures = list(attrib_procedure(day = 20L, main = "PAK.JB.AE")),
    ssis = list(attrib_ssi(day = 20L, present = TRUE)), death = 20L), NULL)), 1L)
  # A surgery form without any code is placed by none: voiding the
  # attribution, and ending the earlier window as a revision, both leave
  # the SSI this warning's.
  expect_equal(nrow(neoipcr:::validation_rule_72(attrib_ds(
    procedures = list(attrib_procedure(day = 0L),
                      attrib_procedure(day = 5L, main = NA_character_)),
    ssis = list(attrib_ssi(day = 10L))), NULL)), 1L)
  expect_equal(nrow(neoipcr:::validation_rule_72(attrib_ds(
    procedures = list(attrib_procedure(day = 0L),
                      attrib_procedure(day = 5L, main = NA_character_,
                                       revision = TRUE)),
    ssis = list(attrib_ssi(day = 10L))), NULL)), 1L)
})

test_that("warning 72 stays silent where no form holds the SSI and for the surgery's own", {
  # No form's window holds the SSI at all: rule 19's error, not a warning.
  expect_equal(nrow(neoipcr:::validation_rule_72(attrib_ds(
    procedures = list(attrib_procedure(day = 0L)),
    ssis = list(attrib_ssi(day = 40L))), NULL)), 0L)
  expect_equal(nrow(neoipcr:::validation_rule_72(
    attrib_ds(ssis = list(attrib_ssi(day = 10L))), NULL)), 0L)
  # The SSI present at the surgery of the date of death leaves with its
  # procedure: the record as it should be, no warning.
  expect_equal(nrow(neoipcr:::validation_rule_72(attrib_ds(
    procedures = list(attrib_procedure(day = 20L, main = "KBF.LI.AA")),
    ssis = list(attrib_ssi(day = 20L, present = TRUE)), death = 20L), NULL)), 0L)
  # The pair's centre may be a code no group takes: the SSI present at its
  # surgery leaves with it, silent like any other pair's.
  expect_equal(nrow(neoipcr:::validation_rule_72(attrib_ds(
    procedures = list(attrib_procedure(day = 20L, main = "ZZZ.ZZ.ZZ")),
    ssis = list(attrib_ssi(day = 20L, present = TRUE)), death = 20L), NULL)), 0L)
})

test_that("warning 72 names the reason an eligible procedure goes without", {
  # Each reason leads its finding's context: the report prints the first
  # context row alone, and it is the procedure the reason is about.
  # The ungrouped form's own window holds the SSI yet no group takes its
  # codes.
  result <- neoipcr:::validation_rule_72(attrib_ds(
    procedures = list(attrib_procedure(day = 5L, main = "ZZZ.ZZ.ZZ",
                                       description = "Ungrouped form")),
    ssis = list(attrib_ssi(day = 10L))), NULL)
  expect_equal(nrow(result), 1L)
  expect_declared_context(result)
  expect_equal(result$context[[1]]$reason[[1]], "ungrouped")
  expect_equal(result$context[[1]]$procedure_description, "Ungrouped form")
  # The codeless revision that closed the earlier window stands among the
  # holding forms and leads the finding. Its own window still holds the SSI,
  # so the missing codes are the record's first defect: named `ungrouped`,
  # not `revision_closed_window`, because entering the codes lets this very
  # revision take the infection and the finding disappear.
  result <- neoipcr:::validation_rule_72(attrib_ds(
    procedures = list(attrib_procedure(day = 0L, description = "First surgery"),
                      attrib_procedure(day = 5L, main = NA_character_,
                                       revision = TRUE,
                                       description = "Closing revision")),
    ssis = list(attrib_ssi(day = 10L))), NULL)
  expect_equal(nrow(result), 1L)
  expect_declared_context(result)
  expect_equal(result$context[[1]]$reason[[1]], "ungrouped")
  expect_equal(result$context[[1]]$procedure_description,
               c("Closing revision", "First surgery"))
  # A closing revision whose own window no longer holds the infection
  # stands outside the holding forms the context lists today: the finding
  # carries it as its first row, as no second row for the same infection.
  # The deep infection reaches the implant procedure's 90-day window while
  # the revision's own 30-day one ends before the infection's day.
  result <- neoipcr:::validation_rule_72(attrib_ds(
    procedures = list(attrib_procedure(day = 0L, implant = TRUE,
                                       description = "First surgery"),
                      attrib_procedure(day = 10L, main = "ZZZ.ZZ.ZZ",
                                       revision = TRUE,
                                       description = "Closing revision")),
    ssis = list(attrib_ssi(day = 40L, type = "2"))), NULL)
  expect_equal(nrow(result), 1L)
  expect_declared_context(result)
  expect_equal(result$context[[1]]$reason[[1]], "revision_closed_window")
  expect_equal(result$context[[1]]$procedure_description,
               c("Closing revision", "First surgery"))
  # The stray procedure that voided the attribution leads it, ahead of the
  # windows it left standing.
  result <- neoipcr:::validation_rule_72(attrib_ds(
    procedures = list(attrib_procedure(day = 0L, description = "First surgery"),
                      attrib_procedure(day = 10L, description = "Recent surgery"),
                      attrib_procedure(day = 12L, main = "ZZZ.ZZ.ZZ",
                                       description = "Stray form")),
    ssis = list(attrib_ssi(day = 15L))), NULL)
  expect_equal(nrow(result), 1L)
  expect_declared_context(result)
  expect_equal(result$context[[1]]$reason[[1]], "voided")
  expect_equal(result$context[[1]]$procedure_description,
               c("Stray form", "First surgery", "Recent surgery"))
  # The surgery on the day of death leads its finding, though it is the
  # latest of the holding forms.
  result <- neoipcr:::validation_rule_72(attrib_ds(
    procedures = list(attrib_procedure(day = 20L, main = "KBF.LI.AA",
                                       description = "Death-day surgery")),
    ssis = list(attrib_ssi(day = 20L)), death = 20L), NULL)
  expect_equal(nrow(result), 1L)
  expect_declared_context(result)
  expect_equal(result$context[[1]]$reason[[1]], "procedure_on_death_date")
  expect_equal(result$context[[1]]$procedure_description,
               "Death-day surgery")
})

test_that("warning 72 decides one reason where several hold for one infection", {
  # The order of the reasons is the one whose repair makes the others fall
  # away; each fixture here holds two reasons together and asserts the
  # earlier one wins.
  # voided before ungrouped: both stray forms are ungrouped and both voided
  # the attribution; the witness is the most recent, since with its codes
  # entered it takes the infection itself while an earlier one repaired
  # would stand voided by it.
  result <- neoipcr:::validation_rule_72(attrib_ds(
    procedures = list(attrib_procedure(day = 0L, description = "Surgery"),
                      attrib_procedure(day = 3L, main = "ZZZ.ZZ.ZZ",
                                       description = "First stray"),
                      attrib_procedure(day = 8L, main = "ZZZ.ZZ.ZZ",
                                       description = "Second stray")),
    ssis = list(attrib_ssi(day = 10L))), NULL)
  expect_equal(nrow(result), 1L)
  expect_equal(result$context[[1]]$reason[[1]], "voided")
  expect_equal(result$context[[1]]$procedure_description[[1]], "Second stray")
  # voided before revision_closed_window: a later window still stood when
  # the stray form voided it, beside the revision that closed the first.
  result <- neoipcr:::validation_rule_72(attrib_ds(
    procedures = list(attrib_procedure(day = 0L, description = "First surgery"),
                      attrib_procedure(day = 5L, main = "ZZZ.ZZ.ZZ",
                                       revision = TRUE,
                                       description = "Closing revision"),
                      attrib_procedure(day = 6L, description = "Second surgery"),
                      attrib_procedure(day = 8L, main = "ZZZ.ZZ.ZZ",
                                       description = "Stray form")),
    ssis = list(attrib_ssi(day = 10L))), NULL)
  expect_equal(nrow(result), 1L)
  expect_equal(result$context[[1]]$reason[[1]], "voided")
  expect_equal(result$context[[1]]$procedure_description[[1]], "Stray form")
  # voided before procedure_on_death_date: the death-date surgery stands
  # beside the voided attribution of the implant procedure's window.
  result <- neoipcr:::validation_rule_72(attrib_ds(
    procedures = list(attrib_procedure(day = 0L, implant = TRUE,
                                       description = "Surgery"),
                      attrib_procedure(day = 15L, main = "ZZZ.ZZ.ZZ",
                                       description = "Stray form"),
                      attrib_procedure(day = 40L, main = "KBF.LI.AA",
                                       description = "Death-day surgery")),
    ssis = list(attrib_ssi(day = 40L, type = "2")), death = 40L), NULL)
  expect_equal(nrow(result), 1L)
  expect_equal(result$context[[1]]$reason[[1]], "voided")
  expect_equal(result$context[[1]]$procedure_description[[1]], "Stray form")
  # ungrouped before revision_closed_window: the closing revision itself
  # holds the infection in its own window and no group takes its codes, so
  # the finding is named for the codes, not for the window it closed; the
  # most recent such form leads.
  result <- neoipcr:::validation_rule_72(attrib_ds(
    procedures = list(attrib_procedure(day = 0L, description = "Surgery"),
                      attrib_procedure(day = 4L, main = "ZZZ.ZZ.ZZ",
                                       description = "Ungrouped form"),
                      attrib_procedure(day = 6L, main = "ZZZ.ZZ.ZZ",
                                       revision = TRUE,
                                       description = "Closing revision")),
    ssis = list(attrib_ssi(day = 10L))), NULL)
  expect_equal(nrow(result), 1L)
  expect_equal(result$context[[1]]$reason[[1]], "ungrouped")
  expect_equal(result$context[[1]]$procedure_description,
               c("Closing revision", "Surgery", "Ungrouped form"))
  # revision_closed_window before procedure_on_death_date: the surgery on
  # the day of death stands beside the closed implant window.
  result <- neoipcr:::validation_rule_72(attrib_ds(
    procedures = list(attrib_procedure(day = 0L, implant = TRUE,
                                       description = "First surgery"),
                      attrib_procedure(day = 10L, main = "ZZZ.ZZ.ZZ",
                                       revision = TRUE,
                                       description = "Closing revision"),
                      attrib_procedure(day = 40L, main = "KBF.LI.AA",
                                       description = "Death-day surgery")),
    ssis = list(attrib_ssi(day = 40L, type = "2")), death = 40L), NULL)
  expect_equal(nrow(result), 1L)
  expect_equal(result$context[[1]]$reason[[1]], "revision_closed_window")
  expect_equal(result$context[[1]]$procedure_description[[1]],
               "Closing revision")
  # ungrouped before procedure_on_death_date: the surgery on the day of
  # death stands beside the ungrouped form, and the ungrouped form's own
  # codes are the record's first defect.
  result <- neoipcr:::validation_rule_72(attrib_ds(
    procedures = list(attrib_procedure(day = 30L, main = "ZZZ.ZZ.ZZ",
                                       description = "Ungrouped form"),
                      attrib_procedure(day = 40L, main = "KBF.LI.AA",
                                       description = "Death-day surgery")),
    ssis = list(attrib_ssi(day = 40L)), death = 40L), NULL)
  expect_equal(nrow(result), 1L)
  expect_equal(result$context[[1]]$reason[[1]], "ungrouped")
  expect_equal(result$context[[1]]$procedure_description,
               c("Ungrouped form", "Death-day surgery"))
})

test_that("warning 72 names one witness where several forms answer it alike", {
  # Where several forms on one date answer the reason, the lower event key
  # leads; where their dates differ, the most recent witness leads, one off
  # the date of death before one on it. Each fixture here fails if the
  # selection picks the other form.
  # Two ungrouped forms on one date hold the SSI: the lower key leads.
  result <- neoipcr:::validation_rule_72(attrib_ds(
    procedures = list(attrib_procedure(day = 12L, main = "ZZZ.ZZ.ZZ",
                                       description = "First ungrouped"),
                      attrib_procedure(day = 12L, main = "ZZZ.ZZ.ZZ",
                                       description = "Second ungrouped")),
    ssis = list(attrib_ssi(day = 15L))), NULL)
  expect_equal(nrow(result), 1L)
  expect_equal(result$context[[1]]$reason[[1]], "ungrouped")
  expect_equal(result$context[[1]]$procedure_description,
               c("First ungrouped", "Second ungrouped"))
  # Two revisions on one date end the implant procedure's window: the lower
  # key leads. Their own 30-day windows stand over before the deep
  # infection's day, as in the closing revision's fixture above.
  result <- neoipcr:::validation_rule_72(attrib_ds(
    procedures = list(attrib_procedure(day = 0L, implant = TRUE,
                                       description = "First surgery"),
                      attrib_procedure(day = 10L, main = "ZZZ.ZZ.ZZ",
                                       revision = TRUE,
                                       description = "First revision"),
                      attrib_procedure(day = 10L, main = "ZZZ.ZZ.ZZ",
                                       revision = TRUE,
                                       description = "Second revision")),
    ssis = list(attrib_ssi(day = 40L, type = "2"))), NULL)
  expect_equal(nrow(result), 1L)
  expect_equal(result$context[[1]]$reason[[1]], "revision_closed_window")
  expect_equal(result$context[[1]]$procedure_description[[1]], "First revision")
  # Two punctures hold the SSI, and the later day stands second in the
  # forms: the most recent date leads, the key of its form not with it.
  result <- neoipcr:::validation_rule_72(attrib_ds(
    procedures = list(attrib_procedure(day = 6L, main = "PAK.JB.AE",
                                       description = "Later drain"),
                      attrib_procedure(day = 4L, main = "PAK.JB.AE",
                                       description = "Earlier drain")),
    ssis = list(attrib_ssi(day = 8L))), NULL)
  expect_equal(nrow(result), 1L)
  expect_equal(result$context[[1]]$reason[[1]], "puncture")
  expect_equal(result$context[[1]]$procedure_description,
               c("Later drain", "Earlier drain"))
  # The surgery on the day of death stands beside another on that date: of
  # the placed forms there, the lower key leads.
  result <- neoipcr:::validation_rule_72(attrib_ds(
    procedures = list(attrib_procedure(day = 20L, main = "KBF.LI.AA",
                                       description = "First death-day surgery"),
                      attrib_procedure(day = 20L,
                                       description = "Second death-day surgery")),
    ssis = list(attrib_ssi(day = 20L)), death = 20L), NULL)
  expect_equal(nrow(result), 1L)
  expect_equal(result$context[[1]]$reason[[1]], "procedure_on_death_date")
  expect_equal(result$context[[1]]$procedure_description,
               c("First death-day surgery", "Second death-day surgery"))
})

test_that("warning 72's witness selection stands where one form could stand instead", {
  # Each fixture pins one of the witness choices: 1 the lower key among the
  # voiders of one date, 2 the most recent ungrouped form, 3 the most recent
  # of the revisions that closed the window, and 4 and 5 the most recent
  # puncture, one off the date of death before one on it. Undoing a choice
  # turns its fixture red; 4 and 5 fail if the code names an earlier
  # puncture or one on the date of death.
  # 1. The surgery of day 0 stands voided by two ungrouped forms of one
  # date: the lower key leads.
  result <- neoipcr:::validation_rule_72(attrib_ds(
    procedures = list(attrib_procedure(day = 0L, description = "Surgery"),
                      attrib_procedure(day = 12L, main = "ZZZ.ZZ.ZZ",
                                       description = "First voider"),
                      attrib_procedure(day = 12L, main = "ZZZ.ZZ.ZZ",
                                       description = "Second voider")),
    ssis = list(attrib_ssi(day = 15L))), NULL)
  expect_equal(nrow(result), 1L)
  expect_equal(result$context[[1]]$reason[[1]], "voided")
  expect_equal(result$context[[1]]$procedure_description,
               c("First voider", "Surgery", "Second voider"))
  # 2. Two ungrouped forms hold the SSI with no surgery and no revision
  # among them: codes entered into the most recent one let it take the
  # infection, while a repaired earlier one would stand voided again.
  result <- neoipcr:::validation_rule_72(attrib_ds(
    procedures = list(attrib_procedure(day = 8L, main = "ZZZ.ZZ.ZZ",
                                       description = "Earlier ungrouped"),
                      attrib_procedure(day = 12L, main = "ZZZ.ZZ.ZZ",
                                       description = "Later ungrouped")),
    ssis = list(attrib_ssi(day = 15L))), NULL)
  expect_equal(nrow(result), 1L)
  expect_equal(result$context[[1]]$reason[[1]], "ungrouped")
  expect_equal(result$context[[1]]$procedure_description,
               c("Later ungrouped", "Earlier ungrouped"))
  # 3. Two revisions close the implant surgery's window, on day 20 and on
  # day 40, and the deep infection of day 80 stands over their own windows:
  # of the closing revisions the most recent leads.
  result <- neoipcr:::validation_rule_72(attrib_ds(
    procedures = list(attrib_procedure(day = 10L, implant = TRUE,
                                       description = "Implant surgery"),
                      attrib_procedure(day = 20L, revision = TRUE,
                                       description = "First closing revision"),
                      attrib_procedure(day = 40L, revision = TRUE,
                                       description = "Second closing revision")),
    ssis = list(attrib_ssi(day = 80L, type = "2"))), NULL)
  expect_equal(nrow(result), 1L)
  expect_equal(result$context[[1]]$reason[[1]], "revision_closed_window")
  expect_equal(result$context[[1]]$procedure_description,
               c("Second closing revision", "Implant surgery"))
  # 4. Three punctures hold the SSI, the last one on the date of death: the
  # most recent puncture off that date leads, before the earlier one and
  # before the one standing on the date of death.
  result <- neoipcr:::validation_rule_72(attrib_ds(
    procedures = list(attrib_procedure(day = 15L, main = "PAK.JB.AE",
                                       description = "Drain of day 15"),
                      attrib_procedure(day = 20L, main = "PAK.JB.AE",
                                       description = "Drain of day 20"),
                      attrib_procedure(day = 40L, main = "PAK.JB.AE",
                                       description = "Drain on the death date")),
    ssis = list(attrib_ssi(day = 40L)), death = 40L), NULL)
  expect_equal(nrow(result), 1L)
  expect_equal(result$context[[1]]$reason[[1]], "puncture")
  expect_equal(result$context[[1]]$procedure_description,
               c("Drain of day 20", "Drain of day 15",
                 "Drain on the death date"))
  # 5. A puncture with an implant on day 0 and a puncture on day 20 hold
  # the deep infection of day 40; the revision on day 5 misses it with
  # its own 30-day window: entering an operation on day 20 clears the
  # finding, so that puncture leads.
  result <- neoipcr:::validation_rule_72(attrib_ds(
    procedures = list(attrib_procedure(day = 0L, main = "PAK.JB.AE",
                                       implant = TRUE,
                                       description = "Puncture with implant"),
                      attrib_procedure(day = 5L, revision = TRUE,
                                       description = "Revision"),
                      attrib_procedure(day = 20L, main = "PAK.JB.AE",
                                       description = "Later puncture")),
    ssis = list(attrib_ssi(day = 40L, type = "2"))), NULL)
  expect_equal(nrow(result), 1L)
  expect_equal(result$context[[1]]$reason[[1]], "puncture")
  expect_equal(result$context[[1]]$procedure_description,
               c("Later puncture", "Puncture with implant"))
})

test_that("warnings 70 to 72 honour exceptions", {
  expect_equal(nrow(neoipcr:::validation_rule_70(
    attrib_ds(procedures = list(attrib_procedure(day = 0L),
                                attrib_procedure(day = 20L, main = "KBF.LI.AA",
                                                 revision = TRUE)),
              ssis = list(attrib_ssi(day = 20L))),
    make_test_exceptions(70L, event_key = 3L))), 0L)
  expect_equal(nrow(neoipcr:::validation_rule_71(
    attrib_ds(procedures = list(attrib_procedure(day = 10L, main = "KBF.LI.AA"),
                                attrib_procedure(day = 10L)),
              ssis = list(attrib_ssi(day = 20L))),
    make_test_exceptions(71L, event_key = 3L))), 0L)
  expect_equal(nrow(neoipcr:::validation_rule_72(
    attrib_ds(procedures = list(attrib_procedure(day = 20L, main = "PAK.JB.AE")),
              ssis = list(attrib_ssi(day = 25L))),
    make_test_exceptions(72L, event_key = 2L))), 0L)
})

test_that("warnings 70 to 72 skip without a warning when the attribution cannot be read", {
  # The rules share the core's columns: the codes and revision flag that
  # decide what is a surgical procedure, the infection-present flag that
  # decides the death-date procedure's own SSI, the infection type and the
  # implant that place the windows, and the surveillance-end reason that
  # says which date is a death. The description decides nothing, but a
  # finding that cannot name its procedures is no finding.
  drop <- function(which) {
    ds <- attrib_ds(procedures = list(attrib_procedure(day = 0L)),
                    ssis = list(attrib_ssi(day = 10L)))
    switch(which,
      codes = ds$surgeryData$main_procedure_code <- NULL,
      description = ds$surgeryData$procedure_description <- NULL,
      revision = ds$surgeryData$revision_procedure <- NULL,
      present = ds$ssiData$infection_present <- NULL,
      type = ds$ssiData$infection_type <- NULL,
      implant = ds$surgeryData$implant <- NULL,
      reason = ds$surveillanceEndData$reason <- NULL)
    ds
  }
  for (which in c("codes", "description", "revision", "present", "type",
                  "implant", "reason")) {
    ds <- drop(which)
    captured <- capture_neoipcr_log_warns(
      expect_no_warning(neoipcr:::validation_rule_70(ds, NULL)),
      expected = rule_skip_pattern(70L))
    expect_null(captured$value, info = which)
    captured <- capture_neoipcr_log_warns(
      expect_no_warning(neoipcr:::validation_rule_71(ds, NULL)),
      expected = rule_skip_pattern(71L))
    expect_null(captured$value, info = which)
    captured <- capture_neoipcr_log_warns(
      expect_no_warning(neoipcr:::validation_rule_72(ds, NULL)),
      expected = rule_skip_pattern(72L))
    expect_null(captured$value, info = which)
  }
})

test_that("warnings 70 to 72 take a surgery form without the side codes", {
  # As in rules 66 to 69: an absent side-code column stands in as a
  # missing value in every row.
  ds <- attrib_ds(
    procedures = list(attrib_procedure(day = 20L, main = "PAK.JB.AE")),
    ssis = list(attrib_ssi(day = 25L)))
  ds$surgeryData$side_procedure_code_1 <- NULL
  ds$surgeryData$side_procedure_code_2 <- NULL
  expect_equal(nrow(neoipcr:::validation_rule_72(ds, NULL)), 1L)
})
