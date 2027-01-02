# Tests for R/ssi-attribution.R — the SSI attribution core that rule 19 and
# the warnings 70 to 72 rest on. The warnings' own tests stand with their
# rule file in test-validation-rules-surgical.R; the builders are in
# helper-ssi-attribution.R.

# --- The core decides the windows and the attribution ---

test_that("the core attributes an SSI to the only procedure whose window holds it", {
  a <- neoipcr:::.ssi_attribution(
    attrib_ds(procedures = list(attrib_procedure(day = 0L)),
              ssis = list(attrib_ssi(day = 10L))))
  expect_equal(nrow(a), 1L)
  expect_equal(a$patient_key, 1L)
  expect_equal(a$event_key, 2L)
  expect_true(a$held_by_form)
  expect_equal(a$holder_keys[[1]], 1L)
  expect_equal(a$attributed_key, 1L)
  expect_equal(a$attributed_date, as.Date("2024-01-01"))
  expect_equal(a$same_date_keys[[1]], 1L)
  expect_equal(a$other_holder_keys[[1]], integer(0))
  expect_false(a$voided)
  expect_true(a$eligible)
  expect_false(a$attributed_is_death_procedure)
})

test_that("the core returns one row per dated SSI and none for an undated one", {
  a <- neoipcr:::.ssi_attribution(attrib_ds(
    procedures = list(attrib_procedure(day = 0L)),
    ssis = list(attrib_ssi(day = 10L), attrib_ssi(day = NA_integer_))))
  expect_equal(a$event_key, 2L)
  expect_true(a$held_by_form)
  expect_equal(nrow(neoipcr:::.ssi_attribution(attrib_ds(
    ssis = list(attrib_ssi(day = NA_integer_))))), 0L)
})

test_that("the core holds an SSI by a form's window whatever that form's codes", {
  # Rule 19's naive predicate: a form no group takes, a revision, and a
  # puncture all hold the SSI in their window for the error judgment.
  a <- neoipcr:::.ssi_attribution(attrib_ds(
    procedures = list(
      attrib_procedure(day = 0L, main = "ZZZ.ZZ.ZZ"),
      attrib_procedure(day = 0L, main = "ZZZ.ZZ.ZZ", revision = TRUE),
      attrib_procedure(day = 0L, main = "KMA.JB.AE")),
    ssis = list(attrib_ssi(day = 10L))))
  expect_true(a$held_by_form)
  # ... yet none opens a window to attribute to: an ungrouped procedure, an
  # ungrouped revision, which opens none though a surgical one would, and a
  # needle puncture.
  expect_equal(a$holder_keys[[1]], integer(0))
  expect_false(a$eligible)
})

test_that("the core counts the procedure day as day 1 and reads 30 or 90 days", {
  windows <- function(implant, type, day) {
    a <- neoipcr:::.ssi_attribution(attrib_ds(
      procedures = list(attrib_procedure(day = 0L, implant = implant)),
      ssis = list(attrib_ssi(day = day, type = type))))
    a$held_by_form && a$eligible
  }
  expect_true(windows(FALSE, "1", 0L))
  expect_true(windows(FALSE, "1", 29L))
  expect_false(windows(FALSE, "1", 30L))
  # A deep infection after an implant reaches the 90-day window, one
  # without an implant does not, and neither does a superficial one.
  expect_true(windows(TRUE, "2", 89L))
  expect_false(windows(TRUE, "2", 90L))
  expect_false(windows(FALSE, "2", 60L))
  expect_false(windows(TRUE, "1", 60L))
  # A type that was not recorded takes the longer window the implant allows.
  expect_true(windows(TRUE, NA_character_, 60L))
  expect_false(windows(FALSE, NA_character_, 60L))
})

test_that("the core reads a not-yet-completed or cancelled form as no window", {
  # The only procedure is a draft: it opens no window and holds nothing.
  a <- neoipcr:::.ssi_attribution(attrib_ds(
    procedures = list(attrib_procedure(day = 0L)),
    ssis = list(attrib_ssi(day = 10L)),
    event_st = c("ACTIVE", "COMPLETED")))
  expect_false(a$held_by_form)
  expect_equal(a$holder_keys[[1]], integer(0))
  # The procedure stands on a cancelled stay: no window either.
  b <- neoipcr:::.ssi_attribution(attrib_ds(
    procedures = list(attrib_procedure(day = 0L, enrollment = 1L)),
    ssis = list(attrib_ssi(day = 10L, enrollment = 2L)),
    n_enrollments = 2L, enrollment_st = c("CANCELLED", "COMPLETED")))
  expect_false(b$held_by_form)
  # An SSI on a cancelled stay is read by nothing: no row at all.
  expect_equal(nrow(neoipcr:::.ssi_attribution(attrib_ds(
    procedures = list(attrib_procedure(day = 0L)),
    ssis = list(attrib_ssi(day = 10L, enrollment = 2L)),
    n_enrollments = 2L, enrollment_st = c("COMPLETED", "CANCELLED")))), 0L)
})

# --- Revisions ---

test_that("a revision ends every earlier window on its own date included", {
  # The SSI of the revision's day lies in the earlier window too: it goes
  # to the revision as the most recent holder, and the earlier procedure
  # stands among the other holders — the case warning 70 reports.
  a <- neoipcr:::.ssi_attribution(attrib_ds(
    procedures = list(attrib_procedure(day = 0L),
                      attrib_procedure(day = 20L, main = "KBF.LI.AA",
                                       revision = TRUE)),
    ssis = list(attrib_ssi(day = 20L))))
  expect_equal(a$holder_keys[[1]], c(2L, 1L))
  expect_equal(a$attributed_key, 2L)
  expect_equal(a$same_date_keys[[1]], 2L)
  expect_equal(a$other_holder_keys[[1]], 1L)
  expect_true(a$eligible)
  # The day after it, the earlier window has ended: only the revision holds.
  b <- neoipcr:::.ssi_attribution(attrib_ds(
    procedures = list(attrib_procedure(day = 0L),
                      attrib_procedure(day = 20L, main = "KBF.LI.AA",
                                       revision = TRUE)),
    ssis = list(attrib_ssi(day = 25L))))
  expect_true(b$held_by_form)
  expect_equal(b$holder_keys[[1]], 2L)
  expect_equal(b$attributed_key, 2L)
  expect_equal(b$other_holder_keys[[1]], integer(0))
  expect_true(b$eligible)
})

test_that("a revision whose codes no group takes ends earlier windows and opens none", {
  # The SSI of the revision's day still lies in the earlier window — the
  # ending runs through that date — goes to it, and is voided within the
  # window the revision would have opened: warning 72's boundary.
  a <- neoipcr:::.ssi_attribution(attrib_ds(
    procedures = list(attrib_procedure(day = 0L),
                      attrib_procedure(day = 20L, main = "ZZZ.ZZ.ZZ",
                                       revision = TRUE)),
    ssis = list(attrib_ssi(day = 20L))))
  expect_true(a$held_by_form)
  expect_equal(a$holder_keys[[1]], 1L)
  expect_equal(a$attributed_key, 1L)
  expect_true(a$voided)
  expect_equal(a$voided_by_key, 2L)
  expect_false(a$eligible)
  # Before the revision's day the would-be window does not reach: no void,
  # the attribution stands.
  b <- neoipcr:::.ssi_attribution(attrib_ds(
    procedures = list(attrib_procedure(day = 0L),
                      attrib_procedure(day = 20L, main = "ZZZ.ZZ.ZZ",
                                       revision = TRUE)),
    ssis = list(attrib_ssi(day = 10L))))
  expect_equal(b$attributed_key, 1L)
  expect_false(b$voided)
  expect_true(b$eligible)
  # Past the earlier window the revision holds nothing and opens nothing:
  # held by a form's window, warning 72 again, nothing to void.
  c_row <- neoipcr:::.ssi_attribution(attrib_ds(
    procedures = list(attrib_procedure(day = 0L),
                      attrib_procedure(day = 20L, main = "ZZZ.ZZ.ZZ",
                                       revision = TRUE)),
    ssis = list(attrib_ssi(day = 40L))))
  expect_true(c_row$held_by_form)
  expect_equal(c_row$holder_keys[[1]], integer(0))
  expect_false(c_row$voided)
  expect_false(c_row$eligible)
})

# --- The voiding by codes no group takes ---

test_that("a procedure whose codes no group takes voids within the window it would open", {
  # Not recorded as a revision it still voids: it ends nothing, so the
  # earlier procedure still holds, and the SSI of its day is voided.
  a <- neoipcr:::.ssi_attribution(attrib_ds(
    procedures = list(attrib_procedure(day = 0L),
                      attrib_procedure(day = 20L, main = "ZZZ.ZZ.ZZ")),
    ssis = list(attrib_ssi(day = 20L))))
  expect_equal(a$attributed_key, 1L)
  expect_true(a$voided)
  expect_false(a$eligible)
  # An ungrouped procedure before the most recent holder voids nothing:
  # its date is not on or after the holder's.
  b <- neoipcr:::.ssi_attribution(attrib_ds(
    procedures = list(attrib_procedure(day = 10L, main = "ZZZ.ZZ.ZZ"),
                      attrib_procedure(day = 20L)),
    ssis = list(attrib_ssi(day = 25L))))
  expect_equal(b$attributed_key, 2L)
  expect_false(b$voided)
  expect_true(b$eligible)
  # A pending code holds its whole procedure out of every group, so it
  # voids like any other code no group takes.
  d <- neoipcr:::.ssi_attribution(attrib_ds(
    procedures = list(attrib_procedure(day = 0L),
                      attrib_procedure(day = 20L, main = "NMR.MK.AB")),
    ssis = list(attrib_ssi(day = 20L))))
  expect_true(d$voided)
  expect_false(d$eligible)
  # The voider stands on the attributed procedure's own date: the voiding
  # reads that day itself, not only what falls after it.
  e <- neoipcr:::.ssi_attribution(attrib_ds(
    procedures = list(attrib_procedure(day = 0L),
                      attrib_procedure(day = 0L, main = "ZZZ.ZZ.ZZ")),
    ssis = list(attrib_ssi(day = 10L))))
  expect_equal(e$attributed_key, 1L)
  expect_true(e$voided)
  expect_equal(e$voided_by_key, 2L)
  expect_false(e$eligible)
  # A voider reaches an SSI only as far as the window its own implant flag
  # would open: 40 days before a deep SSI, the day-20 voider without an
  # implant stands outside its own 30 days and voids nothing; carrying an
  # implant, it reaches the 90 and voids.
  f <- neoipcr:::.ssi_attribution(attrib_ds(
    procedures = list(attrib_procedure(day = 0L, implant = TRUE),
                      attrib_procedure(day = 20L, main = "ZZZ.ZZ.ZZ")),
    ssis = list(attrib_ssi(day = 60L, type = "2"))))
  expect_equal(f$attributed_key, 1L)
  expect_false(f$voided)
  expect_true(f$eligible)
  g <- neoipcr:::.ssi_attribution(attrib_ds(
    procedures = list(attrib_procedure(day = 0L, implant = TRUE),
                      attrib_procedure(day = 20L, main = "ZZZ.ZZ.ZZ",
                                       implant = TRUE)),
    ssis = list(attrib_ssi(day = 60L, type = "2"))))
  expect_true(g$voided)
  expect_false(g$eligible)
})

test_that("a surgery form without any code is placed by none", {
  # Nothing shows a codeless form was a puncture: it joins the reading of
  # the codes no group takes. It ends nothing, so the holder stands and the
  # codeless form of its day voids the attribution.
  a <- neoipcr:::.ssi_attribution(attrib_ds(
    procedures = list(attrib_procedure(day = 0L),
                      attrib_procedure(day = 5L, main = NA_character_)),
    ssis = list(attrib_ssi(day = 10L))))
  expect_equal(a$attributed_key, 1L)
  expect_true(a$voided)
  expect_equal(a$voided_by_key, 2L)
  expect_false(a$eligible)
  # Recorded as a revision it ends the earlier window on its own date, so
  # the SSI of day 10 stands in no window and is attributed to nothing.
  b <- neoipcr:::.ssi_attribution(attrib_ds(
    procedures = list(attrib_procedure(day = 0L),
                      attrib_procedure(day = 5L, main = NA_character_,
                                       revision = TRUE)),
    ssis = list(attrib_ssi(day = 10L))))
  expect_equal(b$attributed_key, NA_integer_)
  expect_false(b$voided)
  expect_false(b$eligible)
  # The codeless form on the date of death stands at the pair's centre: it
  # is placed, only by none, so the SSI present at that day's surgery
  # leaves with it.
  c_row <- neoipcr:::.ssi_attribution(attrib_ds(
    procedures = list(attrib_procedure(day = 20L, main = NA_character_)),
    ssis = list(attrib_ssi(day = 20L, present = TRUE)), death = 20L))
  expect_equal(c_row$attributed_key, 1L)
  expect_true(c_row$attributed_is_death_procedure)
  expect_false(c_row$eligible)
})

# --- What is no surgical procedure ---

test_that("a puncture neither opens nor ends a window", {
  # A drain coded percutaneous is no surgical procedure: its revision flag
  # ends nothing, and the earlier procedure's window stands.
  a <- neoipcr:::.ssi_attribution(attrib_ds(
    procedures = list(attrib_procedure(day = 0L),
                      attrib_procedure(day = 20L, main = "KMA.JB.AE",
                                       revision = TRUE)),
    ssis = list(attrib_ssi(day = 25L))))
  expect_equal(a$holder_keys[[1]], 1L)
  expect_equal(a$attributed_key, 1L)
  expect_true(a$eligible)
  # Held only by the puncture's own form window: warning 72's, not rule
  # 19's error.
  b <- neoipcr:::.ssi_attribution(attrib_ds(
    procedures = list(attrib_procedure(day = 20L, main = "PAK.JB.AE")),
    ssis = list(attrib_ssi(day = 25L))))
  expect_true(b$held_by_form)
  expect_equal(b$holder_keys[[1]], integer(0))
  expect_false(b$eligible)
})

test_that("an operation carrying a drain beside its codes stays surgical", {
  # The classifier drops the codes that are no surgical procedure, so the
  # form joins the group its operation's codes place.
  a <- neoipcr:::.ssi_attribution(attrib_ds(
    procedures = list(attrib_procedure(day = 0L, main = "KBF.LI.AA",
                                       side1 = "KMA.JB.AE")),
    ssis = list(attrib_ssi(day = 10L))))
  expect_equal(a$attributed_key, 1L)
  expect_true(a$eligible)
})

# --- Procedures on the date of death ---

test_that("a procedure on the date of death is absent for attribution", {
  base <- list(attrib_procedure(day = 0L),
               attrib_procedure(day = 20L, main = "KBF.LI.AA"))
  # It opens no window and ends none: the SSI of its date goes to the most
  # recent earlier window, which stands untouched.
  a <- neoipcr:::.ssi_attribution(attrib_ds(
    procedures = base, ssis = list(attrib_ssi(day = 20L)), death = 20L))
  expect_equal(a$holder_keys[[1]], 1L)
  expect_equal(a$attributed_key, 1L)
  expect_false(a$voided)
  expect_true(a$eligible)
  # An SSI only its implant window would reach is held by its form yet
  # attributable to nothing: warning 72's.
  b <- neoipcr:::.ssi_attribution(attrib_ds(
    procedures = list(attrib_procedure(day = 0L),
                      attrib_procedure(day = 20L, main = "KBF.LI.AA",
                                       implant = TRUE)),
    ssis = list(attrib_ssi(day = 40L, type = "2")), death = 20L))
  expect_true(b$held_by_form)
  expect_equal(b$holder_keys[[1]], integer(0))
  expect_false(b$voided)
  expect_false(b$eligible)
  # A revision on the date of death ends nothing either.
  d <- neoipcr:::.ssi_attribution(attrib_ds(
    procedures = list(attrib_procedure(day = 0L),
                      attrib_procedure(day = 20L, main = "KBF.LI.AA",
                                       revision = TRUE)),
    ssis = list(attrib_ssi(day = 25L)), death = 20L))
  expect_equal(d$holder_keys[[1]], 1L)
  expect_equal(d$attributed_key, 1L)
  expect_true(d$eligible)
  # Without the death the very same form takes the SSI itself.
  e <- neoipcr:::.ssi_attribution(attrib_ds(
    procedures = base, ssis = list(attrib_ssi(day = 20L))))
  expect_equal(e$attributed_key, 2L)
})

test_that("a procedure on the date of death takes only an SSI present at its surgery", {
  a <- neoipcr:::.ssi_attribution(attrib_ds(
    procedures = list(attrib_procedure(day = 20L, main = "KBF.LI.AA")),
    ssis = list(attrib_ssi(day = 20L, present = TRUE)), death = 20L))
  expect_equal(a$attributed_key, 1L)
  expect_true(a$attributed_is_death_procedure)
  expect_equal(a$holder_keys[[1]], integer(0))
  # The pair leaves with its procedure: attributed to it, yet not eligible,
  # and silent — the state the Protocol expects, no warning's to ask.
  expect_false(a$eligible)
  # The same SSI without the flag is held by the form yet attributed to
  # nothing — warning 72's.
  b <- neoipcr:::.ssi_attribution(attrib_ds(
    procedures = list(attrib_procedure(day = 20L, main = "KBF.LI.AA")),
    ssis = list(attrib_ssi(day = 20L, present = FALSE)), death = 20L))
  expect_true(b$held_by_form)
  expect_equal(b$attributed_key, NA_integer_)
  expect_false(b$eligible)
  # The pair is dated: a present-at-surgery SSI of an earlier date keeps
  # its ordinary attribution beside a procedure on the date of death.
  c_row <- neoipcr:::.ssi_attribution(attrib_ds(
    procedures = list(attrib_procedure(day = 0L),
                      attrib_procedure(day = 30L, main = "KBF.LI.AA")),
    ssis = list(attrib_ssi(day = 10L, present = TRUE)), death = 30L))
  expect_equal(c_row$attributed_key, 1L)
  expect_false(c_row$attributed_is_death_procedure)
  expect_true(c_row$eligible)
})

test_that("the death pair carries every placed procedure of the death date as its same-date set", {
  # The SSI present at the surgery of the date of death is attributed to one
  # procedure of that date, but the pair's same-date set holds every placed
  # procedure of that date, not only the attributed one. The shared levels those
  # procedures stand in then place the pair's present-at-surgery count exactly as an
  # eligible SSI's candidates do. A set read only from the attributed key would name
  # the lone key here.
  a <- neoipcr:::.ssi_attribution(attrib_ds(
    procedures = list(attrib_procedure(day = 20L, main = "KBF.LI.AA"),
                      attrib_procedure(day = 20L, main = "PAM.MK.AA",
                                       description = "Second procedure")),
    ssis = list(attrib_ssi(day = 20L, present = TRUE)), death = 20L))
  expect_true(a$attributed_is_death_procedure)
  expect_equal(a$attributed_key, 1L)
  expect_false(a$eligible)
  expect_equal(sort(a$same_date_keys[[1]]), c(1L, 2L))
})

test_that("a procedure on the date of death voids nothing", {
  # The voiding skips the death date as opening and ending do: the SSI of
  # that date keeps the attribution the earlier window gave it.
  a <- neoipcr:::.ssi_attribution(attrib_ds(
    procedures = list(attrib_procedure(day = 0L),
                      attrib_procedure(day = 20L, main = "ZZZ.ZZ.ZZ")),
    ssis = list(attrib_ssi(day = 20L)), death = 20L))
  expect_equal(a$attributed_key, 1L)
  expect_false(a$voided)
  expect_true(a$eligible)
})

test_that("the date of death comes only from completed end forms of stays not cancelled", {
  # An end form not yet completed records no death: no pair forms, and the
  # SSI present at the surgery of its date is attributed as on any other
  # day.
  a <- neoipcr:::.ssi_attribution(attrib_ds(
    procedures = list(attrib_procedure(day = 20L, main = "KBF.LI.AA")),
    ssis = list(attrib_ssi(day = 20L, present = TRUE)), death = 20L,
    event_st = c("COMPLETED", "COMPLETED", "VISITED")))
  expect_equal(a$attributed_key, 1L)
  expect_false(a$attributed_is_death_procedure)
  expect_true(a$eligible)
  # The very same form on a cancelled stay records no death either.
  b <- neoipcr:::.ssi_attribution(attrib_ds(
    procedures = list(attrib_procedure(day = 20L, main = "KBF.LI.AA")),
    ssis = list(attrib_ssi(day = 20L, present = TRUE)), death = 20L,
    n_enrollments = 2L, enrollment_st = c("COMPLETED", "CANCELLED"),
    end_enrollment = 2L))
  expect_equal(b$attributed_key, 1L)
  expect_false(b$attributed_is_death_procedure)
  expect_true(b$eligible)
  # Of two completed death forms, one per stay, the earliest records the
  # death: the procedure of that day takes the pair even when the later
  # form was built first, so it is the earliest date the pair falls on.
  c_row <- neoipcr:::.ssi_attribution(attrib_ds(
    procedures = list(attrib_procedure(day = 20L, main = "KBF.LI.AA")),
    ssis = list(attrib_ssi(day = 20L, present = TRUE)), death = c(40L, 20L),
    n_enrollments = 2L, end_enrollment = c(1L, 2L)))
  expect_equal(c_row$attributed_key, 1L)
  expect_true(c_row$attributed_is_death_procedure)
  expect_false(c_row$eligible)
})

test_that("only a procedure the classifier places can take the death pair", {
  # A needle puncture standing on the death date is no surgery at the
  # pair's centre: the SSI present at a surgery of that date goes to the
  # most recent earlier window, like any other SSI of that date.
  a <- neoipcr:::.ssi_attribution(attrib_ds(
    procedures = list(attrib_procedure(day = 0L),
                      attrib_procedure(day = 20L, main = "PAK.JB.AE",
                                       description = "Drain")),
    ssis = list(attrib_ssi(day = 20L, present = TRUE)), death = 20L))
  expect_equal(a$attributed_key, 1L)
  expect_false(a$attributed_is_death_procedure)
  expect_true(a$eligible)
  # With no earlier window the puncture's form still holds the SSI yet
  # nothing receives it: warning 72's case, not the pair's.
  b <- neoipcr:::.ssi_attribution(attrib_ds(
    procedures = list(attrib_procedure(day = 20L, main = "PAK.JB.AE",
                                       description = "Drain")),
    ssis = list(attrib_ssi(day = 20L, present = TRUE)), death = 20L))
  expect_true(b$held_by_form)
  expect_equal(b$attributed_key, NA_integer_)
  expect_false(b$eligible)
  expect_false(b$attributed_is_death_procedure)
  # A code the classifier places in no group stands at the pair's centre
  # too: it is placed, only by none.
  c_row <- neoipcr:::.ssi_attribution(attrib_ds(
    procedures = list(attrib_procedure(day = 20L, main = "ZZZ.ZZ.ZZ")),
    ssis = list(attrib_ssi(day = 20L, present = TRUE)), death = 20L))
  expect_equal(c_row$attributed_key, 1L)
  expect_true(c_row$attributed_is_death_procedure)
  expect_false(c_row$eligible)
})

test_that("a procedure event without its form row is no form to the core", {
  # A completed, dated surgery event carrying no surgery form data is no
  # form to the core: it opens no window and holds no SSI — the SSI stands
  # outside every window, rule 19's to report.
  ds <- attrib_ds(procedures = list(attrib_procedure(day = 0L)),
                  ssis = list(attrib_ssi(day = 10L)))
  ds$surgeryData <- ds$surgeryData[0, , drop = FALSE]
  a <- neoipcr:::.ssi_attribution(ds)
  expect_false(a$held_by_form)
  expect_equal(a$attributed_key, NA_integer_)
  expect_false(a$eligible)
  # It is no voider either: its empty code slots are no codeless form, the
  # event carries no form at all, so the attribution stands.
  ds2 <- attrib_ds(procedures = list(attrib_procedure(day = 0L),
                                      attrib_procedure(day = 5L)),
                   ssis = list(attrib_ssi(day = 10L)))
  ds2$surgeryData <- ds2$surgeryData[ds2$surgeryData$event_key != 2L, ,
                                      drop = FALSE]
  b <- neoipcr:::.ssi_attribution(ds2)
  expect_equal(b$attributed_key, 1L)
  expect_false(b$voided)
  expect_true(b$eligible)
  # Nor does it stand at a pair's centre on the date of death.
  ds3 <- attrib_ds(procedures = list(attrib_procedure(day = 20L)),
                   ssis = list(attrib_ssi(day = 20L, present = TRUE)),
                   death = 20L)
  ds3$surgeryData <- ds3$surgeryData[0, , drop = FALSE]
  c_row <- neoipcr:::.ssi_attribution(ds3)
  expect_equal(c_row$attributed_key, NA_integer_)
  expect_false(c_row$attributed_is_death_procedure)
})

test_that("an SSI event without its form row is attributed to no procedure", {
  ds <- attrib_ds(procedures = list(attrib_procedure(day = 0L)),
                  ssis = list(attrib_ssi(day = 10L), attrib_ssi(day = 12L)))
  dropped <- ds$ssiData$event_key[[1]]
  ds$ssiData <- ds$ssiData[ds$ssiData$event_key != dropped, , drop = FALSE]
  a <- neoipcr:::.ssi_attribution(ds)
  expect_equal(a$event_key, ds$ssiData$event_key)
  expect_equal(a$attributed_key, 1L)
})

test_that("a dataset without the code column leaves every form inert", {
  # Where the option tier leaves the main code column out, nothing can be
  # placed: no window opens, and the death-date pair has no centre — the
  # SSI present at that surgery is held by the form yet takes nothing.
  ds <- attrib_ds(
    procedures = list(attrib_procedure(day = 20L, main = "KBF.LI.AA")),
    ssis = list(attrib_ssi(day = 20L, present = TRUE)), death = 20L)
  ds$surgeryData$main_procedure_code <- NULL
  a <- neoipcr:::.ssi_attribution(ds)
  expect_true(a$held_by_form)
  expect_equal(a$attributed_key, NA_integer_)
  expect_false(a$attributed_is_death_procedure)
  expect_false(a$eligible)
})

test_that("endings read every revision form without pairing masks", {
  # Of the four revisions, only the day-25 and the day-40 one fall after the
  # day-20 window: the day-25 one ends that window on its own date and,
  # carrying a code that places nothing, opens none; the day-40 one opens
  # only its own window, which the SSI of day 35 stands before. Nothing
  # holds the SSI in a window, though its form's naive window does.
  a <- neoipcr:::.ssi_attribution(attrib_ds(
    procedures = list(attrib_procedure(day = 20L),
                      attrib_procedure(day = 5L, revision = TRUE),
                      attrib_procedure(day = 25L, revision = TRUE,
                                       main = "ZZZ.ZZ.ZZ"),
                      attrib_procedure(day = 10L, revision = TRUE,
                                       main = "ZZZ.ZZ.ZZ"),
                      attrib_procedure(day = 40L, revision = TRUE)),
    ssis = list(attrib_ssi(day = 35L))))
  expect_true(a$held_by_form)
  expect_equal(a$holder_keys[[1]], integer(0))
  expect_equal(a$attributed_key, NA_integer_)
  expect_false(a$eligible)
})

# --- The most recent date with several holders ---

test_that("the core names the holders of the most recent date together", {
  # Two procedures of one date hold the SSI: both stand at the attributed
  # date, neither among the other holders — the case warning 71 reports.
  a <- neoipcr:::.ssi_attribution(attrib_ds(
    procedures = list(attrib_procedure(day = 10L, main = "KBF.LI.AA"),
                      attrib_procedure(day = 10L, main = "PAM.MK.AA",
                                       description = "Second procedure")),
    ssis = list(attrib_ssi(day = 20L))))
  expect_equal(a$attributed_date, as.Date("2024-01-11"))
  expect_equal(sort(a$same_date_keys[[1]]), c(1L, 2L))
  expect_equal(a$other_holder_keys[[1]], integer(0))
  expect_true(a$eligible)
  # With an earlier window holding it too, the earlier procedure stands
  # among the other holders — warning 70's case beside 71's.
  b <- neoipcr:::.ssi_attribution(attrib_ds(
    procedures = list(attrib_procedure(day = 0L, main = "JBA.MK.AA"),
                      attrib_procedure(day = 10L, main = "KBF.LI.AA"),
                      attrib_procedure(day = 10L, main = "PAM.MK.AA",
                                       description = "Second procedure")),
    ssis = list(attrib_ssi(day = 20L))))
  expect_equal(sort(b$same_date_keys[[1]]), c(2L, 3L))
  expect_equal(b$other_holder_keys[[1]], 1L)
  expect_true(b$eligible)
})

test_that("the core attributes across stays and to the most recent holder", {
  # A procedure of a later stay opens a window an earlier stay's SSI lies
  # in, and the more recent of two covering procedures takes the SSI.
  a <- neoipcr:::.ssi_attribution(attrib_ds(
    procedures = list(attrib_procedure(day = 0L),
                      attrib_procedure(day = 15L, main = "KBF.LI.AA",
                                       enrollment = 2L)),
    ssis = list(attrib_ssi(day = 20L, enrollment = 1L)),
    n_enrollments = 2L))
  expect_equal(a$holder_keys[[1]], c(2L, 1L))
  expect_equal(a$attributed_key, 2L)
  expect_equal(a$other_holder_keys[[1]], 1L)
  expect_true(a$eligible)
})

test_that("the core leaves an SSI without any procedure unheld and ineligible", {
  a <- neoipcr:::.ssi_attribution(attrib_ds(
    ssis = list(attrib_ssi(day = 10L))))
  expect_false(a$held_by_form)
  expect_equal(a$attributed_key, NA_integer_)
  expect_false(a$eligible)
  # Unheld is rule 19's question, not warning 72's reason: the row carries
  # no reason.
  expect_identical(a$reason, NA_character_)
  expect_identical(a$reason_key, NA_integer_)
})

test_that("the core names the reason and the procedure warning 72 reports", {
  # The reason column stands on every row that goes without an eligible
  # procedure although a form holds it — the row warning 72 reports — and
  # `reason_key` names the procedure the reason is about.
  a <- neoipcr:::.ssi_attribution(attrib_ds(
    procedures = list(attrib_procedure(day = 0L),
                      attrib_procedure(day = 10L),
                      attrib_procedure(day = 12L, main = "ZZZ.ZZ.ZZ")),
    ssis = list(attrib_ssi(day = 15L))))
  expect_equal(a$reason, "voided")
  expect_equal(a$reason_key, 3L)
  a <- neoipcr:::.ssi_attribution(attrib_ds(
    procedures = list(attrib_procedure(day = 5L, main = "ZZZ.ZZ.ZZ")),
    ssis = list(attrib_ssi(day = 10L))))
  expect_equal(a$reason, "ungrouped")
  expect_equal(a$reason_key, 1L)
  # An eligible SSI carries no reason: nothing is missing from it.
  a <- neoipcr:::.ssi_attribution(attrib_ds(
    procedures = list(attrib_procedure(day = 0L)),
    ssis = list(attrib_ssi(day = 10L))))
  expect_identical(a$reason, NA_character_)
  expect_identical(a$reason_key, NA_integer_)
  # The silent death pair carries none either: it is no warning's to ask.
  a <- neoipcr:::.ssi_attribution(attrib_ds(
    procedures = list(attrib_procedure(day = 20L, main = "KBF.LI.AA")),
    ssis = list(attrib_ssi(day = 20L, present = TRUE)), death = 20L))
  expect_true(a$attributed_is_death_procedure)
  expect_identical(a$reason, NA_character_)
  expect_identical(a$reason_key, NA_integer_)
})

# --- Rule 19 keeps judging exactly what the core's naive predicate judges ---

test_that("rule 19 reports what the core finds unheld by any form window", {
  # A form holds the SSI although no surgical procedure does: rule 19
  # stays silent where warning 72 will not.
  expect_equal(nrow(neoipcr:::validation_rule_19(attrib_ds(
    procedures = list(attrib_procedure(day = 20L, main = "PAK.JB.AE")),
    ssis = list(attrib_ssi(day = 25L))), NULL)), 0L)
  # No form's window holds it: rule 19's error stands.
  expect_equal(nrow(neoipcr:::validation_rule_19(attrib_ds(
    procedures = list(attrib_procedure(day = 0L, main = "PAK.JB.AE")),
    ssis = list(attrib_ssi(day = 40L))), NULL)), 1L)
})

# --- .ssi_slot_flags merges the three flag sources for a slot row ---

test_that(".ssi_slot_flags folds a carry-gate rule the wide sources lack", {
  # Event 3 appears in neither wide source, and the carry gate holds rule 777
  # on it — a rule neither the wide findings nor the SSI-form error rules carry.
  # The merge is where a carried form's own narrow error reaches its row, so the
  # carry flag must land; drop it from the bind and this fails.
  res <- neoipcr:::.ssi_slot_flags(
    wide_ssi_flags = tibble::tibble(event_key = c(1L, 1L), rule_id = c(19L, 49L)),
    v_ssi = tibble::tibble(event_key = 2L, rule_id = 55L),
    carry_flags = tibble::tibble(event_key = 3L, rule_id = 777L))
  expect_true(any(res$event_key == 3L & res$rule_id == 777L))
})

test_that(".ssi_slot_flags keeps a rule the wide sources already hold once", {
  # The same (event, rule) arriving as both a wide finding and a carry flag is
  # one row, not two.
  res <- neoipcr:::.ssi_slot_flags(
    wide_ssi_flags = tibble::tibble(event_key = 1L, rule_id = 19L),
    v_ssi = tibble::tibble(event_key = integer(0), rule_id = integer(0)),
    carry_flags = tibble::tibble(event_key = 1L, rule_id = 19L))
  expect_equal(sum(res$event_key == 1L & res$rule_id == 19L), 1L)
})

test_that(".ssi_slot_flags leaves out the v_ssi rules outside the SSI-form set", {
  # v_ssi carries every validation finding; only its SSI-form error rules belong
  # on a slot row. Rule 55 (an error rule) joins; rule 999 (not one) does not.
  res <- neoipcr:::.ssi_slot_flags(
    wide_ssi_flags = tibble::tibble(event_key = integer(0), rule_id = integer(0)),
    v_ssi = tibble::tibble(event_key = c(2L, 2L), rule_id = c(55L, 999L)),
    carry_flags = tibble::tibble(event_key = integer(0), rule_id = integer(0)))
  expect_true(any(res$event_key == 2L & res$rule_id == 55L))
  expect_false(any(res$event_key == 2L & res$rule_id == 999L))
})
