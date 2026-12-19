# Tests for R/validation-rules-dates.R — rules 3, 4, 12-15.

# --- Rule 3: admission event date differs from enrollment date ---

rule_3_ds <- function(admission_date)
  make_test_ds(
    patients    = make_test_patients(1),
    enrollments = make_test_enrollments(1,
      patient_keys = 1L,
      enrolledAt = as.Date("2024-01-01")),
    events = make_test_events(1,
      enrollment_keys = 1L,
      patient_keys    = 1L,
      event_type_keys = "adm",
      occurredAt = as.Date(admission_date)))

test_that("rule 3 detects admission date != enrollment date", {
  ds <- rule_3_ds("2024-01-02")
  result <- neoipcr:::validation_rule_3(ds, NULL)
  expect_equal(nrow(result), 1L)
  expect_declared_context(result)
  expect_declared_form(result, ds)
  expect_equal(result$rule_id, 3L)
  expect_equal(result$enrollment_key, 1L)
  expect_equal(result$event_key, 1L)
  expect_s3_class(result$context[[1]], "tbl_df")
  expect_named(result$context[[1]], c("enrolledAt", "occurredAt"))
  expect_equal(result$context[[1]]$occurredAt, as.Date("2024-01-02"))
})

test_that("rule 3 returns no rows when dates match", {
  expect_equal(nrow(neoipcr:::validation_rule_3(rule_3_ds("2024-01-01"), NULL)), 0L)
})

test_that("rule 3 honours exceptions", {
  result <- neoipcr:::validation_rule_3(
    rule_3_ds("2024-01-02"), make_test_exceptions(3L, enrollment_key = 1L))
  expect_equal(nrow(result), 0L)
})

# --- Rule 4: surveillance end date before admission date ---

rule_4_ds <- function(admission_date, end_date)
  make_test_ds(
    patients    = make_test_patients(1),
    enrollments = make_test_enrollments(1, patient_keys = 1L),
    events = make_test_events(2,
      enrollment_keys = c(1L, 1L),
      patient_keys    = c(1L, 1L),
      event_type_keys = c("adm", "end"),
      occurredAt = as.Date(c(admission_date, end_date))))

test_that("rule 4 detects end date before admission date", {
  ds <- rule_4_ds("2024-01-10", "2024-01-05")
  result <- neoipcr:::validation_rule_4(ds, NULL)
  expect_equal(nrow(result), 1L)
  expect_declared_context(result)
  expect_declared_form(result, ds)
  expect_equal(result$rule_id, 4L)
  # The finding names the end event.
  expect_equal(result$event_key, 2L)
  expect_named(result$context[[1]], c("admOccurredAt", "endOccurredAt"))
})

test_that("rule 4 returns no rows when end is after admission", {
  expect_equal(nrow(neoipcr:::validation_rule_4(rule_4_ds("2024-01-01", "2024-01-15"), NULL)), 0L)
})

test_that("rule 4 honours exceptions", {
  result <- neoipcr:::validation_rule_4(
    rule_4_ds("2024-01-10", "2024-01-05"), make_test_exceptions(4L, enrollment_key = 1L))
  expect_equal(nrow(result), 0L)
})

# --- Rules 12-15: infection/surgery event date outside the enrolment window ---
# Rule 12=bsi, 13=nec, 14=hap, 15=pro. They share one shape. The window runs
# from the later of the enrolment date and the admission date — the
# enrolment date alone where the stay has no admission date — to the
# surveillance-end event, and stays open above while the stay carries no end
# event. A surgical site infection is not held to it (see rule 19).

window_ds <- function(event_type, event_date, admission_date = "2024-01-01",
                      end_date = "2024-01-15", status = NULL)
{
  open <- is.na(end_date)
  status <- status %||% if (open) "ACTIVE" else "COMPLETED"
  types <- if (open) c("adm", event_type) else c("adm", "end", event_type)
  dates <- if (open) c(admission_date, event_date) else
    c(admission_date, end_date, event_date)
  make_test_ds(
    patients    = make_test_patients(1),
    enrollments = make_test_enrollments(1,
      patient_keys = 1L,
      enrolledAt = as.Date("2024-01-01"),
      status = factor(status, levels = c("ACTIVE", "COMPLETED", "CANCELLED"))),
    events = make_test_events(length(types),
      enrollment_keys = rep(1L, length(types)),
      patient_keys    = rep(1L, length(types)),
      event_type_keys = types,
      occurredAt = as.Date(dates)))
}

# An enrolment carrying no admission event: the stay has no admission date to
# narrow the window's lower bound, so the enrolment date alone bounds it from
# below. A surveillance-end event still bounds it from above where the stay
# carries one, which `end_date` asks for.
admless_ds <- function(event_type, event_date, status = "ACTIVE", end_date = NA)
{
  types <- if (is.na(end_date)) event_type else c("end", event_type)
  dates <- if (is.na(end_date)) event_date else c(end_date, event_date)
  make_test_ds(
    patients    = make_test_patients(1),
    enrollments = make_test_enrollments(1,
      patient_keys = 1L,
      enrolledAt = as.Date("2024-01-01"),
      status = factor(status, levels = c("ACTIVE", "COMPLETED", "CANCELLED"))),
    events = make_test_events(length(types),
      enrollment_keys = rep(1L, length(types)),
      patient_keys    = rep(1L, length(types)),
      event_type_keys = types,
      occurredAt = as.Date(dates)))
}

date_rules <- list(
  list(rule = 12L, type = "bsi", fun = neoipcr:::validation_rule_12),
  list(rule = 13L, type = "nec", fun = neoipcr:::validation_rule_13),
  list(rule = 14L, type = "hap", fun = neoipcr:::validation_rule_14),
  list(rule = 15L, type = "pro", fun = neoipcr:::validation_rule_15)
)

for (entry in date_rules) {
  local({
    r <- entry$rule
    t <- entry$type
    f <- entry$fun

    test_that(paste0("rule ", r, " detects ", t, " event after the surveillance end"), {
      result <- f(window_ds(t, "2024-02-01"), NULL)
      expect_equal(nrow(result), 1L)
      expect_declared_context(result)
      expect_equal(result$rule_id, r)
      expect_equal(result$event_key, 3L)
      expect_named(
        result$context[[1]],
        c("enrolledAt", "admOccurredAt", "endOccurredAt", paste0(t, "OccurredAt")))
      expect_equal(result$context[[1]][[paste0(t, "OccurredAt")]], as.Date("2024-02-01"))
    })

    test_that(paste0("rule ", r, " detects ", t, " event before the admission event"), {
      # The enrolment starts on the first, the admission form is dated the
      # third: an event on the second is inside the enrolment but before the
      # admission, and is a finding.
      result <- f(window_ds(t, "2024-01-02", admission_date = "2024-01-03"), NULL)
      expect_equal(nrow(result), 1L)
    })

    test_that(paste0("rule ", r, " returns no rows when ", t, " event is within the window"), {
      expect_equal(nrow(f(window_ds(t, "2024-01-10"), NULL)), 0L)
    })

    test_that(paste0("rule ", r, " counts the admission and surveillance-end days as inside the window"), {
      expect_equal(nrow(f(window_ds(t, "2024-01-01"), NULL)), 0L)
      expect_equal(nrow(f(window_ds(t, "2024-01-15"), NULL)), 0L)
      expect_equal(nrow(f(window_ds(t, "2024-01-16"), NULL)), 1L)
    })

    test_that(paste0("rule ", r, " detects ", t,
                     " event before an open stay's first day"), {
      # Without a surveillance-end event the lower bound is still fully
      # knowable, so the infection dated the day before the enrolment is a
      # finding; the context keeps its fields, the end date missing.
      result <- f(window_ds(t, "2023-12-31", end_date = NA), NULL)
      expect_equal(nrow(result), 1L)
      expect_declared_context(result)
      expect_equal(result$context[[1]][[paste0(t, "OccurredAt")]],
                   as.Date("2023-12-31"))
      expect_identical(result$context[[1]]$endOccurredAt, as.Date(NA))
    })

    test_that(paste0("rule ", r, " detects ", t,
                     " event before an open stay's admission"), {
      result <- f(window_ds(t, "2024-01-02", admission_date = "2024-01-03",
                            end_date = NA), NULL)
      expect_equal(nrow(result), 1L)
      expect_declared_context(result)
    })

    test_that(paste0("rule ", r, " holds no upper bound on an open ", t,
                     " stay"), {
      # The window has no end until the surveillance-end event arrives: an
      # infection far past the admission day and one inside the stay are
      # both unjudged.
      expect_equal(nrow(f(window_ds(t, "2024-06-01", end_date = NA), NULL)), 0L)
      expect_equal(nrow(f(window_ds(t, "2024-01-10", end_date = NA), NULL)), 0L)
    })

    test_that(paste0("rule ", r, " opens and closes ", t,
                     " on the end event, not the enrolment status"), {
      # The window's key is the surveillance-end event alone: a completed
      # enrolment missing that event is open, and a stay carrying it is
      # bounded even while the enrolment is active.
      expect_equal(nrow(f(window_ds(t, "2023-12-31", end_date = NA,
                                    status = "COMPLETED"), NULL)), 1L)
      expect_equal(nrow(f(window_ds(t, "2024-02-01",
                                    status = "ACTIVE"), NULL)), 1L)
      expect_equal(nrow(f(window_ds(t, "2024-01-10",
                                    status = "ACTIVE"), NULL)), 0L)
    })

    test_that(paste0("rule ", r, " detects ", t,
                     " event before an enrolment without an admission event"), {
      # The admission date narrows the lower bound where it stands; where it
      # does not, the enrolment date alone bounds the window, and an
      # infection or surgery form dated before it is a finding on any stay.
      result <- f(admless_ds(t, "2023-12-31"), NULL)
      expect_equal(nrow(result), 1L)
      expect_declared_context(result)
      expect_equal(result$event_key, 1L)
      expect_equal(result$context[[1]][[paste0(t, "OccurredAt")]],
                   as.Date("2023-12-31"))
      expect_identical(result$context[[1]]$admOccurredAt, as.Date(NA))
      expect_identical(result$context[[1]]$endOccurredAt, as.Date(NA))
    })

    test_that(paste0("rule ", r,
                     " bounds an enrolment without an admission event on its enrolment date alone"), {
      # Nothing else may fire where the admission event is absent: on an
      # open stay without one the lower bound is the enrolment date itself,
      # so an infection or surgery event on or after it falls in the window,
      # and only the surveillance-end event, which an open stay lacks,
      # bounds the window from above.
      expect_equal(nrow(f(admless_ds(t, "2024-01-01"), NULL)), 0L)
      expect_equal(nrow(f(admless_ds(t, "2024-01-10"), NULL)), 0L)
    })

    test_that(paste0("rule ", r, " bounds ", t,
                     " dates on the enrolment date where the admission event carries none"), {
      # The lower bound asks for the admission date, not for the event: an
      # admission event without a date bounds nothing, so the enrolment
      # date alone bounds from below, as on a stay without the event.
      result <- f(window_ds(t, "2023-12-31", admission_date = NA), NULL)
      expect_equal(nrow(result), 1L)
      expect_declared_context(result)
      expect_equal(result$event_key, 3L)
      expect_identical(result$context[[1]]$admOccurredAt, as.Date(NA))
      expect_equal(nrow(f(window_ds(t, "2024-01-10",
                                    admission_date = NA), NULL)), 0L)
    })

    test_that(paste0("rule ", r, " judges ", t,
                     " dates on a cancelled enrolment without an admission event"), {
      # The window asks for the events, never for the enrolment status.
      expect_equal(nrow(f(admless_ds(t, "2023-12-31", status = "CANCELLED"), NULL)), 1L)
      expect_equal(nrow(f(admless_ds(t, "2024-01-10", status = "CANCELLED"), NULL)), 0L)
    })

    test_that(paste0("rule ", r,
                     " detects ", t,
                     " event after the surveillance end of an admission-less stay"), {
      # The surveillance-end bound stands on its own: an enrolment without
      # an admission event is still bounded above where it carries the
      # surveillance-end event.
      result <- f(admless_ds(t, "2024-02-01", status = "COMPLETED",
                             end_date = "2024-01-15"), NULL)
      expect_equal(nrow(result), 1L)
      expect_declared_context(result)
      expect_equal(result$event_key, 2L)
      expect_identical(result$context[[1]]$admOccurredAt, as.Date(NA))
      expect_equal(result$context[[1]]$endOccurredAt, as.Date("2024-01-15"))
    })

    test_that(paste0("rule ", r,
                     " keeps an admission-less stay's event within the window unjudged"), {
      # The window's bound days themselves count as inside it: an infection
      # or surgery event dated on the enrolment date or on the surveillance-end
      # date stays unjudged, as on a stay that carries an admission event.
      expect_equal(nrow(f(admless_ds(t, "2024-01-01", status = "COMPLETED",
                                     end_date = "2024-01-15"), NULL)), 0L)
      expect_equal(nrow(f(admless_ds(t, "2024-01-15", status = "COMPLETED",
                                     end_date = "2024-01-15"), NULL)), 0L)
    })

    test_that(paste0("rule ", r, " honours exceptions on an open ", t,
                     " stay"), {
      ds <- window_ds(t, "2023-12-31", end_date = NA)
      expect_equal(nrow(f(ds, NULL)), 1L)
      expect_equal(nrow(f(ds, make_test_exceptions(r, event_key = 2L))), 0L)
    })

    test_that(paste0("rule ", r, " honours exceptions"), {
      result <- f(window_ds(t, "2024-02-01"), make_test_exceptions(r, event_key = 3L))
      expect_equal(nrow(result), 0L)
    })
  })
}
