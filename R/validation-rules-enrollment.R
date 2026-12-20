# Find patient records without an enrolment.
validation_rule_1 <- function(x, exceptions)
{
  check_neoipcr_ds(x)

  x$patients |>
    dplyr::select("patient_key") |>
    dplyr::anti_join(
      x$enrollments,
      dplyr::join_by("patient_key")) |>
    dplyr::anti_join(
      .rule_exceptions(exceptions, 1L),
      dplyr::join_by("patient_key"), na_matches = "never") |>
    dplyr::mutate(
      rule_id        = 1L,
      patient_key    = .data$patient_key,
      enrollment_key = NA_integer_,
      event_key      = NA_integer_,
      context        = list(NULL),
      .keep = "none")
}

# Find active enrolments whose surveillance-end event is completed.
validation_rule_2 <- function(x, exceptions)
{
  check_neoipcr_ds(x)

  .with_status(x$enrollments, .enrollment_status_levels) |>
    dplyr::filter(.data$status == "ACTIVE") |>
    dplyr::select("patient_key", "enrollment_key") |>
    dplyr::inner_join(
      .with_status(x$events, .event_status_levels) |>
        dplyr::filter(.data$event_type_key == "end" &
                      .data$status == "COMPLETED") |>
        dplyr::select("enrollment_key", "event_key"),
      dplyr::join_by("enrollment_key")) |>
    dplyr::anti_join(
      .rule_exceptions(exceptions, 2L),
      dplyr::join_by("enrollment_key"), na_matches = "never") |>
    dplyr::mutate(
      rule_id        = 2L,
      patient_key    = .data$patient_key,
      enrollment_key = .data$enrollment_key,
      event_key      = .data$event_key,
      context        = list(NULL),
      .keep = "none")
}

# Find enrolments of one patient whose surveillance periods overlap. A
# period runs from the enrolment date to the surveillance-end event, both
# days included. An enrolment without a surveillance-end event, or whose
# end event carries no date, is known to be under surveillance on its
# enrolment date only, so that day is its period: it is found when the day
# falls inside another enrolment's period, and two such enrolments are found
# when they share the day.
validation_rule_17 <- function(x, exceptions)
{
  check_neoipcr_ds(x)

  intervals <- x$enrollments |>
    dplyr::select("patient_key", "enrollment_key", "enrolledAt") |>
    dplyr::left_join(
      x$events |>
        dplyr::filter(.data$event_type_key == "end") |>
        dplyr::select("enrollment_key", "endOccurredAt" = "occurredAt"),
      dplyr::join_by("enrollment_key")) |>
    dplyr::mutate(
      surveillanceInterval = lubridate::interval(
        .data$enrolledAt,
        dplyr::coalesce(.data$endOccurredAt, .data$enrolledAt)))

  intervals |>
    dplyr::inner_join(
      intervals,
      dplyr::join_by("patient_key"),
      relationship = "many-to-many",
      suffix = c("_this", "_other")) |>
    dplyr::filter(
      .data$enrollment_key_this != .data$enrollment_key_other &
        lubridate::int_overlaps(
          .data$surveillanceInterval_this,
          .data$surveillanceInterval_other)) |>
    dplyr::select(!c("surveillanceInterval_this", "surveillanceInterval_other")) |>
    dplyr::anti_join(
      .rule_exceptions(exceptions, 17L),
      dplyr::join_by("enrollment_key_this" == "enrollment_key"),
      na_matches = "never") |>
    tidyr::nest(context = c(
      "enrolledAt_this", "endOccurredAt_this",
      "enrolledAt_other", "endOccurredAt_other")) |>
    dplyr::mutate(
      rule_id        = 17L,
      patient_key    = .data$patient_key,
      enrollment_key = .data$enrollment_key_this,
      event_key      = NA_integer_,
      context        = .data$context,
      .keep = "none")
}

# Find completed enrolments without a surveillance-end event.
validation_rule_25 <- function(x, exceptions)
{
  check_neoipcr_ds(x)

  .with_status(x$enrollments, .enrollment_status_levels) |>
    dplyr::filter(.data$status == "COMPLETED") |>
    dplyr::select("patient_key", "enrollment_key") |>
    dplyr::anti_join(
      x$events |>
        dplyr::filter(.data$event_type_key == "end"),
      dplyr::join_by("enrollment_key")) |>
    dplyr::anti_join(
      .rule_exceptions(exceptions, 25L),
      dplyr::join_by("enrollment_key"), na_matches = "never") |>
    dplyr::mutate(
      rule_id        = 25L,
      patient_key    = .data$patient_key,
      enrollment_key = .data$enrollment_key,
      event_key      = NA_integer_,
      context        = list(NULL),
      .keep = "none")
}

# Find completed enrolments without an admission event.
validation_rule_26 <- function(x, exceptions)
{
  check_neoipcr_ds(x)

  .with_status(x$enrollments, .enrollment_status_levels) |>
    dplyr::filter(.data$status == "COMPLETED") |>
    dplyr::select("patient_key", "enrollment_key") |>
    dplyr::anti_join(
      x$events |>
        dplyr::filter(.data$event_type_key == "adm"),
      dplyr::join_by("enrollment_key")) |>
    dplyr::anti_join(
      .rule_exceptions(exceptions, 26L),
      dplyr::join_by("enrollment_key"), na_matches = "never") |>
    dplyr::mutate(
      rule_id        = 26L,
      patient_key    = .data$patient_key,
      enrollment_key = .data$enrollment_key,
      event_key      = NA_integer_,
      context        = list(NULL),
      .keep = "none")
}

# Find enrolments still active more than `.open_enrolment_max_days` after
# their enrolment date, measured against `as_of`, that have no
# surveillance-end event. Skips itself on a dataset that carries the
# enrolments' status but not the events', where an end form that is not
# completed is absent like a missing one.
validation_rule_43 <- function(x, exceptions, as_of)
{
  check_neoipcr_ds(x)

  # An import that requested active enrolments but only completed events
  # left out an end form that is not completed, so on such a dataset the
  # form is absent whether it is missing or merely open — this rule's
  # finding or rule 44's, which the dataset cannot tell apart. The status
  # columns say what was requested: the enrolments carrying one and the
  # events none is that shape.
  if ("status" %in% names(x$enrollments) && !("status" %in% names(x$events)))
    return(.rule_skipped(
      43L, "the events' status column, so an end form that is not completed is absent from it like a missing one"))

  .with_status(x$enrollments, .enrollment_status_levels) |>
    dplyr::filter(.data$status == "ACTIVE") |>
    dplyr::select("patient_key", "enrollment_key", "enrolledAt") |>
    dplyr::anti_join(
      x$events |>
        dplyr::filter(.data$event_type_key == "end"),
      dplyr::join_by("enrollment_key")) |>
    dplyr::mutate(days_open = .days_open(.data$enrolledAt, as_of)) |>
    dplyr::filter(.data$days_open > .open_enrolment_max_days) |>
    dplyr::anti_join(
      .rule_exceptions(exceptions, 43L),
      dplyr::join_by("enrollment_key"), na_matches = "never") |>
    tidyr::nest(context = c("enrolledAt", "days_open")) |>
    dplyr::mutate(
      rule_id        = 43L,
      patient_key    = .data$patient_key,
      enrollment_key = .data$enrollment_key,
      event_key      = NA_integer_,
      context        = .data$context,
      .keep = "none")
}

# Find enrolments still active more than `.open_enrolment_max_days` after
# their enrolment date, measured against `as_of`, whose surveillance-end
# event exists but is not completed. The finding carries that event and its
# status.
validation_rule_44 <- function(x, exceptions, as_of)
{
  check_neoipcr_ds(x)

  .with_status(x$enrollments, .enrollment_status_levels) |>
    dplyr::filter(.data$status == "ACTIVE") |>
    dplyr::select("patient_key", "enrollment_key", "enrolledAt") |>
    dplyr::inner_join(
      .with_status(x$events, .event_status_levels) |>
        dplyr::filter(.data$event_type_key == "end" &
                      .data$status != "COMPLETED") |>
        dplyr::select("enrollment_key", "event_key", "status"),
      dplyr::join_by("enrollment_key")) |>
    dplyr::mutate(days_open = .days_open(.data$enrolledAt, as_of)) |>
    dplyr::filter(.data$days_open > .open_enrolment_max_days) |>
    dplyr::anti_join(
      .rule_exceptions(exceptions, 44L),
      dplyr::join_by("enrollment_key"), na_matches = "never") |>
    tidyr::nest(context = c("enrolledAt", "days_open", "status")) |>
    dplyr::mutate(
      rule_id        = 44L,
      patient_key    = .data$patient_key,
      enrollment_key = .data$enrollment_key,
      event_key      = .data$event_key,
      context        = .data$context,
      .keep = "none")
}

# Find enrolments dated on or after the patient's recorded death: a
# surveillance-end form of another enrolment of the patient gives death as
# its reason (code 2 of the option set NEOIPC_SURVEILLANCE_END_REASON), and
# that form's date is the death date. Where more than one form does, the
# earliest is the death and every enrolment dated from it on is a finding,
# the later death-ended ones included; every enrolment whose own form
# records a death on that day is the record of it, not a stay after it, so
# two such forms on one day exclude both (their overlap is rule 17's). A
# form giving death without a date places the death nowhere and is left to
# the rules about the form. An event dated after the death is caught
# through its enrolment — rules 12 to 15 for a sepsis, NEC, pneumonia or
# procedure of the death enrolment, this rule or 17 for another enrolment —
# except a surgical site infection, which no rule places against the death.
validation_rule_48 <- function(x, exceptions)
{
  check_neoipcr_ds(x)
  if (!"reason" %in% names(x$surveillanceEndData))
    return(.rule_skipped(48L, "the surveillance-end form's reason"))

  death_forms <- x$events |>
    dplyr::filter(.data$event_type_key == "end" & !is.na(.data$occurredAt)) |>
    dplyr::select("patient_key", "enrollment_key", "occurredAt", "event_key") |>
    dplyr::inner_join(
      x$surveillanceEndData |>
        dplyr::filter(.data$reason == "2") |>
        dplyr::select("event_key"),
      dplyr::join_by("event_key"))

  deaths <- death_forms |>
    dplyr::slice_min(.data$occurredAt, by = "patient_key", with_ties = FALSE) |>
    dplyr::select("patient_key", death_date = "occurredAt")

  recorded_the_death <- death_forms |>
    dplyr::inner_join(deaths, dplyr::join_by("patient_key")) |>
    dplyr::filter(.data$occurredAt == .data$death_date) |>
    dplyr::select("enrollment_key")

  x$enrollments |>
    dplyr::select("patient_key", "enrollment_key", "enrolledAt") |>
    dplyr::inner_join(deaths, dplyr::join_by("patient_key")) |>
    dplyr::anti_join(recorded_the_death, dplyr::join_by("enrollment_key")) |>
    dplyr::filter(.data$enrolledAt >= .data$death_date) |>
    dplyr::anti_join(
      .rule_exceptions(exceptions, 48L),
      dplyr::join_by("enrollment_key"), na_matches = "never") |>
    tidyr::nest(context = c("enrolledAt", "death_date")) |>
    dplyr::mutate(
      rule_id        = 48L,
      patient_key    = .data$patient_key,
      enrollment_key = .data$enrollment_key,
      event_key      = NA_integer_,
      context        = .data$context,
      .keep = "none")
}
