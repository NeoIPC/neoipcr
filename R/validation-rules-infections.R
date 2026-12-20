# The rules of this file relate an infection event to the patient's other
# infection events, to the enrolment's surveillance-end form, and to its own
# infectious-agent findings.

# The fewest days between two infections of one type: the protocol registers
# the same type of infection again after 14 days at the earliest, so a
# repeat within that interval is one infection recorded twice, or a new
# organism at a site already infected, rather than a new infection.
.infection_min_interval_days <- 14L

# Find infection events that begin fewer than `.infection_min_interval_days`
# days after the patient's previous infection of the same type that is
# itself no repeat, across the patient's enrolments. Only completed forms of
# enrolments that are not cancelled are read: a not-yet-completed form and a
# cancelled stay neither judge nor base, so that `validate()` finds what
# the import's pass finds. The walk reads only dates, confirmation, rank and
# the exception list: a failing repeat that no exception keeps resets
# nothing and never becomes the base the next infection is judged against,
# while a repeat an exception keeps is an infection the protocol accepts and
# opens the next interval. An infection the other validation rules flag is a
# base too, because this rule reads none of them.
# Each is the finding, with both dates and the days between; an event
# without a date cannot be placed and is left out of the sequence. Two
# infections of one type on one date are ordered by microbiological
# confirmation, the unconfirmed one failing, and of two alike by the
# infection rank the import gives, so that the later-created fails. The
# walk covers every stay of the patient the dataset holds.
validation_rule_49 <- function(x, exceptions)
{
  check_neoipcr_ds(x)
  if (!"infection_rank" %in% names(x$events) ||
      !"no_pos_culture" %in% names(x$sepsisData) ||
      !"sec_bsi" %in% names(x$necData) ||
      !all(c("sec_bsi", "microbiological_test_result") %in%
           names(x$pneumoniaData)) ||
      !all(c("sec_bsi", "infection_type", "organisms_superf",
             "organisms_deep", "organisms_organ") %in% names(x$ssiData)) ||
      !all(c("secondary_bsi", "pathogen_key") %in%
           names(x$infectiousAgentFindings)))
    return(.rule_skipped(
      49L, "the infection rank on the events, the items that decide which infectious-agent slots count on the sepsis, NEC, pneumonia, and SSI forms, and the findings' secondary-BSI flag and infectious agent"))

  # Read without the `NA` keys: a counted finding recorded under no event key
  # confirms no infection, so a keyless event stands unconfirmed like a
  # keyless exception exempts nothing (`read_validation_exceptions()`).
  confirmed_events <- .counted_infectious_agent_findings(x) |>
    dplyr::distinct(.data$event_key) |>
    dplyr::filter(!is.na(.data$event_key)) |>
    dplyr::pull("event_key")

  # Read without the `NA` keys, which exempt nothing, so the walk never marks
  # an `NA`-keyed event accepted (see `read_validation_exceptions()`).
  excepted_events <- .rule_exceptions(exceptions, 49L) |>
    dplyr::filter(!is.na(.data$event_key)) |>
    dplyr::pull("event_key")

  non_cancelled <- .non_cancelled_enrolment_keys(x)

  .completed_events(x) |>
    dplyr::filter(.data$event_type_key %in% .infection_event_types &
                  !is.na(.data$occurredAt) &
                  .data$enrollment_key %in% non_cancelled) |>
    dplyr::select("patient_key", "enrollment_key", "event_key",
                  "event_type_key", "occurredAt", "infection_rank") |>
    dplyr::mutate(confirmed = .data$event_key %in% confirmed_events,
                  excepted = .data$event_key %in% excepted_events) |>
    dplyr::arrange(.data$patient_key, .data$event_type_key,
                   .data$occurredAt, !.data$confirmed,
                   .data$infection_rank) |>
    dplyr::mutate(
      occurredAt_previous = .previous_non_repeat(.data$occurredAt,
                                                 .data$excepted),
      .by = c("patient_key", "event_type_key")) |>
    dplyr::mutate(
      days_between = as.integer(.data$occurredAt - .data$occurredAt_previous)) |>
    dplyr::filter(.data$days_between < .infection_min_interval_days) |>
    dplyr::anti_join(
      .rule_exceptions(exceptions, 49L),
      dplyr::join_by("event_key"), na_matches = "never") |>
    tidyr::nest(context = c("occurredAt", "occurredAt_previous", "days_between")) |>
    dplyr::mutate(
      rule_id        = 49L,
      patient_key    = .data$patient_key,
      enrollment_key = .data$enrollment_key,
      event_key      = .data$event_key,
      context        = .data$context,
      .keep = "none")
}

# The infection each infection of one patient and type, in order, is
# judged against: the previous one that is itself no repeat, `NA` for the
# patient's first. A failing repeat that no exception keeps resets nothing
# and never becomes the base; a repeat an exception keeps is an infection
# the protocol accepts, so it starts the interval like any other. The rows
# arrive in the rule's order, date, then confirmation, then rank, with
# `excepted` marking each one the exception list keeps for this rule.
.previous_non_repeat <- function(occurredAt, excepted)
{
  previous <- as.Date(rep(NA_real_, length(occurredAt)))
  base     <- as.Date(NA)
  for (i in seq_along(occurredAt)) {
    previous[i] <- base
    if (is.na(base) || excepted[i] ||
        occurredAt[i] - base >= .infection_min_interval_days)
      base <- occurredAt[i]
  }
  previous
}

# The device each device-association value names on each infection form,
# as the stem of the surveillance-end column counting its days. The values
# are the codes of the option sets NEOIPC_BSI_DEVICE_ASS (1 a central, 2 a
# peripheral venous catheter) and NEOIPC_HAP_DEVICE_ASS (1 non-invasive, 2
# invasive ventilation); 0 is no association on either.
.device_associations <- tibble::tibble(
  event_type_key = c("bsi", "bsi", "hap", "hap"),
  dev_ass        = c("1",   "2",   "1",   "2"),
  device         = c("cvc", "pvc", "niv", "inv"))

# Find device-associated sepsis and pneumonia events on an enrolment whose
# completed surveillance-end form counts no day of that device. The
# association says the device was in place on the days before the infection,
# which the cumulative count cannot confirm, but a count of zero, or none,
# contradicts it. An enrolment without a completed surveillance-end form has
# its counts still to come and is not judged.
validation_rule_50 <- function(x, exceptions)
{
  check_neoipcr_ds(x)
  if (!"dev_ass" %in% names(x$sepsisData) ||
      !"dev_ass" %in% names(x$pneumoniaData) ||
      !all(c("cvc_days", "pvc_days", "niv_days", "inv_days") %in%
           names(x$surveillanceEndData)))
    return(.rule_skipped(
      50L, "the device association on the sepsis and pneumonia forms and the device days on the surveillance-end form"))

  associations <- dplyr::bind_rows(
    x$sepsisData |>
      dplyr::select("event_key", "dev_ass") |>
      dplyr::mutate(event_type_key = "bsi"),
    x$pneumoniaData |>
      dplyr::select("event_key", "dev_ass") |>
      dplyr::mutate(event_type_key = "hap")) |>
    dplyr::mutate(dev_ass = as.character(.data$dev_ass)) |>
    dplyr::inner_join(
      .device_associations,
      dplyr::join_by("event_type_key", "dev_ass")) |>
    dplyr::select("event_key", "device")

  device_days <- .with_status(x$events, .event_status_levels) |>
    dplyr::filter(.data$event_type_key == "end" &
                  .data$status == "COMPLETED") |>
    dplyr::select("enrollment_key", "event_key") |>
    dplyr::inner_join(
      x$surveillanceEndData |>
        dplyr::select("event_key", "cvc_days", "pvc_days", "niv_days", "inv_days"),
      dplyr::join_by("event_key")) |>
    dplyr::select(!"event_key") |>
    tidyr::pivot_longer(
      !"enrollment_key",
      names_to = "device", names_pattern = "^(.*)_days$",
      values_to = "device_days")

  x$events |>
    dplyr::filter(.data$event_type_key %in% c("bsi", "hap")) |>
    dplyr::select("patient_key", "enrollment_key", "event_key") |>
    dplyr::inner_join(associations, dplyr::join_by("event_key")) |>
    dplyr::inner_join(device_days, dplyr::join_by("enrollment_key", "device")) |>
    dplyr::filter(is.na(.data$device_days) | .data$device_days == 0L) |>
    dplyr::anti_join(
      .rule_exceptions(exceptions, 50L),
      dplyr::join_by("event_key"), na_matches = "never") |>
    tidyr::nest(context = c("device", "device_days")) |>
    dplyr::mutate(
      rule_id        = 50L,
      patient_key    = .data$patient_key,
      enrollment_key = .data$enrollment_key,
      event_key      = .data$event_key,
      context        = .data$context,
      .keep = "none")
}

# Find pneumonia, NEC and SSI events whose secondary-BSI item disagrees with
# the secondary-BSI organisms recorded on them: the item Yes (code 1 of the
# option set NEOIPC_YES_NO_NO_FOLLOWUP) with no organism on any of the three
# forms, and organisms under an item that is not Yes — No, No follow-up or
# unanswered — on a pneumonia or NEC form, whose rules hide the organism
# fields one by one: the client blanks such a field's value on a form the
# user can edit and shows it on one the user cannot, such as a completed
# form, so a value there was stored where no client blanked it and is visible
# to the team. The same organisms on an SSI form sit in a section the client
# hides whatever it holds, so the team cannot see them and they are not this
# rule's finding.
validation_rule_55 <- function(x, exceptions)
{
  check_neoipcr_ds(x)
  if (!"sec_bsi" %in% names(x$necData) ||
      !"sec_bsi" %in% names(x$pneumoniaData) ||
      !"sec_bsi" %in% names(x$ssiData) ||
      !all(c("secondary_bsi", "pathogen_key") %in% names(x$infectiousAgentFindings)))
    return(.rule_skipped(
      55L, "the secondary-BSI item on the NEC, pneumonia, and SSI forms and the findings' secondary-BSI flag and infectious agent"))

  items <- dplyr::bind_rows(
    x$necData       |> dplyr::select("event_key", "sec_bsi"),
    x$pneumoniaData |> dplyr::select("event_key", "sec_bsi"),
    x$ssiData       |> dplyr::select("event_key", "sec_bsi"))

  # A finding row without an organism — a resistance or name companion
  # stored on its own — records no organism.
  organisms <- x$infectiousAgentFindings |>
    dplyr::filter(dplyr::coalesce(.data$secondary_bsi, FALSE) &
                  !is.na(.data$pathogen_key)) |>
    dplyr::count(.data$event_key, name = "organisms")

  x$events |>
    dplyr::filter(.data$event_type_key %in% c("nec", "hap", "ssi")) |>
    dplyr::select("patient_key", "enrollment_key", "event_key", "event_type_key") |>
    # An event whose only stored values are organisms has no form row: its
    # item is unanswered, which is an answer other than Yes.
    dplyr::left_join(items, dplyr::join_by("event_key")) |>
    dplyr::left_join(organisms, dplyr::join_by("event_key")) |>
    dplyr::mutate(
      organisms = tidyr::replace_na(.data$organisms, 0L),
      yes       = dplyr::coalesce(.data$sec_bsi == "1", FALSE)) |>
    dplyr::filter(
      (.data$yes & .data$organisms == 0L) |
      (!.data$yes & .data$organisms > 0L & .data$event_type_key != "ssi")) |>
    dplyr::anti_join(
      .rule_exceptions(exceptions, 55L),
      dplyr::join_by("event_key"), na_matches = "never") |>
    tidyr::nest(context = c("sec_bsi", "organisms")) |>
    dplyr::mutate(
      rule_id        = 55L,
      patient_key    = .data$patient_key,
      enrollment_key = .data$enrollment_key,
      event_key      = .data$event_key,
      context        = .data$context,
      .keep = "none")
}
