# Find surveillance-end events whose stored number of patient days is
# missing, or does not match the value calculated from the enrolment date and
# the event date. patient_days is compulsory in DHIS2 and calculated from those
# dates, so a missing value is a data-quality failure and is flagged like a
# mismatch. The `is.na()` guard is required because `NA != x` is NA, which
# `filter()` drops — so without it a missing value would slip past validation.
# A form that stores no value of its own has no row in `surveillanceEndData`:
# a completed one lacks its patient days like any other, while one not yet
# completed is still to be filled in and is no finding.
validation_rule_18 <- function(x, exceptions)
{
  check_neoipcr_ds(x)
  if (!"patient_days" %in% names(x$surveillanceEndData))
    return(.rule_skipped(18L, "the surveillance-end form's patient days"))

  x$enrollments |>
    dplyr::select("patient_key", "enrollment_key", "enrolledAt") |>
    dplyr::inner_join(
      .with_status(x$events, .event_status_levels) |>
        dplyr::filter(
          .data$event_type_key == "end" &
            (.data$status == "COMPLETED" |
             .data$event_key %in% x$surveillanceEndData$event_key)) |>
        dplyr::select("enrollment_key", "event_key", "occurredAt"),
      dplyr::join_by("enrollment_key")) |>
    dplyr::left_join(
      x$surveillanceEndData |>
        dplyr::select("event_key", "patient_days"),
      dplyr::join_by("event_key")) |>
    dplyr::mutate(
      patient_days_calculated = 1L + as.integer(.data$occurredAt - .data$enrolledAt)) |>
    dplyr::filter(is.na(.data$patient_days) |
                  .data$patient_days != .data$patient_days_calculated) |>
    dplyr::anti_join(
      .rule_exceptions(exceptions, 18L),
      dplyr::join_by("enrollment_key"), na_matches = "never") |>
    tidyr::nest(context = c("patient_days", "patient_days_calculated")) |>
    dplyr::mutate(
      rule_id        = 18L,
      patient_key    = .data$patient_key,
      enrollment_key = .data$enrollment_key,
      event_key      = .data$event_key,
      context        = .data$context,
      .keep = "none")
}

# Find surveillance-end events whose antibiotic substance days sum to less
# than the total number of antibiotic days. The sum may exceed the total —
# combination therapy counts one antibiotic day and several substance days —
# so only the shortfall is a finding, and an event without antibiotic days is
# not checked at all.
validation_rule_21 <- function(x, exceptions)
{
  check_neoipcr_ds(x)
  if (!"ab_days" %in% names(x$surveillanceEndData) ||
      !"days" %in% names(x$substanceDays))
    return(.rule_skipped(21L, "the antibiotic days and the substance days"))

  x$enrollments |>
    dplyr::select("patient_key", "enrollment_key") |>
    dplyr::inner_join(
      x$events |>
        dplyr::filter(.data$event_type_key == "end") |>
        dplyr::select("enrollment_key", "event_key"),
      dplyr::join_by("enrollment_key")) |>
    dplyr::inner_join(
      x$surveillanceEndData |>
        dplyr::filter(.data$ab_days > 0L) |>
        dplyr::select("event_key", "ab_days"),
      dplyr::join_by("event_key")) |>
    dplyr::left_join(
      x$substanceDays |>
        dplyr::group_by(.data$event_key) |>
        dplyr::summarise(
          ab_substance_days = sum(.data$days, na.rm = TRUE),
          .groups = "drop"),
      dplyr::join_by("event_key")) |>
    dplyr::mutate(
      ab_substance_days = tidyr::replace_na(.data$ab_substance_days, 0L)) |>
    dplyr::filter(.data$ab_substance_days < .data$ab_days) |>
    dplyr::anti_join(
      .rule_exceptions(exceptions, 21L),
      dplyr::join_by("enrollment_key"), na_matches = "never") |>
    tidyr::nest(context = c("ab_substance_days", "ab_days")) |>
    dplyr::mutate(
      rule_id        = 21L,
      patient_key    = .data$patient_key,
      enrollment_key = .data$enrollment_key,
      event_key      = .data$event_key,
      context        = .data$context,
      .keep = "none")
}

# The cumulative counts of the surveillance-end form that count patient days
# and so cannot exceed them: the device days, the ventilation days as a whole
# (`vs_days`, the reader's sum of the invasive and non-invasive days — a
# ventilation day is either an invasive or a non-invasive one, so the sum is
# bounded like each part), the antibiotic days and the protective-factor
# days.
.patient_day_counts <- c(
  "cvc_days", "pvc_days", "inv_days", "niv_days", "vs_days", "ab_days",
  "human_milk_days", "kangaroo_care_days", "probiotic_days")

# Find surveillance-end forms on which a cumulative count exceeds the
# patient days, one finding per count, which the finding names by its
# column. A form without patient days compares nothing and is rule 18's.
validation_rule_51 <- function(x, exceptions)
{
  check_neoipcr_ds(x)
  if (!all(c("patient_days", .patient_day_counts) %in%
           names(x$surveillanceEndData)))
    return(.rule_skipped(
      51L, "the surveillance-end form's patient days and cumulative counts"))

  x$enrollments |>
    dplyr::select("patient_key", "enrollment_key") |>
    dplyr::inner_join(
      x$events |>
        dplyr::filter(.data$event_type_key == "end") |>
        dplyr::select("enrollment_key", "event_key"),
      dplyr::join_by("enrollment_key")) |>
    dplyr::inner_join(
      x$surveillanceEndData |>
        dplyr::select("event_key", "patient_days",
                      tidyselect::all_of(.patient_day_counts)),
      dplyr::join_by("event_key")) |>
    tidyr::pivot_longer(
      tidyselect::all_of(.patient_day_counts),
      names_to = "count", values_to = "days") |>
    dplyr::filter(.data$days > .data$patient_days) |>
    dplyr::anti_join(
      .rule_exceptions(exceptions, 51L),
      dplyr::join_by("enrollment_key"), na_matches = "never") |>
    # One finding per count: on the keys alone, a form's counts would nest
    # into one finding with a context row per count.
    dplyr::mutate(finding = dplyr::row_number()) |>
    tidyr::nest(context = c("count", "days", "patient_days")) |>
    dplyr::mutate(
      rule_id        = 51L,
      patient_key    = .data$patient_key,
      enrollment_key = .data$enrollment_key,
      event_key      = .data$event_key,
      context        = .data$context,
      .keep = "none")
}

# The antibiotic substance slots of every surveillance-end form with the
# enrolment's keys: a slot is a substance and its days, and a row exists for
# a slot as soon as either was entered. The substance travels as the option
# code the form stores and as the name the form shows, which the metadata's
# option set gives; a code the option set does not carry has no name.
.substance_slots <- function(x)
  x$events |>
    dplyr::filter(.data$event_type_key == "end") |>
    dplyr::select("patient_key", "enrollment_key", "event_key") |>
    dplyr::inner_join(
      x$substanceDays |>
        dplyr::select("event_key", "index", "substance_code", "days"),
      dplyr::join_by("event_key")) |>
    dplyr::left_join(
      x$metadata$antimicrobialSubstances |>
        dplyr::mutate(
          substance_code = as.character(.data$code),
          substance      = as.character(.data$displayName),
          .keep = "none"),
      dplyr::join_by("substance_code"))

.substance_slot_columns <- c("index", "substance_code", "days")

# Whether the dataset carries what the substance-slot rules read: the slots'
# three columns and the option set that names a substance.
.has_substance_slots <- function(x)
  all(.substance_slot_columns %in% names(x$substanceDays)) &&
    all(c("code", "displayName") %in% names(x$metadata$antimicrobialSubstances))

# Find substance slots that hold a substance without its days, or days
# without a substance. Both are entered together, and the form makes the
# days mandatory once a substance is chosen. A count of zero is no days;
# the field admits positive values only, so only a write outside the form
# records one.
validation_rule_52 <- function(x, exceptions)
{
  check_neoipcr_ds(x)
  if (!.has_substance_slots(x))
    return(.rule_skipped(52L, "the substance slots' substance and days and the substance option set"))

  .substance_slots(x) |>
    dplyr::filter(is.na(.data$substance_code) !=
                  dplyr::coalesce(.data$days < 1L, TRUE)) |>
    dplyr::anti_join(
      .rule_exceptions(exceptions, 52L),
      dplyr::join_by("enrollment_key"), na_matches = "never") |>
    # One finding per slot: on the keys alone, a form's slots would nest
    # into one finding with a context row per slot.
    dplyr::mutate(finding = dplyr::row_number()) |>
    tidyr::nest(context = c("index", "substance_code", "substance", "days")) |>
    dplyr::mutate(
      rule_id        = 52L,
      patient_key    = .data$patient_key,
      enrollment_key = .data$enrollment_key,
      event_key      = .data$event_key,
      context        = .data$context,
      .keep = "none")
}

# Find substance slots whose days exceed the form's antibiotic days or its
# patient days. A substance day is an antibiotic day and an antibiotic day a
# patient day, so a slot's days are bounded by both; a substance on a form
# with no antibiotic days at all exceeds them with its first day.
validation_rule_53 <- function(x, exceptions)
{
  check_neoipcr_ds(x)
  if (!.has_substance_slots(x) ||
      !all(c("ab_days", "patient_days") %in% names(x$surveillanceEndData)))
    return(.rule_skipped(
      53L, "the substance slots' days, the substance option set, and the surveillance-end form's antibiotic and patient days"))

  .substance_slots(x) |>
    dplyr::inner_join(
      x$surveillanceEndData |>
        dplyr::select("event_key", "ab_days", "patient_days"),
      dplyr::join_by("event_key")) |>
    dplyr::filter(
      dplyr::coalesce(.data$days > .data$ab_days, FALSE) |
      dplyr::coalesce(.data$days > .data$patient_days, FALSE)) |>
    dplyr::anti_join(
      .rule_exceptions(exceptions, 53L),
      dplyr::join_by("enrollment_key"), na_matches = "never") |>
    # One finding per slot, as in rule 52.
    dplyr::mutate(finding = dplyr::row_number()) |>
    tidyr::nest(context = c("index", "substance_code", "substance", "days",
                            "ab_days", "patient_days")) |>
    dplyr::mutate(
      rule_id        = 53L,
      patient_key    = .data$patient_key,
      enrollment_key = .data$enrollment_key,
      event_key      = .data$event_key,
      context        = .data$context,
      .keep = "none")
}

# Find substances recorded in two slots of one surveillance-end form, one
# finding per pair, naming the lower slot first. The form means one slot
# per substance: a substance in two has its days either split into one slot
# per treatment course or entered twice, and the record cannot say which,
# so the rule is a warning. A finding carries what tells the cases apart:
# the two slots' days as stored, and their sum over all the substance's
# slots on the form beside the form's antibiotic days, which separate
# courses cannot exceed. The sum is `NA` when no slot of the substance holds
# a value. Each bound the pair is judged against, the form's antibiotic
# days and its patient days, is `NA` where the form holds no value for it,
# where the end event has no form data, or where the dataset lacks the
# column; a pair no bound exceeds is reported whatever the form holds. A
# pair whose two slots hold days while the substance's sum exceeds the
# antibiotic or the patient days proves a mistake: it is rule 62's or 63's,
# not this rule's.
validation_rule_54 <- function(x, exceptions)
{
  check_neoipcr_ds(x)
  if (!.has_substance_slots(x))
    return(.rule_skipped(54L, "the substance slots' substance and days and the substance option set"))

  slots <- .substance_slots(x) |>
    dplyr::filter(!is.na(.data$substance_code))
  substance_days <- slots |>
    dplyr::group_by(.data$event_key, .data$substance_code) |>
    dplyr::summarise(
      substance_days = if (all(is.na(.data$days))) NA_integer_ else sum(.data$days, na.rm = TRUE),
      .groups = "drop")
  ab_days <- if ("ab_days" %in% names(x$surveillanceEndData))
    x$surveillanceEndData |>
      dplyr::select("event_key", "ab_days")
  else
    tibble::tibble(event_key = integer(), ab_days = integer())
  patient_days <- if ("patient_days" %in% names(x$surveillanceEndData))
    x$surveillanceEndData |>
      dplyr::select("event_key", "patient_days")
  else
    tibble::tibble(event_key = integer(), patient_days = integer())

  slots |>
    dplyr::inner_join(
      slots |>
        dplyr::select("event_key", "substance_code", "index_other" = "index", "days_other" = "days"),
      dplyr::join_by("event_key", "substance_code", "index" < "index_other")) |>
    dplyr::left_join(substance_days, dplyr::join_by("event_key", "substance_code")) |>
    dplyr::left_join(ab_days, dplyr::join_by("event_key")) |>
    dplyr::left_join(patient_days, dplyr::join_by("event_key")) |>
    dplyr::filter(!dplyr::coalesce(
      .data$days >= 1L & .data$days_other >= 1L &
        (.data$substance_days > .data$ab_days |
         .data$substance_days > .data$patient_days),
      FALSE)) |>
    dplyr::anti_join(
      .rule_exceptions(exceptions, 54L),
      dplyr::join_by("enrollment_key"), na_matches = "never") |>
    # One finding per pair, as in rule 52.
    dplyr::mutate(finding = dplyr::row_number()) |>
    tidyr::nest(context = c("substance_code", "substance", "index", "index_other",
                            "days", "days_other", "ab_days", "substance_days")) |>
    dplyr::mutate(
      rule_id        = 54L,
      patient_key    = .data$patient_key,
      enrollment_key = .data$enrollment_key,
      event_key      = .data$event_key,
      context        = .data$context,
      .keep = "none")
}

# Find substances whose slots on one surveillance-end form add up to more
# days than the form's antibiotic days, one finding per substance and form.
# A substance day is an antibiotic day, and the form asks for a substance's
# days over all its treatment courses, so separate courses cannot add up to
# more than the antibiotic days: at least one slot counts days twice or
# wrongly, and the analyses would count the substance's days as recorded.
# Only a substance in two or more slots that hold days is judged: a slot
# alone above the antibiotic days is rule 53's, and a slot without days adds
# nothing to the sum. The rule reads the form's antibiotic days and is
# skipped without them; a form without a value, or an end event without form
# data, is not judged.
validation_rule_62 <- function(x, exceptions)
{
  check_neoipcr_ds(x)
  if (!.has_substance_slots(x) || !"ab_days" %in% names(x$surveillanceEndData))
    return(.rule_skipped(
      62L, "the substance slots' substance and days, the substance option set, and the surveillance-end form's antibiotic days"))

  .substance_slots(x) |>
    dplyr::filter(!is.na(.data$substance_code),
                  dplyr::coalesce(.data$days >= 1L, FALSE)) |>
    dplyr::group_by(.data$patient_key, .data$enrollment_key, .data$event_key,
                    .data$substance_code, .data$substance) |>
    dplyr::summarise(
      slots          = dplyr::n(),
      substance_days = sum(.data$days),
      .groups = "drop") |>
    dplyr::filter(.data$slots >= 2L) |>
    dplyr::inner_join(
      x$surveillanceEndData |>
        dplyr::select("event_key", "ab_days"),
      dplyr::join_by("event_key")) |>
    dplyr::filter(dplyr::coalesce(.data$substance_days > .data$ab_days, FALSE)) |>
    dplyr::anti_join(
      .rule_exceptions(exceptions, 62L),
      dplyr::join_by("enrollment_key"), na_matches = "never") |>
    # One finding per substance: on the keys alone, a form's substances would
    # nest into one finding with a context row per substance.
    dplyr::mutate(finding = dplyr::row_number()) |>
    tidyr::nest(context = c("substance_code", "substance", "substance_days", "ab_days")) |>
    dplyr::mutate(
      rule_id        = 62L,
      patient_key    = .data$patient_key,
      enrollment_key = .data$enrollment_key,
      event_key      = .data$event_key,
      context        = .data$context,
      .keep = "none")
}

# Find substances whose slots on one surveillance-end form add up to more
# days than the form's patient days, one finding per substance and form.
# A substance day is an antibiotic day and an antibiotic day a patient day,
# so the sum over a substance's slots is bounded by the patient days as well
# as by the antibiotic days: a form whose antibiotic days go unrecorded,
# where rule 62 finds no bound, still has this one, and on a form whose
# antibiotic days themselves stand above the patient days the substance
# days may exceed the patient days without exceeding the antibiotic days.
# Only a substance in two or more slots that hold days is judged, as in
# rule 62: a slot alone above the patient days is rule 53's, and a slot
# without days adds nothing to the sum. The rule reads the form's patient
# days and is skipped without them; a form without a value, or an end
# event without form data, is not judged.
validation_rule_63 <- function(x, exceptions)
{
  check_neoipcr_ds(x)
  if (!.has_substance_slots(x) || !"patient_days" %in% names(x$surveillanceEndData))
    return(.rule_skipped(
      63L, "the substance slots' substance and days, the substance option set, and the surveillance-end form's patient days"))

  .substance_slots(x) |>
    dplyr::filter(!is.na(.data$substance_code),
                  dplyr::coalesce(.data$days >= 1L, FALSE)) |>
    dplyr::group_by(.data$patient_key, .data$enrollment_key, .data$event_key,
                    .data$substance_code, .data$substance) |>
    dplyr::summarise(
      slots          = dplyr::n(),
      substance_days = sum(.data$days),
      .groups = "drop") |>
    dplyr::filter(.data$slots >= 2L) |>
    dplyr::inner_join(
      x$surveillanceEndData |>
        dplyr::select("event_key", "patient_days"),
      dplyr::join_by("event_key")) |>
    dplyr::filter(dplyr::coalesce(.data$substance_days > .data$patient_days, FALSE)) |>
    dplyr::anti_join(
      .rule_exceptions(exceptions, 63L),
      dplyr::join_by("enrollment_key"), na_matches = "never") |>
    # One finding per substance, as in rule 62.
    dplyr::mutate(finding = dplyr::row_number()) |>
    tidyr::nest(context = c("substance_code", "substance", "substance_days", "patient_days")) |>
    dplyr::mutate(
      rule_id        = 63L,
      patient_key    = .data$patient_key,
      enrollment_key = .data$enrollment_key,
      event_key      = .data$event_key,
      context        = .data$context,
      .keep = "none")
}

# Find completed surveillance-end forms that leave a day count blank which the
# usage tables read, one finding per count, which the finding names by its
# column. The form makes the eight counts compulsory, so a blank reached the
# dataset around it: through the API, or from a form completed before it asked
# for the count. A stated zero is a count, and missing patient days are rule
# 18's. A completed form without a row in `surveillanceEndData` leaves every
# count blank.
validation_rule_74 <- function(x, exceptions)
{
  check_neoipcr_ds(x)
  if (!all(exposure_factor_day_columns %in% names(x$surveillanceEndData)))
    return(.rule_skipped(74L, "the surveillance-end form's day counts"))

  .completed_forms(x, "end", x$surveillanceEndData, exposure_factor_day_columns) |>
    tidyr::pivot_longer(
      tidyselect::all_of(exposure_factor_day_columns),
      names_to = "count", values_to = "days") |>
    dplyr::filter(is.na(.data$days)) |>
    dplyr::anti_join(
      .rule_exceptions(exceptions, 74L),
      dplyr::join_by("enrollment_key"), na_matches = "never") |>
    # One finding per count, as in rule 51.
    dplyr::mutate(finding = dplyr::row_number()) |>
    tidyr::nest(context = "count") |>
    dplyr::mutate(
      rule_id        = 74L,
      patient_key    = .data$patient_key,
      enrollment_key = .data$enrollment_key,
      event_key      = .data$event_key,
      context        = .data$context,
      .keep = "none")
}
