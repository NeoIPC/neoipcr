# Find enrolments whose admission event is not completed.
validation_rule_5 <- function(x, exceptions)
{
  check_neoipcr_ds(x)

  x$enrollments |>
    dplyr::select("patient_key", "enrollment_key") |>
    dplyr::inner_join(
      .with_status(x$events, .event_status_levels) |>
        dplyr::filter(.data$event_type_key == "adm" &
                      .data$status != "COMPLETED") |>
        dplyr::select("enrollment_key", "event_key", "status"),
      dplyr::join_by("enrollment_key")) |>
    dplyr::anti_join(
      .rule_exceptions(exceptions, 5L),
      dplyr::join_by("enrollment_key"), na_matches = "never") |>
    tidyr::nest(context = "status") |>
    dplyr::mutate(
      rule_id        = 5L,
      patient_key    = .data$patient_key,
      enrollment_key = .data$enrollment_key,
      event_key      = .data$event_key,
      context        = .data$context,
      .keep = "none")
}

# Find completed enrolments whose surveillance-end event is not completed.
validation_rule_6 <- function(x, exceptions)
{
  check_neoipcr_ds(x)

  .with_status(x$enrollments, .enrollment_status_levels) |>
    dplyr::filter(.data$status == "COMPLETED") |>
    dplyr::select("patient_key", "enrollment_key") |>
    dplyr::inner_join(
      .with_status(x$events, .event_status_levels) |>
        dplyr::filter(.data$event_type_key == "end" &
                      .data$status != "COMPLETED") |>
        dplyr::select("enrollment_key", "event_key", "status"),
      dplyr::join_by("enrollment_key")) |>
    dplyr::anti_join(
      .rule_exceptions(exceptions, 6L),
      dplyr::join_by("enrollment_key"), na_matches = "never") |>
    tidyr::nest(context = "status") |>
    dplyr::mutate(
      rule_id        = 6L,
      patient_key    = .data$patient_key,
      enrollment_key = .data$enrollment_key,
      event_key      = .data$event_key,
      context        = .data$context,
      .keep = "none")
}

# Rules 7–11 share one shape: an infection or surgery form that is not
# completed while the enrolment, or its surveillance-end form, already is.
# Either completion closes the record, so either one makes an open form a
# finding. The form's own status travels under a type-specific name so the
# consumer's sentence can name the form.
.rule_form_not_completed <- function(x, exceptions, rule_id, event_type)
{
  check_neoipcr_ds(x)
  id <- rule_id
  status_col <- paste0(event_type, "_status")
  events <- .with_status(x$events, .event_status_levels)

  .with_status(x$enrollments, .enrollment_status_levels) |>
    dplyr::select("patient_key", "enrollment_key", "enrollment_status" = "status") |>
    dplyr::left_join(
      events |>
        dplyr::filter(.data$event_type_key == "end") |>
        dplyr::select("enrollment_key", "end_status" = "status"),
      dplyr::join_by("enrollment_key")) |>
    dplyr::inner_join(
      events |>
        dplyr::filter(.data$event_type_key == event_type &
                      .data$status != "COMPLETED") |>
        dplyr::select("enrollment_key", "event_key", "form_status" = "status"),
      dplyr::join_by("enrollment_key")) |>
    dplyr::filter(.data$enrollment_status == "COMPLETED" |
                  .data$end_status == "COMPLETED") |>
    dplyr::anti_join(
      .rule_exceptions(exceptions, id),
      dplyr::join_by("event_key"), na_matches = "never") |>
    dplyr::rename_with(\(nm) status_col, .cols = "form_status") |>
    tidyr::nest(context = c(
      "enrollment_status", "end_status", tidyselect::all_of(status_col))) |>
    dplyr::mutate(
      rule_id        = id,
      patient_key    = .data$patient_key,
      enrollment_key = .data$enrollment_key,
      event_key      = .data$event_key,
      context        = .data$context,
      .keep = "none")
}

# Find sepsis forms not completed on a completed enrolment or surveillance end.
validation_rule_7 <- function(x, exceptions)
  .rule_form_not_completed(x, exceptions, 7L, "bsi")

# Find necrotizing enterocolitis forms not completed on a completed enrolment
# or surveillance end.
validation_rule_8 <- function(x, exceptions)
  .rule_form_not_completed(x, exceptions, 8L, "nec")

# Find pneumonia forms not completed on a completed enrolment or surveillance
# end.
validation_rule_9 <- function(x, exceptions)
  .rule_form_not_completed(x, exceptions, 9L, "hap")

# Find surgical procedure forms not completed on a completed enrolment or
# surveillance end.
validation_rule_10 <- function(x, exceptions)
  .rule_form_not_completed(x, exceptions, 10L, "pro")

# Find surgical site infection forms not completed on a completed enrolment
# or surveillance end.
validation_rule_11 <- function(x, exceptions)
  .rule_form_not_completed(x, exceptions, 11L, "ssi")

# The answers rule 75 holds a completed form to, by the event type of the form
# and as the columns of its table: those that the form makes compulsory and that
# the analyses read, in a figure or, for the admission type, in the rules that
# remove an early infection (29, 33, and 37). The import carries no compulsory
# flags, so the list stands here. The day counts of the surveillance-end form are
# left to rules 18 and 74, and the other compulsory answers are left out, since
# no figure and no removal reads them:
#   1. the day of life on an infection form, which the onset rules derive from
#      the dates instead;
#   2. a procedure's description, ASA score, duration, and endoscopic flag;
#   3. a pneumonia's imaging findings and respiratory support.
.compulsory_answers <- list(
  adm = "type",
  pro = c("main_procedure_code", "wound_class", "implant", "primary_closure",
          "revision_procedure"),
  bsi = "dev_ass",
  nec = "sec_bsi",
  hap = c("dev_ass", "sec_bsi", "microbiological_test_result"),
  ssi = c("infection_type", "sec_bsi", "infection_present"),
  end = "reason")

# The admission events whose form the import's eligibility filter took out of `x`
# (`filter_admissions()`). Their events stay, so that a rule that starts from the
# events meets them like the event of a form that stores no value.
.filtered_admission_keys <- function(x)
{
  if (isTRUE(x$metadata$dataset_options$include_ineligible_patients))
    return(integer())
  if (!is.null(x$filteredAdmissions))
    return(x$filteredAdmissions$event_key)
  # NEOIPC-PERMANENT(dataset-format): never remove this branch. A dataset stored
  # before the slot existed outlives every version of this package and does not
  # tell the two kinds of events apart, so neither is judged; without the branch
  # each of its late admissions would read as a form without an answer.
  setdiff(x$events$event_key[x$events$event_type_key == "adm"],
          x$admissionData$event_key)
}

# Find completed forms that leave a compulsory answer blank which the analyses
# read, one finding per answer. A blank is no denial, but a figure that reads it
# can only leave the infection or the procedure out or take it for one. The
# finding names the answer by the form's event type and the column of the form's
# table (`bsi_dev_ass`), since two of the columns stand on several forms. The
# form asks for each answer before it can be completed, so a blank reached the
# dataset around it, as rule 74's do. A completed form without a row in its table
# leaves every answer blank, but for an admission form that the eligibility filter
# took out of the dataset.
validation_rule_75 <- function(x, exceptions)
{
  check_neoipcr_ds(x)
  x$events <- x$events |>
    dplyr::filter(!(.data$event_key %in% .filtered_admission_keys(x)))
  forms <- c(.event_data_slot, adm = "admissionData", end = "surveillanceEndData")
  absent <- purrr::imap(.compulsory_answers, \(answers, type)
    sprintf("%s$%s", forms[[type]], setdiff(answers, names(x[[forms[[type]]]])))) |>
    unlist(use.names = FALSE)
  if (length(absent) > 0L)
    return(.rule_skipped(
      75L, paste("the compulsory answers", toString(absent))))

  .compulsory_answers |>
    purrr::imap(\(answers, type)
      .completed_forms(x, type, x[[forms[[type]]]], answers) |>
        dplyr::mutate(dplyr::across(tidyselect::all_of(answers), is.na)) |>
        tidyr::pivot_longer(
          tidyselect::all_of(answers),
          names_to = "item", values_to = "blank") |>
        dplyr::filter(.data$blank) |>
        dplyr::mutate(item = paste(.env$type, .data$item, sep = "_"))) |>
    dplyr::bind_rows() |>
    dplyr::anti_join(
      .rule_exceptions(exceptions, 75L),
      dplyr::join_by("event_key"), na_matches = "never") |>
    # One finding per answer, as in rule 51.
    dplyr::mutate(finding = dplyr::row_number()) |>
    tidyr::nest(context = "item") |>
    dplyr::mutate(
      rule_id        = 75L,
      patient_key    = .data$patient_key,
      enrollment_key = .data$enrollment_key,
      event_key      = .data$event_key,
      context        = .data$context,
      .keep = "none")
}
