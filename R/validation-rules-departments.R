# The rules of this file compare a record's department with its stay's.
# The calculations count an infection and its days for the stay's
# department wherever the record was recorded (see `API-DESIGN.md`,
# §13.1.5), so what these rules find is a record the team wants to look
# at, not one the analyses misread: both rules are warnings, and neither
# removes anything.

# Find events recorded under an organisation unit other than their stay's.
# The import resolves both sides of the department pair — the event's own
# unit and its stay's — because DHIS2 checks an event's unit against the
# program's scope alone, never against the enrolment's, so the two may
# differ. An empty side of the pair proves no difference: the import leaves
# the recording side empty where the event's unit is not among the imported
# departments, and the stay's side empty where its unit is not.
validation_rule_64 <- function(x, exceptions)
{
  check_neoipcr_ds(x)
  if (!all(c("event_department_key", "enrollment_department_key") %in%
           names(x$events)))
    return(.rule_skipped(
      64L, "the events' own and stay's department keys"))
  x$events |>
    dplyr::filter(!is.na(.data$event_department_key) &
                    !is.na(.data$enrollment_department_key) &
                    .data$event_department_key !=
                    .data$enrollment_department_key) |>
    dplyr::select("patient_key", "enrollment_key", "event_key",
                  "event_department_key", "enrollment_department_key") |>
    dplyr::anti_join(.rule_exceptions(exceptions, 64L),
                     dplyr::join_by("event_key"), na_matches = "never") |>
    tidyr::nest(context = c("event_department_key",
                            "enrollment_department_key")) |>
    dplyr::mutate(
      rule_id        = 64L,
      patient_key    = .data$patient_key,
      enrollment_key = .data$enrollment_key,
      event_key      = .data$event_key,
      context        = .data$context,
      .keep = "none")
}

# Find patients whose own department none of their stays that are not
# cancelled stands under. A patient holds no single stay, so the
# comparison is against every such stay at once: a record sitting in the
# department of one of its stays is left alone even where another stay
# sits elsewhere, which is what a transfer within the network looks like.
# A stay without a department proves neither side and counts for nothing,
# and a patient with no such stay or no department of its own has nothing
# to compare and is left alone. The finding names the patient; its
# context holds one row per stay, naming the patient's own department
# beside that stay's. The rule compares against `metadata$.stays_read`
# where the import supplies it — the stays it read that are not
# cancelled, on which a reporting period narrows nothing — and, where no
# snapshot stands, against the dataset's own enrolments that are not
# cancelled; a cancelled stay covers no department, whether the import
# read it or the returned dataset kept it.
validation_rule_65 <- function(x, exceptions)
{
  check_neoipcr_ds(x)
  if (!("department_key" %in% names(x$patients)))
    return(.rule_skipped(65L, "the patients' department key"))
  stays <- x$metadata$.stays_read
  if (is.null(stays)) {
    if (!("department_key" %in% names(x$enrollments)))
      return(.rule_skipped(65L, "the enrolments' department key"))
    stays <- .non_cancelled_enrolments(x$enrollments) |>
      dplyr::select("patient_key", "department_key")
  }
  stays <- dplyr::rename(stays, enrollment_department_key = "department_key")
  x$patients |>
    dplyr::filter(!is.na(.data$department_key)) |>
    dplyr::select("patient_key", "department_key") |>
    dplyr::inner_join(stays, dplyr::join_by("patient_key")) |>
    dplyr::group_by(.data$patient_key) |>
    dplyr::filter(
      any(!is.na(.data$enrollment_department_key) &
            .data$enrollment_department_key != .data$department_key),
      !any(!is.na(.data$enrollment_department_key) &
             .data$enrollment_department_key == .data$department_key)) |>
    dplyr::ungroup() |>
    dplyr::anti_join(.rule_exceptions(exceptions, 65L),
                     dplyr::join_by("patient_key"), na_matches = "never") |>
    tidyr::nest(context = c("department_key", "enrollment_department_key")) |>
    dplyr::mutate(
      rule_id        = 65L,
      patient_key    = .data$patient_key,
      enrollment_key = NA_integer_,
      event_key      = NA_integer_,
      context        = .data$context,
      .keep = "none")
}
