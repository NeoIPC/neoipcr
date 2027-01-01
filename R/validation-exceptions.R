#' Read a validation exception list
#'
#' Reads the records a data manager has reviewed and wants kept despite the
#' validation rule that flags them, from the CSV file the Validation Report
#' and the reporting tools exchange. Its columns are `RULE_ID`,
#' `DEPARTMENT_CODE`, `NEOIPC_PATIENT_ID`, `ENROLMENT_DATE`, `EVENT_TYPE` and
#' `EVENT_DATE`. A record is written at the level of the rule it names, as
#' the "Context fields" section of [validate()] lists it: for rules 1, 56–58,
#' 65, and 73 the patient alone, with `ENROLMENT_DATE`, `EVENT_TYPE` and `EVENT_DATE` empty;
#' for an enrolment-level rule the patient and `ENROLMENT_DATE`, with the
#' event columns empty or, where the rule shows its finding on a form,
#' naming that form's type and date; for an event-level rule the event's
#' type (one the rule concerns) and date as well. `DEPARTMENT_CODE` may be
#' absent, or left empty throughout, when the list covers a single
#' department. Dates are read in ISO 8601 form.
#'
#' A record exempts findings only of the dataset records it resolves to. An
#' exception whose key is `NA` therefore exempts nothing: a record naming a
#' patient, enrolment or event the dataset does not hold resolves to `NA`
#' keys throughout and exempts no finding, not even one whose key is
#' likewise missing, and [validation_exception_usage()] reports it as
#' unmatched.
#'
#' @param path Path to the CSV file.
#'
#' @returns A tibble with one row per exception record: `RULE_ID` (integer),
#'  `NEOIPC_PATIENT_ID` and `EVENT_TYPE` (character), `ENROLMENT_DATE` and
#'  `EVENT_DATE` (`Date`), and `DEPARTMENT_CODE` (character) when the file
#'  carries it with a value — the shape [dhis2_dataset_options()] accepts as
#'  `include_invalid_patients` and [validate()] as `exceptions`. A path that
#'  is not a file, a file that is not UTF-8 text (UTF-16, or a byte another
#'  encoding wrote), lacks a record column, holds a row with the wrong number
#'  of fields or a value that does not parse, names a rule
#'  outside [validation_rule_ids()], or holds a record written at another
#'  level than its rule's, is an error of class
#'  `neoipcr_invalid_exception_list`. Its message gives the column and the
#'  line of a value it refuses, or the record where a quoted field of the file
#'  spans lines, never the value, which can be a patient's id.
#' @family validation
#' @export
read_validation_exceptions <- function(path)
{
  check_string(path)
  if (!file.exists(path) || dir.exists(path))
    rlang::abort(c(
      gettext("The validation exception file does not exist."),
      x = gettextf("%s is \"%s\".", "`path`", path)),
      class = "neoipcr_invalid_exception_list")
  header <- gettextf(
    "The validation exception file \"%s\" does not hold exception records.", path)

  # readr reads the file as UTF-8 without checking it: a UTF-16 file fails
  # inside it on the NUL bytes, and a byte that is not UTF-8 fails a string
  # function further on, both outside this function's class.
  bytes <- readBin(path, "raw", n = file.size(path))
  if (any(bytes == as.raw(0L)) || !validUTF8(rawToChar(bytes)))
    rlang::abort(c(
      header,
      x = gettext("The file is not UTF-8 text."),
      i = gettext("Save it as CSV in the UTF-8 encoding.")),
      class = "neoipcr_invalid_exception_list")

  # The file is read from a copy where its line ends are not what readr needs.
  text <- .with_readable_line_ends(bytes)
  source <- path
  if (!identical(text, bytes)) {
    source <- tempfile(fileext = ".csv")
    on.exit(unlink(source), add = TRUE)
    writeBin(text, source)
  }

  # Every column arrives as text and is parsed below, where a value that
  # does not parse can be told by its place; readr's own guessing would
  # coerce a whole column silently on the first bad row. Its parsing problems
  # are read off `problems()` rather than left as the warning it also raises.
  # The names are repaired in silence: in a file without its header, the first
  # record stands in the header's place, and readr's message would show it. The
  # file is never read lazily, since that keeps it open, and Windows deletes no
  # open file: the copy would stay.
  ex <- suppressWarnings(readr::read_csv(
    source,
    col_types = readr::cols(.default = readr::col_character()),
    name_repair = "unique_quiet",
    show_col_types = FALSE,
    progress = FALSE,
    lazy = FALSE))
  ragged <- readr::problems(ex)
  if (nrow(ragged) > 0L) {
    # The counts are taken here rather than from readr's own English
    # "<n> columns" strings, so that the sentence translates as a whole;
    # count_fields() numbers the records as problems() does, the header first.
    row <- ragged$row[1] - 1L
    fields <- readr::count_fields(source, readr::tokenizer_csv())[row + 1L]
    row_has <- sprintf(ngettext(fields, "%d field", "%d fields"), fields)
    header_has <- sprintf(ngettext(ncol(ex), "%d column", "%d columns"), ncol(ex))
    line <- .record_line(source, row, nrow(ex))
    rlang::abort(c(
      header,
      x = if (is.na(line))
            gettextf("Record %d, not counting the header, has %s where the header has %s.",
                     row, row_has, header_has)
          else
            gettextf("Line %d has %s where the header has %s.", line, row_has, header_has)),
      class = "neoipcr_invalid_exception_list")
  }
  missing_cols <- setdiff(.exception_list_cols, names(ex))
  if (length(missing_cols) > 0L)
    rlang::abort(c(
      header,
      x = if (length(missing_cols) == 1L)
            gettextf("Missing column: %s.", missing_cols)
          else
            gettextf("Missing columns: %s.", paste(missing_cols, collapse = ", ")),
      i = gettextf("An exception record carries %s (and %s when more than one department is imported).",
                   paste(.exception_list_cols, collapse = ", "), "DEPARTMENT_CODE")),
      class = "neoipcr_invalid_exception_list")

  # Refuse the values of `column` in the rows `rows` of `ex`, by their number
  # and the first one's place in the file. The message names no value: where a
  # list's columns are shifted, a value is a patient's id. `what` picks the
  # whole sentence rather than a phrase pasted into one, since a translation
  # may need to inflect or move the phrase.
  refuse_values <- function(rows, column, what) {
    n <- length(rows)
    if (n == 0L)
      return(invisible(NULL))
    line <- .record_line(source, rows[1], nrow(ex))
    rlang::abort(c(
      header,
      x = sprintf(switch(what,
        whole_number = ngettext(n,
          "`%s` holds %d value that cannot be read as a whole number.",
          "`%s` holds %d values that cannot be read as a whole number."),
        date = ngettext(n,
          "`%s` holds %d value that cannot be read as a date.",
          "`%s` holds %d values that cannot be read as a date."),
        rule = ngettext(n,
          "`%s` holds %d rule id that does not exist.",
          "`%s` holds %d rule ids that do not exist.")),
        column, n),
      i = if (is.na(line))
            sprintf(ngettext(n,
              "See record %d of the file, not counting the header.",
              "The first is record %d of the file, not counting the header."),
              rows[1])
          else
            sprintf(ngettext(n,
              "See line %d of the file.",
              "The first is on line %d of the file."),
              line)),
      class = "neoipcr_invalid_exception_list")
  }
  parse <- function(values, parser, column, what) {
    parsed <- suppressWarnings(parser(values))
    refuse_values(readr::problems(parsed)$row, column, what)
    parsed
  }
  # Assigned outside `dplyr::mutate()`, which rethrows an error raised in
  # one of its expressions under its own class and would hide the documented
  # class from a caller's handler.
  ex$RULE_ID        <- parse(ex$RULE_ID, readr::parse_integer, "RULE_ID", "whole_number")
  ex$ENROLMENT_DATE <- parse(ex$ENROLMENT_DATE, readr::parse_date, "ENROLMENT_DATE", "date")
  ex$EVENT_DATE     <- parse(ex$EVENT_DATE, readr::parse_date, "EVENT_DATE", "date")
  refuse_values(
    which(!is.na(ex$RULE_ID) & !ex$RULE_ID %in% validation_rule_ids()), "RULE_ID", "rule")
  check_exception_list(ex, header)
}

# The bytes of a CSV file with line ends that vroom, which reads for readr,
# reads in full. Where the last line is not ended, vroom reports no wrong
# number of fields in the last record and leaves a record with too few of them
# out. Where the lines end in CR alone, as in Excel's "CSV (Macintosh)", it
# takes an empty line for a record and can lose another. So the last line is
# ended, and in a file whose first line ends in CR alone each such CR becomes
# an LF, which leaves every line its number.
.with_readable_line_ends <- function(bytes)
{
  cr <- charToRaw("\r")
  lf <- charToRaw("\n")
  if (length(bytes) == 0L)
    return(bytes)
  lone_cr <- bytes == cr & c(bytes[-1L], as.raw(0L)) != lf
  line_ends <- which(lone_cr | bytes == lf)
  if (length(line_ends) > 0L && lone_cr[line_ends[1]])
    bytes[lone_cr] <- lf
  if (bytes[length(bytes)] != lf)
    bytes <- c(bytes, lf)
  bytes
}

# The line of the CSV file `path` that holds the record `row`, of the `n_rows`
# that readr read below the header, or `NA` where the lines do not tell. readr
# leaves out a line without content, so that each record holds one line where
# the lines with content are as many as the records and the header. There are
# more where a quoted field holds line ends, and no count of quotation marks
# settles which lines it spans, since a mark can also be a field's own text.
.record_line <- function(path, row, n_rows)
{
  with_content <- grep(
    "[^ \t]", readr::read_lines(path, progress = FALSE, lazy = FALSE))
  if (length(with_content) == n_rows + 1L) with_content[row + 1L] else NA_integer_
}

#' Resolve an exception list onto the records of a dataset
#'
#' Maps each exception record, written in terms of patient id, department
#' code and dates, onto the integer keys of the dataset it applies to. A
#' record resolves as a whole: the patient, and the enrolment and event when
#' the record names them, must all be in the dataset, or every key is `NA`
#' and the record exempts nothing — so a mistyped event date cannot exempt
#' the enrolment it belongs to. A record whose values fit several dataset
#' records (two enrolments of one patient on one day, two procedures of one
#' enrolment on one day) resolves to each of them, since nothing a list can
#' say tells them apart. [validate()] resolves a list itself; call this to
#' see which records a list actually reaches.
#'
#' @param x A `neoipcr_ds` that carries the patients' id — the full patient
#'  tier keeps it, and an import given the list as `include_invalid_patients`
#'  keeps it while it resolves and drops it from a pseudonymized dataset
#'  before returning — since the records are matched by patient id and joined
#'  through the enrollments' patient link and the events' type, which the
#'  pseudonymized enrollment and event tiers carry; and with a department
#'  tier: `"pseudo"` suffices for a single department, while more than one
#'  department needs `include_department = "full"`, since the records are
#'  then matched by department code as well. A list carrying
#'  `DEPARTMENT_CODE` is matched by it whenever the dataset holds the codes.
#' @param exceptions The list as [read_validation_exceptions()] returns it.
#'
#' @returns A tibble with `rule_id`, `patient_key`, `enrollment_key` and
#'  `event_key` (`department_key` too when the records were matched by
#'  department code): one row per record, or one per dataset record it fits.
#'  `rule_id` is kept on every row; the keys are `NA` throughout where a
#'  record did not resolve, and otherwise `NA` below the level the record
#'  is written at — an enrolment-level record that names its rule's form
#'  carries the event's key too.
#' @family validation
#' @export
resolve_validation_exceptions <- function(x, exceptions)
{
  checked <- .exception_resolution(x, exceptions, "resolve_validation_exceptions")
  transform_user_exceptions(checked$exceptions, x, checked$departments)
}

#' How an exception list's records fare on a dataset
#'
#' For each record of an exception list that concerns the dataset's
#' departments: whether it matches a record of the dataset, and how many
#' records it exempted from its rule in a validation result. A record that
#' matches nothing exempts nothing, and neither does one whose record its
#' rule no longer flags, as that of a stay cancelled since in a dataset that
#' holds it; both are candidates for the list's upkeep. A
#' record for a department the dataset does not hold is left out, since it
#' describes that department.
#'
#' @param x A `neoipcr_ds`, as [resolve_validation_exceptions()] needs it. A
#'  list carrying `DEPARTMENT_CODE` also needs the departments' codes
#'  (`include_department = "full"`), by which other departments' records
#'  are left out.
#' @param exceptions The list as [read_validation_exceptions()] returns it.
#' @param findings The result of [validate()] on `x` with `exceptions`, as
#'  it returned it: only its attributes are read, which describe the whole
#'  run.
#'
#' @returns The list's records for the dataset's departments, in the list's
#'  order and with its columns, and `matched` (logical: the record resolves
#'  onto the dataset) and `n_exempted` (integer: the distinct records, at
#'  its rule's level, that it exempted from the rule; `NA` where the result
#'  did not run the rule). A list without `DEPARTMENT_CODE`, which only a
#'  single-department dataset accepts, is kept whole. A list with it, on a
#'  dataset without the departments' codes, is an error of class
#'  `neoipcr_validation_needs_facts`; findings without the attributes
#'  [validate()] sets are an error of class
#'  `neoipcr_invalid_validation_result`.
#' @family validation
#' @export
validation_exception_usage <- function(x, exceptions, findings)
{
  run <- .validation_run(findings)
  checked <- .exception_resolution(x, exceptions, "validation_exception_usage")
  ex <- checked$exceptions
  by_department <- "DEPARTMENT_CODE" %in% names(ex)
  if (by_department && !"code" %in% names(checked$departments))
    rlang::abort(c(
      gettext("An exception list with department codes is narrowed to the dataset's departments by their codes, which this dataset does not carry."),
      i = gettextf("Import with %s.", "`include_department = \"full\"`")),
      class = "neoipcr_validation_needs_facts")
  keep <- if (by_department)
    ex$DEPARTMENT_CODE %in% checked$departments$code
  else
    rep(TRUE, nrow(ex))
  ex <- ex[keep, ]
  ex$.record <- seq_len(nrow(ex))

  resolved <- transform_user_exceptions(ex, x, checked$departments, record = TRUE)
  resolved$record_key <- .level_record_key(resolved)
  exempted_records <- tibble::tibble(
    rule_id    = run$exempted$rule_id,
    record_key = .level_record_key(run$exempted),
    exempted   = TRUE) |>
    dplyr::distinct()
  usage <- resolved |>
    dplyr::left_join(
      exempted_records,
      dplyr::join_by("rule_id", "record_key"),
      na_matches = "never") |>
    dplyr::group_by(.data$.record) |>
    dplyr::summarise(
      matched    = any(!is.na(.data$patient_key)),
      n_exempted = dplyr::n_distinct(
        .data$record_key[dplyr::coalesce(.data$exempted, FALSE)], na.rm = TRUE),
      .groups = "drop")

  # The caller's records rather than the checked copy, which drops a
  # `DEPARTMENT_CODE` column left empty throughout. A record for a rule the
  # result did not run exempted nothing for want of a run, not of a record.
  records <- exceptions[keep, , drop = FALSE]
  records$.record <- seq_len(nrow(records))
  records |>
    dplyr::left_join(usage, dplyr::join_by(".record")) |>
    dplyr::mutate(n_exempted = dplyr::if_else(
      .data$RULE_ID %in% run$rules_run, .data$n_exempted, NA_integer_)) |>
    dplyr::select(!".record")
}

# The list checked, and the departments it is resolved within: the
# dataset's tiers and patient ids, and a department code on every record
# wherever more than one department is imported. `fn_name` and `call` name
# the exported function in a refusal.
.exception_resolution <- function(x, exceptions, fn_name, call = rlang::caller_env())
{
  check_neoipcr_ds(x)
  exceptions <- check_exception_list(
    exceptions, gettextf("%s must be a data frame of exception records.", "`exceptions`"))
  assert_options_for(x, required = list(
    include_patient    = c("pseudo", "full"),
    include_enrollment = c("pseudo", "full"),
    include_event      = c("pseudo", "full")
  ), fn_name = fn_name)
  # The patient id is what the records join on. A full-tier dataset keeps it
  # on the returned patients; a pseudonymized one reads it only during the
  # import's own resolution and drops it before returning, so a returned
  # pseudonymized dataset carries no id and this check refuses it — the
  # caller passes the list to `import_dhis2()` instead, which resolves it
  # while the id is still in hand.
  if (!"patient_id" %in% names(x$patients))
    rlang::abort(c(
      gettext("An exception list is matched by patient id, which this dataset does not carry."),
      i = gettextf("Import with %s and %s in %s, or pass the list to the import as %s.",
                   "`include_patient = \"full\"`", "`\"id\"`", "`patient_columns`",
                   "`include_invalid_patients`")),
      class = "neoipcr_validation_needs_facts",
      call = call)

  # The import resolves before it strips its internal maps, which carry the
  # department codes whatever `include_department` says; a returned dataset
  # carries its departments on `metadata$departments` — none under the
  # `"no"` tier, and with their codes under the full tier only.
  departments <- x$metadata$.departments_internal_map
  if (is.null(departments))
    departments <- x$metadata$departments
  if (is.null(departments) || ncol(departments) == 0L)
    rlang::abort(c(
      gettext("An exception list needs a department tier: its records are matched within their department."),
      x = gettext("This dataset carries no departments."),
      i = gettextf("Import with %s (one department) or %s.",
                   "`include_department = \"pseudo\"`", "`\"full\"`")),
      class = "neoipcr_validation_needs_facts",
      call = call)
  if (nrow(departments) > 1L) {
    if (!"DEPARTMENT_CODE" %in% names(exceptions))
      rlang::abort(c(
        gettextf("The exception list needs %s when more than one department is imported.",
                 "`DEPARTMENT_CODE`"),
        x = sprintf(ngettext(nrow(departments),
                             "%d department was imported.",
                             "%d departments were imported."),
                    nrow(departments)),
        i = gettextf("Add the column, or narrow the import to one department with %s.",
                     "`department_filter`")),
        class = "neoipcr_invalid_exception_list",
        call = call)
    if (!"code" %in% names(departments))
      rlang::abort(c(
        gettext("An exception list for more than one department is matched by department code, which this dataset does not carry."),
        i = gettextf("Import with %s.", "`include_department = \"full\"`")),
        class = "neoipcr_validation_needs_facts",
        call = call)
  }
  list(exceptions = exceptions, departments = departments)
}

# The columns an exception record carries in the form a user writes it (see
# `read_validation_exceptions()`); `DEPARTMENT_CODE` joins in addition when
# more than one department is imported.
.exception_list_cols <- c(
  "RULE_ID", "NEOIPC_PATIENT_ID", "ENROLMENT_DATE", "EVENT_TYPE", "EVENT_DATE")

# The event types an exception record may name, as
# `resolve_validation_exceptions()` levels them.
.exception_event_types <- c("adm", "pro", "bsi", "nec", "ssi", "hap", "end")

# Whether `include_invalid_patients` carries an exception list rather than a
# switch. The full patient tier keeps `patient_id` whatever `patient_columns`
# says; the pseudonymized tier admits it only while a list is present, so the
# import can match the list and drops it before the dataset returns.
has_exception_list <- function(dataset_options)
  is.data.frame(dataset_options$include_invalid_patients)

# Assert that `ex` is an exception list of the shape the records join on:
# the record columns, `Date` dates (a `POSIXct` is refused rather than
# cast, since one carrying a time of day would silently match nothing
# against the records' dates), a rule id that names a registered rule, a patient id and a
# department code (where the column is present) on every record — a blank
# one would match nothing and exempt nothing in silence — and an event type
# from the stage vocabulary (case does not matter; the type and the event
# date are both `NA` or both set, and a record that names an event names
# its enrolment date too). `header` opens the message,
# since the same shape is refused from an option and from a file.
check_exception_list <- function(ex, header)
{
  missing_cols <- if (is.data.frame(ex))
    setdiff(.exception_list_cols, names(ex))
  else
    character()
  if (!is.data.frame(ex) || length(missing_cols) > 0L)
    rlang::abort(c(
      header,
      x = if (!is.data.frame(ex))
            gettextf("Got %s.", obj_type_friendly(ex))
          else if (length(missing_cols) == 1L)
            gettextf("Missing column: %s.", missing_cols)
          else
            gettextf("Missing columns: %s.", paste(missing_cols, collapse = ", ")),
      i = gettextf("An exception record carries %s (and %s when more than one department is imported).",
                   paste(.exception_list_cols, collapse = ", "), "DEPARTMENT_CODE")),
      class = "neoipcr_invalid_exception_list")

  event_types <- .fold_identifier_lower(as.character(ex$EVENT_TYPE))
  wrong <- c(
    if (!inherits(ex$ENROLMENT_DATE, "Date"))
      gettextf("%s is not a %s", "`ENROLMENT_DATE`", "`Date`"),
    if (!inherits(ex$EVENT_DATE, "Date"))
      gettextf("%s is not a %s", "`EVENT_DATE`", "`Date`"),
    .rule_id_problem(ex$RULE_ID, "RULE_ID"),
    if (!is.character(ex$NEOIPC_PATIENT_ID))
      gettextf("%s is not %s", "`NEOIPC_PATIENT_ID`", "`character`")
    else if (any(.blank(ex$NEOIPC_PATIENT_ID)))
      gettextf("%s is empty on some record", "`NEOIPC_PATIENT_ID`"),
    if ("DEPARTMENT_CODE" %in% names(ex) && !is.character(ex$DEPARTMENT_CODE))
      gettextf("%s is not %s", "`DEPARTMENT_CODE`", "`character`")
    else if ("DEPARTMENT_CODE" %in% names(ex) && any(.blank(ex$DEPARTMENT_CODE)) &&
             !all(.blank(ex$DEPARTMENT_CODE)))
      gettextf("%s is empty on some record (fill it on every record, or leave it empty throughout for a single-department list)",
               "`DEPARTMENT_CODE`"),
    if (!all(is.na(event_types) | event_types %in% .exception_event_types))
      gettextf("%s outside %s or %s",
               "`EVENT_TYPE`", paste(.exception_event_types, collapse = "/"), "`NA`"),
    if (inherits(ex$EVENT_DATE, "Date") && any(is.na(event_types) != is.na(ex$EVENT_DATE)))
      gettextf("%s and %s not both set or both %s (an enrolment-level record has neither)",
               "`EVENT_TYPE`", "`EVENT_DATE`", "`NA`"))
  if (length(wrong) > 0L)
    rlang::abort(c(
      gettext("An exception list's columns must be of the types the records join on."),
      rlang::set_names(wrong, rep("x", length(wrong)))),
      class = "neoipcr_invalid_exception_list")

  misplaced <- .record_level_problems(ex, event_types)
  if (length(misplaced) > 0L)
    rlang::abort(c(
      gettext("An exception record is written at the level of the rule it names."),
      rlang::set_names(misplaced, rep("x", length(misplaced))),
      i = gettextf("The %s section of %s lists each rule's level and event types.",
                   "\"Context fields\"", "`?validate`")),
      class = "neoipcr_invalid_exception_list")

  # A `DEPARTMENT_CODE` column left empty throughout is the single-department
  # list written in the six-column shape the tools exchange; it says nothing
  # and is treated as absent. A list without records keeps the column: the
  # empty template exempts nothing and is valid for any number of
  # departments.
  if (nrow(ex) > 0L && "DEPARTMENT_CODE" %in% names(ex) &&
      all(.blank(ex$DEPARTMENT_CODE)))
    ex <- ex |> dplyr::select(!"DEPARTMENT_CODE")

  ex
}

# A character value that would match no record: `NA`, or nothing but
# whitespace. readr reads an empty CSV field as `NA`; a data frame built in
# code can carry the empty string instead.
.blank <- function(x)
  is.na(x) | !nzchar(trimws(x))

# Whether a key or id column holds nothing but whole numbers within R's
# integer range and `NA` — what `as.integer()` carries over unchanged; a
# fraction would be truncated onto another record's key, an infinity, a
# `NaN` or a value beyond the range onto `NA`. A column of bare `NA`s is
# logical and passes; an `NA` of another type does not, since it could not
# be bound onto the integer keys.
.whole_or_na <- function(x)
  (is.numeric(x) &&
     all((is.na(x) & !is.nan(x)) |
         (is.finite(x) & x == round(x) & abs(x) <= .Machine$integer.max))) ||
    (is.logical(x) && all(is.na(x)))

# Why `ids` cannot name rules, or `NULL` when every one does: a rule id must
# be a finite whole number that `validation_rule_ids()` lists, whichever
# form the list arrives in. `column` names the column in the message, which
# gives the position of an id that names no rule and not the id, since in a
# list whose columns are shifted it is a patient's.
.rule_id_problem <- function(ids, column)
{
  if (!is.numeric(ids))
    gettextf("`%s` is not %s", column, "`numeric`")
  else if (anyNA(ids) || !.whole_or_na(ids))
    gettextf("`%s` is empty or not a whole number on some record", column)
  else if (!all(ids %in% validation_rule_ids()))
    gettextf("`%s` names a rule that does not exist, first on record %d", column,
             which(!ids %in% validation_rule_ids())[1])
}

# Which records of `ex` — whose rule ids and column types have passed — are
# not written at the level of the rule they name, as `validation_rules`
# declares it, each as a sentence naming the rule ids concerned. A record
# at another level would resolve keys its rule never joins on and exempt
# nothing, or name an event of a type the rule does not look at. The one
# latitude is the form an enrolment-level finding is shown on: a record
# may name it, since the rule keys on the enrolment either way.
.record_level_problems <- function(ex, event_types)
{
  ids <- ex$RULE_ID
  level <- unname(.rule_levels()[as.character(ids)])
  has_enrolment <- !is.na(ex$ENROLMENT_DATE)
  has_event     <- !is.na(event_types)
  # The types a record for the rule may name: what an event-level rule
  # concerns, or the form an enrolment-level rule shows its finding on. A
  # rule with none is recorded on no event at all.
  allowed <- lapply(ids, .rule_event_types)
  names_no_form <- has_event & lengths(allowed) == 0L
  type_fits <- vapply(
    seq_along(ids),
    \(i) !has_event[i] || names_no_form[i] || event_types[i] %in% allowed[[i]],
    logical(1))
  rules_where <- function(cond)
    sort(unique(ids[cond]))
  listed <- function(rules)
    paste(rules, collapse = ", ")
  c(
    if (any(level == "patient" & has_enrolment)) {
      rules <- rules_where(level == "patient" & has_enrolment)
      if (length(rules) == 1L)
        gettextf("rule %s concerns the patient alone: its records leave %s empty", rules, "`ENROLMENT_DATE`")
      else
        gettextf("rules %s concern the patient alone: their records leave %s empty",
                 listed(rules), "`ENROLMENT_DATE`")
    },
    if (any(level != "patient" & !has_enrolment)) {
      rules <- rules_where(level != "patient" & !has_enrolment)
      if (length(rules) == 1L)
        gettextf("rule %s is recorded on the enrolment or an event: its records name %s",
                 rules, "`ENROLMENT_DATE`")
      else
        gettextf("rules %s are recorded on the enrolment or an event: their records name %s",
                 listed(rules), "`ENROLMENT_DATE`")
    },
    if (any(names_no_form)) {
      rules <- rules_where(names_no_form)
      if (length(rules) == 1L)
        gettextf("rule %s is not recorded on an event: its records leave %s and %s empty",
                 rules, "`EVENT_TYPE`", "`EVENT_DATE`")
      else
        gettextf("rules %s are not recorded on an event: their records leave %s and %s empty",
                 listed(rules), "`EVENT_TYPE`", "`EVENT_DATE`")
    },
    if (any(level == "event" & !has_event)) {
      rules <- rules_where(level == "event" & !has_event)
      if (length(rules) == 1L)
        gettextf("rule %s is recorded on an event: its records name %s and %s",
                 rules, "`EVENT_TYPE`", "`EVENT_DATE`")
      else
        gettextf("rules %s are recorded on an event: their records name %s and %s",
                 listed(rules), "`EVENT_TYPE`", "`EVENT_DATE`")
    },
    if (!all(type_fits)) {
      rules <- rules_where(!type_fits)
      if (length(rules) == 1L)
        gettextf("rule %s does not concern the %s its records name", rules, "`EVENT_TYPE`")
      else
        gettextf("rules %s do not concern the %s their records name", listed(rules), "`EVENT_TYPE`")
    })
}

# Map the records onto the dataset's keys. Every join matches on the values
# a record gives, an `NA` matching nothing, and a record then resolves as a
# whole or not at all. Only the record columns take part, so a stray column
# that happens to share a key's name cannot derail a join; with `record`,
# the caller's `.record` index rides along, so each result row can be traced
# to the list record it came from.
transform_user_exceptions <- function(ex, ds, departments, record = FALSE)
{
  carried <- if (record) ".record" else character()
  ex <- ex |>
    dplyr::select(tidyselect::any_of(c(.exception_list_cols, "DEPARTMENT_CODE", carried))) |>
    dplyr::mutate(
      event_type_key = factor(
        .fold_identifier_lower(.data$EVENT_TYPE),
        levels = .exception_event_types),
      .keep = "unused")

  # With the codes at hand a record is matched within its department, so a
  # list written for another department exempts nothing here even where the
  # patient ids coincide; without them (one department under the pseudo
  # tier) the column has nothing to match against and is ignored.
  by_department <- "DEPARTMENT_CODE" %in% names(ex) && "code" %in% names(departments)
  if (by_department)
    ex <- ex |>
      dplyr::left_join(
        departments |>
          dplyr::select("department_key", "code"),
        dplyr::join_by("DEPARTMENT_CODE" == "code"),
        na_matches = "never") |>
      dplyr::left_join(
        ds$patients |>
          dplyr::select("department_key", "patient_key", "patient_id"),
        dplyr::join_by("department_key", "NEOIPC_PATIENT_ID" == "patient_id"),
        na_matches = "never")
  else
    ex <- ex |>
      dplyr::left_join(
        ds$patients |>
          dplyr::select("patient_key", "patient_id"),
        dplyr::join_by("NEOIPC_PATIENT_ID" == "patient_id"),
        na_matches = "never")

  ex |>
    dplyr::left_join(
      ds$enrollments |>
        dplyr::select("patient_key", "enrollment_key", "enrolledAt"),
      dplyr::join_by("patient_key", "ENROLMENT_DATE" == "enrolledAt"),
      na_matches = "never") |>
    dplyr::left_join(
      ds$events |>
        dplyr::select("event_key", "enrollment_key", "event_type_key", "occurredAt"),
      dplyr::join_by("enrollment_key", "event_type_key", "EVENT_DATE" == "occurredAt"),
      na_matches = "never") |>
    dplyr::mutate(
      resolved = !is.na(.data$patient_key) &
        (is.na(.data$ENROLMENT_DATE) | !is.na(.data$enrollment_key)) &
        (is.na(.data$event_type_key) | !is.na(.data$event_key))) |>
    dplyr::mutate(
      dplyr::across(
        tidyselect::any_of(c("department_key", "patient_key", "enrollment_key", "event_key")),
        \(key) dplyr::if_else(.data$resolved, key, NA_integer_)),
      rule_id = as.integer(.data$RULE_ID)) |>
    dplyr::select(
      tidyselect::any_of(carried), "rule_id", tidyselect::any_of("department_key"),
      "patient_key", "enrollment_key", "event_key")
}
