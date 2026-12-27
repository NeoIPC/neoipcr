# Tests for R/validation-exceptions.R — the exception list's reader and its
# resolution onto a dataset's keys.

# The documented class must sit on the condition itself, where a caller's
# handler for it fires; `expect_error(class =)` also accepts it on a parent
# condition wrapped around the one raised, which a handler would miss.
expect_error_of_class <- function(expr, class) {
  cnd <- rlang::catch_cnd(expr)
  expect_true(inherits(cnd, "error"))
  expect_true(
    inherits(cnd, class),
    info = paste("condition class:", paste(class(cnd), collapse = "/")))
}

# --- read_validation_exceptions() ---

write_exception_csv <- function(rows, path = withr::local_tempfile(fileext = ".csv", .local_envir = parent.frame())) {
  readr::write_csv(rows, path, na = "")
  path
}

exception_rows <- function()
  tibble::tibble(
    RULE_ID           = c("3", "12"),
    DEPARTMENT_CODE   = c("DEPT_1", "DEPT_1"),
    NEOIPC_PATIENT_ID = c("PAT_1", "PAT_1"),
    ENROLMENT_DATE    = c("2024-01-01", "2024-01-01"),
    EVENT_TYPE        = c("", "BSI"),
    EVENT_DATE        = c("", "2024-01-06"))

test_that("read_validation_exceptions reads the record columns in their types", {
  path <- write_exception_csv(exception_rows())
  ex <- neoipcr::read_validation_exceptions(path)
  expect_s3_class(ex, "tbl_df")
  expect_equal(nrow(ex), 2L)
  expect_type(ex$RULE_ID, "integer")
  expect_equal(ex$RULE_ID, c(3L, 12L))
  expect_type(ex$NEOIPC_PATIENT_ID, "character")
  expect_type(ex$DEPARTMENT_CODE, "character")
  expect_s3_class(ex$ENROLMENT_DATE, "Date")
  expect_s3_class(ex$EVENT_DATE, "Date")
  # An enrolment-level record leaves the event columns empty.
  expect_true(is.na(ex$EVENT_TYPE[1]))
  expect_true(is.na(ex$EVENT_DATE[1]))
  expect_equal(ex$EVENT_DATE[2], as.Date("2024-01-06"))
})

test_that("read_validation_exceptions accepts a list without department codes", {
  path <- write_exception_csv(exception_rows() |> dplyr::select(!"DEPARTMENT_CODE"))
  ex <- neoipcr::read_validation_exceptions(path)
  expect_false("DEPARTMENT_CODE" %in% names(ex))
  expect_equal(nrow(ex), 2L)
})

test_that("read_validation_exceptions reads a record naming the form its rule's finding shows", {
  # Rules 5 and 18 are recorded on the enrolment but shown on the admission
  # and surveillance-end forms, which is how a reader of the report writes
  # them.
  rows <- tibble::tibble(
    RULE_ID           = c("5", "18", "44"),
    DEPARTMENT_CODE   = c("", "", ""),
    NEOIPC_PATIENT_ID = c("PAT_1", "PAT_1", "PAT_1"),
    ENROLMENT_DATE    = c("2024-01-01", "2024-01-01", "2024-01-01"),
    EVENT_TYPE        = c("ADM", "END", "END"),
    EVENT_DATE        = c("2024-01-01", "2024-01-20", "2024-01-20"))
  ex <- neoipcr::read_validation_exceptions(write_exception_csv(rows))
  expect_equal(ex$RULE_ID, c(5L, 18L, 44L))
  expect_equal(ex$EVENT_TYPE, c("ADM", "END", "END"))
  expect_error(
    neoipcr::read_validation_exceptions(
      write_exception_csv(rows |> dplyr::mutate(EVENT_TYPE = c("END", "ADM", "ADM")))),
    regexp = "rules 5, 18, 44 do not concern",
    class = "neoipcr_invalid_exception_list")
})

test_that("read_validation_exceptions is the shape import_dhis2 accepts", {
  path <- write_exception_csv(exception_rows())
  ex <- neoipcr::read_validation_exceptions(path)
  expect_no_error(neoipcr:::check_exception_list(ex, "unused header"))
})

test_that("read_validation_exceptions refuses a path that is not a file", {
  expect_error_of_class(
    neoipcr::read_validation_exceptions(file.path(tempdir(), "no-such-file.csv")),
    "neoipcr_invalid_exception_list")
  expect_error_of_class(
    neoipcr::read_validation_exceptions(tempdir()),
    "neoipcr_invalid_exception_list")
})

test_that("read_validation_exceptions refuses a file that is not UTF-8 text", {
  path <- write_exception_csv(exception_rows())
  text <- readBin(path, "raw", n = file.size(path))
  # UTF-16 as a spreadsheet's Unicode text export writes it: a byte order
  # mark, and a NUL byte beside every ASCII character.
  utf16 <- withr::local_tempfile(fileext = ".csv")
  writeBin(c(as.raw(c(0xFF, 0xFE)), as.vector(rbind(text, as.raw(0L)))), utf16)
  cnd <- rlang::catch_cnd(neoipcr::read_validation_exceptions(utf16))
  expect_true(inherits(cnd, "neoipcr_invalid_exception_list"))
  expect_match(conditionMessage(cnd), "The file is not UTF-8 text.", fixed = TRUE)
  # A patient id holding the byte Windows-1252 writes for an accented e.
  ansi <- withr::local_tempfile(fileext = ".csv")
  writeBin(c(
    charToRaw(paste0(
      "RULE_ID,DEPARTMENT_CODE,NEOIPC_PATIENT_ID,ENROLMENT_DATE,EVENT_TYPE,EVENT_DATE\n",
      "3,DEPT_1,PAT_")),
    as.raw(0xE9),
    charToRaw(",2024-01-01,,\n")), ansi)
  expect_error_of_class(
    neoipcr::read_validation_exceptions(ansi), "neoipcr_invalid_exception_list")
  # A byte order mark and CRLF line ends are UTF-8 text all the same.
  bom <- withr::local_tempfile(fileext = ".csv")
  writeBin(c(as.raw(c(0xEF, 0xBB, 0xBF)),
             charToRaw(gsub("\n", "\r\n", rawToChar(text), fixed = TRUE))), bom)
  expect_equal(neoipcr::read_validation_exceptions(bom)$RULE_ID, c(3L, 12L))
})

test_that("read_validation_exceptions refuses a file without the record columns", {
  path <- write_exception_csv(exception_rows() |> dplyr::select(!"ENROLMENT_DATE"))
  expect_error(
    neoipcr::read_validation_exceptions(path),
    regexp = "ENROLMENT_DATE",
    class = "neoipcr_invalid_exception_list")
})

test_that("the exception-list checks name one missing column in the singular and several in the plural", {
  one <- write_exception_csv(exception_rows() |> dplyr::select(!"ENROLMENT_DATE"))
  cnd <- expect_error(neoipcr::read_validation_exceptions(one), class = "neoipcr_invalid_exception_list")
  expect_match(conditionMessage(cnd), "Missing column: ENROLMENT_DATE.", fixed = TRUE)

  two <- write_exception_csv(exception_rows() |> dplyr::select(!c("ENROLMENT_DATE", "EVENT_DATE")))
  cnd <- expect_error(neoipcr::read_validation_exceptions(two), class = "neoipcr_invalid_exception_list")
  expect_match(conditionMessage(cnd), "Missing columns: ENROLMENT_DATE, EVENT_DATE.", fixed = TRUE)

  ex <- neoipcr::read_validation_exceptions(write_exception_csv(exception_rows()))
  cnd <- expect_error(
    neoipcr:::check_exception_list(ex[, setdiff(names(ex), "EVENT_TYPE")], "header"),
    class = "neoipcr_invalid_exception_list")
  expect_match(conditionMessage(cnd), "Missing column: EVENT_TYPE.", fixed = TRUE)
  cnd <- expect_error(
    neoipcr:::check_exception_list(ex[, setdiff(names(ex), c("RULE_ID", "EVENT_TYPE"))], "header"),
    class = "neoipcr_invalid_exception_list")
  expect_match(conditionMessage(cnd), "Missing columns: RULE_ID, EVENT_TYPE.", fixed = TRUE)
})

test_that("read_validation_exceptions refuses a row with the wrong number of fields", {
  path <- write_exception_csv(exception_rows())
  # A record short of its two event fields would otherwise be read as an
  # enrolment-level one.
  lines <- c(readLines(path), "3,DEPT_1,PAT_2,2024-01-01")
  # A binary connection keeps the fixture LF whatever the platform.
  con <- file(path, open = "wb")
  writeLines(lines, con, sep = "\n", useBytes = TRUE)
  close(con)
  # Named by its line in the file, the header being line one. The first
  # condition signalled is caught, so readr's own warning about the row,
  # were it let through, would be it and fail the class check.
  cnd <- rlang::catch_cnd(neoipcr::read_validation_exceptions(path))
  expect_true(inherits(cnd, "neoipcr_invalid_exception_list"))
  expect_match(conditionMessage(cnd), "Line 4 has 4 fields where the header has 6 columns.",
               fixed = TRUE)
})

test_that("read_validation_exceptions counts a one-field row in the singular", {
  path <- write_exception_csv(exception_rows())
  lines <- c(readLines(path), "3")
  con <- file(path, open = "wb")
  writeLines(lines, con, sep = "\n", useBytes = TRUE)
  close(con)
  cnd <- rlang::catch_cnd(neoipcr::read_validation_exceptions(path))
  expect_true(inherits(cnd, "neoipcr_invalid_exception_list"))
  expect_match(conditionMessage(cnd), "Line 4 has 1 field where", fixed = TRUE)
})

test_that("read_validation_exceptions refuses a record without a patient id or department code", {
  # A blank value would match nothing and exempt nothing in silence.
  rows <- exception_rows()
  rows$NEOIPC_PATIENT_ID[2] <- ""
  expect_error(
    neoipcr::read_validation_exceptions(write_exception_csv(rows)),
    regexp = "NEOIPC_PATIENT_ID",
    class = "neoipcr_invalid_exception_list")
  rows <- exception_rows()
  rows$DEPARTMENT_CODE[2] <- ""
  expect_error(
    neoipcr::read_validation_exceptions(write_exception_csv(rows)),
    regexp = "DEPARTMENT_CODE",
    class = "neoipcr_invalid_exception_list")
})

test_that("read_validation_exceptions treats a department column left empty throughout as absent", {
  # The single-department list written in the six-column shape the tools
  # exchange.
  rows <- exception_rows()
  rows$DEPARTMENT_CODE <- ""
  ex <- neoipcr::read_validation_exceptions(write_exception_csv(rows))
  expect_false("DEPARTMENT_CODE" %in% names(ex))
  expect_equal(nrow(ex), 2L)
})

test_that("read_validation_exceptions keeps the columns of a file without records", {
  # The empty template exempts nothing and is valid for any number of
  # departments, so its department column is not dropped.
  ex <- neoipcr::read_validation_exceptions(write_exception_csv(exception_rows()[0, ]))
  expect_equal(nrow(ex), 0L)
  expect_true("DEPARTMENT_CODE" %in% names(ex))
  ds <- make_test_ds(
    patients    = make_test_patients(1),
    enrollments = make_test_enrollments(1, patient_keys = 1L),
    events      = make_test_events(1, enrollment_keys = 1L, patient_keys = 1L))
  ds$metadata$departments <- make_test_metadata_departments(n = 2)
  expect_equal(nrow(neoipcr::resolve_validation_exceptions(ds, ex)), 0L)
})

test_that("read_validation_exceptions names the column and the line of a value that does not parse, not the value", {
  # In a list whose columns are shifted, the value is a patient's id.
  refusal <- function(rows) {
    cnd <- rlang::catch_cnd(neoipcr::read_validation_exceptions(write_exception_csv(rows)))
    expect_true(inherits(cnd, "neoipcr_invalid_exception_list"))
    conditionMessage(cnd)
  }
  bad_date <- exception_rows()
  bad_date$EVENT_DATE[2] <- "PAT_1"
  message <- refusal(bad_date)
  expect_match(message, "`EVENT_DATE` holds 1 value that cannot be read as a date.", fixed = TRUE)
  expect_match(message, "See line 3 of the file.", fixed = TRUE)
  expect_no_match(message, "PAT_1", fixed = TRUE)
  bad_date$ENROLMENT_DATE <- "PAT_1"
  message <- refusal(bad_date)
  expect_match(message, "`ENROLMENT_DATE` holds 2 values that cannot be read as a date.", fixed = TRUE)
  expect_match(message, "The first is on line 2 of the file.", fixed = TRUE)
  expect_no_match(message, "PAT_1", fixed = TRUE)

  bad_rule <- exception_rows()
  bad_rule$RULE_ID[2] <- "PAT_1"
  message <- refusal(bad_rule)
  expect_match(message, "`RULE_ID` holds 1 value that cannot be read as a whole number.", fixed = TRUE)
  expect_match(message, "See line 3 of the file.", fixed = TRUE)
  expect_no_match(message, "PAT_1", fixed = TRUE)
  bad_rule$RULE_ID[1] <- "PAT_1"
  message <- refusal(bad_rule)
  expect_match(message, "`RULE_ID` holds 2 values that cannot be read as a whole number.", fixed = TRUE)
  expect_match(message, "The first is on line 2 of the file.", fixed = TRUE)
  expect_no_match(message, "PAT_1", fixed = TRUE)

  # A patient's id can be a number too, which names no rule.
  no_rule <- exception_rows()
  no_rule$RULE_ID[2] <- "4711"
  message <- refusal(no_rule)
  expect_match(message, "`RULE_ID` holds 1 rule id that does not exist.", fixed = TRUE)
  expect_match(message, "See line 3 of the file.", fixed = TRUE)
  expect_no_match(message, "4711", fixed = TRUE)
  no_rule$RULE_ID[1] <- "4711"
  message <- refusal(no_rule)
  expect_match(message, "`RULE_ID` holds 2 rule ids that do not exist.", fixed = TRUE)
  expect_match(message, "The first is on line 2 of the file.", fixed = TRUE)
  expect_no_match(message, "4711", fixed = TRUE)
})

# The refusal of the exception list of the lines `...`.
refusal_of_lines <- function(...) {
  path <- withr::local_tempfile(fileext = ".csv")
  writeBin(charToRaw(paste0(paste(c(...), collapse = "\n"), "\n")), path)
  conditionMessage(expect_error(
    neoipcr::read_validation_exceptions(path), class = "neoipcr_invalid_exception_list"))
}
commented_header <- "RULE_ID,NEOIPC_PATIENT_ID,ENROLMENT_DATE,EVENT_TYPE,EVENT_DATE,COMMENT"

test_that("read_validation_exceptions counts the lines of the file as an editor does", {
  # readr leaves out a line without content, before the header too.
  expect_match(
    refusal_of_lines("", commented_header, "3,PAT_1,2024-01-01,,,", "", "  ", "x,PAT_1,2024-01-01,,,"),
    "See line 6 of the file.", fixed = TRUE)
  # The line of a row with the wrong number of fields is counted alike.
  expect_match(refusal_of_lines(commented_header, "", "3,PAT_1,2024-01-01"),
               "Line 3 has 3 fields where the header has 6 columns.", fixed = TRUE)
})

test_that("read_validation_exceptions reads the last row whatever ends the lines and whether the last one is ended", {
  # Excel's "CSV (Macintosh)" ends the lines in CR alone. Without the end of
  # the last line, readr leaves a short last row out and says of no last row
  # that it does not fit.
  good <- "3,PAT_1,2024-01-01,,,"
  for (eol in c("\n", "\r\n", "\r")) for (ended in c(TRUE, FALSE)) {
    label <- paste("lines ended by", encodeString(eol),
                   if (ended) "with" else "without", "the last end")
    read_lines_of <- function(...) {
      path <- withr::local_tempfile(fileext = ".csv")
      writeBin(charToRaw(paste0(paste(c(...), collapse = eol), if (ended) eol)), path)
      tryCatch(neoipcr::read_validation_exceptions(path), error = identity)
    }
    expect_identical(
      read_lines_of(commented_header, good, "12,PAT_2,2024-01-01,BSI,2024-01-06,")$NEOIPC_PATIENT_ID,
      c("PAT_1", "PAT_2"), label = label)
    # An empty line and spaces are no row.
    expect_identical(
      read_lines_of(commented_header, "", good, "", "  ")$NEOIPC_PATIENT_ID,
      "PAT_1", label = label)
    # A cell's own line end can be an LF, whatever ends the lines.
    expect_identical(
      read_lines_of(commented_header, paste0(good, "\"reviewed\ntwice\""), good)$COMMENT,
      c("reviewed\ntwice", NA), label = label)
    for (fields in c(3L, 7L)) {
      bad <- paste0("3,PAT_1,2024-01-01", strrep(",", fields - 3L))
      cnd <- read_lines_of(commented_header, "", good, bad)
      expect_s3_class(cnd, "neoipcr_invalid_exception_list")
      expect_match(conditionMessage(cnd),
                   sprintf("Line 4 has %d fields where the header has 6 columns.", fields),
                   fixed = TRUE, label = label)
    }
  }
})

test_that("read_validation_exceptions leaves no copy of the list behind", {
  # Read lazily, a file stays open on Windows, which then keeps it.
  withr::local_options(readr.read_lazy = TRUE)
  path <- withr::local_tempfile(fileext = ".csv")
  writeBin(charToRaw(paste0(commented_header, "\n3,PAT_1,2024-01-01,,,\nx,PAT_1,2024-01-01,,,")), path)
  before <- list.files(tempdir(), all.files = TRUE)
  expect_error(neoipcr::read_validation_exceptions(path), class = "neoipcr_invalid_exception_list")
  expect_setequal(list.files(tempdir(), all.files = TRUE), before)
})

test_that("read_validation_exceptions names the right line beside stray quotation marks", {
  # A quotation mark inside a field that opens with none belongs to its text,
  # and two such marks enclose no field over the lines between them.
  marked <- rep("3,PAT_1,2024-01-01,,,a 5\" tube", 2L)
  good <- rep("3,PAT_1,2024-01-01,,,", 2L)
  for (n_marked in 1:2) for (after in list(character(), good)) {
    line <- n_marked + 2L
    refuse <- \(bad) refusal_of_lines(commented_header, marked[seq_len(n_marked)], bad, after)
    label <- paste(n_marked, "marks and", length(after), "rows after")
    expect_match(refuse("99,PAT_1,2024-01-01,,,"), sprintf("See line %d of the file.", line),
                 fixed = TRUE, label = label)
    expect_match(refuse("x,PAT_1,2024-01-01,,,"), sprintf("See line %d of the file.", line),
                 fixed = TRUE, label = label)
    expect_match(refuse("3,PAT_1,2024-01-01"), sprintf("Line %d has 3 fields", line),
                 fixed = TRUE, label = label)
  }
})

test_that("read_validation_exceptions names the record where a quoted field spans lines", {
  # The lines do not tell then on which one a record begins.
  spanning <- "3,PAT_1,2024-01-01,,,\"reviewed\n\ntwice\""
  expect_match(refusal_of_lines(commented_header, spanning, "x,PAT_1,2024-01-01,,,"),
               "See record 2 of the file, not counting the header.", fixed = TRUE)
  expect_match(refusal_of_lines(commented_header, spanning, rep("x,PAT_1,2024-01-01,,,", 2L)),
               "The first is record 2 of the file, not counting the header.", fixed = TRUE)
  expect_match(
    refusal_of_lines(commented_header, spanning, "3,PAT_1,2024-01-01"),
    "Record 2, not counting the header, has 3 fields where the header has 6 columns.",
    fixed = TRUE)
})

test_that("read_validation_exceptions says nothing of the values of a list without its header", {
  # The first record stands in the header's place, and its empty fields would
  # have readr report the names it gives them, beside the values it keeps.
  path <- withr::local_tempfile(fileext = ".csv")
  writeBin(charToRaw("3,DEPT_1,PAT_7,2024-01-01,,\n3,DEPT_1,PAT_8,2024-01-01,,\n"), path)
  cnd <- NULL
  expect_no_message(expect_no_warning(
    cnd <- tryCatch(neoipcr::read_validation_exceptions(path), error = identity)))
  expect_s3_class(cnd, "neoipcr_invalid_exception_list")
  expect_match(conditionMessage(cnd), "Missing columns: RULE_ID,", fixed = TRUE)
  expect_no_match(conditionMessage(cnd), "PAT_|DEPT_")
})

test_that("read_validation_exceptions refuses a rule id no rule carries", {
  rows <- exception_rows()
  rows$RULE_ID[1] <- "99"
  expect_error(
    neoipcr::read_validation_exceptions(write_exception_csv(rows)),
    regexp = "RULE_ID",
    class = "neoipcr_invalid_exception_list")
  rows$RULE_ID[1] <- ""
  expect_error(
    neoipcr::read_validation_exceptions(write_exception_csv(rows)),
    regexp = "RULE_ID",
    class = "neoipcr_invalid_exception_list")
})

test_that("read_validation_exceptions refuses an event type outside the stage vocabulary", {
  rows <- exception_rows()
  rows$EVENT_TYPE[2] <- "XYZ"
  expect_error(
    neoipcr::read_validation_exceptions(write_exception_csv(rows)),
    regexp = "EVENT_TYPE",
    class = "neoipcr_invalid_exception_list")
})

test_that("read_validation_exceptions refuses an event record without its enrolment date", {
  rows <- exception_rows()
  rows$ENROLMENT_DATE[2] <- ""
  expect_error(
    neoipcr::read_validation_exceptions(write_exception_csv(rows)),
    regexp = "ENROLMENT_DATE",
    class = "neoipcr_invalid_exception_list")
})

# --- resolve_validation_exceptions() ---

# One patient (PAT_1) in department 1, enrolled 2024-01-01, with an admission
# event (key 1, 2024-01-01) and a sepsis event (key 2, 2024-01-06).
resolvable_ds <- function(n_departments = 1L, include_department = "full") {
  ds <- make_test_ds(
    patients    = make_test_patients(1),
    enrollments = make_test_enrollments(1,
      patient_keys = 1L,
      enrolledAt = as.Date("2024-01-01")),
    events = make_test_events(2,
      enrollment_keys = c(1L, 1L),
      patient_keys    = c(1L, 1L),
      event_type_keys = c("adm", "bsi"),
      occurredAt = as.Date(c("2024-01-01", "2024-01-06"))))
  ds$metadata$departments <- make_test_metadata_departments(
    n = n_departments, include_department = include_department)
  ds
}

# One record at each level: rule 3 on the enrolment, rule 12 on the sepsis
# event, rule 1 on a patient the dataset does not hold.
written_exceptions <- function(department_code = NULL) {
  ex <- tibble::tibble(
    RULE_ID           = c(3L, 12L, 1L),
    NEOIPC_PATIENT_ID = c("PAT_1", "PAT_1", "PAT_9"),
    ENROLMENT_DATE    = as.Date(c("2024-01-01", "2024-01-01", NA)),
    EVENT_TYPE        = c(NA, "bsi", NA),
    EVENT_DATE        = as.Date(c(NA, "2024-01-06", NA)))
  if (!is.null(department_code))
    ex$DEPARTMENT_CODE <- department_code
  ex
}

test_that("resolve_validation_exceptions maps records onto the dataset's keys", {
  keys <- neoipcr::resolve_validation_exceptions(resolvable_ds(), written_exceptions())
  expect_named(keys, c("rule_id", "patient_key", "enrollment_key", "event_key"))
  expect_equal(keys$rule_id, c(3L, 12L, 1L))
  # An enrolment-level record resolves the patient and enrolment only.
  expect_equal(keys$patient_key[1], 1L)
  expect_equal(keys$enrollment_key[1], 1L)
  expect_true(is.na(keys$event_key[1]))
  # An event-level record resolves the event by type and date.
  expect_equal(keys$event_key[2], 2L)
  # A record naming a patient the dataset does not hold resolves to nothing.
  expect_true(all(is.na(c(keys$patient_key[3], keys$enrollment_key[3], keys$event_key[3]))))
})

test_that("resolve_validation_exceptions resolves a record as a whole or not at all", {
  ds <- resolvable_ds()
  # The event named is not in the dataset: nothing resolves, not even the
  # patient and enrolment that are, so the record cannot exempt them.
  ex <- written_exceptions()[2, ] |> dplyr::mutate(EVENT_DATE = as.Date("2024-01-07"))
  keys <- neoipcr::resolve_validation_exceptions(ds, ex)
  expect_equal(nrow(keys), 1L)
  expect_true(all(is.na(c(keys$patient_key, keys$enrollment_key, keys$event_key))))
  # Likewise an enrolment date the patient was not enrolled on.
  ex <- written_exceptions()[1, ] |> dplyr::mutate(ENROLMENT_DATE = as.Date("2024-01-02"))
  keys <- neoipcr::resolve_validation_exceptions(ds, ex)
  expect_true(all(is.na(c(keys$patient_key, keys$enrollment_key))))
  # A patient-level record names the patient alone.
  ex <- written_exceptions()[3, ] |> dplyr::mutate(NEOIPC_PATIENT_ID = "PAT_1")
  keys <- neoipcr::resolve_validation_exceptions(ds, ex)
  expect_equal(keys$patient_key, 1L)
  expect_true(is.na(keys$enrollment_key))
})

test_that("resolve_validation_exceptions refuses a record written at another level than its rule", {
  ds <- resolvable_ds()
  refuse <- function(ex, pattern)
    expect_error(
      neoipcr::resolve_validation_exceptions(ds, ex),
      regexp = pattern,
      class = "neoipcr_invalid_exception_list")
  # Rule 1 concerns the patient alone.
  refuse(written_exceptions()[3, ] |> dplyr::mutate(ENROLMENT_DATE = as.Date("2024-01-01")),
         "ENROLMENT_DATE")
  # Rule 3 is recorded on the enrolment and shows its finding on the
  # admission form, so a record for it may name that form but no other.
  refuse(written_exceptions()[1, ] |>
           dplyr::mutate(EVENT_TYPE = "bsi", EVENT_DATE = as.Date("2024-01-06")),
         "concern")
  # Rule 25 compares enrolments alone and is recorded on no event.
  refuse(written_exceptions()[1, ] |>
           dplyr::mutate(RULE_ID = 25L, EVENT_TYPE = "adm", EVENT_DATE = as.Date("2024-01-01")),
         "EVENT_TYPE")
  # Rule 1 concerns the patient alone, whether the record names an
  # enrolment or an event.
  refuse(written_exceptions()[3, ] |>
           dplyr::mutate(EVENT_TYPE = "adm", EVENT_DATE = as.Date("2024-01-01")),
         "EVENT_TYPE")
  # Rule 12 is recorded on a sepsis event and needs one named.
  refuse(written_exceptions()[2, ] |>
           dplyr::mutate(EVENT_TYPE = NA_character_, EVENT_DATE = as.Date(NA)),
         "EVENT_TYPE")
  refuse(written_exceptions()[2, ] |> dplyr::mutate(EVENT_TYPE = "hap"), "12")
  # The message names the rules concerned.
  refuse(written_exceptions() |> dplyr::mutate(EVENT_TYPE = c("end", "bsi", NA),
                                              EVENT_DATE = as.Date(c("2024-01-01", "2024-01-06", NA))),
         "rule 3 does not concern")
  # Rules 1 and 56 both concern the patient alone, and one sentence names
  # them together.
  refuse(dplyr::bind_rows(written_exceptions()[3, ],
                          written_exceptions()[3, ] |> dplyr::mutate(RULE_ID = 56L)) |>
           dplyr::mutate(ENROLMENT_DATE = as.Date("2024-01-01")),
         "rules 1, 56 concern the patient alone: their records leave")
})

test_that("validation_exception_usage reports how each record for the departments held fared", {
  namespace <- readLines(system.file("NAMESPACE", package = "neoipcr"))
  expect_true("export(validation_exception_usage)" %in% namespace)
  ds <- resolvable_ds(n_departments = 2L)
  # The admission is dated a day after the enrolment, so rule 3 flags it.
  ds$events$occurredAt[1] <- as.Date("2024-01-02")
  ex <- dplyr::bind_rows(
    written_exceptions("DEPT_1"),
    written_exceptions("DEPT_3")[1, ])
  findings <- neoipcr::validate(ds, rules = c(1L, 3L, 12L), exceptions = ex)
  usage <- neoipcr::validation_exception_usage(ds, ex, findings)
  # The record for a department the dataset does not hold is left out.
  expect_equal(nrow(usage), 3L)
  expect_named(usage, c(names(ex), "matched", "n_exempted"))
  expect_equal(usage$RULE_ID, c(3L, 12L, 1L))
  # Rule 3's record exempts the enrolment; rule 12's matches a sepsis event
  # the rule does not flag; rule 1's names a patient the dataset lacks.
  expect_equal(usage$matched, c(TRUE, TRUE, FALSE))
  expect_equal(usage$n_exempted, c(1L, 0L, 0L))
})

test_that("validation_exception_usage keeps a single-department list whole", {
  ds <- resolvable_ds()
  ex <- written_exceptions()
  findings <- neoipcr::validate(ds, rules = c(1L, 3L, 12L), exceptions = ex)
  usage <- neoipcr::validation_exception_usage(ds, ex, findings)
  expect_equal(usage$RULE_ID, c(3L, 12L, 1L))
  expect_equal(usage$n_exempted, c(0L, 0L, 0L))
})

test_that("validation_exception_usage keeps the list's columns", {
  ds <- resolvable_ds()
  # The six-column shape of a single-department list, its department code
  # left empty throughout, and a column of the caller's own.
  ex <- written_exceptions(NA_character_) |> dplyr::mutate(NOTE = c("a", "b", "c"))
  usage <- neoipcr::validation_exception_usage(
    ds, ex, neoipcr::validate(ds, rules = c(1L, 3L, 12L), exceptions = ex))
  expect_named(usage, c(names(ex), "matched", "n_exempted"))
  expect_equal(usage$NOTE, c("a", "b", "c"))
})

test_that("validation_exception_usage counts the distinct records a record exempted", {
  # PAT_1's admission forms, each a day after its enrolment on 2024-01-01,
  # which rule 3 flags.
  late_admissions_ds <- function(enrollment_keys) {
    n <- length(enrollment_keys)
    ds <- make_test_ds(
      patients    = make_test_patients(1),
      enrollments = make_test_enrollments(max(enrollment_keys),
        patient_keys = rep(1L, max(enrollment_keys)),
        enrolledAt = rep(as.Date("2024-01-01"), max(enrollment_keys))),
      events = make_test_events(n,
        enrollment_keys = enrollment_keys,
        patient_keys    = rep(1L, n),
        event_type_keys = rep("adm", n),
        occurredAt = rep(as.Date("2024-01-02"), n)))
    ds$metadata$departments <- make_test_metadata_departments(n = 1)
    ds
  }
  # Two enrolments on one day: the record fits, and exempts, both.
  ds <- late_admissions_ds(c(1L, 2L))
  ex <- written_exceptions()[1, ]
  usage <- neoipcr::validation_exception_usage(
    ds, ex, neoipcr::validate(ds, rules = 3L, exceptions = ex))
  expect_equal(usage$n_exempted, 2L)
  # One enrolment with two admission forms that day: a record naming the form
  # fits both, and exempts the one enrolment the rule is recorded on.
  ds <- late_admissions_ds(c(1L, 1L))
  ex <- ex |> dplyr::mutate(EVENT_TYPE = "adm", EVENT_DATE = as.Date("2024-01-02"))
  usage <- neoipcr::validation_exception_usage(
    ds, ex, neoipcr::validate(ds, rules = 3L, exceptions = ex))
  expect_equal(usage$n_exempted, 1L)
})

test_that("validation_exception_usage counts nothing exempted for a rule the result did not run", {
  ds <- resolvable_ds()
  ds$events$occurredAt[1] <- as.Date("2024-01-02")
  ex <- written_exceptions()
  # Rules 12 and 1 were not selected: their records match or not all the
  # same, but exempted nothing for want of a run.
  usage <- neoipcr::validation_exception_usage(
    ds, ex, neoipcr::validate(ds, rules = 3L, exceptions = ex))
  expect_equal(usage$matched, c(TRUE, TRUE, FALSE))
  expect_equal(usage$n_exempted, c(1L, NA, NA))
  # Likewise a rule that could not run: rule 18 reads the patient days, which
  # this dataset lacks.
  ds$surveillanceEndData$patient_days <- NULL
  ex <- written_exceptions()[1, ] |> dplyr::mutate(RULE_ID = 18L)
  findings <- neoipcr::validate(ds, rules = c(3L, 18L), exceptions = ex)
  expect_identical(attr(findings, "rules_skipped"), 18L)
  expect_true(is.na(neoipcr::validation_exception_usage(ds, ex, findings)$n_exempted))
})

test_that("validation_exception_usage needs the department codes to leave out other departments' records", {
  # Under the pseudonymized department tier the dataset carries no codes, so
  # another department's records could not be told from its own.
  ds <- resolvable_ds(include_department = "pseudo")
  ex <- written_exceptions("DEPT_1")
  expect_error(
    neoipcr::validation_exception_usage(
      ds, ex, neoipcr::validate(ds, rules = 3L, exceptions = ex)),
    regexp = "include_department",
    class = "neoipcr_validation_needs_facts")
  # A single-department list without the column is kept whole.
  ex <- written_exceptions()
  usage <- neoipcr::validation_exception_usage(
    ds, ex, neoipcr::validate(ds, rules = 3L, exceptions = ex))
  expect_equal(nrow(usage), 3L)
})

test_that("validation_exception_usage refuses findings that are not a result of validate", {
  ds <- resolvable_ds()
  findings <- neoipcr::validate(ds, rules = 3L)
  attr(findings, "findings_exempted") <- NULL
  expect_error(
    neoipcr::validation_exception_usage(ds, written_exceptions(), findings),
    class = "neoipcr_invalid_validation_result")
})

test_that("resolve_validation_exceptions lets an enrolment-level record name its rule's form", {
  ds <- resolvable_ds()
  # Rule 3 shows its finding on the admission form: a record naming that
  # form resolves the event as well, and still carries the enrolment key
  # the rule reads.
  named <- written_exceptions()[1, ] |>
    dplyr::mutate(EVENT_TYPE = "ADM", EVENT_DATE = as.Date("2024-01-01"))
  keys <- neoipcr::resolve_validation_exceptions(ds, named)
  expect_equal(keys$enrollment_key, 1L)
  expect_equal(keys$event_key, 1L)
  # The record resolves as a whole: a form date the dataset does not hold
  # exempts nothing, not even the enrolment it names correctly.
  keys <- neoipcr::resolve_validation_exceptions(
    ds, named |> dplyr::mutate(EVENT_DATE = as.Date("2024-01-02")))
  expect_true(is.na(keys$enrollment_key))
  expect_true(is.na(keys$event_key))
})

test_that("resolve_validation_exceptions lets a rule 44 record name the surveillance-end form", {
  # Rule 44 shows its finding on the end form that is not completed, so a
  # record may name that form and resolves its event; one naming the
  # admission form instead is refused.
  ds <- resolvable_ds()
  ds$events <- make_test_events(3,
    enrollment_keys = c(1L, 1L, 1L),
    patient_keys    = c(1L, 1L, 1L),
    event_type_keys = c("adm", "bsi", "end"),
    occurredAt = as.Date(c("2024-01-01", "2024-01-06", "2024-01-20")))
  named <- written_exceptions()[1, ] |>
    dplyr::mutate(RULE_ID = 44L, EVENT_TYPE = "END", EVENT_DATE = as.Date("2024-01-20"))
  keys <- neoipcr::resolve_validation_exceptions(ds, named)
  expect_equal(keys$rule_id, 44L)
  expect_equal(keys$enrollment_key, 1L)
  expect_equal(keys$event_key, 3L)
  keys <- neoipcr::resolve_validation_exceptions(
    ds, named |> dplyr::mutate(EVENT_TYPE = NA_character_, EVENT_DATE = as.Date(NA)))
  expect_equal(keys$enrollment_key, 1L)
  expect_true(is.na(keys$event_key))
  expect_error(
    neoipcr::resolve_validation_exceptions(
      ds, named |> dplyr::mutate(EVENT_TYPE = "ADM", EVENT_DATE = as.Date("2024-01-01"))),
    regexp = "concern",
    class = "neoipcr_invalid_exception_list")
})

test_that("resolve_validation_exceptions resolves a record to every dataset record it fits", {
  # Two sepsis events of one enrolment on one day: a record naming that day
  # names both, since nothing a list can say tells them apart.
  ds <- make_test_ds(
    patients    = make_test_patients(1),
    enrollments = make_test_enrollments(1,
      patient_keys = 1L,
      enrolledAt = as.Date("2024-01-01")),
    events = make_test_events(3,
      enrollment_keys = c(1L, 1L, 1L),
      patient_keys    = c(1L, 1L, 1L),
      event_type_keys = c("adm", "bsi", "bsi"),
      occurredAt = as.Date(c("2024-01-01", "2024-01-06", "2024-01-06"))))
  ds$metadata$departments <- make_test_metadata_departments(n = 1)
  keys <- neoipcr::resolve_validation_exceptions(ds, written_exceptions()[2, ])
  expect_equal(nrow(keys), 2L)
  expect_setequal(keys$event_key, c(2L, 3L))
  expect_equal(keys$rule_id, c(12L, 12L))
})

test_that("resolve_validation_exceptions ignores columns beyond the record's", {
  # A stray column named like a key must not derail the joins.
  ex <- written_exceptions() |> dplyr::mutate(enrollment_key = 7L, note = "x")
  keys <- neoipcr::resolve_validation_exceptions(resolvable_ds(), ex)
  expect_named(keys, c("rule_id", "patient_key", "enrollment_key", "event_key"))
  expect_equal(keys$enrollment_key[1], 1L)
  # A rule id given as a double comes back as the integer the rules compare.
  keys <- neoipcr::resolve_validation_exceptions(
    resolvable_ds(), written_exceptions() |> dplyr::mutate(RULE_ID = c(3, 12, 1)))
  expect_type(keys$rule_id, "integer")
})

test_that("resolve_validation_exceptions matches the event type in any case", {
  ex <- written_exceptions()
  ex$EVENT_TYPE[2] <- "BSI"
  keys <- neoipcr::resolve_validation_exceptions(resolvable_ds(), ex)
  expect_equal(keys$event_key[2], 2L)
})

test_that("resolve_validation_exceptions joins on the department code with more than one department", {
  ds <- resolvable_ds(n_departments = 2L)
  cnd <- expect_error(
    neoipcr::resolve_validation_exceptions(ds, written_exceptions()),
    regexp = "DEPARTMENT_CODE",
    class = "neoipcr_invalid_exception_list")
  # The refusal names the function called, not the helper that checks.
  expect_identical(rlang::call_name(cnd$call), "resolve_validation_exceptions")
  keys <- neoipcr::resolve_validation_exceptions(ds, written_exceptions("DEPT_1"))
  expect_named(keys, c("rule_id", "department_key", "patient_key", "enrollment_key", "event_key"))
  expect_equal(keys$event_key[2], 2L)
  # A record for the other department names none of this department's records.
  keys <- neoipcr::resolve_validation_exceptions(ds, written_exceptions("DEPT_2"))
  expect_true(all(is.na(keys$patient_key)))
  # A record for a department that was not imported is kept, resolving to
  # nothing, so the list still comes back one row per record.
  keys <- neoipcr::resolve_validation_exceptions(
    ds, written_exceptions(c("DEPT_1", "DEPT_9", "DEPT_1")))
  expect_equal(keys$rule_id, c(3L, 12L, 1L))
  expect_equal(keys$patient_key[1], 1L)
  expect_true(is.na(keys$department_key[2]))
  expect_true(all(is.na(c(keys$patient_key[2], keys$enrollment_key[2], keys$event_key[2]))))
  # A record whose department matched but whose patient did not is `NA`
  # throughout, the department key included.
  expect_true(is.na(keys$department_key[3]))
})

test_that("resolve_validation_exceptions matches by department code whenever the dataset carries the codes", {
  # One department under the full tier: a list written for another
  # department exempts nothing here, even where the patient ids coincide.
  keys <- neoipcr::resolve_validation_exceptions(resolvable_ds(), written_exceptions("DEPT_2"))
  expect_true(all(is.na(keys$patient_key)))
  keys <- neoipcr::resolve_validation_exceptions(resolvable_ds(), written_exceptions("DEPT_1"))
  expect_equal(keys$patient_key[1], 1L)
  # Under the pseudo tier there are no codes to match against, so the
  # column is ignored and the patient id decides.
  keys <- neoipcr::resolve_validation_exceptions(
    resolvable_ds(include_department = "pseudo"), written_exceptions("DEPT_2"))
  expect_false("department_key" %in% names(keys))
  expect_equal(keys$patient_key[1], 1L)
})

test_that("resolve_validation_exceptions needs the department codes for several departments", {
  ds <- resolvable_ds(n_departments = 2L, include_department = "pseudo")
  expect_error(
    neoipcr::resolve_validation_exceptions(ds, written_exceptions("DEPT_1")),
    class = "neoipcr_validation_needs_facts")
  # A department column left empty throughout counts as absent, so with
  # several departments the list is refused for want of the codes.
  expect_error(
    neoipcr::resolve_validation_exceptions(
      resolvable_ds(n_departments = 2L), written_exceptions(NA_character_)),
    regexp = "DEPARTMENT_CODE",
    class = "neoipcr_invalid_exception_list")
  # With one department it resolves like a list without the column.
  keys <- neoipcr::resolve_validation_exceptions(resolvable_ds(), written_exceptions(NA_character_))
  expect_false("department_key" %in% names(keys))
  expect_equal(keys$patient_key[1], 1L)
})

test_that("resolve_validation_exceptions needs a department tier", {
  # Without departments the count is unknown, so the list is refused as the
  # import refuses it, rather than misread as several departments.
  ds <- resolvable_ds(include_department = "no")
  expect_error(
    neoipcr::resolve_validation_exceptions(ds, written_exceptions()),
    regexp = "include_department",
    class = "neoipcr_validation_needs_facts")
  ds$metadata$departments <- NULL
  expect_error(
    neoipcr::resolve_validation_exceptions(ds, written_exceptions()),
    class = "neoipcr_validation_needs_facts")
})

test_that("resolve_validation_exceptions needs the patient ids", {
  # The full patient tier alone does not carry them; the hint names what does.
  ds <- resolvable_ds()
  ds$patients$patient_id <- NULL
  expect_error(
    neoipcr::resolve_validation_exceptions(ds, written_exceptions()),
    regexp = "patient_columns",
    class = "neoipcr_validation_needs_facts")
})

test_that("resolve_validation_exceptions refuses blank identifiers in a list built in code", {
  # readr turns an empty field into `NA`; a data frame can carry the empty
  # string or whitespace instead, which would match nothing in silence.
  for (blank in c("", "  ")) {
    expect_error(
      neoipcr::resolve_validation_exceptions(
        resolvable_ds(),
        written_exceptions() |> dplyr::mutate(NEOIPC_PATIENT_ID = c("PAT_1", blank, "PAT_9"))),
      regexp = "NEOIPC_PATIENT_ID",
      class = "neoipcr_invalid_exception_list")
    expect_error(
      neoipcr::resolve_validation_exceptions(
        resolvable_ds(), written_exceptions(c("DEPT_1", blank, "DEPT_1"))),
      regexp = "DEPARTMENT_CODE",
      class = "neoipcr_invalid_exception_list")
  }
})

test_that("resolve_validation_exceptions needs the tiers and the id it joins on", {
  # The joins read the enrollments' patient link and the events' type, which
  # the "no" tier leaves out, and the patients' id. The pseudonymized tiers
  # carry those links and are accepted; only the tier that drops a column the
  # list joins on is refused by name. The patient tier is asserted as an
  # option, not inferred from a column that happens to be present.
  ds <- resolvable_ds()
  ds$metadata$dataset_options$include_patient <- "no"
  expect_error(
    neoipcr::resolve_validation_exceptions(ds, written_exceptions()),
    regexp = "include_patient")
  ds <- resolvable_ds()
  ds$metadata$dataset_options$include_enrollment <- "no"
  expect_error(
    neoipcr::resolve_validation_exceptions(ds, written_exceptions()),
    regexp = "include_enrollment")
  ds <- resolvable_ds()
  ds$metadata$dataset_options$include_event <- "no"
  expect_error(
    neoipcr::resolve_validation_exceptions(ds, written_exceptions()),
    regexp = "include_event")
  # The pseudonymized tiers are accepted: the resolver runs on the links they
  # carry, on the state the import resolves an exception list in.
  ds <- resolvable_ds()
  ds$metadata$dataset_options$include_patient    <- "pseudo"
  ds$metadata$dataset_options$include_enrollment <- "pseudo"
  ds$metadata$dataset_options$include_event      <- "pseudo"
  expect_no_error(
    neoipcr::resolve_validation_exceptions(ds, written_exceptions()))
  # A returned pseudonymized dataset carries no id to match on, so the
  # resolver refuses it by that name rather than by tier: the caller passes
  # the list to the import, which resolves it while the id is still in hand.
  ds <- resolvable_ds()
  ds$metadata$dataset_options$include_patient <- "pseudo"
  ds$patients$patient_id <- NULL
  expect_error(
    neoipcr::resolve_validation_exceptions(ds, written_exceptions()),
    class = "neoipcr_validation_needs_facts")
})

test_that("resolve_validation_exceptions checks the list's shape", {
  expect_error(
    neoipcr::resolve_validation_exceptions(
      resolvable_ds(), written_exceptions() |> dplyr::select(!"EVENT_DATE")),
    class = "neoipcr_invalid_exception_list")
  # A rule id that names no rule, or is not a whole number, is refused as
  # `validate(rules =)` refuses it, rather than exempting nothing in silence.
  # The refusal names the record, not the number, which can be a patient's id.
  refusal <- conditionMessage(expect_error(
    neoipcr::resolve_validation_exceptions(
      resolvable_ds(), written_exceptions() |> dplyr::mutate(RULE_ID = c(3L, 4711L, 4712L))),
    class = "neoipcr_invalid_exception_list"))
  expect_match(refusal, "`RULE_ID` names a rule that does not exist, first on record 2", fixed = TRUE)
  expect_no_match(refusal, "471")
  expect_error(
    neoipcr::resolve_validation_exceptions(
      resolvable_ds(), written_exceptions() |> dplyr::mutate(RULE_ID = c(3, 1.5, 1))),
    class = "neoipcr_invalid_exception_list")
})
