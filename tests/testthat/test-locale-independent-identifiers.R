# Tests for identifier folding under letter-case settings: the fold helpers of
# R/types-check.R (`.fold_identifier_lower()`, `.fold_identifier_upper()`) and
# their call sites in the import, the calculations, the exception list, and the
# query trace.
#
# Under a Turkish setting (`LC_CTYPE` `tr_TR.UTF-8`) R's `tolower()` maps "I"
# to the dotless "ı" and `toupper()` maps "i" to "İ", so every match, filter,
# and join that folds a DHIS2 code or identifier through those functions fails
# there without a word. These tests drive the package under that setting and
# guard `R/` against new such calls.
#
# Where the setting cannot be created — Windows, or a machine without the
# locale — the tests skip with a reason. A job that provides the setting
# declares it required through the environment variable
# NEOIPC_TURKISH_REQUIRED, and there a missing locale is a failure, never a
# pass by skipping. The file is listed first under Config/testthat/start-first
# in DESCRIPTION, which gives its session a worker of its own before the
# parallel pool: the tests here change the letter-case rules of their session.

# Whether this machine can run under tr_TR.UTF-8 in the sense that matters:
# R takes the setting AND its case rules follow it. Windows answers the probe
# `Sys.setlocale` with the name yet keeps the ASCII case rules, so the fold
# itself is what decides; observed on R 4.6.2, where `tolower("I")` stays "i".
can_run_turkish <- function() {
  before <- Sys.getlocale("LC_CTYPE")
  set <- Sys.setlocale("LC_CTYPE", "tr_TR.UTF-8")
  folds <- identical(tolower("I"), "\u0131")
  Sys.setlocale("LC_CTYPE", before)
  nzchar(set) && folds
}

expect_turkish_available <- function() {
  if (can_run_turkish())
    return(invisible(TRUE))
  if (Sys.getenv("NEOIPC_TURKISH_REQUIRED") == "true")
    rlang::abort(c(
      paste("The setting tr_TR.UTF-8 is required by NEOIPC_TURKISH_REQUIRED,",
            "but it is not settable here, or settable without its case rules."),
      i = paste("The job running these tests must generate the locale with",
                "`locale-gen`: tests under a setting that does not fold would",
                "prove nothing.")),
      .internal = TRUE)
  skip("the setting tr_TR.UTF-8 does not carry its case rules on this machine")
}

turkish <- list(LC_CTYPE = "tr_TR.UTF-8")
# The baselines are set explicitly, not inherited: the CI job starts the
# session under the Turkish setting itself, and a baseline that merely skipped
# the withr block would compare Turkish against Turkish.
plain <- list(LC_CTYPE = "C")

# The fold functions answer the ASCII letters under both settings. As their
# premise, the base functions break under the Turkish one.
test_that("the fold functions answer the ASCII letters under any setting", {
  expect_equal(neoipcr:::.fold_identifier_lower("I"), "i")
  expect_equal(neoipcr:::.fold_identifier_upper("i"), "I")
  expect_equal(
    neoipcr:::.fold_identifier_lower("NEOIPC_PATIENT_ID"),
    "neoipc_patient_id")
  expect_equal(
    neoipcr:::.fold_identifier_upper("neoipc_patient_id"),
    "NEOIPC_PATIENT_ID")

  expect_turkish_available()
  withr::with_locale(turkish, {
    expect_equal(neoipcr:::.fold_identifier_lower("I"), "i")
    expect_equal(neoipcr:::.fold_identifier_upper("i"), "I")
    expect_equal(
      neoipcr:::.fold_identifier_lower("NEOIPC_PATIENT_ID"),
      "neoipc_patient_id")
    # The premise of the whole file, asserted where it can fail: under this
    # setting the base functions are what breaks.
    expect_equal(tolower("I"), "\u0131")
    expect_equal(toupper("i"), "\u0130")
  })
})

# A mocked import of the tier network — a patient's attributes and one event of
# each form — under the Turkish setting. Folded with the base functions, the
# tracked-entity filter `normalized_code %in% allowed_codes` removes every
# attribute without a word, and the form items stop matching their folded stems.
test_that("the import reads attributes and form items under the Turkish setting", {
  expect_turkish_available()
  fixtures <- tier_fixtures()
  opts <- tier_opts("full")
  ds_c <- withr::with_locale(plain, import_tier(opts, fixtures))

  withr::with_locale(turkish, {
    ds <- import_tier(opts, fixtures)

    expect_identical(names(ds$patients), names(ds_c$patients))
    expect_gt(nrow(ds$patients), 0L)
    # The patient's attributes arrive: the identifier and the two the
    # eligibility reads are folded by the extraction that must not follow the
    # setting.
    expect_false(all(is.na(ds$patients$patient_id)))
    expect_true(all(grepl("^PAT_", stats::na.omit(ds$patients$patient_id))))
    expect_false(all(is.na(ds$patients$birth_weight)))

    # One event of each form arrived, and its data kept the items the folded
    # codes name: the admission form's type, and a sepsis form's slot.
    expect_setequal(unique(ds$events$event_type_key),
                    c("adm", "pro", "bsi", "nec", "ssi", "hap", "end"))
    expect_gt(nrow(ds$admissionData), 0L)
    expect_false(all(is.na(ds$admissionData$type)))
    expect_identical(dim(ds$admissionData), dim(ds_c$admissionData))
    expect_gt(nrow(ds$infectiousAgentFindings), 0L)
    expect_false(all(is.na(ds$infectiousAgentFindings$pathogen_key)))
    expect_identical(dim(ds$infectiousAgentFindings),
                     dim(ds_c$infectiousAgentFindings))
  })
})

# The infectious-agent detection-rate table counts its slots through the
# pattern `sprintf("^NEOIPC_%s_...", .fold_identifier_upper(type))` in
# `calc-rates.R`. Folded with the base `toupper()`, the pattern carries "İ",
# matches nothing, the counts answer `Inf`, and the Total row's upper limit
# moves with them.
test_that("the detection-rate slot counts stand under the Turkish setting", {
  expect_turkish_available()
  opts <- tier_opts("full")
  ds_c <- withr::with_locale(plain, import_tier(opts))
  tbl_c <- withr::with_locale(plain, get_infectious_agent_detection_rate_per_agent_table(
    ds_c, include_quartiles = FALSE, use_cache = FALSE))
  total_c <- tbl_c[tbl_c$level == 0L, ]
  slots_c <- withr::with_locale(plain, neoipcr:::.infectious_agent_slot_counts(ds_c))
  # The premise: the C setting's slot counts are finite and its Total row
  # carries a number as upper limit, so an `Inf` or an `NA` under the setting
  # below can only come from the fold and cannot pass as equal.
  expect_false(any(is.infinite(slots_c)))
  expect_false(is.na(total_c$ci_upper))

  withr::with_locale(turkish, {
    ds_tr <- import_tier(opts)
    expect_equal(neoipcr:::.infectious_agent_slot_counts(ds_tr), slots_c)
    tbl_tr <- get_infectious_agent_detection_rate_per_agent_table(
      ds_tr, include_quartiles = FALSE, use_cache = FALSE)
    total_tr <- tbl_tr[tbl_tr$level == 0L, ]
    expect_equal(total_tr$ci_upper, total_c$ci_upper)
  })
})

# An exception list naming event types in capitals, read under the Turkish
# setting. Folded with the base `tolower()`, "BSI" leaves the vocabulary and
# the reader refuses the list over its event types.
test_that("the exception list reads its event types under the Turkish setting", {
  expect_turkish_available()
  rows <- tibble::tibble(
    RULE_ID           = c("3", "12"),
    DEPARTMENT_CODE   = c("DEPT_1", "DEPT_1"),
    NEOIPC_PATIENT_ID = c("PAT_1", "PAT_1"),
    ENROLMENT_DATE    = c("2024-01-01", "2024-01-01"),
    EVENT_TYPE        = c("", "BSI"),
    EVENT_DATE        = c("", "2024-01-06"))
  path <- withr::local_tempfile(fileext = ".csv")
  readr::write_csv(rows, path, na = "")
  # The premise on this very list: it reads in the C locale.
  expect_equal(suppressWarnings(withr::with_locale(
    plain, neoipcr::read_validation_exceptions(path)))$EVENT_TYPE[2], "BSI")

  withr::with_locale(turkish, {
    expect_no_error(neoipcr::read_validation_exceptions(path))
    # A type outside the vocabulary is still refused under the setting: the
    # repair folds, it does not widen what the reader accepts.
    bad <- withr::local_tempfile(fileext = ".csv")
    readr::write_csv(rows |> dplyr::mutate(EVENT_TYPE = c("", "NOSUCHTYPE")),
                     bad, na = "")
    expect_error(
      neoipcr::read_validation_exceptions(bad),
      class = "neoipcr_invalid_exception_list")
  })
})

# `token_refusal()` learns why the server refuses a token from the
# `ApiToken` challenge in the `WWW-Authenticate` header of the 401 answer,
# which it reads through a fold. Under the Turkish setting the mixed-case
# "ApiToken" folds to "apitoken" either way, so the recognition stands here
# by that property; an all-upper-case "API" does fold to "apı", which is what
# the fold helper guards. The test holds the invariant.
test_that("the ApiToken challenge is recognized under the Turkish setting", {
  expect_turkish_available()
  refusal_response <- function(req) {
    httr2::response(
      status_code = 401L,
      url = "https://dhis2.example.org/api/me?fields=id",
      headers = list("WWW-Authenticate" = "ApiToken realm=\"Dhis2\""),
      body = charToRaw(""))
  }
  ask <- function() {
    httr2::with_mocked_responses(
      refusal_response,
      neoipcr:::token_refusal("https://dhis2.example.org/api", "d2pat_alpha"))
  }
  # The premise on this mock: the C setting reads the refusal.
  verdict_c <- withr::with_locale(plain, ask())
  expect_true(is.list(verdict_c))

  withr::with_locale(turkish, {
    expect_identical(ask(), verdict_c)
  })
})

# The neoipcr-namespace log lines `expr` emits, with its threshold lowered to
# TRACE for the duration and restored after. test-log.R defines its own copy;
# each test file runs in a session of its own, so a definition there is not
# visible here.
with_trace_lines <- function(expr) {
  prev_threshold <- logger::log_threshold(namespace = "neoipcr")
  on.exit(
    logger::log_threshold(prev_threshold, namespace = "neoipcr"),
    add = TRUE)
  logger::log_threshold(logger::TRACE, namespace = "neoipcr")
  utils::capture.output(invisible(force(expr)), type = "message")
}

# The DHIS2 query trace keeps the enrolment ids out of what it logs, by a
# pattern with `ignore.case = TRUE` and by the ids removed with fixed
# matching. The letters of that pattern carry no "i", so no setting's case
# rules change the scrub; the test holds the invariant that the trace keeps
# its behaviour under the Turkish setting.
test_that("the query trace keeps enrolment ids out under the Turkish setting", {
  expect_turkish_available()
  withr::with_locale(turkish, {
    url <- paste0("https://dhis2.example.org/api/tracker/events?",
                  "enrollments=ENR_S01&ENROLLMENTS%3DTE_7")
    scrubbed <- neoipcr:::.without_url_enrolments(url, url)
    expect_no_match(scrubbed, "ENR_S01", fixed = TRUE)
    expect_no_match(scrubbed, "TE_7", fixed = TRUE)

    m <- new_dhis2_mock(tier_fixtures())
    lines <- with_trace_lines(
      httr2::with_mocked_responses(
        m$mock, import_dhis2(
          dhis2_connection_options(
            session_id = "test", hostname = "dhis2.example.org"),
          tier_opts("full", department_filter = "DEPT_02"))))
    expect_true(any(grepl("enrollments=ENR_", m$urls(), fixed = TRUE)))
    expect_no_match(lines, "\\b(ENR|TE|EVT|PAT)_")
  })
})

# The guard reads the sources only where they actually stand: the coverage run
# executes the tests from inside the installed package, whose folder named R
# holds the lazy-load database and no .R file, and a loop over it checks
# nothing. A folder counts as the sources where it holds at least one .R file,
# which the installed database folder never does and the sources always do.
.locate_r_sources <- function(from) {
  for (up in list("..", file.path("..", ".."), file.path("..", "..", ".."))) {
    cand <- normalizePath(file.path(from, up, "R"), mustWork = FALSE)
    if (length(list.files(cand, pattern = "[.]R$")) > 0L) return(cand)
  }
  NULL
}

test_that("the guard accepts as sources only a folder that holds .R files", {
  root <- withr::local_tempdir()
  installed <- file.path(root, "installed", "testthat")
  dir.create(installed, recursive = TRUE)
  db <- file.path(root, "installed", "R")
  dir.create(db)
  for (name in c("neoipcr", "neoipcr.rdb", "neoipcr.rdx", "sysdata.rdb", "sysdata.rdx"))
    writeLines("lazy-load database", file.path(db, name))
  expect_null(.locate_r_sources(installed))
  source <- file.path(root, "source", "testthat")
  dir.create(source, recursive = TRUE)
  dir.create(file.path(root, "source", "R"))
  file.create(file.path(file.path(root, "source", "R"), "other.R"))
  expect_equal(.locate_r_sources(source),
               normalizePath(file.path(root, "source", "R"), mustWork = FALSE))
})

# The guard: R/ hands none of the base functions whose case rules follow the
# session's setting to any caller, written value or not — neither the call
# `tolower(x)` nor the name passed as an argument, `vapply(x, tolower, ...)`,
# because the harm rides on the function, not on the brackets. It carries the
# pattern option `ignore.case` on no line with any written value but FALSE,
# and no pattern the regex engine folds case for through an inline `(?i)`.
# It reads the sources through R's own parser, never a regex over their text.
# The fold helpers build their tables with `chartr()`, and the ontology file
# folds its one flag the same way within itself, so no place in R/ has a
# reason to hand over these four names.
# `stringr::str_to_lower()` and `str_to_upper()` are deliberately absent from
# the list: their `locale` argument decides the case rules and defaults to
# "en", not the session's setting.
# What the scan cannot see, three things: 1, an argument given by its place
# rather than by name, at a call or in a body that forwards what its formal
# default holds (`grepl("bsi", x, TRUE)`); 2, a function or a value assembled
# at run time (`get("tolower")`); and 3, an inline fold written with a string
# escape (`"(?\\x69)"`), whose parse row holds the escape, not the `(?i)` the
# engine will read. The scan keeps the shapes it can read in the parse honest;
# the three stay a reader's judgment.
.scan_locale_case_calls <- function(r_dir, reviewed_option = "log.R") {
  case_ops <- c("tolower", "toupper", "casefold", "toTitleCase")
  flagged <- character()
  reviewed <- character()
  for (file in sort(list.files(r_dir, pattern = "[.]R$", full.names = TRUE))) {
    name <- basename(file)
    pd <- utils::getParseData(parse(file, keep.source = TRUE))
    if (nrow(pd) == 0L) next

    # The four names as symbols: called with brackets (SYMBOL_FUNCTION_CALL,
    # bare or through `::`), and handed over as plain values (SYMBOL), which
    # is what `vapply(x, tolower, ...)` and `dplyr::across("code", tolower)`
    # look like in the parse. Only a member selected by `$` stands out:
    # `x$tolower` names a column, not the base function. The parser gives
    # such a symbol no parent of its own — under the enclosing expr, whose
    # direct children are the selected expression, the '$' token, and the
    # symbol, only a symbol that follows a '$' token among them, by line and
    # column, is the member; the selection can also break the line, `x$` at
    # one line and the member at the next. A name after `@` needs no rule:
    # the parser reads it as a SLOT token, never a SYMBOL, so it is not in
    # what this filter selects. A symbol the fold does reach never sits at
    # the member's place: in the chain `tolower(x)$y`, the fold's `tolower`
    # stands under the call's expr, one level below the '$'.
    named <- pd[(pd$token == "SYMBOL_FUNCTION_CALL" | pd$token == "SYMBOL") &
                  pd$text %in% case_ops, ]
    for (i in seq_len(nrow(named))) {
      kids <- pd[pd$parent == named$parent[i], ]
      before <- (kids$line1 < named$line1[i]) |
        (kids$line1 == named$line1[i] & kids$col1 < named$col1[i])
      if (any(kids$token == "'$'" & before))
        next
      flagged <- c(flagged, sprintf("%s:%d: %s", name, named$line1[i],
                                    named$text[i]))
    }

    # The option `ignore.case` written as a literal argument: under the
    # SYMBOL_SUB `ignore.case` stand an EQ_SUB `'='` and then the expression
    # holding the value. Only the single literal FALSE passes: TRUE, T, F, a
    # quoted word, or a computed value all decide the fold somewhere the
    # reader cannot see, and each is refused.
    sub <- pd[pd$token == "SYMBOL_SUB" & pd$text == "ignore.case", ]
    for (i in seq_len(nrow(sub))) {
      kids <- pd[pd$parent == sub$parent[i], ]
      at <- which(kids$id == sub$id[i])
      if (length(at) != 1L || at + 2L > nrow(kids)) next
      if (kids$token[at + 1L] != "EQ_SUB" || kids$token[at + 2L] != "expr")
        next
      value <- pd[pd$parent == kids$id[at + 2L], ]
      is_false <- nrow(value) == 1L && value$token == "NUM_CONST" &&
        value$text == "FALSE"
      if (is_false) next
      written <- if (nrow(value) == 1L) value$text else "<computed>"
      hit <- sprintf("%s:%d: ignore.case = %s", name, sub$line1[i], written)
      if (name == reviewed_option && nrow(value) == 1L &&
          value$token == "NUM_CONST" && value$text == "TRUE")
        reviewed <- c(reviewed, hit)
      else
        flagged <- c(flagged, hit)
    }

    # The same option as a formal default, `f <- function(ignore.case = TRUE)`:
    # the parser reads a formal through SYMBOL_FORMALS and EQ_FORMALS, and a
    # default set here is handed to every match the body runs, so the rule is
    # the option's, with FALSE alone accepted.
    formal <- pd[pd$token == "SYMBOL_FORMALS" & pd$text == "ignore.case", ]
    for (i in seq_len(nrow(formal))) {
      kids <- pd[pd$parent == formal$parent[i], ]
      at <- which(kids$id == formal$id[i])
      if (length(at) != 1L || at + 2L > nrow(kids)) next
      if (kids$token[at + 1L] != "EQ_FORMALS" ||
          kids$token[at + 2L] != "expr")
        next
      value <- pd[pd$parent == kids$id[at + 2L], ]
      if (nrow(value) == 1L && value$token == "NUM_CONST" &&
          value$text == "FALSE")
        next
      written <- if (nrow(value) == 1L) value$text else "<computed>"
      flagged <- c(flagged, sprintf("%s:%d: ignore.case = %s (formal default)",
                                    name, formal$line1[i], written))
    }

    # An inline `(?i)` in a string literal makes the engine fold the case of
    # the pattern at match time, wherever the pattern comes from.
    str <- pd[pd$token == "STR_CONST" &
                grepl("(?i)", pd$text, fixed = TRUE), ]
    for (i in seq_len(nrow(str)))
      flagged <- c(flagged, sprintf("%s:%d: (?i) in a pattern", name,
                                    str$line1[i]))
  }
  list(flagged = flagged, reviewed = reviewed)
}

# The shapes above are what the scan of R/ must catch before R/ gains one; the
# fixtures hand them to the scan as files, exactly as the sources carry them.
# Each fixture stands in a named folder of the test's own temporary directory,
# so no fixture sees another's lines; the folder is written where the test
# body runs, not from a helper, because a withr local made in a helper is
# cleaned up when the helper returns.
test_that("the scan catches a case operation named as a value, an unwritten option, and an inline (?i)", {
  root <- withr::local_tempdir()
  fixture <- function(name, lines) {
    d <- file.path(root, name)
    dir.create(d)
    # LF pinned, as everywhere in this repository: R's text connection would
    # write CRLF on Windows.
    writeLines(lines, file.path(d, "fixture.R"), sep = "\n", useBytes = TRUE)
    d
  }

  bare <- c("vapply(x, tolower, character(1))",
            "dplyr::across(\"code\", tolower)",
            "dplyr::rename_with(x, base::tolower)",
            "vapply(x, toupper, character(1))",
            "purrr::map(x, casefold)",
            "tools::toTitleCase")
  out <- .scan_locale_case_calls(fixture("empty", character()))
  expect_length(out$flagged, 0L)
  for (i in seq_along(bare)) {
    hit <- .scan_locale_case_calls(fixture(sprintf("bare%02d", i), bare[i]))
    expect_equal(length(hit$flagged), 1L, info = bare[i])
    expect_match(hit$flagged[1], "(tolower|toupper|casefold|toTitleCase)$",
                 info = bare[i])
  }

  # An option carried without being written and a pattern folded inline:
  # `ignore.case = T` sets the same case-insensitive match as TRUE through R's
  # abbreviation of TRUE; `(?i)` hands it to the regex engine itself.
  expect_length(.scan_locale_case_calls(fixture("option", c(
    "grepl(\"bsi\", x, ignore.case = T)",
    "dplyr::select(x, !tidyselect::contains(\"At\", ignore.case = T))")))$flagged, 2L)
  expect_length(.scan_locale_case_calls(fixture(
    "inline", "grepl(\"(?i)bsi\", x, perl = TRUE)"))$flagged, 1L)

  # Only the single literal FALSE passes the option rule, as the reviewed
  # sources carry it at R/dhis2-trackedEntities.R.
  expect_length(.scan_locale_case_calls(fixture(
    "false", "tidyselect::contains(\"At\", ignore.case = FALSE)"))$flagged, 0L)

  # The blind spot the header names: an `ignore.case` given by its place is no
  # `ignore.case` in the parse, and no scan of a static parse could read it as
  # one. This asserts the limit so that it stays a known one, not a surprise.
  expect_length(.scan_locale_case_calls(fixture(
    "positional", "grepl(\"bsi\", x, TRUE)"))$flagged, 0L)

  # A selection by `$` names a member, not the base function; a name after
  # `@` parses as a SLOT and is out of the filter's reach by itself. The
  # selection may break the line, so the member's place is read by line and
  # column, not by column alone.
  expect_length(.scan_locale_case_calls(fixture("member", c(
    "x$tolower",
    "environmentToFrame(e)$tolower",
    "methods::slot(obj, \"tolower\")")))$flagged, 0L)
  expect_length(.scan_locale_case_calls(fixture("member_break", c(
    "x$", "tolower")))$flagged, 0L)

  # The option as a formal default decides the fold for every match the body
  # runs, so the rule is the option's: FALSE alone passes.
  expect_length(.scan_locale_case_calls(fixture(
    "formal", "f <- function(ignore.case = TRUE) NULL"))$flagged, 1L)
  expect_length(.scan_locale_case_calls(fixture(
    "formal_false", "f <- function(ignore.case = FALSE) NULL"))$flagged, 0L)

  # A name assigned at package scope shadows the base function for every
  # later hand-over and call in the package, so it counts as a hand-over of
  # the name even though nothing calls it.
  expect_length(.scan_locale_case_calls(fixture(
    "rebind", "tolower <- 42"))$flagged, 1L)

  # Clean sources — the fold's own shape — hand over nothing.
  expect_length(.scan_locale_case_calls(fixture("clean", c(
    ".fold <- function(x) chartr(\"A-Z\", \"a-z\", x)",
    "grepl(\"bsi\", x)")))$flagged, 0L)
})

test_that("R/ hands no locale-dependent case operation to any caller", {
  r_dir <- .locate_r_sources(normalizePath(getwd()))
  if (is.null(r_dir))
    skip("no folder of .R sources stands beside the test directory")

  # The enrolment-id sweep in R/log.R is the single reviewed exception to the
  # option rule: its pattern holds no letter i, so no setting's case rules can
  # unmatch it, and the Turkish-setting test above drives it.
  out <- .scan_locale_case_calls(r_dir, "log.R")

  # The reviewed exception must actually be there, exactly once, as the parser
  # reads it: if the line changes its spelling or goes, the exception must not
  # linger as a silent licence, and a second site must not join it unnoticed.
  expect_length(out$reviewed, 1L)

  expect_equal(out$flagged, character(),
               info = paste(out$flagged, collapse = "\n"))
})
