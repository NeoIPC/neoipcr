# Tests for the neoipcr logging layer (R/log.R). No network: a fake httr2
# response is constructed offline. The headline assertion is the data-
# protection guard — log_dhis2_request must record URL + status + row count
# but never any part of the response body.

# Run `expr` with the neoipcr-namespace log threshold set to `threshold`,
# returning the log lines it emits. neoipcr's appender is the inherited
# console appender (stderr), so the output is captured from the message
# stream; only the threshold is mutated, and it is restored afterwards.
with_captured_neoipcr_logs <- function(expr, threshold = logger::TRACE) {
  prev_threshold <- logger::log_threshold(namespace = "neoipcr")
  on.exit(
    logger::log_threshold(prev_threshold, namespace = "neoipcr"),
    add = TRUE)
  logger::log_threshold(threshold, namespace = "neoipcr")
  utils::capture.output(invisible(force(expr)), type = "message")
}

# A minimal offline httr2 response carrying a recognizable body token that must
# never appear in any log line.
fake_response <- function(status = 200L, url = "https://example.org/api/me") {
  httr2::response(
    status_code = status,
    url = url,
    body = charToRaw('{"SENSITIVE_BODY_TOKEN":"surveillance-data"}'))
}

test_that("log_dhis2_request records URL + status + row count, never the body", {
  lines <- with_captured_neoipcr_logs(
    neoipcr:::log_dhis2_request(fake_response(), "me", n_rows = 42L))

  expect_length(lines, 1L)
  expect_match(lines, "https://example.org/api/me", fixed = TRUE)
  expect_match(lines, "status=200")
  expect_match(lines, "rows=42")
  # Data-protection guard: the response body must never reach the log.
  expect_no_match(lines, "SENSITIVE_BODY_TOKEN", fixed = TRUE)
  expect_no_match(lines, "surveillance-data", fixed = TRUE)
})

test_that("log_dhis2_request omits the row count when not supplied", {
  lines <- with_captured_neoipcr_logs(
    neoipcr:::log_dhis2_request(fake_response(), "me"))

  expect_match(lines, "status=200")
  expect_no_match(lines, "rows=")
})

test_that("log_dhis2_request writes the number of the enrolments an address names, not their ids", {
  address <- "https://example.org/api/tracker/events?paging=false&enrollments=ENR_1&enrollments=ENR_2&program=P1"
  lines <- with_captured_neoipcr_logs(
    neoipcr:::log_dhis2_request(fake_response(url = address), "events"))

  expect_length(lines, 1L)
  expect_match(lines, "enrolments=2", fixed = TRUE)
  expect_no_match(lines, "ENR_", fixed = TRUE)
  # The rest of the address stands as it was requested.
  expect_match(lines, "https://example.org/api/tracker/events?paging=false&program=P1",
               fixed = TRUE)
})

# The log lines of a filtered import whose requests `mock` answers.
filtered_import_lines <- function(mock)
  with_captured_neoipcr_logs(
    httr2::with_mocked_responses(mock, import_dhis2(
      dhis2_connection_options(session_id = "test", hostname = "dhis2.example.org"),
      tier_opts("full", department_filter = "DEPT_02"))))

test_that("the trace of a filtered import names no patient, enrolment, or event", {
  m <- new_dhis2_mock(tier_fixtures(), honour_fields = TRUE)
  lines <- filtered_import_lines(m$mock)

  expect_true(any(grepl("enrollments=ENR_", m$urls(), fixed = TRUE)))
  expect_match(lines, "DHIS2 events: status=200", fixed = TRUE, all = FALSE)
  expect_no_match(lines, "\\b(ENR|TE|EVT|PAT)_")
})

test_that("the trace names no enrolment where another address answers", {
  # A login service that a request is sent on to can carry the address of the
  # request in its own, in a parameter that the package does not know or in
  # the path.
  for (carries in c("check?back=", "back/")) {
    m <- new_dhis2_mock(tier_fixtures(), honour_fields = TRUE)
    sent_on <- function(req) {
      resp <- m$mock(req)
      if (grepl("/tracker/events", req$url, fixed = TRUE))
        resp$url <- paste0("https://login.example.org/sso/", carries,
                           utils::URLencode(req$url, reserved = TRUE, repeated = TRUE))
      resp
    }
    lines <- filtered_import_lines(sent_on)

    line <- grep("DHIS2 events: status=200", lines, fixed = TRUE, value = TRUE)
    expect_length(line, 1L)
    # The request's own address, the number of its enrolments, and of the
    # address that answered the host and the path.
    expect_match(line, "https://dhis2.example.org/api/tracker/events?", fixed = TRUE)
    expect_match(line, " enrolments=[0-9]+")
    expect_match(line, paste0(" answered by https://login.example.org/sso/",
                              sub("?back=", "", carries, fixed = TRUE)), fixed = TRUE)
    expect_no_match(line, "?back=", fixed = TRUE)
    expect_no_match(lines, "ENR_", fixed = TRUE)
  }
})

test_that("log_dhis2_request accepts an httr2 error object (failed request)", {
  err <- tryCatch(
    httr2::resp_check_status(fake_response(status = 404L)),
    error = function(e) e)
  expect_true(rlang::is_error(err))

  lines <- with_captured_neoipcr_logs(
    neoipcr:::log_dhis2_request(err, "events"))

  expect_match(lines, "status=404")
  expect_match(lines, "events", fixed = TRUE)
  expect_no_match(lines, "SENSITIVE_BODY_TOKEN", fixed = TRUE)
})

test_that("the DHIS2 query trace is gated by the log threshold", {
  resp <- fake_response()
  # At INFO (normal) the DEBUG query trace is suppressed ...
  expect_length(
    with_captured_neoipcr_logs(
      neoipcr:::log_dhis2_request(resp, "me"), threshold = logger::INFO),
    0L)
  # ... and at DEBUG (verbose) it appears.
  expect_length(
    with_captured_neoipcr_logs(
      neoipcr:::log_dhis2_request(resp, "me"), threshold = logger::DEBUG),
    1L)
})

test_that("neoipcr_log_config maps verbosity and reads NEOIPC_LOG_LEVEL", {
  prev <- logger::log_threshold(namespace = "neoipcr")
  withr::defer(logger::log_threshold(prev, namespace = "neoipcr"))

  expect_equal(neoipcr_log_config("quiet"),   logger::WARN)
  expect_equal(neoipcr_log_config("normal"),  logger::INFO)
  expect_equal(neoipcr_log_config("verbose"), logger::DEBUG)
  expect_equal(neoipcr_log_config("debug"),   logger::TRACE)
  # Unknown levels fall back to the silent-by-default INFO.
  expect_equal(neoipcr_log_config("bogus"),   logger::INFO)

  withr::local_envvar(NEOIPC_LOG_LEVEL = "debug")
  expect_equal(neoipcr_log_config(), logger::TRACE)
})
