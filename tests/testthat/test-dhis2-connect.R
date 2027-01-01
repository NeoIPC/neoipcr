# Tests for R/dhis2-connect.R — connection options, authentication, token
# handling, and password resolution.

# A syntactically valid test token for neoipcr's read_token(), which checks a
# token's shape: version 1 is `d2pat_`, 32 letters or digits, and 10 digits;
# version 2 is `d2p_`, 44 letters or digits, and 6 more. Shaped to resemble
# real DHIS2 personal access tokens (a mixed Base64-alphabet body rather
# than all digits; DHIS2's real generators append a CRC32 checksum to the
# random part). Neither is a checksum-valid token and neither ever reaches
# a server — the tests are offline, and DHIS2 checks the checksum only
# when the token is used.
test_token <- "d2pat_aBcDeFgHiJkLmNoPqRsTuVwXyZ0123456789012345"
# The version-2 fixture of the shape DHIS2 2.41 and later issue.
test_token_v2 <- "d2p_aB3dEfGhaB3dEfGhaB3dEfGhaB3dEfGhaB3dEfGhaB3dKx7Qm2"
test_host  <- "dhis2.example.org"

# --- dhis2_connection_options() ---

test_that("dhis2_connection_options errors without a host or NEOIPC_DHIS2_HOST", {
  # neoipcr is a public library: it does not default to any deployment's host.
  withr::local_envvar(NEOIPC_DHIS2_HOST = NA)
  expect_error(
    dhis2_connection_options(test_token),
    class = "neoipcr_missing_hostname")
  expect_error(
    dhis2_connection_options(test_token, hostname = ""),
    class = "neoipcr_missing_hostname")
  # An explicit NA is treated as unset (nzchar(NA) is TRUE, so it would otherwise slip past the guard and
  # reach httr2::url_build() as an unbranded error).
  expect_error(
    dhis2_connection_options(test_token, hostname = NA_character_),
    class = "neoipcr_missing_hostname")
})

test_that("dhis2_connection_options builds a base URL from an explicit host", {
  withr::local_envvar(NEOIPC_DHIS2_HOST = NA)
  result <- dhis2_connection_options(test_token, hostname = test_host)
  expect_equal(result$base_url, "https://dhis2.example.org/api")
})

test_that("dhis2_connection_options resolves the host from NEOIPC_DHIS2_HOST", {
  withr::local_envvar(NEOIPC_DHIS2_HOST = "env.example.org")
  result <- dhis2_connection_options(test_token)
  expect_equal(result$base_url, "https://env.example.org/api")
})

test_that("an explicit hostname overrides NEOIPC_DHIS2_HOST", {
  withr::local_envvar(NEOIPC_DHIS2_HOST = "env.example.org")
  result <- dhis2_connection_options(test_token, hostname = test_host)
  expect_equal(result$base_url, "https://dhis2.example.org/api")
})

test_that("dhis2_connection_options builds custom base URL", {
  result <- dhis2_connection_options(
    token    = test_token,
    scheme   = "http",
    hostname = "testhost",
    port     = 8080,
    path     = "/api/41")
  expect_equal(result$base_url, "http://testhost:8080/api/41")
})

test_that("dhis2_connection_options coerces string port", {
  result <- dhis2_connection_options(
    token    = test_token,
    hostname = "testhost",
    port     = "9090")
  expect_true(grepl(":9090", result$base_url, fixed = TRUE))
})

test_that("dhis2_connection_options rejects token and username together", {
  expect_error(
    dhis2_connection_options(
      token = test_token, username = "admin", hostname = test_host),
    "Exactly one of")
})

test_that("dhis2_connection_options returns neoipcr_dhis2_conopt class", {
  result <- dhis2_connection_options(test_token, hostname = test_host)
  expect_s3_class(result, "neoipcr_dhis2_conopt")
})

# --- print.neoipcr_dhis2_conopt() ---

test_that("print method shows token authentication", {
  result <- dhis2_connection_options(test_token, hostname = test_host)
  output <- capture.output(print(result))
  expect_true(any(grepl("Token", output)))
})

test_that("print method shows base URL", {
  result <- dhis2_connection_options(test_token, hostname = test_host)
  output <- capture.output(print(result))
  expect_true(any(grepl(test_host, output)))
})

# --- read_token() ---

test_that("read_token accepts a valid inline token", {
  # NEOIPC-COMPAT(dhis2-version-1-token): see read_token() in R/dhis2-connect.R
  expect_equal(neoipcr:::read_token(test_token), test_token)
})

test_that("read_token accepts a valid inline version-2 token", {
  expect_equal(neoipcr:::read_token(test_token_v2), test_token_v2)
})

test_that("read_token rejects a token with wrong prefix", {
  expect_error(
    neoipcr:::read_token(
      "xxxxx_789012345678901234567890123456789012345678"),
    "Invalid")
})

test_that("read_token rejects a token that is too short", {
  expect_error(
    neoipcr:::read_token("d2pat_abc"),
    "Invalid")
})

test_that("read_token rejects a token with correct prefix but wrong length", {
  # NEOIPC-COMPAT(dhis2-version-1-token): see read_token() in R/dhis2-connect.R
  # 49 chars total (one too many)
  expect_error(
    neoipcr:::read_token(
      "d2pat_7890123456789012345678901234567890123456789"),
    "Invalid")
})

test_that("read_token rejects a version-1 prefix carrying a version-2 body", {
  expect_error(
    neoipcr:::read_token(
      "d2pat_aB3dEfGhaB3dEfGhaB3dEfGhaB3dEfGhaB3dEfGhaB3dKx7Qm2"),
    "Invalid")
})

test_that("read_token rejects a version-2 prefix carrying a version-1 body", {
  expect_error(
    neoipcr:::read_token(
      "d2p_aBcDeFgHiJkLmNoPqRsTuVwXyZ0123456789012345"),
    "Invalid")
})

test_that("read_token rejects a version-1 token with a character outside its set", {
  # NEOIPC-COMPAT(dhis2-version-1-token): see read_token() in R/dhis2-connect.R
  # A `-` among the 32 random characters, and a letter among the 10 checksum digits.
  expect_error(
    neoipcr:::read_token(
      "d2pat_aBcDeFgHiJkLmNo-qRsTuVwXyZ0123456789012345"),
    "Invalid")
  expect_error(
    neoipcr:::read_token(
      "d2pat_aBcDeFgHiJkLmNoPqRsTuVwXyZ012345678901234a"),
    "Invalid")
})

test_that("read_token rejects a version-2 token with a character outside its set", {
  # A `-` among the 44 random characters.
  expect_error(
    neoipcr:::read_token(
      "d2p_aB3dEfGhaB3dEfGhaB3dE-GhaB3dEfGhaB3dEfGhaB3dKx7Qm2"),
    "Invalid")
})

test_that("read_token rejects each version one character short and one long", {
  # NEOIPC-COMPAT(dhis2-version-1-token): see read_token() in R/dhis2-connect.R
  expect_error(
    neoipcr:::read_token(substring(test_token, 1, 47)),
    "Invalid")
  expect_error(
    neoipcr:::read_token(paste0(test_token, "7")),
    "Invalid")
  expect_error(
    neoipcr:::read_token(substring(test_token_v2, 1, 53)),
    "Invalid")
  expect_error(
    neoipcr:::read_token(paste0(test_token_v2, "7")),
    "Invalid")
})

test_that("read_token rejects an inline token with a trailing space or line break", {
  # NEOIPC-COMPAT(dhis2-version-1-token): see read_token() in R/dhis2-connect.R
  expect_error(neoipcr:::read_token(paste0(test_token, " ")), "Invalid")
  expect_error(neoipcr:::read_token(paste0(test_token, "\n")), "Invalid")
  expect_error(neoipcr:::read_token(paste0(test_token_v2, " ")), "Invalid")
  expect_error(neoipcr:::read_token(paste0(test_token_v2, "\n")), "Invalid")
  # Whitespace standing inside a full-length string, where a check of prefix
  # and length alone would let the token through.
  expect_error(
    neoipcr:::read_token(paste0(substring(test_token, 1, 47), " ")),
    "Invalid")
  expect_error(
    neoipcr:::read_token(paste0(substring(test_token, 1, 47), "\n")),
    "Invalid")
})

test_that("read_token rejects a non-existent file path", {
  expect_error(
    neoipcr:::read_token(
      file.path(tempdir(), "nonexistent_token_file.txt")),
    "Invalid")
})

test_that("read_token reads a valid token from a file", {
  # NEOIPC-COMPAT(dhis2-version-1-token): see read_token() in R/dhis2-connect.R
  tmp <- withr::local_tempfile(lines = test_token)
  expect_equal(neoipcr:::read_token(tmp), test_token)
})

test_that("read_token reads a valid version-2 token from a file", {
  tmp <- withr::local_tempfile(lines = test_token_v2)
  expect_equal(neoipcr:::read_token(tmp), test_token_v2)
})

test_that("read_token rejects a file containing an invalid token", {
  tmp <- withr::local_tempfile(lines = "not-a-valid-token")
  expect_error(neoipcr:::read_token(tmp), "Invalid")
})

test_that("read_token strips one line break of a token file and nothing else", {
  tmp <- withr::local_tempfile()
  write_bytes <- function(...) writeBin(charToRaw(paste0(...)), tmp)
  for (ending in c("", "\n", "\r\n")) {
    write_bytes(test_token_v2, ending)
    expect_equal(neoipcr:::read_token(tmp), test_token_v2)
  }
  for (ending in c(" ", "\n\n", "\r\r\n", "\nanother line")) {
    write_bytes(test_token_v2, ending)
    expect_error(neoipcr:::read_token(tmp), class = "neoipcr_invalid_token")
  }
  # UTF-16, whose every other byte is a null byte.
  writeBin(as.raw(rbind(utf8ToInt(test_token_v2), 0L)), tmp)
  expect_error(neoipcr:::read_token(tmp), class = "neoipcr_invalid_token")
})

test_that("the refusal of a token says where the value came from and what is wrong, and holds none of it", {
  wrong_file <- withr::local_tempfile(lines = "S3cret-In-A-File")
  problems <- list(
    list("S3cret-In-The-Wrong-Place",
         "NEOIPC_DHIS2_TOKEN holds neither a token nor the path of an existing file."),
    list(wrong_file, "The file that NEOIPC_DHIS2_TOKEN names holds no token."),
    list(dirname(wrong_file),
         "NEOIPC_DHIS2_TOKEN holds the path of a folder, not of a file with a token."),
    list(c("S3cret-One", "S3cret-Two"), "NEOIPC_DHIS2_TOKEN is not a single string."))
  for (case in problems) {
    error <- expect_error(
      neoipcr:::read_token(case[[1]], "NEOIPC_DHIS2_TOKEN"),
      class = "neoipcr_invalid_token")
    expect_match(conditionMessage(error), case[[2]], fixed = TRUE)
    shown <- c(conditionMessage(error), capture.output(print(error)),
               format(error$trace), names(warnings()))
    for (secret in c("S3cret", basename(wrong_file)))
      expect_false(any(grepl(secret, shown, fixed = TRUE)), label = case[[2]])
  }
  # The argument as the source.
  error <- expect_error(
    dhis2_connection_options(token = "S3cret-Argument", hostname = test_host),
    class = "neoipcr_invalid_token")
  expect_match(conditionMessage(error), "`token` holds neither", fixed = TRUE)
  expect_false(any(grepl("S3cret", c(capture.output(print(error)), format(error$trace)))))
})

# --- Where a token does not work ---

# Nobody has set a credential of their own.
local_no_credentials <- function(..., env = parent.frame())
  withr::local_envvar(
    utils::modifyList(
      list(NEOIPC_DHIS2_SESSION_ID = NA, NEOIPC_DHIS2_TOKEN = NA,
           NEOIPC_DHIS2_USER = NA, NEOIPC_DHIS2_PASSWORD = NA),
      list(...)),
    .local_envir = env)

# Somebody who answers the two questions, and what was asked.
local_somebody <- function(username = "typed-user", password = "typed-password",
                           env = parent.frame()) {
  asked <- new.env()
  asked$prompts <- character()
  answer <- function(value) function(prompt) {
    asked$prompts <- c(asked$prompts, prompt)
    value
  }
  testthat::local_mocked_bindings(
    can_ask = function() TRUE,
    ask_username = answer(username), ask_password = answer(password),
    .package = "neoipcr", .env = env)
  asked
}

# The server's answers, and the requests that it got.
local_server <- function(answer, env = parent.frame()) {
  seen <- new.env()
  seen$requests <- list()
  httr2::local_mocked_responses(function(req) {
    seen$requests <- c(seen$requests, list(req))
    answer(req)
  }, env = env)
  seen
}

# DHIS2's answer to a token that it refuses: the header of
# DhisApiTokenAuthenticationEntryPoint and the web message of
# CrudControllerAdvice.
refused <- function(message, status = 401L)
  function(req) httr2::response_json(
    status_code = status, url = req$url,
    headers = list(`WWW-Authenticate` = "ApiToken"),
    body = list(httpStatus = "", httpStatusCode = status, status = "ERROR",
                message = message))
accepted <- function(req)
  httr2::response_json(url = req$url, body = list(id = "meUser0001"))

test_that("a token that is none leads to the question for a username and a password", {
  local_no_credentials(NEOIPC_DHIS2_TOKEN = "S3cret-In-The-Wrong-Place")
  asked <- local_somebody()
  server <- local_server(accepted)
  told <- expect_message(
    options <- dhis2_connection_options(hostname = test_host),
    class = "neoipcr_token_not_used")
  expect_match(conditionMessage(told), "NEOIPC_DHIS2_TOKEN holds neither a token", fixed = TRUE)
  expect_match(conditionMessage(told), "sign in with a username and a password", fixed = TRUE)
  expect_no_match(conditionMessage(told), "S3cret", fixed = TRUE)
  expect_equal(options$username, "typed-user")
  expect_equal(options$password, "typed-password")
  expect_null(options$token)
  expect_match(asked$prompts, test_host, fixed = TRUE)
  expect_length(asked$prompts, 2L)
  # What is no token goes to no server.
  expect_length(server$requests, 0L)

  told <- expect_message(
    options <- dhis2_connection_options("S3cret-Argument", hostname = test_host),
    class = "neoipcr_token_not_used")
  expect_match(conditionMessage(told), "`token` holds neither a token", fixed = TRUE)
  expect_equal(options$username, "typed-user")
})

test_that("a token that the server refuses leads to the question, with the reason", {
  # The messages of 2.41.11, 2.42.7.1, and 2.43.3, and one that is none of them.
  no_reason <- "The server gives no reason. The token may have expired or been deleted."
  reasons <- list(
    list("Failed to authenticate API token, token has expired.", "It has expired."),
    list("The API token does not exists", "The server does not know it."),
    list("The API token owner does not exists.", "no longer exists"),
    list("The API token does not have any owner.", "no longer exists"),
    list("The API token is disabled, locked or 2FA is enabled.",
         "The account that it belongs to is disabled, locked, or expired, its password has expired, or it uses two-factor authentication.",
         "Please sign in with another account instead."),
    list("Failed to authenticate API token, request ip address is not allowed.",
         "restricted to other addresses"),
    list("Unauthorized", no_reason))
  local_no_credentials(NEOIPC_DHIS2_TOKEN = test_token_v2)
  for (reason in reasons) {
    asked <- local_somebody()
    server <- local_server(refused(reason[[1]]))
    told <- expect_message(
      options <- dhis2_connection_options(hostname = test_host),
      class = "neoipcr_token_not_used")
    expect_match(conditionMessage(told),
                 "refuses the personal access token given in NEOIPC_DHIS2_TOKEN.", fixed = TRUE)
    expect_match(conditionMessage(told), reason[[2]], fixed = TRUE)
    # An account that cannot sign in with a token cannot with a password.
    expect_match(conditionMessage(told),
                 if (length(reason) > 2L) reason[[3]]
                 else "Please sign in with a username and a password instead.", fixed = TRUE)
    expect_no_match(conditionMessage(told), test_token_v2, fixed = TRUE)
    expect_equal(options$username, "typed-user", label = reason[[1]])
    expect_null(options$token)
    expect_length(server$requests, 1L)
    expect_equal(httr2::url_parse(server$requests[[1]]$url)$path, "/api/me")
  }
  # A refusal whose body is no web message.
  local_server(function(req) httr2::response(
    status_code = 401L, url = req$url,
    headers = list(`WWW-Authenticate` = "ApiToken", `Content-Type` = "text/html"),
    body = charToRaw("<html>")))
  expect_message(dhis2_connection_options(hostname = test_host), no_reason, fixed = TRUE)
  # The refusal of 2.40.12, whose body is empty, for a token of either version.
  empty <- function(req) httr2::response(
    status_code = 401L, url = req$url,
    headers = list(`WWW-Authenticate` = "ApiToken", `Content-Length` = "0"))
  for (token in c(test_token, test_token_v2)) {
    local_no_credentials(NEOIPC_DHIS2_TOKEN = token)
    server <- local_server(empty)
    told <- expect_message(
      options <- dhis2_connection_options(hostname = test_host),
      class = "neoipcr_token_not_used")
    expect_match(conditionMessage(told), no_reason, fixed = TRUE)
    expect_match(conditionMessage(told),
                 "Please sign in with a username and a password instead.", fixed = TRUE)
    expect_no_match(conditionMessage(told), token, fixed = TRUE)
    expect_equal(options$username, "typed-user")
    expect_length(server$requests, 1L)
  }
  # The argument as the source.
  local_no_credentials()
  expect_message(dhis2_connection_options(test_token_v2, hostname = test_host),
                 "refuses the personal access token given in `token`.", fixed = TRUE)
})

test_that("a refused checksum says what is wrong by the token's version", {
  local_somebody()
  local_server(refused("Checksum validation failed", 400L))
  # NEOIPC-COMPAT(dhis2-version-1-token): see token_refusal() in R/dhis2-connect.R
  local_no_credentials(NEOIPC_DHIS2_TOKEN = test_token)
  expect_message(dhis2_connection_options(hostname = test_host),
                 "no longer accept a token of its version")
  local_no_credentials(NEOIPC_DHIS2_TOKEN = test_token_v2)
  expect_message(dhis2_connection_options(hostname = test_host),
                 "checksum does not fit")
})

test_that("a token stays where the server takes it or says nothing of it", {
  local_no_credentials(NEOIPC_DHIS2_TOKEN = test_token_v2)
  answers <- list(
    accepted = accepted,
    forbidden = function(req) httr2::response(status_code = 403L, url = req$url),
    `another bad request` = function(req) httr2::response(status_code = 400L, url = req$url),
    `a proxy's own refusal` = function(req) httr2::response(
      status_code = 401L, url = req$url, headers = list(`WWW-Authenticate` = "Basic realm=\"proxy\"")),
    # The token does not go along to another address.
    `another address's refusal` = function(req) httr2::response(
      status_code = 401L, url = "https://login.example.net/api/me"),
    `not found` = function(req) httr2::response(status_code = 404L, url = req$url),
    `gone wrong` = function(req) httr2::response(status_code = 502L, url = req$url),
    `a login page` = function(req) httr2::response(
      headers = list(`Content-Type` = "text/html"), url = req$url, body = charToRaw("<html>")),
    `no connection` = function(req) rlang::abort("Could not resolve host", class = "httr2_failure"))
  for (answer in names(answers)) {
    asked <- local_somebody()
    server <- local_server(answers[[answer]])
    expect_no_message(options <- dhis2_connection_options(hostname = test_host))
    expect_equal(options$token, test_token_v2, label = answer)
    expect_length(asked$prompts, 0L)
    expect_length(server$requests, 1L)
  }
})

test_that("where nobody can answer, a token ends or stands without a request", {
  # testthat counts as nobody, so can_ask() stands as it is.
  local_no_credentials(NEOIPC_DHIS2_TOKEN = test_token_v2)
  server <- local_server(refused("The API token does not exists"))
  expect_equal(dhis2_connection_options(hostname = test_host)$token, test_token_v2)
  local_no_credentials(NEOIPC_DHIS2_TOKEN = "no-token", NEOIPC_DHIS2_USER = "admin",
                       NEOIPC_DHIS2_PASSWORD = "secret")
  expect_error(dhis2_connection_options(hostname = test_host),
               class = "neoipcr_invalid_token")
  expect_length(server$requests, 0L)
})

test_that("the other credentials keep their order around a token that does not work", {
  asked <- local_somebody()
  local_server(refused("The API token does not exists"))
  local_no_credentials(NEOIPC_DHIS2_TOKEN = test_token_v2, NEOIPC_DHIS2_USER = "admin",
                       NEOIPC_DHIS2_PASSWORD = "secret")
  expect_message(options <- dhis2_connection_options(hostname = test_host),
                 "The account of NEOIPC_DHIS2_USER is used instead.", fixed = TRUE)
  expect_equal(options[c("username", "password")], list(username = "admin", password = "secret"))
  # An argument is somebody's choice for this call, which no variable replaces.
  local_no_credentials(NEOIPC_DHIS2_USER = "admin")
  expect_message(options <- dhis2_connection_options(test_token_v2, hostname = test_host),
                 "sign in with a username and a password")
  expect_equal(options$username, "typed-user")
  local_no_credentials(NEOIPC_DHIS2_SESSION_ID = "session", NEOIPC_DHIS2_TOKEN = "no-token")
  expect_no_message(options <- dhis2_connection_options(hostname = test_host))
  expect_equal(options$session_id, "session")
  expect_length(asked$prompts, 2L)
})

test_that("no answer to a question ends the call", {
  local_no_credentials(NEOIPC_DHIS2_TOKEN = "no-token")
  asked <- local_somebody(username = "")
  suppressMessages(expect_error(
    dhis2_connection_options(hostname = test_host), "No username provided"))
  expect_length(asked$prompts, 1L)
  asked <- local_somebody(password = "")
  suppressMessages(expect_error(
    dhis2_connection_options(hostname = test_host), "No password provided"))
  expect_length(asked$prompts, 2L)
})

test_that("where nobody turns out to be there, the error is the one of the token or of no credentials", {
  asked <- local_somebody(username = NULL)
  local_no_credentials(NEOIPC_DHIS2_TOKEN = "no-token")
  error <- suppressMessages(expect_error(
    dhis2_connection_options(hostname = test_host), class = "neoipcr_invalid_token"))
  expect_match(conditionMessage(error), "NEOIPC_DHIS2_TOKEN holds neither a token", fixed = TRUE)
  local_server(refused("Failed to authenticate API token, token has expired."))
  local_no_credentials(NEOIPC_DHIS2_TOKEN = test_token_v2)
  error <- suppressMessages(expect_error(
    dhis2_connection_options(hostname = test_host), class = "neoipcr_invalid_token"))
  expect_match(conditionMessage(error), "refuses the personal access token", fixed = TRUE)
  expect_match(conditionMessage(error), "It has expired.", fixed = TRUE)
  local_no_credentials()
  expect_error(dhis2_connection_options(hostname = test_host),
               class = "neoipcr_no_credentials")
  # The username is asked for each time, the password never.
  expect_length(asked$prompts, 3L)

  # Whoever typed the username has left before the password.
  local_somebody(password = NULL)
  expect_error(dhis2_connection_options(hostname = test_host),
               class = "neoipcr_no_credentials")
  local_no_credentials(NEOIPC_DHIS2_TOKEN = "no-token")
  suppressMessages(expect_error(
    dhis2_connection_options(hostname = test_host), class = "neoipcr_invalid_token"))
  local_no_credentials(NEOIPC_DHIS2_USER = "admin")
  expect_error(dhis2_connection_options(hostname = test_host), "No password found")
})

test_that("an account without a password is asked for it at the terminal of a script", {
  # can_ask() stands as it is, for a script at a terminal.
  asked <- character()
  testthat::local_mocked_bindings(
    in_terminal = function() TRUE,
    ask_username = function(prompt) stop("The username is known."),
    ask_password = function(prompt) {
      asked <<- c(asked, prompt)
      "typed-password"
    }, .package = "neoipcr")
  withr::local_envvar(TESTTHAT = NA, CI = NA)
  withr::local_options(knitr.in.progress = NULL, rlib_interactive = NULL,
                       rlang_interactive = NULL)
  account <- list(username = "admin", password = "typed-password")

  local_no_credentials(NEOIPC_DHIS2_USER = "admin")
  options <- dhis2_connection_options(hostname = test_host)
  expect_equal(options[c("username", "password")], account)
  local_no_credentials()
  options <- dhis2_connection_options(username = "admin", hostname = test_host)
  expect_equal(options[c("username", "password")], account)

  local_no_credentials(NEOIPC_DHIS2_TOKEN = "no-token", NEOIPC_DHIS2_USER = "admin")
  expect_message(options <- dhis2_connection_options(hostname = test_host),
                 "The account of NEOIPC_DHIS2_USER is used instead.", fixed = TRUE)
  expect_equal(options[c("username", "password")], account)
  expect_length(asked, 3L)
  expect_match(asked, paste0("your password for https://", test_host), fixed = TRUE)
})

test_that("a typed username never goes with the password of NEOIPC_DHIS2_PASSWORD", {
  typed <- list(username = "typed-user", password = "typed-password")
  asked <- local_somebody()
  local_no_credentials(NEOIPC_DHIS2_PASSWORD = "of-another-account")
  options <- dhis2_connection_options(hostname = test_host)
  expect_equal(options[c("username", "password")], typed)
  local_no_credentials(NEOIPC_DHIS2_TOKEN = "no-token",
                       NEOIPC_DHIS2_PASSWORD = "of-another-account")
  suppressMessages(options <- dhis2_connection_options(hostname = test_host))
  expect_equal(options[c("username", "password")], typed)
  suppressMessages(options <- dhis2_connection_options("no-token", hostname = test_host))
  expect_equal(options[c("username", "password")], typed)
  expect_length(asked$prompts, 6L)
})

test_that("no error about a credential holds one", {
  # The caller's own code stands in a trace, with what it passes on.
  sign_in <- function(...) dhis2_connection_options(...)
  holds_none <- function(error, label) {
    expect_null(conditionCall(error), label = label)
    shown <- c(conditionMessage(error), capture.output(print(error)), format(error$trace))
    for (secret in c("S3cret", test_token_v2, "typed-user"))
      expect_false(any(grepl(secret, shown, fixed = TRUE)), label = label)
  }
  local_no_credentials()
  withr::local_envvar(NEOIPC_DHIS2_HOST = NA)
  holds_none(expect_error(sign_in("S3cret-Argument"), class = "neoipcr_missing_hostname"),
             "no hostname")
  holds_none(expect_error(sign_in("S3cret-One", "S3cret-Two", hostname = test_host),
                          "Exactly one of"), "two credentials")
  holds_none(expect_error(sign_in(username = "S3cret-User", hostname = test_host),
                          "No password found"), "no password found")

  local_server(refused("The API token does not exists"))
  for (token in c("S3cret-Argument", test_token_v2)) {
    local_somebody(username = "")
    holds_none(suppressMessages(expect_error(
      sign_in(token, hostname = test_host), "No username provided")), "no username typed")
    local_somebody(password = "")
    holds_none(suppressMessages(expect_error(
      sign_in(token, hostname = test_host), "No password provided")), "no password typed")
    local_somebody(username = NULL)
    holds_none(suppressMessages(expect_error(
      sign_in(token, hostname = test_host), class = "neoipcr_invalid_token")), "nobody there")
  }
  local_no_credentials(NEOIPC_DHIS2_PASSWORD = "S3cret-Password")
  holds_none(expect_error(sign_in(hostname = test_host), class = "neoipcr_no_credentials"),
             "no credentials")
})

test_that("what is typed stands in no variable, option, message, or log line", {
  local_no_credentials(NEOIPC_DHIS2_TOKEN = test_token_v2)
  local_somebody(username = "typed-user", password = "typed-password")
  local_server(refused("The API token does not exists"))
  before <- list(Sys.getenv(), options())
  log <- withr::local_tempfile()
  threshold <- logger::log_threshold(namespace = "neoipcr")
  withr::defer({
    logger::log_threshold(threshold, namespace = "neoipcr")
    logger::log_appender(logger::appender_console, namespace = "neoipcr")
  })
  logger::log_threshold(logger::TRACE, namespace = "neoipcr")
  logger::log_appender(logger::appender_file(log), namespace = "neoipcr")
  told <- testthat::capture_messages(dhis2_connection_options(hostname = test_host))
  expect_identical(list(Sys.getenv(), options()), before)
  lines <- readLines(log)
  expect_match(lines, "/api/me", fixed = TRUE, all = FALSE)
  for (secret in c("typed-user", "typed-password", test_token_v2))
    expect_false(any(grepl(secret, c(lines, told), fixed = TRUE)), label = secret)

  # Another address answers, whose query can hold a secret of its own.
  local_server(function(req) httr2::response(
    url = "https://login.example.net/sign-in?ticket=S3cret-Ticket"))
  dhis2_connection_options(hostname = test_host)
  lines <- setdiff(readLines(log), lines)
  expect_match(lines, "/api/me", fixed = TRUE, all = FALSE)
  expect_match(lines, "answered by https://login.example.net/sign-in", fixed = TRUE, all = FALSE)
  expect_false(any(grepl("S3cret", lines, fixed = TRUE)))
})

# --- can_ask() ---

test_that("nobody is asked where R runs unattended", {
  # Somebody sits at a terminal, but for what each case says.
  testthat::local_mocked_bindings(in_terminal = function() TRUE, .package = "neoipcr")
  withr::local_envvar(TESTTHAT = NA, CI = NA)
  withr::local_options(knitr.in.progress = NULL, rlib_interactive = NULL,
                       rlang_interactive = NULL)
  expect_true(neoipcr:::can_ask())
  withr::with_envvar(c(TESTTHAT = "true"), expect_false(neoipcr:::can_ask()))
  withr::with_envvar(c(CI = "true"), expect_false(neoipcr:::can_ask()))
  withr::with_envvar(c(CI = "1"), expect_false(neoipcr:::can_ask()))
  withr::with_envvar(c(CI = "false"), expect_true(neoipcr:::can_ask()))
  withr::with_options(list(knitr.in.progress = TRUE), expect_false(neoipcr:::can_ask()))
  withr::with_options(list(rlib_interactive = FALSE), expect_false(neoipcr:::can_ask()))
  withr::with_options(list(rlang_interactive = FALSE), expect_false(neoipcr:::can_ask()))
})

test_that("a script without a terminal waits for no answer", {
  # Rscript itself, with the functions that decide and read as the package has
  # them, on every kind of input that is no terminal. The environment says
  # nothing of a test or a build server there, so that the input decides. The
  # child carries only what the list names, and can_ask() folds through the
  # internal helper, so the list names the helper too.
  skip_on_cran()
  functions <- withr::local_tempfile(fileext = ".R")
  dump(c("can_ask", "in_terminal", "in_signed_in_console", "read_terminal_line",
         ".fold_identifier_lower"),
       functions, envir = asNamespace("neoipcr"))
  script <- withr::local_tempfile(fileext = ".R", lines = c(
    "source(commandArgs(TRUE)[1])",
    "cat('answered:', can_ask() && !is.null(read_terminal_line('')), '\\n')"))
  empty <- withr::local_tempfile(lines = character())
  filled <- withr::local_tempfile(lines = "a line that nobody typed")
  withr::local_envvar(TESTTHAT = NA, CI = NA, R_TESTS = NA)
  # A script that waits ends by the time limit, with a status.
  run <- function(stdin) suppressWarnings(system2(
    file.path(R.home("bin"), "Rscript"),
    c("--vanilla", shQuote(script), shQuote(functions)),
    stdin = stdin, stdout = TRUE, stderr = FALSE, timeout = 60))
  for (input in c(nullfile(), empty, filled)) {
    out <- run(input)
    expect_null(attr(out, "status"), label = input)
    expect_match(out, "answered: FALSE", fixed = TRUE, all = FALSE, label = input)
  }
})

test_that("a script at a terminal takes what is typed, and waits no longer than its limit", {
  # A pseudo-terminal of util-linux's `script`, which types what its input
  # holds. Windows has none, and the one of macOS takes other arguments. The
  # child carries only what the list names, and can_ask() folds through the
  # internal helper, so the list names the helper too.
  skip_on_cran()
  skip_on_os(c("windows", "mac", "solaris"))
  skip_if(!nzchar(Sys.which("script")), "`script` is not installed")
  functions <- withr::local_tempfile(fileext = ".R")
  dump(c("can_ask", "in_terminal", "read_terminal_line",
         ".fold_identifier_lower"),
       functions, envir = asNamespace("neoipcr"))
  code <- withr::local_tempfile(fileext = ".R", lines = c(
    "given <- commandArgs(TRUE)",
    "source(given[1])",
    "started <- Sys.time()",
    "line <- if (can_ask()) read_terminal_line('', given[2] == 'hidden', as.integer(given[3])) else 'not asked'",
    "cat('characters:', if (is.null(line)) 'none' else nchar(line), '\\n')",
    "cat('waited:', Sys.time() - started >= as.integer(given[3]), '\\n')"))
  withr::local_envvar(TESTTHAT = NA, CI = NA, R_TESTS = NA)
  # The terminal's own shell outlives a Ctrl+C, as somebody's does, and runs
  # `after`.
  run <- function(typing, ..., after = "") {
    command <- paste0("trap : INT; ", paste(c(
      shQuote(file.path(R.home("bin"), "Rscript")), "--vanilla",
      shQuote(code), shQuote(functions), ...), collapse = " "), after)
    paste(system2("sh", c("-c", shQuote(sprintf(
      "{ %s; } | script -qec %s /dev/null", typing, shQuote(command)))),
      stdout = TRUE), collapse = "\n")
  }
  typing <- "sleep 3; echo 'an answer'; sleep 3"
  out <- run(typing, "shown", 60L)
  expect_match(out, "characters: 9", fixed = TRUE)
  expect_match(out, "waited: FALSE", fixed = TRUE)
  expect_match(out, "an answer", fixed = TRUE)
  out <- run(typing, "hidden", 60L)
  expect_match(out, "characters: 9", fixed = TRUE)
  expect_no_match(out, "an answer", fixed = TRUE)
  for (kind in c("shown", "hidden")) {
    out <- run("sleep 8", kind, 1L)
    expect_match(out, "characters: none", fixed = TRUE, label = kind)
    expect_match(out, "waited: TRUE", fixed = TRUE, label = kind)
  }
  # A Ctrl+C ends the question and with it the process that keeps its time, which
  # the shell of the terminal would not end. Its command names the limit.
  skip_if(!nzchar(Sys.which("ps")), "`ps` is not installed")
  limit <- 100000L + Sys.getpid()
  for (kind in c("shown", "hidden")) {
    out <- run("sleep 3; printf '\\003'; sleep 5", kind, limit,
               after = "; sleep 2; ps -ww -eo args")
    expect_match(out, "script -qec", fixed = TRUE, label = kind)
    processes <- strsplit(out, "\n", fixed = TRUE)[[1L]]
    expect_length(grep(paste0("kill.* ", limit), processes, value = TRUE), 0L)
  }
})

# --- get_auth_data() ---

test_that("get_auth_data returns session_id from env var (highest priority)", {
  withr::with_envvar(
    c(NEOIPC_DHIS2_SESSION_ID = "test-session-abc",
      NEOIPC_DHIS2_TOKEN      = test_token,
      NEOIPC_DHIS2_USER       = "admin",
      NEOIPC_DHIS2_PASSWORD   = "secret"),
    {
      result <- neoipcr:::get_auth_data("https://example.com")
      expect_equal(result, list(session_id = "test-session-abc"))
    })
})

test_that("get_auth_data returns token when session_id absent", {
  withr::with_envvar(
    c(NEOIPC_DHIS2_SESSION_ID = NA_character_,
      NEOIPC_DHIS2_TOKEN      = test_token,
      NEOIPC_DHIS2_USER       = NA_character_),
    {
      result <- neoipcr:::get_auth_data("https://example.com")
      expect_equal(result, list(token = test_token))
    })
})

test_that("get_auth_data returns username and password from env vars", {
  withr::with_envvar(
    c(NEOIPC_DHIS2_SESSION_ID = NA_character_,
      NEOIPC_DHIS2_TOKEN      = NA_character_,
      NEOIPC_DHIS2_USER       = "admin",
      NEOIPC_DHIS2_PASSWORD   = "secret"),
    {
      result <- neoipcr:::get_auth_data("https://example.com")
      expect_equal(result, list(username = "admin", password = "secret"))
    })
})

test_that("get_auth_data aborts when user set but password missing (non-interactive)", {
  withr::with_envvar(
    c(NEOIPC_DHIS2_SESSION_ID = NA_character_,
      NEOIPC_DHIS2_TOKEN      = NA_character_,
      NEOIPC_DHIS2_USER       = "admin",
      NEOIPC_DHIS2_PASSWORD   = NA_character_),
    expect_error(
      neoipcr:::get_auth_data("https://example.com"),
      "No password found"))
})

test_that("get_auth_data aborts with no credentials (non-interactive)", {
  withr::with_envvar(
    c(NEOIPC_DHIS2_SESSION_ID = NA_character_,
      NEOIPC_DHIS2_TOKEN      = NA_character_,
      NEOIPC_DHIS2_USER       = NA_character_,
      NEOIPC_DHIS2_PASSWORD   = NA_character_),
    expect_error(
      neoipcr:::get_auth_data("https://example.com"),
      "No authentication credentials found"))
})

# --- get_password() ---

test_that("get_password returns password from env var", {
  withr::with_envvar(
    c(NEOIPC_DHIS2_PASSWORD = "secret123"),
    expect_equal(
      neoipcr:::get_password("https://example.com", username_from_env = TRUE),
      "secret123"))
})

test_that("an empty NEOIPC_DHIS2_PASSWORD counts as none, as the other variables do", {
  local_mocked_bindings(ask_password = function(prompt) "typed-password",
                        .package = "neoipcr")
  # R on Windows can inherit an empty variable and not set one, so that this
  # tests the empty one elsewhere alone.
  withr::with_envvar(c(NEOIPC_DHIS2_PASSWORD = ""), {
    expect_error(
      neoipcr:::get_password("https://example.com", username_from_env = TRUE),
      "No password found")
    local_mocked_bindings(can_ask = function() TRUE, .package = "neoipcr")
    expect_equal(
      neoipcr:::get_password("https://example.com", username_from_env = FALSE),
      "typed-password")
  })
})

test_that("get_password aborts without env var (non-interactive)", {
  withr::with_envvar(
    c(NEOIPC_DHIS2_PASSWORD = NA_character_),
    expect_error(
      neoipcr:::get_password("https://example.com", username_from_env = TRUE),
      "No password found"))
})

test_that("the missing-password error names the source the username came from", {
  # A username passed as an argument says nothing about NEOIPC_DHIS2_USER,
  # which may be unset.
  withr::with_envvar(
    c(NEOIPC_DHIS2_USER = NA_character_, NEOIPC_DHIS2_PASSWORD = NA_character_),
    {
      error <- expect_error(
        dhis2_connection_options(username = "admin", hostname = test_host),
        "No password found")
      expect_match(conditionMessage(error),
                   "A username was given, but NEOIPC_DHIS2_PASSWORD is not set.", fixed = TRUE)
      expect_no_match(conditionMessage(error), "NEOIPC_DHIS2_USER", fixed = TRUE)
    })
  withr::with_envvar(
    c(NEOIPC_DHIS2_SESSION_ID = NA_character_,
      NEOIPC_DHIS2_TOKEN      = NA_character_,
      NEOIPC_DHIS2_USER       = "admin",
      NEOIPC_DHIS2_PASSWORD   = NA_character_),
    {
      error <- expect_error(
        dhis2_connection_options(hostname = test_host),
        "No password found")
      expect_match(conditionMessage(error),
                   "NEOIPC_DHIS2_USER is set but NEOIPC_DHIS2_PASSWORD is not.", fixed = TRUE)
    })
})
