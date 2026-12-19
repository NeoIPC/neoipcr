# Offline DHIS2 HTTP interception helpers.
#
# neoipcr's import pipeline performs HTTP through httr2 — a sequential
# `req_perform()` for /me and `req_perform_parallel()` for the metadata and
# tracker stages. httr2's `local_mocked_responses()` intercepts both, so these
# helpers let tests drive the full pipeline against synthetic fixtures with no
# network, honouring the package's no-real-HTTP test rule.

# Build a synthetic JSON httr2 response.
#
# `url` MUST be the request URL: `read_metadata_reponse()` dispatches the
# metadata-vs-organisationUnits response by URL-path suffix, and the
# request-shape assertions read the URL back off the response.
mock_json_response <- function(url, body, status = 200L) {
  if (!is.character(body))
    body <- jsonlite::toJSON(body, auto_unbox = TRUE, null = "null")
  httr2::response(
    status_code = status,
    url = url,
    method = "GET",
    headers = list(`Content-Type` = "application/json"),
    body = charToRaw(paste(body, collapse = "\n")))
}

# Read a fixture file's raw JSON text (served as-is, never parsed here).
read_fixture_text <- function(name) {
  path <- testthat::test_path("fixtures", name)
  paste(readLines(path, warn = FALSE), collapse = "\n")
}

# The mock id of the main ICHI-code data element the `procedure_codes` flag
# of build_metadata_response() merges in; the test suite's pass fixtures
# carry it as `pass_des$pro_main_code`.
pro_main_code_de_id <- "surgMainCd1"

# Assemble a synthetic /api/metadata response body from the shared metadata
# fixtures (the same merge read_test_metadata() feeds to read_metadata()), so
# the version matrix reuses one metadata graph and varies only the reported
# `system.version`. `org_unit_attributes` merges the custom-attribute
# definitions in on request; the baseline graph carries none.
# `surveillance_end` adds the Surveillance-End stage with its patient-days
# field and two antibiotic-substance slots, which the baseline program lacks.
# `patient_eligibility` adds the birth-weight, gestational-age and
# total-gestation-days attributes, which the baseline program lacks too, so
# its patients arrive with neither value. `reconciliation` adds the sepsis and
# surgical site infection stages with the items the reconciliations read, and
# the option sets of those items and of the admission type. `nec_hap` adds the
# necrotizing enterocolitis and pneumonia stages, which the baseline program
# lacks, so an import can hold NEC and HAP events at all. `procedure_codes`
# adds the main ICHI-code data element to the surgical stage, which the
# baseline program likewise lacks, so a form can carry its code. `sex` gives
# the baseline program's sex attribute its option set (by code, which the
# baseline omits) with two options, so an import that selects sex reads it as a
# factor rather than text; a real instance carries the option set, the baseline
# graph does not.
build_metadata_response <- function(version = "2.40.3.2",
                                    org_unit_attributes = FALSE,
                                    surveillance_end = FALSE,
                                    patient_eligibility = FALSE,
                                    reconciliation = FALSE,
                                    nec_hap = FALSE,
                                    procedure_codes = FALSE,
                                    sex = FALSE) {
  read_fx <- function(name)
    jsonlite::fromJSON(
      testthat::test_path("fixtures", name), simplifyVector = FALSE)

  md <- utils::modifyList(read_fx("system.json"), read_fx("program.json"))
  md <- utils::modifyList(md, read_fx("org-units.json"))
  if (org_unit_attributes)
    md <- utils::modifyList(md, read_fx("org-unit-attributes.json"))
  if (surveillance_end)
    md$programs[[1]]$programStages <- c(
      md$programs[[1]]$programStages,
      list(read_fx("program-stage-surveillance-end.json")))
  if (patient_eligibility)
    md$programs[[1]]$programTrackedEntityAttributes <- c(
      md$programs[[1]]$programTrackedEntityAttributes,
      read_fx("patient-eligibility-attributes.json"))
  if (reconciliation) {
    stages <- read_fx("program-stages-reconciliation.json")
    md$programs[[1]]$programStages <- c(
      md$programs[[1]]$programStages, stages$programStages)
    md$options <- c(md$options, stages$options)
  }
  if (nec_hap) {
    stages <- read_fx("program-stages-nec-hap.json")
    md$programs[[1]]$programStages <- c(
      md$programs[[1]]$programStages, stages$programStages)
    md$options <- c(md$options, stages$options)
  }
  # The baseline program's surgical stage carries no ICHI-code element: a
  # test that wants its procedures placed by the classifier turns this flag
  # on and records the data value whose id is `pro_main_code_de_id`;
  # `pass_fixtures` turns it on for every event set that records such a
  # value, so a coded form is never served by metadata that would drop it.
  if (procedure_codes) {
    stages <- md$programs[[1]]$programStages
    at <- which(vapply(stages, function(s) any(vapply(
      s$programStageDataElements, function(pde)
        identical(pde$dataElement$code, "NEOIPC_SURGERY_EMERGENCY_PROCEDURE"),
      logical(1))), logical(1)))
    if (length(at) != 1L)
      rlang::abort("procedure_codes: the surgical stage is not in the program")
    stages[[at]]$programStageDataElements <- c(
      stages[[at]]$programStageDataElements,
      list(list(dataElement = list(
        id = pro_main_code_de_id,
        code = "NEOIPC_SURGERY_MAIN_PROCEDURE_CODE",
        valueType = "TEXT",
        displayName = "NeoIPC Surgery Main procedure code",
        displayShortName = "NeoIPC Surg. Main ICHI",
        displayFormName = "Main procedure code"))))
    md$programs[[1]]$programStages <- stages
  }
  am <- read_fx("antimicrobials.json")
  md$options        <- c(md$options, am$options)
  md$optionGroupSets <- c(md$optionGroupSets, am$optionGroupSets)
  # The sex option set: the baseline program's sex attribute names an option
  # set by id only, so a selected sex never gains factor levels and stays text.
  # Give it a code and two options here, on the same serialization path as every
  # other fixture merge, so the reader pins sex to a factor as a real instance's
  # option set would.
  if (sex) {
    tea <- md$programs[[1]]$programTrackedEntityAttributes
    sex_at <- which(vapply(tea, function(a)
      identical(a$trackedEntityAttribute$code, "NEOIPC_TEA_SEX"), logical(1)))
    tea[[sex_at]]$trackedEntityAttribute$optionSet$code <- "NEOIPC_SEX"
    md$programs[[1]]$programTrackedEntityAttributes <- tea
    md$options <- c(md$options, list(
      list(code = "M", displayName = "Male", displayFormName = "Male",
           sortOrder = 1L, optionSet = list(id = "R2yCnsqxamL", code = "NEOIPC_SEX")),
      list(code = "F", displayName = "Female", displayFormName = "Female",
           sortOrder = 2L, optionSet = list(id = "R2yCnsqxamL", code = "NEOIPC_SEX"))))
  }
  # The reconciliation and NEC/HAP fixtures both carry the shared
  # NEOIPC_YES_NO_NO_FOLLOWUP set, so its rows arrive twice when both
  # flags are on; DHIS2 lists each option once, and a reader that feeds
  # these rows' codes to `factor()` would stop on the duplicated levels.
  option_keys <- vapply(md$options, function(o)
    paste0(o$optionSet$code, ":", o$code), character(1))
  md$options <- md$options[!duplicated(option_keys)]
  md$system$version <- version

  jsonlite::toJSON(md, auto_unbox = TRUE, null = "null")
}

# URL-dispatching mock for the whole import_dhis2() pipeline.
#
# `fixtures` maps endpoint keys — me, metadata, organisationUnits, testUnits
# (the `IsTestunit` follow-up, told apart from the org-unit request by its
# filter on one attribute's value), trackedEntities, enrollments, events — to
# raw JSON text. Returns:
#   * `mock` — pass to httr2::local_mocked_responses()
#   * `urls` — zero-arg accessor returning every request URL seen, in order
#     (used to assert per-version request shapes)
# A request whose URL matches no fixture ABORTS: a NULL return from the mock
# would silently fall through to a real network call, the one failure mode the
# no-real-HTTP test rule must forbid.
# With `honour_fields`, each tracker response keeps only the fields its
# request's `fields` selector names, as a server's does; without it the mock
# serves every fixture whole, whatever the request asks for.
new_dhis2_mock <- function(fixtures, status = list(), honour_fields = FALSE) {
  seen <- character()

  endpoint_of <- function(url) {
    path <- url$path
    if (endsWith(path, "/me")) "me"
    else if (endsWith(path, "/metadata")) "metadata"
    else if (endsWith(path, "/organisationUnits")) {
      filters <- unlist(url$query[names(url$query) == "filter"])
      if (any(grepl("^[^.]+:eq:true$", filters))) "testUnits"
      else "organisationUnits"
    }
    else if (grepl("/tracker/trackedEntities", path, fixed = TRUE))
      "trackedEntities"
    else if (grepl("/tracker/enrollments", path, fixed = TRUE)) "enrollments"
    else if (grepl("/tracker/events", path, fixed = TRUE)) "events"
    else NA_character_
  }

  mock <- function(req) {
    seen[[length(seen) + 1L]] <<- req$url
    key <- endpoint_of(httr2::url_parse(req$url))
    if (is.na(key) || is.null(fixtures[[key]]))
      rlang::abort(paste0("unmocked DHIS2 request: ", req$url))
    # A function-valued fixture is called with the request, so a single
    # endpoint can return per-request bodies — e.g. the /tracker/events
    # per-org-unit fan-out returns each department's own events.
    body <- fixtures[[key]]
    if (is.function(body)) body <- body(req)
    if (honour_fields && key %in% c("trackedEntities", "enrollments", "events"))
      body <- select_requested_fields(
        body, httr2::url_parse(req$url)$query$fields)
    mock_json_response(req$url, body, status[[key]] %||% 200L)
  }

  list(mock = mock, urls = function() seen)
}

# A tracker response body narrowed to a request's `fields` selector: every
# instance of each collection in it keeps only the selected fields.
select_requested_fields <- function(body, fields) {
  if (is.character(body))
    body <- jsonlite::fromJSON(body, simplifyVector = FALSE)
  selector <- parse_fields_selector(fields)
  body <- lapply(body, \(collection)
    if (is.list(collection)) select_fields(collection, selector)
    else collection)
  jsonlite::toJSON(body, auto_unbox = TRUE, null = "null")
}

# Parse a DHIS2 `fields` selector such as `a,b[c,d[e]]` into a named list with
# one entry per selected field: TRUE for a field taken whole, the parsed inner
# selector for one narrowed by brackets.
parse_fields_selector <- function(selector) {
  chars <- strsplit(selector, "", fixed = TRUE)[[1]]
  pos <- 0L
  # Consumes characters up to the `]` closing this level, or to the end;
  # `pos` is shared, so a nested call resumes its caller after the bracket.
  read_level <- function() {
    selected <- list()
    name <- ""
    while (pos < length(chars)) {
      pos <<- pos + 1L
      ch <- chars[[pos]]
      if (ch == "[") {
        selected[[name]] <- read_level()
        name <- ""
      } else if (ch %in% c(",", "]")) {
        if (nzchar(name)) selected[[name]] <- TRUE
        name <- ""
        if (ch == "]") return(selected)
      } else {
        name <- paste0(name, ch)
      }
    }
    if (nzchar(name)) selected[[name]] <- TRUE
    selected
  }
  read_level()
}

# Apply a parsed selector to a parsed JSON value: an object keeps the selected
# fields, each narrowed further where the selector says so; an array applies
# the selector to every element.
select_fields <- function(x, selector) {
  if (!is.list(x))
    return(x)
  if (is.null(names(x)))
    return(lapply(x, select_fields, selector))
  x <- x[intersect(names(x), names(selector))]
  for (field in names(x))
    if (is.list(selector[[field]]))
      x[[field]] <- select_fields(x[[field]], selector[[field]])
  x
}
