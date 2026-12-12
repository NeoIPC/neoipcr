test_that("write_json emits plain JSON for a metadata-shaped list", {
  metadata <- list(
    calculated = as.POSIXct("2026-05-10 12:00:00", tz = "UTC"),
    surveillance_end_from = as.Date("2024-01-01"),
    surveillance_end_to = as.Date("2025-12-31"),
    birth_weight_from = NULL,
    countries = c("DE", "AT"),
    include_test_data = FALSE
  )

  json <- write_json(metadata)
  parsed <- jsonlite::fromJSON(json)

  expect_equal(parsed$surveillance_end_from, "2024-01-01")
  expect_equal(parsed$surveillance_end_to, "2025-12-31")
  expect_equal(parsed$countries, c("DE", "AT"))
  expect_false(parsed$include_test_data)
  expect_match(parsed$calculated, "^2026-05-10T12:00:00")
})

test_that("write_json writes to a file when given a path", {
  path <- withr::local_tempfile(fileext = ".json")
  write_json(list(a = 1L, b = "two"), file = path)

  expect_true(file.exists(path))
  parsed <- jsonlite::fromJSON(path)
  expect_equal(parsed$a, 1L)
  expect_equal(parsed$b, "two")
})

test_that("write_json writes LF line endings and no BOM on every platform", {
  # R translates LF to CRLF in text mode on Windows, so passing a path straight to writeLines()
  # emits CRLF there. The bytes are read by other languages (the .NET reporting service, JS
  # tooling), so they must not depend on the platform that produced them. Asserted on the raw
  # bytes rather than via readLines(), which normalizes line endings and would pass either way.
  path <- withr::local_tempfile(fileext = ".json")
  write_json(list(a = 1L, b = "two"), file = path, pretty = TRUE)

  bytes <- readBin(path, "raw", file.size(path))

  expect_false(as.raw(0x0D) %in% bytes)
  expect_true(as.raw(0x0A) %in% bytes)
  expect_false(identical(bytes[seq_len(3)], as.raw(c(0xEF, 0xBB, 0xBF))))
})

test_that("write_json preserves character vectors as JSON arrays", {
  json <- write_json(list(countries = c("DE", "AT", "CH")))
  parsed <- jsonlite::fromJSON(json)
  expect_equal(parsed$countries, c("DE", "AT", "CH"))
})

test_that("write_json emits NA as null", {
  json <- write_json(list(value = NA_integer_))
  parsed <- jsonlite::fromJSON(json)
  expect_null(parsed$value)
})

test_that("a serialized reference table by infection type gives a share a type lacks as null", {
  # A sepsis and a pneumonia tested positive name an infectious agent; a
  # second pneumonia is not tested.
  ds <- make_infection_calc_test_ds(
    forms = tibble::tibble(
      event_type_key              = c("bsi", "hap", "hap"),
      microbiological_test_result = c(NA, "1", "-1")),
    findings = tibble::tibble(
      form = 1:2, secondary_bsi = FALSE, pathogen_key = 1L))

  json <- write_json(calculate_reference_data(ds, use_cache = FALSE)$
                       infectious_agent_detection_rate_per_inf_type_table)
  records <- jsonlite::parse_json(json)

  expect_equal(vapply(records, \(r) r$inf, character(1)),
               c("bsi", "hap", "ssi"))
  hap <- records[[2]]
  expect_equal(c(hap$n, hap$tested, hap$total), c(1L, 1L, 2L))
  expect_equal(c(hap$pooled, hap$tested_pooled), c(100, 50))
  # No department reaches the minimum of 5, and the number entering is given
  # all the same.
  expect_equal(c(hap$quartile_departments, hap$tested_quartile_departments),
               c(0L, 0L))
  bsi <- records[[1]]
  expect_equal(c(bsi$n, bsi$tested, bsi$total), c(1L, 1L, 1L))
  expect_true(all(c("tested_pooled", "tested_q1",
                    "tested_quartile_departments") %in% names(bsi)))
  expect_null(bsi$tested_pooled)
  expect_null(bsi$tested_q1)
  expect_null(bsi$tested_quartile_departments)
  expect_equal(bsi$quartile_departments, 0L)
})

test_that("serialized reference metadata names neither the exception records nor the departments", {
  ds <- make_calc_test_ds()
  ds$metadata$dataset_options$department_filter <- "DEPT_ONLY"
  ds$metadata$dataset_options$include_invalid_patients <- tibble::tibble(
    RULE_ID           = 3L,
    NEOIPC_PATIENT_ID = "PAT_LISTED",
    ENROLMENT_DATE    = as.Date("2024-02-29"),
    EVENT_TYPE        = NA_character_,
    EVENT_DATE        = as.Date(NA))

  json <- write_json(calculate_reference_data(ds, use_cache = FALSE)$metadata)

  expect_false(grepl("PAT_LISTED", json, fixed = TRUE))
  expect_false(grepl("2024-02-29", json, fixed = TRUE))
  expect_false(grepl("DEPT_ONLY", json, fixed = TRUE))
  expect_true(grepl("exception_list_applied", json, fixed = TRUE))
})

test_that("the withheld index serializes as coordinates only and carries no value", {
  # A withheld cell rides in the JSON only as its coordinate, so the dataset
  # the reporting service binds cannot leak what the report withholds.
  index <- neoipcr:::withheld_index() |>
    neoipcr:::withheld_mark("birth_weight_figure", part = "density") |>
    neoipcr:::withheld_mark("n_infections", part = "q1",
                            keys = c(inf_type = "ssi"))

  parsed <- jsonlite::fromJSON(write_json(index))

  # Only coordinates: no column can carry a withheld value.
  expect_setequal(names(parsed),
                  c("cell", "table", "part", "key_column", "key_value"))
  # The coordinates themselves ride, key columns and values included.
  expect_equal(parsed$table, c("birth_weight_figure", "n_infections"))
  expect_equal(parsed$part, c("density", "q1"))
  expect_equal(parsed$key_column, c(NA_character_, "inf_type"))
  expect_equal(parsed$key_value, c(NA_character_, "ssi"))
})

test_that("a freshly calculated dataset serializes its empty withheld index as an empty array", {
  # A calculated dataset carries the withheld index with no coordinates; its
  # wire form is the JSON empty array, and the dataset passes write_json's
  # check because no marked cell holds a value.
  ref <- calculate_reference_data(make_calc_test_ds(), use_cache = FALSE)
  json <- as.character(write_json(ref))
  expect_match(json, '"withheld"\\s*:\\s*\\[\\]')
})

test_that("a withheld dataset serializes the coordinates and never the blanked figures", {
  # The reporting service binds a serialized dataset: it must see the
  # coordinates, and the write itself proves the invariant — the guard runs
  # before the first byte. The index block carries no column that could hold
  # a value.
  ds <- withhold_cells(
    calculate_department_data(make_calc_test_ds(), use_cache = FALSE),
    "incidence_density_rate_table", keys = c(inf = "bsi"))
  json <- write_json(ds)
  parsed <- jsonlite::fromJSON(json)

  expect_equal(parsed$withheld$table, "incidence_density_rate_table")
  expect_equal(parsed$withheld$key_column, "inf")
  expect_equal(parsed$withheld$key_value, "bsi")
  expect_named(parsed$withheld,
               c("cell", "table", "part", "key_column", "key_value"))
  # The blanked measures reach the wire as null, which `fromJSON` reads back as
  # no number: the withheld row carries none of n, pooled, or the interval
  # bounds, while another infectious agent keeps its figures.
  idrt <- parsed$incidence_density_rate_table
  bi <- which(as.character(idrt$inf) == "bsi")
  expect_true(all(is.na(unlist(idrt[bi, c("n", "pooled", "ci_lower", "ci_upper")]))))
  expect_true(any(!is.na(unlist(idrt[-bi, c("n", "pooled", "ci_lower", "ci_upper")]))))
})

test_that("a withheld figure serializes every piece's measures as null and keeps its axes", {
  # The reporting service must see a withheld figure's parameters and scale as
  # null too, and only the two subplots keep the x axis they would draw.
  ds <- withhold_cells(
    calculate_department_data(make_calc_test_ds(), use_cache = FALSE),
    "birth_weight_figure")
  fig <- jsonlite::fromJSON(write_json(ds))$birth_weight_figure
  # location_parameters (q1, q2, q3, mean) and scale (min, max) are all measures.
  expect_false(any(!is.na(unlist(fig$location_parameters))))
  expect_false(any(!is.na(unlist(fig$scale))))
  # The density and frequency pieces keep their x column; their measures are null.
  expect_true(all(!is.na(fig$density$birth_weight)))
  expect_false(any(!is.na(fig$density$density)))
  expect_true(all(!is.na(fig$frequency$birth_weight_cat)))
  expect_false(any(!is.na(fig$frequency$n)))
})

test_that("write_json refuses a dataset that marks a cell it still holds a value for", {
  # The guard sits where the dataset is serialized: a mark that did not come
  # from `withhold_cells()` must not turn into a file that carries the
  # withheld count beside its coordinate.
  ds <- calculate_department_data(make_calc_test_ds(), use_cache = FALSE)
  ds$withheld <- neoipcr:::withheld_mark(
    ds$withheld, "incidence_density_rate_table", keys = c(inf = "bsi"))
  expect_error(write_json(ds), class = "neoipcr_withheld_value")
})

test_that("the benchmark serializes its withheld accounts as an empty array or an object keyed by dataset", {
  # `validationSummary` and `reconciliationSummary` take the same two shapes:
  # no dataset carrying the slot gives the JSON empty array, one carrying it
  # gives an object under its name.
  ds <- make_calc_test_ds()
  own <- calculate_department_data(ds, use_cache = FALSE)
  ref <- calculate_reference_data(ds, use_cache = FALSE)
  empty_json <- as.character(write_json(get_benchmark_data(own = own, ref = ref)))
  expect_match(empty_json, '"withheld"\\s*:\\s*\\[\\]')

  marked <- get_benchmark_data(
    own = withhold_cells(own, "n_patients", part = "total"),
    ref = ref)
  parsed <- jsonlite::fromJSON(as.character(write_json(marked)))
  expect_equal(names(parsed$withheld), "own")
  expect_equal(parsed$withheld$own$table, "n_patients")
})

test_that("write_json serializes the stored SSI attribution of a dataset that carries one", {
  ds <- attrib_ds(procedures = list(attrib_procedure(day = 10L)))
  ds$ssiAttribution <- attrib_slot_row(event_key = 2L, day = 15L,
                                       attributed_key = 1L, sec_bsi = "1")

  # The slot member as the dataset carries it: the fixture metadata holds the
  # server's system identifier as a `UUID`, which `write_json()` has never
  # serialized; the member's own shape is what the consumer binds.
  json <- write_json(list(ssiAttribution = ds$ssiAttribution))
  parsed <- jsonlite::fromJSON(as.character(json))$ssiAttribution
  loose <- jsonlite::fromJSON(as.character(json), simplifyVector = FALSE)
  row <- loose$ssiAttribution[[1L]]
  expect_equal(names(row), names(ds$ssiAttribution), ignore_attr = TRUE)

  expect_equal(nrow(parsed), 1L)
  expect_equal(as.logical(parsed$from_other_period), TRUE)
  expect_equal(as.character(parsed$occurredAt), "2024-01-16")
  expect_equal(as.character(parsed$sec_bsi), "1")
})
