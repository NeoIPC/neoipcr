# Tests for R/calc-api.R: the withheld-figure representation, the
# withhold_cells() operation that blanks a cell and records its coordinate,
# and the checks that refuse a marked cell still holding a value.

# --- The withheld-figure representation --------------------------------------

# A withheld figure is named by its coordinate — the table it belongs to, the
# part of it withheld, and the row's key columns — never by its values.

# --- Withholding cells: blanking, coverage, and the guard --------------------

test_that("a withheld index begins as an empty frame of the coordinate columns", {
  index <- neoipcr:::withheld_index()
  expect_s3_class(index, "data.frame")
  expect_named(index, c("cell", "table", "part", "key_column", "key_value"))
  expect_identical(index$cell, integer())
  expect_identical(index$table, character())
  expect_identical(nrow(index), 0L)
})

test_that("the withheld index holds coordinates only, with no column for a value", {
  index <- neoipcr:::withheld_index() |>
    neoipcr:::withheld_mark("birth_weight_figure", part = "density")
  expect_named(index, c("cell", "table", "part", "key_column", "key_value"))
})

test_that("withheld_mark records a part of a table that has no row key", {
  index <- neoipcr:::withheld_mark(NULL, "n_patients", part = "q2")
  expect_identical(nrow(index), 1L)
  expect_identical(index$cell, 1L)
  expect_identical(index$table, "n_patients")
  expect_identical(index$part, "q2")
  expect_identical(index$key_column, NA_character_)
  expect_identical(index$key_value, NA_character_)
})

test_that("withheld_mark records a row once per key column, sharing one cell", {
  index <- neoipcr:::withheld_mark(
    NULL, "incidence_density_rate_table",
    keys = c(inf = "bsi", department_key = "DEP_3"))
  expect_identical(nrow(index), 2L)
  expect_identical(index$cell, c(1L, 1L))
  expect_identical(index$table, c("incidence_density_rate_table",
                                  "incidence_density_rate_table"))
  expect_identical(index$part, c("", ""))
  expect_identical(index$key_column, c("inf", "department_key"))
  expect_identical(index$key_value, c("bsi", "DEP_3"))
})

test_that("successive marks number each cell apart", {
  index <- neoipcr:::withheld_index() |>
    neoipcr:::withheld_mark("n_patients", part = "q2") |>
    neoipcr:::withheld_mark("n_infections", part = "q1",
                            keys = c(inf_type = "ssi", department_key = "D1"))
  expect_identical(index$cell, c(1L, 2L, 2L))
})

test_that("withheld_is_withheld matches a coordinate by its whole key set", {
  index <- neoipcr:::withheld_mark(
    NULL, "incidence_density_rate_table",
    keys = c(inf = "bsi", department_key = "DEP_3"))
  expect_true(neoipcr:::withheld_is_withheld(
    index, "incidence_density_rate_table",
    keys = c(inf = "bsi", department_key = "DEP_3")))
  expect_true(neoipcr:::withheld_is_withheld(
    index, "incidence_density_rate_table",
    keys = c(department_key = "DEP_3", inf = "bsi")))
  expect_false(neoipcr:::withheld_is_withheld(
    index, "incidence_density_rate_table", keys = c(inf = "bsi")))
  expect_false(neoipcr:::withheld_is_withheld(
    index, "incidence_density_rate_table",
    keys = c(inf = "hap", department_key = "DEP_3")))
})

test_that("the part tells one withheld measure of a cell from another", {
  index <- neoipcr:::withheld_mark(NULL, "n_infections", part = "q1",
                                   keys = c(inf_type = "ssi"))
  expect_true(neoipcr:::withheld_is_withheld(
    index, "n_infections", part = "q1", keys = c(inf_type = "ssi")))
  expect_false(neoipcr:::withheld_is_withheld(
    index, "n_infections", part = "q2", keys = c(inf_type = "ssi")))
  expect_false(neoipcr:::withheld_is_withheld(index, "n_patients", part = "q2"))
})

test_that("withheld_mark refuses a key that names no column", {
  expect_error(neoipcr:::withheld_mark(NULL, "n_infections", keys = c("ssi")),
               class = "neoipcr_withheld_keys")
  expect_error(
    neoipcr:::withheld_mark(NULL, "n_infections",
                            keys = c(inf_type = "ssi", "x")),
    class = "neoipcr_withheld_keys")
})

test_that("withheld_mark records a withheld row whose key value is NA", {
  index <- neoipcr:::withheld_mark(
    NULL, "incidence_density_rate_table",
    keys = c(inf = "bsi", department_key = NA))
  expect_identical(index$key_column, c("inf", "department_key"))
  expect_identical(index$key_value, c("bsi", NA_character_))
  expect_true(neoipcr:::withheld_is_withheld(
    index, "incidence_density_rate_table",
    keys = c(inf = "bsi", department_key = NA)))
  expect_false(neoipcr:::withheld_is_withheld(
    index, "incidence_density_rate_table", keys = c(inf = "bsi")))
})

test_that("an NA key value is not the literal string NA", {
  na <- neoipcr:::withheld_mark(NULL, "n_infections", part = "q1",
                                keys = c(inf_type = NA))
  literal <- neoipcr:::withheld_mark(NULL, "n_infections", part = "q1",
                                     keys = c(inf_type = "NA"))
  expect_false(neoipcr:::withheld_is_withheld(
    na, "n_infections", part = "q1", keys = c(inf_type = "NA")))
  expect_false(neoipcr:::withheld_is_withheld(
    literal, "n_infections", part = "q1", keys = c(inf_type = NA)))
})

test_that("a key value equal to a control character is not a missing key value", {
  # A coordinate tells a value from a missing one by content, never by any
  # reserved character: the literal U+0001 is a real value, so it never stands
  # for a missing key value, nor the missing key value for it.
  sentinel <- neoipcr:::withheld_mark(NULL, "n_infections", part = "q1",
                                      keys = c(inf_type = "\u0001"))
  missing <- neoipcr:::withheld_mark(NULL, "n_infections", part = "q1",
                                     keys = c(inf_type = NA))
  expect_false(neoipcr:::withheld_is_withheld(
    sentinel, "n_infections", part = "q1", keys = c(inf_type = NA)))
  expect_false(neoipcr:::withheld_is_withheld(
    missing, "n_infections", part = "q1", keys = c(inf_type = "\u0001")))
  expect_true(neoipcr:::withheld_is_withheld(
    sentinel, "n_infections", part = "q1", keys = c(inf_type = "\u0001")))
  expect_true(neoipcr:::withheld_is_withheld(
    missing, "n_infections", part = "q1", keys = c(inf_type = NA)))
})

test_that("a restored index row with a missing part matches no key-less query", {
  # An index can hold a row the writers never mark, such as one whose part is
  # missing; a query that names no key column must not answer TRUE for a cell
  # that was never withheld.
  restored <- tibble::tibble(
    cell = 1L, table = "surgery_rate_table", part = NA_character_,
    key_column = "department_key", key_value = "D1")
  expect_false(neoipcr:::withheld_is_withheld(
    restored, "surgery_rate_table", part = ""))
})

test_that("a restored index row with a missing table matches no key-less query", {
  # The counterpart of the missing-part row: an index row whose table is
  # missing must not answer a query naming a concrete table.
  restored <- tibble::tibble(
    cell = 1L, table = NA_character_, part = "q1",
    key_column = "department_key", key_value = "D1")
  expect_false(neoipcr:::withheld_is_withheld(
    restored, "n_patients", part = "q1"))
})

test_that("a coordinate is told by its whole key set, not a flattened one", {
  # The signature keeps a column apart from its value by their lengths, so a
  # colon inside a key column cannot move the boundary between one coordinate's
  # column and another's value: two cells that a flattened column:value join
  # would give one encoding are still told apart.
  a <- neoipcr:::withheld_mark(NULL, "n_infections", part = "q1",
                               keys = c("a:1" = "x", b = "2"))
  b <- neoipcr:::withheld_mark(NULL, "n_infections", part = "q1",
                               keys = c(a = "1:x", b = "2"))
  expect_true(neoipcr:::withheld_is_withheld(
    a, "n_infections", part = "q1", keys = c("a:1" = "x", b = "2")))
  expect_false(neoipcr:::withheld_is_withheld(
    a, "n_infections", part = "q1", keys = c(a = "1:x", b = "2")))
  expect_true(neoipcr:::withheld_is_withheld(
    b, "n_infections", part = "q1", keys = c(a = "1:x", b = "2")))
  expect_false(neoipcr:::withheld_is_withheld(
    b, "n_infections", part = "q1", keys = c("a:1" = "x", b = "2")))
})

test_that("a withheld coordinate must name a concrete slot and part", {
  expect_error(neoipcr:::withheld_mark(NULL, NA_character_, part = "q2"),
               class = "neoipcr_withheld_coordinate")
  expect_error(
    neoipcr:::withheld_mark(NULL, "n_patients", part = NA_character_),
    class = "neoipcr_withheld_coordinate")
  index <- neoipcr:::withheld_mark(NULL, "n_patients", part = "q2")
  expect_false(neoipcr:::withheld_is_withheld(index, NA_character_, part = "q2"))
  expect_false(
    neoipcr:::withheld_is_withheld(index, "n_patients", part = NA_character_))
})

test_that("get_benchmark_data carries each dataset's withheld coordinates under its name", {
  ds <- make_calc_test_ds()
  own <- calculate_department_data(ds, use_cache = FALSE)
  ref <- calculate_reference_data(ds, use_cache = FALSE)
  own <- withhold_cells(own, "n_patients", part = "total")
  ref <- withhold_cells(ref, "birth_weight_figure",
                        part = "location_parameters")

  benchmark <- get_benchmark_data(own = own, ref = ref)
  expect_named(benchmark$withheld, c("own", "ref"))

  expect_true(neoipcr:::withheld_is_withheld(
    benchmark$withheld$own, "n_patients", part = "total"))
  expect_true(neoipcr:::withheld_is_withheld(
    benchmark$withheld$ref, "birth_weight_figure", part = "location_parameters"))
  expect_false(neoipcr:::withheld_is_withheld(
    benchmark$withheld$ref, "birth_weight_figure", part = "density"))
})

test_that("a dataset without a withheld index contributes no withheld entry to the benchmark", {
  ds <- make_calc_test_ds()
  own <- calculate_department_data(ds, use_cache = FALSE)
  ref <- calculate_reference_data(ds, use_cache = FALSE)
  # NEOIPC-PERMANENT(dataset-format): a dataset serialized before the
  # `withheld` slot existed carries no element there, and a file on disk
  # outlives the code that wrote it; the benchmark gives it no entry.
  # As such a dataset: no `withheld` element.
  ref$withheld <- NULL
  own <- withhold_cells(own, "n_patient_days", part = "total")

  benchmark <- get_benchmark_data(own = own, ref = ref)

  expect_named(benchmark$withheld, "own")
})

test_that("calculate_reference_data and calculate_department_data carry an empty withheld index", {
  ds <- make_calc_test_ds()
  own <- calculate_department_data(ds, use_cache = FALSE)
  ref <- calculate_reference_data(ds, use_cache = FALSE)
  for (calculated in list(own, ref)) {
    expect_true("withheld" %in% names(calculated))
    expect_identical(calculated$withheld, neoipcr:::withheld_index())
  }
})

test_that("a withheld row covers every figure under it and a whole-table mark every row", {
  # A reader asking about one figure of a withheld row must never hear "not
  # withheld": a mark answers for everything its coordinate names.
  row <- neoipcr:::withheld_mark(
    NULL, "incidence_density_rate_table", keys = c(inf = "bsi"))
  expect_true(neoipcr:::withheld_is_withheld(
    row, "incidence_density_rate_table", part = "n", keys = c(inf = "bsi")))
  expect_true(neoipcr:::withheld_is_withheld(
    row, "incidence_density_rate_table", part = "ci_upper",
    keys = c(inf = "bsi")))
  expect_false(neoipcr:::withheld_is_withheld(
    row, "incidence_density_rate_table", part = "n", keys = c(inf = "hap")))
  part <- neoipcr:::withheld_mark(
    NULL, "incidence_density_rate_table", part = "n", keys = c(inf = "bsi"))
  expect_false(neoipcr:::withheld_is_withheld(
    part, "incidence_density_rate_table", keys = c(inf = "bsi")))
  whole <- neoipcr:::withheld_mark(NULL, "incidence_density_rate_table")
  expect_true(neoipcr:::withheld_is_withheld(
    whole, "incidence_density_rate_table", part = "n", keys = c(inf = "hap")))
})

test_that("withheld_mark takes a factor key by its label and refuses any other type", {
  # A factor taken by `as.character()` stores its integer code where the row
  # shows a name, and a double would store "1e+05" where it shows 100000.
  index <- neoipcr:::withheld_mark(
    NULL, "incidence_density_rate_table",
    keys = c(inf = factor("bsi", levels = c("si", "bsi"))))
  expect_identical(index$key_value, "bsi")
  expect_true(neoipcr:::withheld_is_withheld(
    index, "incidence_density_rate_table", keys = c(inf = "bsi")))
  expect_error(neoipcr:::withheld_mark(NULL, "n_infections", keys = c(inf_type = 1L)),
               class = "neoipcr_withheld_keys")
})

test_that("withhold_cells blanks the row's measures and keeps what places the row", {
  own <- calculate_department_data(make_calc_test_ds(), use_cache = FALSE)
  before <- own$incidence_density_rate_table
  bi <- which(as.character(before$inf) == "bsi")
  # The withheld row must have held a value before, or the NA below proves
  # nothing: a green run on an empty fixture cell would not show blanking.
  expect_false(any(is.na(unlist(
    before[bi, c("n", "pooled", "ci_lower", "ci_upper")]))))
  own <- withhold_cells(own, "incidence_density_rate_table",
                        keys = c(inf = "bsi"))

  row <- own$incidence_density_rate_table
  i <- which(as.character(row$inf) == "bsi")
  expect_true(all(is.na(unlist(row[i, c("n", "pooled", "ci_lower", "ci_upper")]))))
  expect_equal(as.character(row$inf), as.character(before$inf))
  expect_equal(row$n[-i], before$n[-i])
  expect_true(neoipcr:::withheld_is_withheld(
    own$withheld, "incidence_density_rate_table", part = "n",
    keys = c(inf = "bsi")))
  expect_error(neoipcr:::check_neoipcr_rep_ds(own), NA)
})

test_that("withhold_cells blanks one named measure under a part coordinate", {
  own <- calculate_department_data(make_calc_test_ds(), use_cache = FALSE)
  bi <- which(as.character(own$incidence_density_rate_table$inf) == "bsi")
  expect_false(is.na(own$incidence_density_rate_table$ci_upper[bi]))
  own <- withhold_cells(own, "incidence_density_rate_table", part = "ci_upper",
                        keys = c(inf = "bsi"))
  row <- own$incidence_density_rate_table
  i <- which(as.character(row$inf) == "bsi")
  expect_true(is.na(row$ci_upper[i]))
  expect_false(is.na(row$pooled[i]))
})

test_that("withhold_cells blanks a figure part's measures and keeps its axis", {
  own <- calculate_department_data(make_calc_test_ds(), use_cache = FALSE)
  expect_false(all(is.na(own$birth_weight_figure$density$density)))
  own <- withhold_cells(own, "birth_weight_figure", part = "density")
  density <- own$birth_weight_figure$density
  expect_true(all(is.na(density$density)))
  expect_gt(nrow(density), 0L)
  expect_false(any(is.na(density$birth_weight)))
  other <- own$birth_weight_figure$frequency
  expect_false(any(is.na(other$n)))
})

test_that("withholding a whole figure blanks every measure of every piece and keeps only the axes", {
  own <- calculate_department_data(make_calc_test_ds(), use_cache = FALSE)
  # The pieces must carry values before, so the NA below shows the withholding.
  expect_false(any(is.na(unlist(own$birth_weight_figure$location_parameters))))
  expect_false(any(is.na(unlist(own$birth_weight_figure$scale))))
  own <- withhold_cells(own, "birth_weight_figure")
  fig <- own$birth_weight_figure
  # location_parameters (q1, q2, q3, mean) and scale (min, max) are all measures:
  # withheld whole, first columns included.
  expect_true(all(is.na(unlist(fig$location_parameters))))
  expect_true(all(is.na(unlist(fig$scale))))
  # Only the density and frequency pieces keep their x axis; their measures blank.
  expect_false(any(is.na(fig$density$birth_weight)))
  expect_true(all(is.na(fig$density$density)))
  expect_false(any(is.na(fig$frequency$birth_weight_cat)))
  expect_true(all(is.na(fig$frequency$n)))
  expect_error(neoipcr:::check_neoipcr_rep_ds(own), NA)
})

test_that("a keyless whole-column mark covers a keyed query for that measure", {
  own <- calculate_department_data(make_calc_test_ds(), use_cache = FALSE)
  bi <- which(as.character(own$incidence_density_rate_table$inf) == "bsi")
  expect_false(is.na(own$incidence_density_rate_table$n[bi]))
  # No key: the whole `n` column is withheld, every infectious agent included.
  own <- withhold_cells(own, "incidence_density_rate_table", part = "n")
  row <- own$incidence_density_rate_table
  expect_true(all(is.na(row$n)))
  # The predicate must report the withheld value under a keyed query, not only
  # for the empty coordinate that wrote the mark.
  expect_true(neoipcr:::withheld_is_withheld(
    own$withheld, "incidence_density_rate_table", part = "n",
    keys = c(inf = "bsi")))
})

test_that("a key naming a subset of the key columns blanks every matching row and reports a fuller key withheld", {
  # A key naming only some of the slot's key columns is a mark on the rows that
  # carry that value, not a single row. It must blank every row it matches and
  # the predicate must answer TRUE for a fuller key of any of them, or a reader
  # takes a blanked figure for one the reference lacks.
  own <- calculate_department_data(make_calc_test_ds(), use_cache = FALSE)
  rt <- own$resistance_test_rate_table
  matched <- which(as.character(rt$cond) == "routine")
  other <- which(as.character(rt$cond) != "routine")
  expect_gt(length(matched), 1L)
  expect_gt(length(other), 0L)
  expect_true(any(!is.na(rt$n[matched])))
  # The fuller `(abr, cond)` keys are taken before the blanking, so the
  # predicate check does not depend on it keeping the identity columns.
  full_keys <- lapply(matched, function(i)
    c(abr = as.character(rt$abr[i]), cond = as.character(rt$cond[i])))

  own <- withhold_cells(own, "resistance_test_rate_table", keys = c(cond = "routine"))
  rt2 <- own$resistance_test_rate_table
  expect_true(all(is.na(rt2$n[matched])))
  expect_true(all(is.na(rt2$pooled[matched])))
  for (k in full_keys) {
    expect_true(neoipcr:::withheld_is_withheld(
      own$withheld, "resistance_test_rate_table", part = "n", keys = k))
  }
  expect_identical(rt2$n[other], rt$n[other])
})

test_that("withhold_cells refuses a coordinate whose key names no row", {
  own <- calculate_department_data(make_calc_test_ds(), use_cache = FALSE)
  # A real key column naming no row of the slot: the mark would cover nothing
  # while the row meant keeps its figures.
  expect_error(
    withhold_cells(own, "incidence_density_rate_table",
                   keys = c(inf = "nonexistent_agent")),
    class = "neoipcr_withheld_no_row")
})

test_that("withhold_cells blanks a bare scalar count and serializes it as null", {
  # n_departments is a single integer, not a table or a figure: withholding it
  # blanks the scalar and records the slot's own coordinate. A scalar has no
  # rows to key and no named measure beyond the count itself.
  own <- calculate_department_data(make_calc_test_ds(), use_cache = FALSE)
  expect_true(rlang::is_scalar_integer(own$n_departments))
  withheld <- withhold_cells(own, "n_departments")
  expect_true(is.na(withheld$n_departments))
  expect_error(neoipcr:::check_neoipcr_rep_ds(withheld), NA)
  parsed <- jsonlite::fromJSON(as.character(write_json(withheld)))
  expect_null(parsed$n_departments)
  expect_equal(unname(parsed$withheld$table), "n_departments")
  expect_error(withhold_cells(own, "n_departments", part = "q1"),
               class = "neoipcr_withheld_part")
  expect_error(withhold_cells(own, "n_departments",
                              keys = c(inf = "bsi")),
               class = "neoipcr_withheld_keys")
})

test_that("withhold_cells reports a bad coordinate as a user error, not a bug", {
  # A person drives withhold_cells() with `table`, `part`, and `keys`; a mistake
  # in one is their error to read, not a fault to report to the authors. None of
  # these refusals may carry rlang's internal-error note.
  own <- calculate_department_data(make_calc_test_ds(), use_cache = FALSE)
  cnd <- tryCatch(withhold_cells(own, c("n_patients", "n_infections")),
                  error = function(e) e)
  expect_s3_class(cnd, "neoipcr_withheld_coordinate")
  expect_false(grepl("internal error", conditionMessage(cnd)))
  cnd <- tryCatch(withhold_cells(own, "n_infections", keys = c(inf_type = 2L)),
                  error = function(e) e)
  expect_s3_class(cnd, "neoipcr_withheld_keys")
  expect_false(grepl("internal error", conditionMessage(cnd)))
  cnd <- tryCatch(withhold_cells(own, "n_infections", keys = c(2L)),
                  error = function(e) e)
  expect_s3_class(cnd, "neoipcr_withheld_keys")
  expect_false(grepl("internal error", conditionMessage(cnd)))
})

test_that("withhold_cells refuses the validation and reconciliation summaries", {
  # Only the report's figures, tables, and counts are withholdable. A summary
  # has no figure to blank, so a mark on one would blank its id and leave a row
  # that names nothing; the slot is refused rather than accepted.
  own <- calculate_department_data(make_calc_test_ds(), use_cache = FALSE)
  expect_true("validationSummary" %in% names(own))
  expect_error(withhold_cells(own, "validationSummary"),
               class = "neoipcr_withheld_table",
               regexp = "cannot be withheld")
  expect_error(withhold_cells(own, "reconciliationSummary"),
               class = "neoipcr_withheld_table",
               regexp = "cannot be withheld")
})

test_that("a single infectious-agent row and a single resistance row can be withheld", {
  ds <- calculate_department_data(make_calc_test_ds(), use_cache = FALSE)

  # An infectious-agent row is named by its identity: withhold one by abr and
  # node_id together, keep the row standing, blank its measures, and leave the
  # identity columns the report draws the tree from.
  ia <- ds$infectious_agent_resistance_rate_table
  i <- which(!is.na(ia$node_id) & !is.na(ia$total) & ia$total > 0L)[1]
  key <- c(abr = as.character(ia$abr[i]), node_id = ia$node_id[i])
  before_total <- ia$total[i]
  ia2 <- withhold_cells(
    ds, "infectious_agent_resistance_rate_table", keys = key)$
    infectious_agent_resistance_rate_table
  expect_gt(before_total, 0L)
  expect_identical(ia2$total[i], NA_integer_)
  expect_true(is.na(ia2$pooled[i]))
  expect_equal(as.character(ia2$node_id), as.character(ia$node_id))

  # The resistance-rate table names a row by abr and condition together.
  rt <- ds$resistance_test_rate_table
  j <- which(!is.na(rt$total))[1]
  rkey <- c(abr = as.character(rt$abr[j]), cond = as.character(rt$cond[j]))
  expect_false(is.na(rt$n[j]))
  rt2 <- withhold_cells(ds, "resistance_test_rate_table", keys = rkey)$
    resistance_test_rate_table
  expect_true(is.na(rt2$n[j]))
  expect_equal(as.character(rt2$abr), as.character(rt$abr))
})

test_that("the withheld check refuses a whole-row mark whose surviving measure is logical, apart from the blanking", {
  # The check is independent of the blanking rule: a logical measure that is
  # neither a declared key nor a row-layout column is one it must require
  # missing under a whole-row mark. The blanking already passed this column over
  # — it was not there when the row was blanked — so the check must refuse the
  # dataset by its own rule.
  ds <- calculate_department_data(make_calc_test_ds(), use_cache = FALSE)
  slot <- "incidence_density_rate_table"
  bi <- which(as.character(ds[[slot]]$inf) == "bsi")
  expect_false(is.na(ds[[slot]]$n[bi]))
  # Blank the row the faithful way first, so its measures are already missing and
  # the only value the withheld row can still carry is the logical measure added
  # next: that isolates the check's handling of a non-numeric measure, the numeric
  # refusal it already makes masked out.
  ds <- withhold_cells(ds, slot, keys = c(inf = "bsi"))
  expect_true(is.na(ds[[slot]]$n[bi]))
  ds[[slot]]$flag <- TRUE
  expect_error(neoipcr:::check_neoipcr_rep_ds(ds), class = "neoipcr_withheld_value")
})

test_that("a withheld antibiotic row keeps its display label, row type, and AWaRe class", {
  # A withheld row keeps the columns that name it: the report prints the
  # department's own figures in that row beside the note that the reference
  # withholds it, so the row's labels must survive the blanking that takes its
  # measures.
  ds <- calculate_department_data(make_calc_test_ds(), use_cache = FALSE)
  ab <- ds$antibiotic_utilization_table
  i <- which(ab$row_type == "substance" & !is.na(ab$n))[1]
  expect_gt(i, 0L)
  keys <- c(row_id = ab$row_id[i], atc5_group = ab$atc5_group[i])
  expect_false(is.na(ab$aware[i]))
  own <- withhold_cells(ds, "antibiotic_utilization_table", keys = keys)
  kept <- own$antibiotic_utilization_table
  expect_true(is.na(kept$n[i]))
  expect_equal(as.character(kept$display_name), as.character(ab$display_name))
  expect_equal(as.character(kept$row_type), as.character(ab$row_type))
  expect_equal(as.character(kept$aware), as.character(ab$aware))
  expect_error(neoipcr:::check_neoipcr_rep_ds(own), NA)
})

test_that("the withheld check refuses a whole figure whose measures survive, apart from the blanking", {
  # The invariant the check guards, asserted independently of the blanking rule:
  # a whole-figure mark placed without blanking leaves the quartiles and the min
  # and max valued, and the check names them from its own must-be-missing rule.
  ds <- calculate_department_data(make_calc_test_ds(), use_cache = FALSE)
  expect_false(all(is.na(unlist(ds$birth_weight_figure$location_parameters))))
  expect_false(all(is.na(unlist(ds$birth_weight_figure$scale))))
  ds$withheld <- neoipcr:::withheld_mark(ds$withheld, "birth_weight_figure")
  expect_error(neoipcr:::check_neoipcr_rep_ds(ds), class = "neoipcr_withheld_value")
})

test_that("withhold_cells blanks a whole row's measures and a whole keyless slot", {
  own <- calculate_department_data(make_calc_test_ds(), use_cache = FALSE)
  bi <- which(own$n_infections$inf_type == "bsi")
  expect_false(is.na(own$n_infections$total[bi]))
  own <- withhold_cells(own, "n_infections", keys = c(inf_type = "bsi"))
  n_inf <- own$n_infections
  i <- which(n_inf$inf_type == "bsi")
  expect_true(all(is.na(n_inf$total[i])))
  expect_false(any(is.na(n_inf$total[-i])))
  expect_false(any(is.na(n_inf$inf_type)))
  own2 <- calculate_department_data(make_calc_test_ds(), use_cache = FALSE)
  expect_false(all(is.na(unlist(own2$n_surgical_patients))))
  own2 <- withhold_cells(own2, "n_surgical_patients")
  expect_true(all(is.na(unlist(own2$n_surgical_patients))))
})

test_that("withhold_cells refuses an unknown part, an unknown key column, and an unknown slot", {
  own <- calculate_department_data(make_calc_test_ds(), use_cache = FALSE)
  expect_error(
    withhold_cells(own, "incidence_density_rate_table", part = "nope",
                   keys = c(inf = "bsi")),
    class = "neoipcr_withheld_part")
  expect_error(
    withhold_cells(own, "incidence_density_rate_table",
                   keys = c(inf = "bsi", department_key = "D1")),
    class = "neoipcr_withheld_keys")
  expect_error(withhold_cells(own, "no_such_slot"),
               class = "neoipcr_withheld_table")
})

test_that("withhold_cells refuses a part naming a key column and blanks a whole count-table mark", {
  own <- calculate_department_data(make_calc_test_ds(), use_cache = FALSE)
  # A key column places the row and is never blanked, so naming it as a part is
  # refused rather than left valued under a vacuous guard.
  expect_error(
    withhold_cells(own, "incidence_density_rate_table", part = "inf",
                   keys = c(inf = "bsi")),
    class = "neoipcr_withheld_part")
  # A whole-table mark on a reference count tibble (every column numeric, so a
  # table not a figure with an axis) blanks its every measure, the first
  # included, and the guard then sees none.
  ref <- calculate_reference_data(make_calc_test_ds(), use_cache = FALSE)
  expect_false(is.na(ref$n_patients$total))
  ref <- withhold_cells(ref, "n_patients")
  expect_true(all(is.na(unlist(ref$n_patients))))
  expect_error(neoipcr:::check_neoipcr_rep_ds(ref), NA)
})

test_that("a dataset checked or built with a marked cell still holding a value is refused", {
  # The invariant behind the guard: the only way a mark covers a value is a
  # mark that did not come from `withhold_cells()` — a stale index restored
  # from an old file, or hand-written state.
  own <- calculate_department_data(make_calc_test_ds(), use_cache = FALSE)
  own$withheld <- neoipcr:::withheld_mark(
    own$withheld, "incidence_density_rate_table", keys = c(inf = "bsi"))
  expect_error(neoipcr:::check_neoipcr_rep_ds(own), class = "neoipcr_withheld_value")
  own$withheld <- neoipcr:::withheld_index()
  expect_error(neoipcr:::check_neoipcr_rep_ds(own), NA)
})

test_that("get_benchmark_data keeps a withheld reference row apart from one the reference lacks", {
  # A withheld reference row must not read as a row the reference lacks: the
  # join would fill a reference count of 0 and fix_zero_event_ci would add a
  # zero-event interval, printing a reference rate the reference never gave.
  ds <- make_calc_test_ds()
  own <- calculate_department_data(ds, use_cache = FALSE)
  ref <- calculate_reference_data(ds, use_cache = FALSE)
  plain <- get_benchmark_data(own = own, ref = ref)
  withheld_ref <- withhold_cells(
    ref, "incidence_density_rate_table", keys = c(inf = "bsi"))
  merged <- get_benchmark_data(own = own, ref = withheld_ref)

  idrt <- merged$incidence_density_rate_table
  i <- which(as.character(idrt$inf) == "bsi")
  expect_true(is.na(idrt$n_ref[i]))
  expect_true(is.na(idrt$ci_lower_ref[i]))
  expect_true(is.na(idrt$ci_upper_ref[i]))
  # Apart from the withheld row, the tables are the plain merge: a withheld
  # row changes its own reference figures, not the rows around it.
  expect_equal(idrt[-i, ], plain$incidence_density_rate_table[-i, ])
  expect_equal(plain$incidence_density_rate_table$n_ref[i],
               ref$incidence_density_rate_table$n[
                 as.character(ref$incidence_density_rate_table$inf) == "bsi"])
})

test_that("withholding the reference's whole table leaves its rows missing without inventing rows", {
  ds <- make_calc_test_ds()
  own <- calculate_department_data(ds, use_cache = FALSE)
  ref <- calculate_reference_data(ds, use_cache = FALSE)
  plain <- get_benchmark_data(own = own, ref = ref)
  # The reference's own columns must have held values before, so the NA below
  # shows the withholding, not an empty merge.
  expect_false(all(is.na(plain$incidence_density_rate_table$n_ref)))
  merged <- get_benchmark_data(
    own = own,
    ref = withhold_cells(ref, "incidence_density_rate_table"))
  idrt <- merged$incidence_density_rate_table
  expect_true(all(is.na(c(idrt$n_ref, idrt$pooled_ref, idrt$ci_lower_ref,
                          idrt$ci_upper_ref))))
  # No row is invented or dropped: the merge keeps the plain rows, only the
  # reference's figures go missing.
  expect_equal(nrow(idrt), nrow(plain$incidence_density_rate_table))
})

test_that("withholding the reference's count of a row leaves its other figures, not a zero-event rate", {
  # A mark on `n` alone blanks the reference's count, leaving its denominator
  # standing. The completion that fills a row the reference lacks keys on `n`;
  # it must read a row as lacking only where the denominator is missing too, or
  # the withheld count is rewritten as 0 events and the reference's true rate is
  # lost. The completion runs before the masking pass blanks `n_ref`, so the
  # fill and the blank meet on the same row.
  ds <- make_infectious_agent_calc_test_ds()
  slot <- "infectious_agent_detection_rate_per_agent_table"
  own <- calculate_department_data(ds, use_cache = FALSE)
  ref <- calculate_reference_data(ds, use_cache = FALSE)
  plain <- get_benchmark_data(own = own, ref = ref)
  withheld_ref <- withhold_cells(
    ref, slot, part = "n",
    keys = c(node_id = "gram_reaction|positive", group = "Gram-positive"))
  merged <- get_benchmark_data(own = own, ref = withheld_ref)

  # A row the reference reports: its denominator present in the plain merge, its
  # count blanked in the withheld merge.
  i <- which(!is.na(plain[[slot]]$total_ref) &
               is.na(merged[[slot]]$n_ref))
  expect_gte(length(i), 1L)
  for (k in i) {
    expect_equal(merged[[slot]]$total_ref[k], plain[[slot]]$total_ref[k])
    expect_equal(merged[[slot]]$pooled_ref[k], plain[[slot]]$pooled_ref[k])
    expect_equal(merged[[slot]]$ci_lower_ref[k], plain[[slot]]$ci_lower_ref[k])
    expect_equal(merged[[slot]]$ci_upper_ref[k], plain[[slot]]$ci_upper_ref[k])
  }
})

test_that("withhold_cells refuses a key column named twice", {
  # A named vector cannot hold two values for one column in a row match: the
  # first silently governs and the second is lost, so a coordinate that names a
  # key column twice could blank one row yet report another. Refused as an
  # unnamed key is. withhold_cells() and the standalone withheld_mark() run the
  # same key-name check before any blanking or recording, as does the read-only
  # withheld_is_withheld(); the two write paths are exercised here.
  ds <- calculate_department_data(make_calc_test_ds(), use_cache = FALSE)
  expect_error(
    withhold_cells(ds, "incidence_density_rate_table",
                   keys = c(inf = "bsi", inf = "hap")),
    class = "neoipcr_withheld_keys_duplicate")
  expect_error(
    withhold_cells(ds, "incidence_density_rate_table",
                   keys = c(inf = "bsi", inf = "bsi")),
    class = "neoipcr_withheld_keys_duplicate")
  expect_error(
    neoipcr:::withheld_mark(
      NULL, "incidence_density_rate_table", keys = c(inf = "bsi", inf = "hap")),
    class = "neoipcr_withheld_keys_duplicate")
})

test_that(".assert_benchmark_cells_blank refuses a benchmark whose join refilled a withheld cell", {
  # The masking pass runs first, so the assert never fires in the pipeline; it
  # is the backstop for a masking regression. Driven directly: the merged table
  # shows a value (`n_ref`) under a withheld reference row, which must abort.
  ds <- list(
    withheld = neoipcr:::withheld_mark(
      NULL, "incidence_density_rate_table", keys = c(inf = "bsi")),
    incidence_density_rate_table = tibble::tibble(inf = "bsi", n = 0L))
  benchmark <- list(
    incidence_density_rate_table = tibble::tibble(inf = "bsi", n_ref = 5L))
  expect_error(
    neoipcr:::.assert_benchmark_cells_blank(benchmark, ds, "_ref"),
    class = "neoipcr_withheld_value")
})

test_that(".assert_benchmark_cells_blank refuses a benchmark whose join refilled a withheld logical cell", {
  # The backstop of the masking pass, asserted independently of it, for a
  # non-numeric measure: the merged reference column is a logical standing on a
  # withheld reference row (a logical the masking pass left, or would leave, after
  # a refill), and the check must refuse the benchmark by its own rule. A numeric
  # benchmark checker would miss it; a type-blind one names it. The logical's type
  # is the only difference from the numeric backstop test above.
  ds <- list(
    withheld = neoipcr:::withheld_mark(
      NULL, "incidence_density_rate_table", keys = c(inf = "bsi")),
    incidence_density_rate_table = tibble::tibble(inf = "bsi", n = 0L, flag = FALSE))
  benchmark <- list(
    incidence_density_rate_table = tibble::tibble(inf = "bsi", flag_ref = TRUE))
  expect_error(
    neoipcr:::.assert_benchmark_cells_blank(benchmark, ds, "_ref"),
    class = "neoipcr_withheld_value")
})

test_that("a withheld row blanks a logical column too, in the dataset, the JSON, and the benchmark", {
  # The blanking and the withheld-value check must agree on every column that is
  # not a key, a layout column, or a figure axis, whatever its type. The logical
  # flag stands in for such a measure: a report keeps or drops it by the
  # coordinate, never by whether it happens to be numeric.
  ds <- calculate_department_data(make_calc_test_ds(), use_cache = FALSE)
  slot <- "incidence_density_rate_table"
  ds[[slot]]$flag <- TRUE
  bi <- which(as.character(ds[[slot]]$inf) == "bsi")
  expect_gt(ds[[slot]]$n[bi], 0L)
  own <- withhold_cells(ds, slot, keys = c(inf = "bsi"))
  # withhold_cells reaches its own withheld-value check; a surviving logical
  # column is a value under the coordinate and is refused there.
  expect_no_error(neoipcr:::check_neoipcr_rep_ds(own))
  expect_true(is.na(own[[slot]]$flag[bi]))
  expect_false(any(is.na(own[[slot]]$flag[-bi])))
  # The JSON must not serialize a value under the withheld coordinate either:
  # parse it and read the withheld row's flag back, so a writer that emitted the
  # value there would fail rather than merely parse.
  parsed <- jsonlite::fromJSON(write_json(own))
  jrow <- which(as.character(parsed[[slot]]$inf) == "bsi")
  expect_true(is.na(parsed[[slot]]$flag[jrow]))
  # The benchmark masks the reference the same way, so a withheld reference
  # row carries no surviving flag.
  ref <- calculate_reference_data(make_calc_test_ds(), use_cache = FALSE)
  ref[[slot]]$flag <- TRUE
  merged <- get_benchmark_data(
    own = own, ref = withhold_cells(ref, slot, keys = c(inf = "bsi")))
  m <- merged[[slot]]
  w <- which(as.character(m$inf) == "bsi")
  expect_true(is.na(m$flag_ref[w]))
})

test_that("the benchmark masks a withheld reference cell's logical measure after the join", {
  # The masking pass runs after every join, on the suffixed reference columns, to
  # undo what the joins refill a withheld coordinate and to catch a measure the
  # masking rule would otherwise miss. A reference column for the withheld slot
  # suffixed `_ref` must stand missing on a withheld row whatever its type; the
  # shared join key, here `inf`, names the row and must survive the blanking. A
  # logical measure is set standing after `withhold_cells` to isolate the mask's
  # handling of a non-numeric column, the numeric refusal it already makes masked
  # out (the mirror of the dataset withheld-value check's own-rule test).
  slot <- "incidence_density_rate_table"
  ref <- calculate_reference_data(make_calc_test_ds(), use_cache = FALSE)
  ref <- withhold_cells(ref, slot, keys = c(inf = "bsi"))
  bi <- which(as.character(ref[[slot]]$inf) == "bsi")
  ref[[slot]]$flag <- FALSE
  ref[[slot]]$flag[bi] <- TRUE
  own <- calculate_department_data(make_calc_test_ds(), use_cache = FALSE)
  merged <- get_benchmark_data(own = own, ref = ref)
  m <- merged[[slot]]
  w <- which(as.character(m$inf) == "bsi")
  expect_true(is.na(m$flag_ref[w]))
  expect_false(is.na(as.character(m$inf[w])))
})

test_that("every withholdable table slot names its key columns and they stand in it", {
  # .withheld_slot_keys() reads the keys off .withheld_key_columns and returns
  # none for a slot the list omits, so a withholdable table added later would be
  # withholdable neither by row (its keys are unknown) nor whole (its non-numeric
  # key columns would not be blanked). A `*_table` result slot added without an
  # entry trips this. The guard enumerates the real result tables — each
  # `*_table` and `n_infections`, the slots a coordinate can key by row — not the
  # summaries or the index, which no coordinate names.
  own <- calculate_department_data(make_calc_test_ds(), use_cache = FALSE)
  ref <- calculate_reference_data(make_calc_test_ds(), use_cache = FALSE)
  kc <- neoipcr:::.withheld_key_columns
  withholdable <- function(slot) grepl("_table$", slot) || identical(slot, "n_infections")
  for (ds in list(own, ref))
    for (slot in names(ds)) {
      if (!is.data.frame(ds[[slot]]) || !withholdable(slot))
        next
      expect_true(slot %in% names(kc), info = slot)
      expect_true(all(kc[[slot]] %in% names(ds[[slot]])), info = slot)
    }
})

test_that("a dataset name with regular-expression characters still masks the withheld coordinate", {
  # A dataset's name is the suffix of its columns in the merged benchmark, and
  # the masking pass strips that suffix to find the columns to blank. The strip
  # must read the name literally: with a name such as `ref (2025)` a regular
  # expression selects no column, so the completion's zero-fill of a row the
  # reference lacks stays visible instead of being re-blanked. Blank the whole
  # `n` column so a lacking row's completion is a visible 0, then mask it: the
  # honest name and the metacharacter name must agree that it is missing.
  ds <- make_infectious_agent_calc_test_ds()
  slot <- "infectious_agent_detection_rate_per_agent_table"
  own <- calculate_department_data(ds, use_cache = FALSE)
  ref <- calculate_reference_data(ds, use_cache = FALSE)
  # Drop one reported node so the department reports a row the reference lacks.
  absent_node <- ref[[slot]]$node_id[2]
  ref[[slot]] <- ref[[slot]][ref[[slot]]$node_id != absent_node, ]
  withheld_ref <- withhold_cells(ref, slot, part = "n")  # whole n column
  honest <- get_benchmark_data(own = own, ref = withheld_ref)
  meta <- get_benchmark_data(own = own, "ref (2025)" = withheld_ref)
  k <- which(honest[[slot]]$node_id == absent_node)
  expect_length(k, 1L)
  # The honest name re-blanks the completed count to missing; the metacharacter
  # name must not leave its zero-event count visible.
  expect_true(is.na(honest[[slot]]$n_ref[k]))
  expect_true(is.na(meta[[slot]][["n_ref (2025)"]][k]))
})

test_that("withholding the reference's count and denominator of a row keeps its interval", {
  # Withholding `n` and then `total` of one reference row leaves that row with
  # every figure missing, the same shape as a row the reference does not report.
  # Completion must not read the withheld row as absent and overwrite its real
  # rate with a zero-event one; the interval the plain merge reports stands.
  ds <- make_infectious_agent_calc_test_ds()
  slot <- "infectious_agent_detection_rate_per_agent_table"
  gp <- c(node_id = "gram_reaction|positive", group = "Gram-positive")
  own <- calculate_department_data(ds, use_cache = FALSE)
  ref <- calculate_reference_data(ds, use_cache = FALSE)
  plain <- get_benchmark_data(own = own, ref = ref)
  r <- which(plain[[slot]]$node_id == "gram_reaction|positive")
  expect_length(r, 1L)
  n_only <- withhold_cells(ref, slot, part = "n", keys = gp)
  n_and_total <- withhold_cells(n_only, slot, part = "total", keys = gp)
  merged <- get_benchmark_data(own = own, ref = n_and_total)
  expect_equal(merged[[slot]]$pooled_ref[r], plain[[slot]]$pooled_ref[r])
  expect_equal(merged[[slot]]$ci_lower_ref[r], plain[[slot]]$ci_lower_ref[r])
  expect_equal(merged[[slot]]$ci_upper_ref[r], plain[[slot]]$ci_upper_ref[r])
  expect_false(isTRUE(all.equal(merged[[slot]]$pooled_ref[r], 0)))
})

test_that("withholding the reference's whole count column fills a lacking row from its other rows", {
  # Blank the reference's whole `n` column. The completion takes the denominator
  # for a row the reference lacks from a row it holds; a held row is one the
  # reference reports, not one whose count survives the blank. With no held row
  # that denominator falls to 0 and the filled row loses the exposure it should
  # share. Drop a node so the department reports a lacking row, and withhold the
  # whole column: the lacking row keeps the denominator the plain merge shared.
  ds <- make_infectious_agent_calc_test_ds()
  slot <- "infectious_agent_detection_rate_per_agent_table"
  own <- calculate_department_data(ds, use_cache = FALSE)
  ref <- calculate_reference_data(ds, use_cache = FALSE)
  absent_node <- ref[[slot]]$node_id[2]
  ref[[slot]] <- ref[[slot]][ref[[slot]]$node_id != absent_node, ]
  plain <- get_benchmark_data(own = own, ref = ref)
  whole_n <- withhold_cells(ref, slot, part = "n")
  merged <- get_benchmark_data(own = own, ref = whole_n)
  k <- which(plain[[slot]]$node_id == absent_node)
  expect_length(k, 1L)
  expect_gt(plain[[slot]]$total_ref[k], 0)
  # The whole-column blank must not collapse the shared denominator to 0.
  expect_equal(merged[[slot]]$total_ref[k], plain[[slot]]$total_ref[k])
  expect_equal(merged[[slot]]$ci_upper_ref[k], plain[[slot]]$ci_upper_ref[k])
})

test_that("the completion never leaves a presence marker in a benchmark table", {
  # Completion marks each dataset's rows as present, suffixed like the rest, to
  # tell a withheld row from an absent one. That column is a step of the join,
  # not a figure: it must be dropped before the benchmark is returned, from every
  # table, so no caller, serialisation, or provenance check sees it. It rides the
  # paths completion itself skips — a dataset left empty for a table, and a legacy
  # table without `node_id` — so those are the cases that would leak.
  ds <- make_infectious_agent_calc_test_ds()
  slot <- "infectious_agent_detection_rate_per_agent_table"
  own <- calculate_department_data(ds, use_cache = FALSE)
  ref <- calculate_reference_data(ds, use_cache = FALSE)
  withheld <- withhold_cells(
    ref, slot, part = "n",
    keys = c(node_id = "gram_reaction|positive", group = "Gram-positive"))
  # An unstamped reference does not share its rate definitions, so it is left
  # empty for the agent tables rather than joined and completed.
  unstamped <- function(calculated) {
    calculated$metadata$rate_definitions <- NULL
    calculated$metadata$infectious_agent_tables <- NULL
    calculated$metadata$neoipcr_version <- NULL
    calculated
  }
  has_marker <- function(bench)
    any(vapply(bench[vapply(bench, is.data.frame, logical(1))], function(t)
      any(startsWith(names(t), "neoipcr_withheld_")), logical(1)))
  cases <- list(
    get_benchmark_data(own = own, ref = ref),
    get_benchmark_data(own = own, ref = withheld),
    suppressWarnings(get_benchmark_data(own = own, ref = unstamped(ref))))
  for (bench in cases)
    expect_false(has_marker(bench))
})

test_that("withholding the first reference row whole does not deny a lacking row its shared denominator", {
  # A row withheld whole is held, so `shared()` may draw a lacking row's
  # denominator from it; its measures are missing, so `shared()` must take the
  # first reported value, not the first held row's. Drop a node the reference
  # then lacks, withhold the first real row whole: the lacking row still shares
  # the denominator the plain merge gave it, not a missing one.
  ds <- make_infectious_agent_calc_test_ds()
  slot <- "infectious_agent_detection_rate_per_agent_table"
  own <- calculate_department_data(ds, use_cache = FALSE)
  ref <- calculate_reference_data(ds, use_cache = FALSE)
  ref[[slot]] <- ref[[slot]][ref[[slot]]$node_id != "parasites", ]
  plain <- get_benchmark_data(own = own, ref = ref)
  withheld <- withhold_cells(
    ref, slot, part = "",
    keys = c(node_id = "gram_reaction|positive", group = "Gram-positive"))
  merged <- get_benchmark_data(own = own, ref = withheld)
  kp <- which(plain[[slot]]$node_id == "parasites")
  k <- which(merged[[slot]]$node_id == "parasites")
  expect_length(k, 1L)
  expect_false(is.na(merged[[slot]]$total_ref[k]))
  expect_equal(merged[[slot]]$total_ref[k], plain[[slot]]$total_ref[k])
  expect_equal(merged[[slot]]$ci_upper_ref[k], plain[[slot]]$ci_upper_ref[k])
})

test_that("withholding a reference incidence count and lower bound keeps its real upper bound", {
  # A part coordinate blanks only the measures it names, so the reference's real
  # `ci_upper` survives the join. A present row with a withheld count must not be
  # zero-filled and recomputed as a zero-event row: that would overwrite the real
  # upper bound with the zero-event one while leaving it unmarked. `n_ref` and the
  # withheld `ci_lower_ref` go missing; the unmarked `ci_upper_ref` stays the plain
  # merge's value.
  ds <- make_calc_test_ds()
  idr <- "incidence_density_rate_table"
  own <- calculate_department_data(ds, use_cache = FALSE)
  ref <- calculate_reference_data(ds, use_cache = FALSE)
  plain <- get_benchmark_data(own = own, ref = ref)
  pk <- which(plain[[idr]]$inf == "si")
  expect_gt(plain[[idr]]$n_ref[pk], 0)
  withheld <- withhold_cells(ref, idr, part = "n", keys = c(inf = "si"))
  withheld <- withhold_cells(withheld, idr, part = "ci_lower", keys = c(inf = "si"))
  merged <- get_benchmark_data(own = own, ref = withheld)
  k <- which(merged[[idr]]$inf == "si")
  expect_true(is.na(merged[[idr]]$n_ref[k]))
  expect_true(is.na(merged[[idr]]$ci_lower_ref[k]))
  expect_equal(merged[[idr]]$ci_upper_ref[k], plain[[idr]]$ci_upper_ref[pk])
})

test_that("a reference row the reference genuinely lacks goes through the zero-event fill and arrives flagged without an interval", {
  # The withheld marker's job is to spare a row whose count is withheld from the
  # zero-event fill, not a row the reference does not report. Drop a row the
  # department has from the reference: the join backfills its count with 0 - a
  # row the marker wrongly spared would keep `NA` there - and §13.1.4 item 2
  # gives a reference's pooled 0 no interval: the fill leaves its limits
  # missing and flags the row, while a department's 0 keeps its interval
  # (§13.1.3).
  ds <- make_calc_test_ds()
  idr <- "incidence_density_rate_table"
  own <- calculate_department_data(ds, use_cache = FALSE)
  ref <- calculate_reference_data(ds, use_cache = FALSE)
  ref[[idr]] <- ref[[idr]][as.character(ref[[idr]]$inf) != "si", ]
  plain <- get_benchmark_data(own = own, ref = ref)
  k <- which(plain[[idr]]$inf == "si")
  expect_length(k, 1L)
  expect_equal(plain[[idr]]$n_ref[k], 0L)
  expect_true(is.na(plain[[idr]]$ci_lower_ref[k]))
  expect_true(is.na(plain[[idr]]$ci_upper_ref[k]))
  expect_true(plain[[idr]]$no_interval_ref[k])
  expect_true(plain[[idr]]$sparse_data_ref[k])
})

test_that("the builders' added zero-event rows keep their bounds on the department's side and arrive flagged on the reference's", {
  # The usage builder adds each level a dataset lacks as a row with `n` 0
  # (R/calc-tables.R:431), the incidence builder each infection type it lacks
  # likewise (R/calc-tables.R:1148), each built with the figure its side's role
  # gives: a department's 0 keeps its exact interval (§13.1.3), a reference's
  # pooled 0 stores no limits and says so with `no_interval` and `sparse_data`
  # (§13.1.4 item 2). Nothing is withheld in the plain merge, so every such row
  # is a reported row on its way through the zero-event path: the marker that
  # spares a withheld row must not spare one the dataset merely reports with a
  # zero count.
  ds <- make_calc_test_ds()
  own <- calculate_department_data(ds, use_cache = FALSE)
  ref <- calculate_reference_data(ds, use_cache = FALSE)
  plain <- get_benchmark_data(own = own, ref = ref)
  # The incidence builder backfills each infection level a dataset lacks, and
  # the plain merge withholds nothing, so the two levels the fixture's
  # datasets lack carry the figure of their side's role on both sides.
  idr <- plain$incidence_density_rate_table
  for (level in c("hap", "nec")) {
    k <- which(as.character(idr$inf) == level)
    expect_length(k, 1L)
    expect_equal(idr$n_own[k], 0L)
    expect_equal(idr$ci_lower_own[k], 0)
    expect_gt(idr$ci_upper_own[k], 0)
    expect_equal(idr$n_ref[k], 0L)
    expect_true(is.na(idr$ci_lower_ref[k]))
    expect_true(is.na(idr$ci_upper_ref[k]))
    expect_true(idr$no_interval_ref[k])
    expect_true(idr$sparse_data_ref[k])
  }
  # The same holds wherever a side of a density table reports a zero count:
  # the department's row carries its zero-event interval, the reference's
  # carries its flags instead of limits. In this fixture those counts sit on
  # the incidence sides and the usage reference's; the antibiotic and surgery
  # tables report no zero count here, so those iterations pin the columns
  # only, and the surgery row a department lacks is checked by the surgery
  # test below. A side with no count column (the usage table's own, a rate
  # over days) has no zero count to check; a table with a count column must
  # state the reference-side limits' and flags' columns too.
  for (slot in c("usage_density_rate_table", "incidence_density_rate_table",
                 "antibiotic_utilization_table", "surgery_rate_table")) {
    tbl <- plain[[slot]]
    for (side in c("own", "ref")) {
      n_col <- paste0("n_", side)
      if (!(n_col %in% names(tbl))) {
        next
      }
      zero <- !is.na(tbl[[n_col]]) & tbl[[n_col]] == 0
      lower <- tbl[[paste0("ci_lower_", side)]][zero]
      upper <- tbl[[paste0("ci_upper_", side)]][zero]
      if (side == "own") {
        expect_false(anyNA(lower), info = paste(slot, side, "lower"))
        expect_false(anyNA(upper), info = paste(slot, side, "upper"))
        expect_true(all(lower == 0), info = paste(slot, side, "lower non-zero"))
        expect_true(all(upper > 0), info = paste(slot, side, "upper non-positive"))
      } else {
        limit_cols <- paste0(c("ci_lower_", "ci_upper_", "no_interval_",
                               "sparse_data_"), side)
        for (name in limit_cols)
          expect_true(name %in% names(tbl),
                      info = paste(slot, side, "lacks", name))
        expect_true(all(is.na(lower)),
                    info = paste(slot, side, "lower limits on zero rows"))
        expect_true(all(is.na(upper)),
                    info = paste(slot, side, "upper limits on zero rows"))
        expect_true(all(tbl[[paste0("no_interval_", side)]][zero]),
                    info = paste(slot, side, "no_interval unflagged"))
        expect_true(all(tbl[[paste0("sparse_data_", side)]][zero]),
                    info = paste(slot, side, "sparse_data unflagged"))
      }
    }
  }
})

test_that("the surgery table's zero-event fill respects the withheld marker both ways", {
  # Surgery's zero-fill matches every non-`q`/`ci` column, so it must leave every
  # dataset's withheld marker alone: coercing a marked value would let a withheld
  # row be recomputed as a zero-event one and lose its real upper bound. A row the
  # department lacks still gets its zero-event bounds; the reference's row with a
  # withheld count keeps its real upper bound.
  ds <- make_calc_test_ds()
  srt <- "surgery_rate_table"
  own <- calculate_department_data(ds, use_cache = FALSE)
  ref <- calculate_reference_data(ds, use_cache = FALSE)
  head_lacking <- own[[srt]]$pro_cat[1]
  own[[srt]] <- own[[srt]][own[[srt]]$pro_cat != head_lacking, ]
  plain <- get_benchmark_data(own = own, ref = ref)
  khl <- which(plain[[srt]]$pro_cat == head_lacking)
  expect_equal(plain[[srt]]$n_own[khl], 0L)
  expect_equal(plain[[srt]]$ci_lower_own[khl], 0)
  expect_false(is.na(plain[[srt]]$ci_upper_own[khl]))
  withheld <- withhold_cells(
    ref, srt, part = "n", keys = c(pro_cat = "overall"))
  withheld <- withhold_cells(
    withheld, srt, part = "ci_lower", keys = c(pro_cat = "overall"))
  merged <- get_benchmark_data(own = own, ref = withheld)
  wo <- which(plain[[srt]]$pro_cat == "overall")
  mw <- which(merged[[srt]]$pro_cat == "overall")
  expect_true(is.na(merged[[srt]]$n_ref[mw]))
  expect_equal(merged[[srt]]$ci_upper_ref[mw], plain[[srt]]$ci_upper_ref[wo])
})

test_that("the stale withheld mark's refusal names a repair that works", {
  # `withhold_cells()` checks the dataset before blanking, so a dataset already
  # holding a stale mark fails the same check with the same message. Advice that
  # says to blank the cell with `withhold_cells()` is circular on that dataset;
  # the repair must be dropping the mark or recalculating.
  ref <- calculate_reference_data(make_calc_test_ds(), use_cache = FALSE)
  ref$withheld <- neoipcr:::withheld_mark(
    ref$withheld, "incidence_density_rate_table", keys = c(inf = "bsi"))
  msg <- expect_error(
    neoipcr:::check_neoipcr_rep_ds(ref), class = "neoipcr_withheld_value")
  advice <- conditionMessage(msg)
  expect_false(grepl("Blank the cell with `withhold_cells()`", advice, fixed = TRUE))
  expect_true(grepl("recalculate", advice, fixed = TRUE) ||
                grepl("drop", advice, fixed = TRUE))
})

test_that("a damaged withheld index is refused, not read as marking nothing", {
  # The one reader every withheld pass goes through splits the index by `cell`,
  # which drops a row whose `cell` is missing, and a stored index that lost a
  # column reads back with the wrong shape. Either then marks nothing in the
  # blanking pass, the benchmark mask, and the check before `write_json()`, so a
  # withheld figure stands. `.withheld_index_cells()` is the single reader all
  # three call, so it refuses the damaged index instead.
  idx <- neoipcr:::withheld_mark(
    neoipcr:::withheld_index(), "incidence_density_rate_table",
    part = "n", keys = c(inf = "bsi"))
  expect_length(neoipcr:::.withheld_index_cells(idx), 1L)
  expect_null(neoipcr:::.withheld_index_cells(NULL))
  expect_null(neoipcr:::.withheld_index_cells(neoipcr:::withheld_index()))
  expect_null(neoipcr:::.withheld_index_cells(list()))
  no_cell <- idx[, setdiff(names(idx), "cell")]
  expect_error(neoipcr:::.withheld_index_cells(no_cell),
               class = "neoipcr_malformed_withheld_index")
  extra_col <- idx
  extra_col$extra <- NA_character_
  expect_error(neoipcr:::.withheld_index_cells(extra_col),
               class = "neoipcr_malformed_withheld_index")
  expect_error(neoipcr:::.withheld_index_cells(as.list(idx)),
               class = "neoipcr_malformed_withheld_index")
  miss_cell <- idx
  miss_cell$cell <- NA_integer_
  expect_error(neoipcr:::.withheld_index_cells(miss_cell),
               class = "neoipcr_malformed_withheld_index")
  miss_table <- idx
  miss_table$table <- NA_character_
  expect_error(neoipcr:::.withheld_index_cells(miss_table),
               class = "neoipcr_malformed_withheld_index")
  miss_part <- idx
  miss_part$part <- NA_character_
  expect_error(neoipcr:::.withheld_index_cells(miss_part),
               class = "neoipcr_malformed_withheld_index")
})

test_that("a damaged withheld index is refused wherever a dataset is checked", {
  # The check that runs before `write_json()` and on every calculated dataset
  # reads the index through the same reader as the blanking pass and the
  # benchmark mask, so it refuses a stored dataset whose index lost its
  # coordinate rather than treating it as one that withholds nothing and letting
  # the withheld figure through. The row must hold a value before the mark, or
  # the refusal proves nothing.
  ds <- calculate_reference_data(make_calc_test_ds(), use_cache = FALSE)
  before <- ds$incidence_density_rate_table
  bi <- which(as.character(before$inf) == "bsi")
  expect_false(any(is.na(unlist(
    before[bi, c("n", "pooled", "ci_lower", "ci_upper")]))))
  ds$withheld <- neoipcr:::withheld_mark(
    ds$withheld, "incidence_density_rate_table", keys = c(inf = "bsi"))
  ds$withheld$cell <- NA_integer_
  expect_error(neoipcr:::check_neoipcr_rep_ds(ds),
               class = "neoipcr_malformed_withheld_index")
})
