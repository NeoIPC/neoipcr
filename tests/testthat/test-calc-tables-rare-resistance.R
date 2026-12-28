# A rare resistance in a reference (§13.8.2): a row whose resistance only 1 or 2
# departments found says so and gives no number of it, in the four resistance tables
# and in the completeness of testing.

# A network of `n_dep` departments of 1 patient with 100 patient-days each, in
# which every department has a sepsis by Escherichia coli (1807), and as many a
# sepsis by Klebsiella pneumoniae (390). `gcr` names the departments whose E. coli
# is resistant to third-generation cephalosporins, `gcr_klebsiella` those whose
# K. pneumoniae is, and `car` those whose E. coli is resistant to carbapenems too;
# every other infectious agent was tested and is not.
make_rare_resistance_ds <- function(gcr, gcr_klebsiella = integer(),
                                    car = integer(), n_dep = 16L) {
  departments <- seq_len(n_dep)
  result <- function(resistant) ifelse(departments %in% resistant, "yes", "no")
  make_clustered_calc_test_ds(
    tibble::tibble(patient_key = departments, department_key = departments,
                   patient_days = 100L),
    forms = tibble::tibble(event_type_key = "bsi", stay = rep(departments, 2L)),
    findings = tibble::tibble(
      form = seq_len(2L * n_dep),
      pathogen_key = rep(c(1807L, 390L), each = n_dep),
      `3gcr` = c(result(gcr), result(gcr_klebsiella)),
      car = c(result(car), result(integer()))))
}

# The rows of the category `category` in the table `slot`, by their labels.
rows_of <- function(ds, slot, category) {
  tbl <- ds[[slot]][ds[[slot]]$abr == category, ]
  key <- if ("cond" %in% names(tbl)) tbl$cond else tbl$group
  split(tbl, factor(as.character(key), unique(as.character(key))))
}

resistance_slots <- c(
  neoipcr:::abr_infection_rate_table_names,
  neoipcr:::infectious_agent_resistance_rate_table_names)

# The measures of a row that tell of the resistant ones: all but its key and its
# denominator, that of the Tested share included.
finding_columns <- function(tbl)
  setdiff(names(tbl), c(
    "abr", "cond", "level", "rank", "node_id", "parent_id", "group", "total",
    "resistant_in_few_departments", grep("^tested_", names(tbl), value = TRUE)))

test_that("a reference says of a resistance found in 1 or 2 departments that it occurs there, and gives no number of it", {
  # E. coli resistant in 4 departments, K. pneumoniae in 2.
  ref <- calculate_reference_data(
    make_rare_resistance_ds(gcr = 1:4, gcr_klebsiella = 5:6),
    use_cache = FALSE)
  for (slot in resistance_slots) {
    rows <- rows_of(ref, slot, "3gcr")
    few <- vapply(rows, \(row) row$resistant_in_few_departments, NA)
    rare <- if (grepl("ontology", slot)) c("Klebsiella", "Klebsiella pneumoniae")
      else character()
    expect_setequal(names(few)[few], rare)
    for (row in rows[few]) {
      expect_true(all(is.na(row[finding_columns(row)])),
                  label = paste(slot, row$group))
      # What says nothing of the resistant ones stands.
      expect_false(is.na(row$total), label = slot)
      if ("tested_n" %in% names(row))
        expect_equal(c(row$tested_n, row$tested_total), c(16, 16), label = slot)
    }
    for (row in rows[!few])
      expect_false(is.na(row$n), label = paste(slot, row$group))
    # Every other row shows its number.
    expect_equal(rows$Enterobacterales$n, 6L, label = slot)
    # A row without a rate stands after its siblings with one.
    if (length(rare) > 0L)
      expect_lt(match("Escherichia", names(rows)), match("Klebsiella", names(rows)))
  }
  # A resistance found nowhere is a 0.
  for (slot in resistance_slots)
    for (row in rows_of(ref, slot, "car")) {
      expect_false(row$resistant_in_few_departments, label = slot)
      expect_equal(row$n, 0L, label = slot)
    }
})

test_that("a third department gives the row its number", {
  slot <- "infectious_agent_resistance_rate_ontology_table"
  row <- function(klebsiella)
    rows_of(calculate_reference_data(
      make_rare_resistance_ds(gcr = 1:4, gcr_klebsiella = klebsiella),
      use_cache = FALSE), slot, "3gcr")[["Klebsiella pneumoniae"]]
  two <- row(5:6)
  expect_true(two$resistant_in_few_departments)
  expect_true(is.na(two$quartile_departments))
  three <- row(5:7)
  expect_false(three$resistant_in_few_departments)
  expect_equal(c(three$n, three$total, three$pooled), c(3, 16, 18.75))
  expect_false(is.na(three$quartile_departments))
})

test_that("a Total that only 1 or 2 departments found says so as well", {
  ref <- calculate_reference_data(make_rare_resistance_ds(gcr = 1:4, car = 1),
                                  use_cache = FALSE)
  for (slot in neoipcr:::abr_infection_rate_table_names) {
    total <- rows_of(ref, slot, "car")$Total
    expect_true(total$resistant_in_few_departments, label = slot)
    expect_true(all(is.na(total[finding_columns(total)])), label = slot)
    expect_equal(total$total, 1600L, label = slot)
  }
})

test_that("the completeness of testing says of the detections resistant in 1 or 2 departments no number", {
  # The row of colistin where 3GCR and carbapenem resistance are recorded has 2
  # detections, that of carbapenems where 3GCR is recorded 4.
  ref <- calculate_reference_data(
    make_rare_resistance_ds(gcr = 1:4, car = 1:2), use_cache = FALSE)
  slot <- "resistance_test_rate_table"
  car <- rows_of(ref, slot, "car")
  cor <- rows_of(ref, slot, "cor")
  expect_false(car$if_3gcr$resistant_in_few_departments)
  expect_equal(c(car$if_3gcr$n, car$if_3gcr$total), c(4L, 4L))
  few <- cor[["if_3gcr&car"]]
  expect_true(few$resistant_in_few_departments)
  expect_true(all(is.na(few[c(finding_columns(few), "total")])))
  # The plain rows hold every detection, resistant or not.
  expect_false(cor$routine$resistant_in_few_departments)
  expect_equal(car$routine$total, 32L)
  # The row's contributors are empty with it.
  entries <- ref$table_contributors[ref$table_contributors$table == slot, ]
  entry <- entries[entries$abr %in% "cor" & entries$row %in% "if_3gcr&car", ]
  expect_equal(nrow(entry), 1L)
  expect_true(is.na(entry$n_departments) && is.na(entry$n_patients))
  expect_false(anyNA(entries$n_departments[entries$abr %in% "car"]))
  # Without a detection of either resistance, the row is a 0 over 0.
  none <- calculate_reference_data(make_rare_resistance_ds(gcr = 1:4),
                                   use_cache = FALSE)
  none <- rows_of(none, slot, "cor")[["if_3gcr&car"]]
  expect_false(none$resistant_in_few_departments)
  expect_equal(c(none$n, none$total), c(0L, 0L))
})

test_that("a department's own tables and its side of the benchmark keep every number", {
  ref <- calculate_reference_data(
    make_rare_resistance_ds(gcr = 1:4, gcr_klebsiella = 5:6, car = 1:2),
    use_cache = FALSE)
  own <- calculate_department_data(
    make_rare_resistance_ds(gcr = 1, gcr_klebsiella = 1, car = 1, n_dep = 1L),
    use_cache = FALSE)
  joined <- get_benchmark_data(own = own, ref = ref)
  for (slot in c(resistance_slots, "resistance_test_rate_table"))
    expect_false("resistant_in_few_departments" %in% names(own[[slot]]),
                 label = slot)
  for (slot in grep("ontology", resistance_slots, value = TRUE)) {
    row <- rows_of(joined, slot, "3gcr")[["Klebsiella pneumoniae"]]
    expect_equal(row$n_own, 1L, label = slot)
    expect_true(row$resistant_in_few_departments_ref, label = slot)
    expect_true(is.na(row$n_ref) && is.na(row$pooled_ref), label = slot)
  }
  # No join fills the reference's missing number with a 0, whichever dataset comes
  # first and however many.
  for (benchmark in list(joined, get_benchmark_data(ref = ref, own = own),
                         get_benchmark_data(ref = ref, own = own, other = own))) {
    row <- rows_of(benchmark, "resistance_test_rate_table", "cor")[["if_3gcr&car"]]
    expect_true(row$resistant_in_few_departments_ref)
    expect_true(is.na(row$n_ref) && is.na(row$total_ref))
    expect_equal(row$n_own, 1L)
  }
  # A stored reference keeps the words and no number.
  expect_error(neoipcr:::check_neoipcr_rep_ds(ref), NA)
  stored <- jsonlite::fromJSON(write_json(ref))$abr_infection_rate_ontology_table
  row <- stored[stored$abr == "3gcr" & stored$group == "Klebsiella pneumoniae", ]
  expect_true(row$resistant_in_few_departments)
  expect_true(is.na(row$n))
})
