# The stamps that keep the exposure rates and the antibiotic use comparable:
# the digests of the AWaRe category and the ATC group the dataset's metadata
# gives every substance, the benchmark's refusal of datasets whose metadata
# differ in them or one of which predates them, and the refusal of metadata
# that place one substance in two groups of either option group set.

# The stamps of `ds` for `slot`, as the one row of its rate_definitions.
stamp_row <- function(ds, slot) {
  row <- ds$metadata$rate_definitions
  row[row$table == slot, , drop = FALSE]
}

test_that("the calculated dataset stamps the AWaRe categories and ATC groups of the tables that read them", {
  ds <- calculate_department_data(make_calc_test_ds(), use_cache = FALSE)
  stamps <- ds$metadata$rate_definitions
  expect_true(all(c("aware_category_digest", "atc5_group_digest") %in%
                    names(stamps)))
  aware <- stamps$aware_category_digest
  atc5 <- stamps$atc5_group_digest
  expect_identical(!is.na(aware), stamps$table %in%
                     c("usage_density_rate_table",
                       "antibiotic_utilization_table"))
  expect_identical(!is.na(atc5), stamps$table == "antibiotic_utilization_table")
  # The same metadata gives the same digest, in the department and the
  # reference edition alike.
  ref <- calculate_reference_data(make_calc_test_ds(), use_cache = FALSE)
  expect_identical(stamp_row(ref, "usage_density_rate_table")$aware_category_digest,
                   stamp_row(ds, "usage_density_rate_table")$aware_category_digest)
  expect_identical(stamp_row(ref, "antibiotic_utilization_table")$atc5_group_digest,
                   stamp_row(ds, "antibiotic_utilization_table")$atc5_group_digest)
  # Another category of one substance is another digest.
  watch <- calculate_reference_data(
    make_calc_test_ds("antimicrobials_watch_j01ca04"), use_cache = FALSE)
  expect_false(identical(
    stamp_row(watch, "usage_density_rate_table")$aware_category_digest,
    stamp_row(ds, "usage_density_rate_table")$aware_category_digest))
  # So is a group of one substance the other metadata lacks.
  atc <- calculate_reference_data(
    make_calc_test_ds("antimicrobials_atc_j01ca04"), use_cache = FALSE)
  expect_false(identical(
    stamp_row(atc, "antibiotic_utilization_table")$atc5_group_digest,
    stamp_row(ds, "antibiotic_utilization_table")$atc5_group_digest))
  # A category the other metadata lacks gives a third digest; the ATC groups
  # of the base and that metadata stand equal.
  uncategorized <- calculate_reference_data(
    make_calc_test_ds("antimicrobials_without_j01ca04"), use_cache = FALSE)
  expect_false(identical(
    stamp_row(uncategorized, "usage_density_rate_table")$aware_category_digest,
    stamp_row(ds, "usage_density_rate_table")$aware_category_digest))
  expect_identical(
    stamp_row(uncategorized, "antibiotic_utilization_table")$atc5_group_digest,
    stamp_row(ds, "antibiotic_utilization_table")$atc5_group_digest)
})

test_that("option sets differing by a substance neither places in a group digest differently, for the stamp covers the unclassified as such", {
  ds <- calculate_department_data(make_calc_test_ds(), use_cache = FALSE)
  # J01MA17 stands in no group of either set; an option set without it
  # assigns the rest of the substances exactly as the base does. A digest
  # taken over only the classified substances would not see the difference.
  lacking <- calculate_reference_data(
    make_calc_test_ds("antimicrobials_without_j01ma17"), use_cache = FALSE)
  expect_false(identical(
    stamp_row(lacking, "usage_density_rate_table")$aware_category_digest,
    stamp_row(ds, "usage_density_rate_table")$aware_category_digest))
  expect_false(identical(
    stamp_row(lacking, "antibiotic_utilization_table")$atc5_group_digest,
    stamp_row(ds, "antibiotic_utilization_table")$atc5_group_digest))
})

test_that(".antimicrobial_digests reads a substance table without an ATC5 column as giving every substance no group", {
  # The wide table of metadata whose option set is placed in no ATC5 group
  # carries no ATC5 column at all; that is the assignment the column of
  # nothing but missing values says.
  substances <- dplyr::tibble(
    code = c("J01CA04", "J01CR02"),
    WHO_AWARE = c("WHO_AWARE_ACCESS", NA_character_))
  expect_identical(
    neoipcr:::.antimicrobial_digests(substances)$atc5,
    neoipcr:::.antimicrobial_digests(
      dplyr::mutate(substances, ATC5 = NA_character_))$atc5)
})

test_that("get_benchmark_data joins the antibiotic tables only across datasets whose metadata give every substance the same AWaRe categories", {
  own <- calculate_department_data(make_calc_test_ds(), use_cache = FALSE)
  both <- c("usage_density_rate_table", "antibiotic_utilization_table")
  # A different category, and a category the other metadata lacks: the two
  # antibiotic tables are not joined; every other table is.
  for (variant in c("antimicrobials_watch_j01ca04",
                    "antimicrobials_without_j01ca04")) {
    ref <- calculate_reference_data(
      make_calc_test_ds(variant), use_cache = FALSE)
    r <- benchmark_warnings(get_benchmark_data(own = own, ref = ref))
    expect_equal(length(r$warnings), 1L, label = variant)
    expect_identical(r$warnings[[1L]]$not_comparable,
                     tibble::tibble(table = both, dataset = c("ref", "ref")),
                     label = variant)
    expect_left_empty(r$value, own, "usage_density_rate_table", "ref")
    expect_left_empty(r$value, own, "antibiotic_utilization_table", "ref")
  }
  # The same metadata joins both.
  watch <- calculate_reference_data(
    make_calc_test_ds("antimicrobials_watch_j01ca04"), use_cache = FALSE)
  own_watch <- calculate_department_data(
    make_calc_test_ds("antimicrobials_watch_j01ca04"), use_cache = FALSE)
  benchmark <- get_benchmark_data(own = own_watch, ref = watch)
  expect_equal(nrow(benchmark$not_comparable), 0L)
})

test_that("get_benchmark_data joins the antibiotic use only across datasets whose metadata place every substance in the same ATC group", {
  own <- calculate_department_data(make_calc_test_ds(), use_cache = FALSE)
  ref <- calculate_reference_data(
    make_calc_test_ds("antimicrobials_atc_j01ca04"), use_cache = FALSE)
  r <- benchmark_warnings(get_benchmark_data(own = own, ref = ref))
  expect_length(r$warnings, 1L)
  expect_identical(
    r$warnings[[1L]]$not_comparable,
    tibble::tibble(table = "antibiotic_utilization_table", dataset = "ref"))
  # The exposure rates read no ATC groups and join.
  joined <- r$value$usage_density_rate_table
  theirs <- grep("_ref$", names(joined), value = TRUE)
  expect_gt(length(theirs), 0L)
  expect_false(all(is.na(joined[[theirs[1]]])))
})

test_that("get_benchmark_data joins neither antibiotic table of a dataset calculated before they carried the new stamps", {
  own <- calculate_department_data(make_calc_test_ds(), use_cache = FALSE)
  ref <- calculate_reference_data(make_calc_test_ds(), use_cache = FALSE)
  ref$metadata$rate_definitions <-
    ref$metadata$rate_definitions[
      , setdiff(names(ref$metadata$rate_definitions),
                c("aware_category_digest", "atc5_group_digest")),
      drop = FALSE]
  r <- benchmark_warnings(get_benchmark_data(own = own, ref = ref))
  expect_length(r$warnings, 1L)
  expect_identical(
    r$warnings[[1L]]$not_comparable,
    tibble::tibble(
      table = c("usage_density_rate_table", "antibiotic_utilization_table"),
      dataset = c("ref", "ref")))
})

test_that(".rate_definitions stamps the substance digests missing for want of substance metadata", {
  # A raw dataset kept before the import read the antimicrobial substances
  # option set calculates with both substance digests NA: it stands, in the
  # benchmark, as a dataset whose stamps lack the columns stands, calculated
  # under assignments no other dataset's can match.
  stamps <- neoipcr:::.rate_definitions()
  antimicrobials <- stamps$aware_category_digest[stamps$table %in%
    c("usage_density_rate_table", "antibiotic_utilization_table")]
  expect_identical(antimicrobials, c(NA_character_, NA_character_))
  expect_true(all(is.na(stamps$atc5_group_digest)))
})

test_that("metadata that place one substance in two groups of either option group set are refused", {
  # The double placement stands in the metadata the test reads, so the
  # refusal fires while the fixture reads it.
  expect_error(make_calc_test_ds("antimicrobials_double_aware"),
               class = "neoipcr_metadata_double_group_placement")
  error <- tryCatch(make_calc_test_ds("antimicrobials_double_aware"),
                    error = function(e) e)
  expect_match(conditionMessage(error), "J01CA04")
  expect_match(conditionMessage(error), "WHO_AWARE_ACCESS")
  expect_match(conditionMessage(error), "WHO_AWARE_WATCH")
  error <- tryCatch(make_calc_test_ds("antimicrobials_double_atc5"),
                    error = function(e) e)
  expect_s3_class(error, "neoipcr_metadata_double_group_placement")
  expect_match(conditionMessage(error), "J01CR02")
  expect_match(conditionMessage(error), "J01DH")
  expect_match(conditionMessage(error), "J01CR")
})

test_that("metadata that place several substances in two groups are refused once, naming all of them", {
  # The two doubles touch different substances and different sets, so the
  # two variants commute and the refusal names every one.
  error <- tryCatch(
    make_calc_test_ds(c("antimicrobials_double_aware",
                        "antimicrobials_double_atc5")),
    error = function(e) e)
  expect_s3_class(error, "neoipcr_metadata_double_group_placement")
  expect_match(conditionMessage(error), "Some substances", fixed = TRUE)
  expect_match(conditionMessage(error), "J01CA04")
  expect_match(conditionMessage(error), "J01CR02")
})
