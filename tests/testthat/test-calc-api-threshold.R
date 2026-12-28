# The sparse-data threshold is a `calculate_*_data()` argument the pipeline
# threads through every figure of the dataset it builds; these tests drive it
# through that public argument alone. `test-calc-tables.R` pins the figures'
# flags against the threshold; these pin that the argument reaches them.

# Two departments of ten patients each, every patient exposed to a central
# venous catheter. In the dataset's own edition the exposed mean-days figure
# counts each patient once, an effect of 1, so its effective number is the
# twenty exposed patients: above the default threshold of sixteen and below
# the forty these tests raise it to, so the figure's sparse flag is the only
# thing a changed threshold can move.
threshold_fixture <- function() {
  stays <- tibble::tibble(
    patient_key    = 1:20L,
    department_key = rep(1:2, each = 10L),
    patient_days   = rep(10L, 20L),
    cvc_days       = rep(4L, 20L),
    ab_days        = rep(0L, 20L))
  make_clustered_calc_test_ds(stays)
}

exposed_mean_days <- function(out) {
  row <- out$patients_exposed_table
  row[row$factor == "cvc" & row$measure == "mean_days", ]
}

test_that("a calculation records its sparse-data threshold in the dataset's metadata", {
  # The threshold is recorded in the dataset it returns, so a later reader of
  # the dataset's tables tests a figure's flag against the same cut the figure
  # was drawn with, whether or not it carries the argument itself.
  default <- calculate_department_data(threshold_fixture(), use_cache = FALSE)
  raised <- calculate_department_data(
    threshold_fixture(), sparse_threshold = 40L, use_cache = FALSE)
  expect_equal(default$metadata$sparse_threshold, 16)
  expect_equal(raised$metadata$sparse_threshold, 40)

  ref_default <- calculate_reference_data(threshold_fixture(), use_cache = FALSE)
  ref_raised <- calculate_reference_data(
    threshold_fixture(), sparse_threshold = 40L, use_cache = FALSE)
  expect_equal(ref_default$metadata$sparse_threshold, 16)
  expect_equal(ref_raised$metadata$sparse_threshold, 40)

  # The unwithheld twin takes it as the published calculation does, so that an
  # audit compares figures flagged at one threshold.
  twin <- calculate_unwithheld_reference_data(
    threshold_fixture(), sparse_threshold = 40L, use_cache = FALSE)
  expect_equal(twin$metadata$sparse_threshold, 40)
  expect_identical(twin$incidence_density_rate_table,
                   ref_raised$incidence_density_rate_table)
})

test_that("a non-default sparse-data threshold moves the exposed mean-days figure's sparse flag", {
  # A figure whose effective number lies between the default threshold and a
  # raised one is not sparse under the default and sparse under the raised one:
  # the argument carries through to the figure, not only to the metadata. The
  # argument moves the threshold a flag tests against, never the effective
  # number itself, which stays the twenty exposed patients throughout.
  default <- exposed_mean_days(
    calculate_department_data(threshold_fixture(), use_cache = FALSE))
  raised <- exposed_mean_days(
    calculate_department_data(
      threshold_fixture(), sparse_threshold = 40L, use_cache = FALSE))

  expect_equal(nrow(default), 1L)
  expect_equal(nrow(raised), 1L)
  expect_equal(default$effective_value, 20)
  expect_equal(raised$effective_value, 20)
  expect_false(default$no_interval)
  expect_false(default$sparse_data)
  expect_true(raised$sparse_data)
})

test_that("a reused import recalculated at another sparse-data threshold answers to the new threshold", {
  # A dataset's calculated tables are memoised on the dataset itself, each under
  # a key that names the threshold it was drawn against, so that a calculation
  # reads no table an earlier calculation of the same object cached at another
  # threshold. Each calculation answers to its own argument:
  # raised after default the figure is sparse, lowered after raised it is not,
  # so the served flag follows the threshold just asked for, never the cached
  # one, in both directions across the threshold.
  raised_then <- function(first, second) {
    ds <- threshold_fixture()
    calculate_department_data(ds, sparse_threshold = first, use_cache = TRUE)
    calculate_department_data(
      ds, sparse_threshold = second, use_cache = TRUE)
  }
  up <- exposed_mean_days(raised_then(16L, 40L))
  down <- exposed_mean_days(raised_then(40L, 16L))

  expect_equal(nrow(up), 1L)
  expect_equal(nrow(down), 1L)
  expect_equal(up$effective_value, 20)
  expect_equal(down$effective_value, 20)
  expect_true(up$sparse_data)
  expect_false(down$sparse_data)
})

test_that("a reused import recalculated at a threshold past fifteen significant digits recomputes its entries", {
  # The threshold argument accepts whole numbers past the fifteen significant
  # digits `as.character` names them by; two such thresholds stay distinct
  # cuts and the second calculation must write its own entries.
  ds <- threshold_fixture()
  calculate_department_data(ds, sparse_threshold = 1e15, use_cache = TRUE)
  at_huge <- sort(ls(ds$.cache))
  calculate_department_data(ds, sparse_threshold = 1e15 + 1, use_cache = TRUE)
  held <- sort(ls(ds$.cache))

  expect_gt(length(at_huge), 0L)
  expect_true(all(at_huge %in% held))
  expect_gt(length(held), length(at_huge))
})

# One department of twenty patients, every one of them given an antibiotic, so
# the department holds twenty patients given any antibiotic. The department
# recorded J01CA04 and the reference the same stays on J01CR02 it alone holds, so
# the benchmark backfills J01CR02 onto the department's side as a share of 0
# over those twenty patients - an effective denominator above the default
# threshold of sixteen and below the forty used here, so the repaired row's
# sparse flag is the only thing a changed threshold can move.
backfilled_share_fixture <- function(threshold) {
  stays <- tibble::tibble(
    patient_key    = 1:20L,
    department_key = rep(1L, 20L),
    patient_days   = rep(10L, 20L),
    cvc_days       = rep(0L, 20L),
    ab_days        = rep(4L, 20L))
  own <- make_clustered_calc_test_ds(stays)
  ref <- make_clustered_calc_test_ds(
    stays,
    substances = tibble::tibble(stay = 1:20L, substance_code = "J01CR02",
                                days = 4L))
  get_benchmark_data(
    own = calculate_department_data(own, sparse_threshold = threshold,
                                    use_cache = FALSE),
    ref = calculate_reference_data(ref, sparse_threshold = threshold,
                                   use_cache = FALSE)
  )$antibiotic_utilization_table
}

backfilled_own_share <- function(antibiotic) {
  antibiotic[antibiotic$row_id %in% "J01CR02", ]
}

test_that("a benchmark's backfilled zero share flags its department side against the dataset's threshold, not a fixed count", {
  # The repaired row reads as a genuine zero share on its own side, so its
  # sparse flag is `.figure_flags()`'s on the patients given any antibiotic the
  # share rests on, exactly as the engine's own rows are flagged (§13.1.2): it
  # tracks the threshold that dataset was calculated at, never a count baked
  # into the repair. Twenty patients given any antibiotic stand above the
  # default sixteen and below the forty, so the flag is not sparse under the
  # default and sparse under the raised threshold, while the effective
  # denominator the flag tests - the twenty patients - stays put throughout.
  default <- backfilled_own_share(backfilled_share_fixture(16L))
  raised <- backfilled_own_share(backfilled_share_fixture(40L))

  expect_equal(nrow(default), 1L)
  expect_equal(nrow(raised), 1L)
  expect_equal(default$effective_value_share_own, 20)
  expect_equal(raised$effective_value_share_own, 20)
  expect_false(default$sparse_data_share_own)
  expect_true(raised$sparse_data_share_own)
})

# A benchmark of a department and the reference it is measured against: the two
# datasets are the pair whose thresholds the benchmark must reconcile. The
# department recorded J01CA04 and the reference the same stays on the J01CR02 it
# alone holds, so both datasets reach a comparable table and both must answer to
# one threshold.
benchmark_datasets <- function(own_thr, ref_thr) {
  stays <- tibble::tibble(
    patient_key    = 1:20L,
    department_key = rep(1L, 20L),
    patient_days   = rep(10L, 20L),
    cvc_days       = rep(0L, 20L),
    ab_days        = rep(4L, 20L))
  own <- make_clustered_calc_test_ds(stays)
  ref <- make_clustered_calc_test_ds(
    stays,
    substances = tibble::tibble(stay = 1:20L, substance_code = "J01CR02",
                                days = 4L))
  list(
    own = calculate_department_data(own, sparse_threshold = own_thr,
                                    use_cache = FALSE),
    ref = calculate_reference_data(ref, sparse_threshold = ref_thr,
                                   use_cache = FALSE))
}

benchmark_pair <- function(own_thr, ref_thr, named = TRUE) {
  d <- benchmark_datasets(own_thr, ref_thr)
  if (named) get_benchmark_data(own = d$own, ref = d$ref)
  else get_benchmark_data(d$own, d$ref)
}

test_that("the benchmark refuses datasets calculated at different sparse-data thresholds", {
  # A benchmark merges its datasets into one set of tables whose figures must
  # all answer to one sparse-data cut, so it refuses a pair calculated at
  # different thresholds and joins a pair calculated at one (§13.1.2). The
  # refusal names every participating dataset, so the message carries each.
  expect_error(
    benchmark_pair(16L, 40L),
    "different sparse-data thresholds \\(`own` = 16, `ref` = 40\\)",
    class = "neoipcr_benchmark_thresholds_differ")
  # Passed unnamed, a pair whose thresholds differ still answers to one refusal,
  # so the label stands in for the datasets without names.
  expect_error(
    benchmark_pair(16L, 40L, named = FALSE),
    "different sparse-data thresholds \\(an unnamed dataset = 16, an unnamed dataset = 40\\)",
    class = "neoipcr_benchmark_thresholds_differ")
  expect_error(benchmark_pair(40L, 16L), class = "neoipcr_benchmark_thresholds_differ")
  expect_no_error(benchmark_pair(16L, 16L))
  expect_no_error(benchmark_pair(40L, 40L))
})

test_that("the benchmark joins two thresholds where the datasets share only counts", {
  # A count carries no sparse-data flag, so a dataset that joins no table of
  # rates has no figure its threshold could contradict (§13.1.2): one that holds
  # none, and one whose rate tables stand under other definitions.
  ds <- benchmark_datasets(16L, 40L)
  tables <- grep("_table$", names(ds$ref), value = TRUE)
  expect_gt(length(tables), 10L)
  counts_only <- ds$ref
  counts_only[tables] <- NULL
  joined <- get_benchmark_data(own = ds$own, ref = counts_only)
  expect_equal(joined$sparse_threshold, 16)
  expect_equal(joined$n_patients$total_ref, ds$ref$n_patients$total)
  # One shared table is enough to refuse the pair.
  one_table <- counts_only
  one_table$usage_density_rate_table <- ds$ref$usage_density_rate_table
  expect_error(get_benchmark_data(own = ds$own, ref = one_table),
               class = "neoipcr_benchmark_thresholds_differ")
})

test_that("a calculation refuses a sparse-data threshold that is not a whole number at least 1", {
  # The threshold is a positive whole number; a lesser, fractional, or
  # non-numeric argument is refused before any table is built (§13.1.2).
  for (bad in list(0L, -1L, 2.5, "16")) {
    expect_error(calculate_department_data(threshold_fixture(),
                                           sparse_threshold = bad,
                                           use_cache = FALSE),
                 "sparse_threshold.*must be a whole number", class = "rlang_error")
  }
  expect_error(calculate_reference_data(threshold_fixture(),
                                        sparse_threshold = 0L,
                                        use_cache = FALSE),
               "must be a whole number", class = "rlang_error")
})

test_that("a benchmark reads a dataset stored before the threshold member at the default", {
  # A dataset serialized before metadata carried sparse_threshold has no member
  # to read, so it answers to the flag functions' default 16 (the only place the
  # 16 stands for that case, NEOIPC-PERMANENT(sparse-threshold-from-metadata)):
  # a partner at another threshold still clashes with it, and a partner at 16
  # joins it (§13.1.2). A dataset built at 16 has that member removed to stand
  # for one stored before it existed.
  clash <- benchmark_datasets(16L, 40L)
  clash$own$metadata$sparse_threshold <- NULL
  expect_error(
    get_benchmark_data(own = clash$own, ref = clash$ref),
    "different sparse-data thresholds \\(`own` = 16, `ref` = 40\\)",
    class = "neoipcr_benchmark_thresholds_differ")
  join <- benchmark_datasets(16L, 16L)
  join$own$metadata$sparse_threshold <- NULL
  expect_no_error(get_benchmark_data(own = join$own, ref = join$ref))
})

test_that("the benchmark carries the one sparse-data threshold it flagged against", {
  # The join tests every merged figure against a single threshold, so a reader
  # must not re-derive it from which datasets took part; `get_benchmark_data()`
  # stores it as a top-level member (§13.1.2). A join at the default carries 16;
  # a join at a raised threshold carries the raised value; a dataset stored
  # before metadata carried the member still reads the default.
  expect_equal(benchmark_pair(16L, 16L)$sparse_threshold, 16)
  expect_equal(benchmark_pair(40L, 40L)$sparse_threshold, 40)
  before <- benchmark_datasets(16L, 16L)
  before$own$metadata$sparse_threshold <- NULL
  expect_equal(get_benchmark_data(own = before$own, ref = before$ref)$sparse_threshold, 16)
})
