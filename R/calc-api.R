#' Calculate a NeoIPC reference data set
#'
#' The `metadata$dataset_options` the result carries are a serializable copy
#' of the dataset's: an exception list is replaced by the marker
#' `"exception_list_applied"` and the department filter by `"applied"` — an
#' empty filter, which the import does not apply, leaves as `NULL` — so
#' reference data names neither the records a list exempted nor the
#' departments it was built from. `validationSummary` is the dataset's
#' validation summary (see [import_dhis2()]), or, where a non-NULL `edition`
#' narrowed the import, that part's own recount of it (see `edition`); a
#' dataset without it is refused. `reconciliationSummary` is the dataset's
#' reconciliation summary (see [import_dhis2()]), the part's recount under an
#' `edition` likewise, `NULL` for a dataset written before the summary
#' existed; a summary of another shape is refused. `withheld` is the dataset's
#' index of the cells its report withholds — the rows, counts, figures, and
#' numbers of patients it does not print — named by coordinate and never by
#' value; a reference dataset as calculated already carries the cells its
#' reference SSI rate table suppressed (§13.10.4), and, of a row of the usage
#' table that lacks stays of fewer than 5 departments because their forms leave
#' its days blank, the contributors, and the figure too where it would tell
#' these stays' patient-days; a figure that hides them stands at 1 decimal, over
#' all of the table's patient-days, by which it can be a few tenths too low, and
#' a 0 as it is (§13.1.6). The days of any
#' ventilatory support, in the device-associated table as well, can be among
#' these cells.
#' `table_contributors`
#' counts who fed the figures of the pooled tables that the dataset holds (API
#' design §13.1.6), without the patients where the report of a class or range
#' withholds their number, keyed
#' `table`, the table's slot: a table's own entry leaves `abr` and `row`
#' `NA`, every data row of a table carries its own `row`, and a row of the
#' density tables of §13.8.5, the resistance-rate tables of §13.8.6, and the
#' completeness table of §13.8.7 carries `abr` too, the resistance category,
#' the completeness table's `row` holding the test condition; the measures are
#' `n_departments` and `n_patients`, and no entry names a department.
#' `n_patients_without_birth_weight` is the number of the patient records
#' without a recorded birth weight, which no birth-weight class holds. A dataset
#' over a class or range has no such slot, since beside its number of patient
#' records it could give away the size of a withheld birth-weight figure (API
#' design §13.2).
#'
#' The dataset must have been imported with `include_department`,
#' `include_patient`, `include_enrollment`, and `include_event` each not
#' `"no"` (see [dhis2_dataset_options()]): the calculations group on the
#' department, weight on the patients and enrolments, and read the events'
#' dates, types, and links, and under the `"pseudo"` event tier the findings
#' carry the infectious-agent `pathogen_key`. The reference calculation also
#' reads the patient table's `birth_weight` and `total_gestation_days`, which
#' the patient table carries at the `"pseudo"` and the `"full"` tier alike when
#' `patient_columns` selects `birth_weight` and `gestational_age`. A dataset
#' below any of these tiers, or missing either column, is refused with an error
#' of class `neoipcr_unmet_import_options`.
#'
#' Where the findings hold codes the NeoIPC infectious-agent list lacks, a
#' warning of class `neoipcr_unknown_infectious_agent_code` is raised once,
#' with the codes in its field `codes`: the infectious-agent tables count such
#' a code in their Totals only, and no resistance category applies to it.
#'
#' @section Versions of the rate definitions:
#' `metadata$rate_definitions` stamps each table the result carries, one row
#' per slot (`table`), with `version`, the version of the definitions of the
#' table's rates, which a change to that table's definitions raises and no
#' other; and the digests of what the table reads from the bundled
#' infectious-agent list, each `NA` where it does not read it:
#' `common_commensal_digest`, the common commensals, on which the incidence
#' densities' rate definitions split the kinds of sepsis;
#' `concept_mapping_digest`, the concept each code names, by which the tables
#' whose rows are infectious agents and the completeness of antimicrobial
#' susceptibility testing count an infectious agent once per infection;
#' `groups_tree_digest` or `ontology_tree_digest`, the tree of the rows over
#' the reporting groups or over the full ontology, which a table whose rows
#' are infectious agents reads in its version, with the `layout` of its rows;
#' and `applicability_digest`, to which infectious agents each resistance
#' category applies, which the tables of the resistance categories read. Two
#' digests of what the table reads from the dataset's own substance metadata
#' stand beside them: `aware_category_digest`, the AWaRe category the
#' metadata gives every substance of the antimicrobial substances option set,
#' a substance without a category included as such, which the exposure rates
#' and the antibiotic use read; and `atc5_group_digest`, the ATC group the
#' metadata gives each such substance, a substance without a group included
#' as such, which the antibiotic use reads.
#' [get_benchmark_data()] joins a table of two datasets only where its stamps
#' match, so that a release of the list that changes only what a table does
#' not read leaves it comparable. `metadata$infectious_agent_tables` names
#' the release of the list (`version`, `commit`) and the `layout` of the
#' tables whose rows are infectious agents, and `metadata$neoipcr_version`
#' the version of neoipcr that calculated the result. The stamps do not
#' reach the `table_contributors` counts (API design §13.1.6): they define
#' no rate, join no benchmark table, and `get_benchmark_data()` carries them
#' unjoined beside the joined figures (API design §13.11.2).
#'
#' @param x The neoipcr_ds object containing the data
#' @param edition The birth-weight class or gestational-age range to report:
#'   one of the published edition names (`"500–999 g"`, `"1000–1499 g"`,
#'   `"24–27 weeks"`, `"28–31 weeks"`), or a named list of range options
#'   (`birth_weight_from`, `birth_weight_to`, `gestational_age_from`,
#'   `gestational_age_to`), each a whole number within R's integer range given
#'   as an integer, a whole double, or a numeric string, or `NULL` naming the
#'   side that stays unbounded; `NULL` (the default) reports the whole import.
#'   A malformed `edition` aborts with class `neoipcr_invalid_edition` whatever
#'   its bounds. An edition that bounds at least one side runs the reference
#'   calculation over `x` narrowed to those bounds on a fresh cache, states the
#'   whole-range import's effective analysis period, records beside it in
#'   `metadata$effective_analysis_period_is_whole_range_import` that this
#'   period is the whole-range import's — the result's stamped options, being
#'   the narrowed ones, cannot tell the edition's narrowing from one applied
#'   at the import, and a dataset without the record states its own span —
#'   and requires a
#'   whole-range import (one that carries no range bound of its own), so an
#'   already-bound import aborts with the same class. The narrowed run recounts
#'   the part's own `validationSummary` and `reconciliationSummary`, since what
#'   the whole-range import recorded of the patients the bounds drop says
#'   nothing about the part; an import missing the kept content its populated
#'   summary recounts from, or keeping it in a shape this version's import does
#'   not write, aborts with class `neoipcr_edition_needs_kept_slots` — import
#'   it again at the whole range. An edition that bounds nothing runs the plain
#'   calculation over `x`. Of these, only the
#'   bounds of the four published reports — a name's, or a list matching one
#'   of them, whichever order it names its options in — are a part of their
#'   division as API-DESIGN.md §13.11.2 names it, the part the joint
#'   withholding rules of that section judge; any other bounds name no such
#'   part. The narrowing itself applies to every bounds, published or not, and
#'   a published edition's part then carries the joint rules of §13.11.2, which
#'   mark and blank the cells its report withholds; any other bounds name no
#'   such part and store none. Every run, `edition` or none, aborts with class
#'   `neoipcr_unmet_import_options` when the patient table lacks `birth_weight`
#'   or `total_gestation_days`, which the reference calculation reads for every
#'   dataset it builds.
#'   A run that bounds nothing — no `edition`, or a list whose named bounds all
#'   stand `NULL` — is the overall report. [calculate_reference_data()] takes a
#'   whole-range import for it: over an import that carries a range bound of its
#'   own it aborts with the same class, since the bound such an import carries
#'   and the marks an unwithheld edition leaves off cannot be told apart by a
#'   reader. [calculate_unwithheld_reference_data()], the route of a published
#'   edition's audit, takes such an import and builds the range it holds.
#' @param use_cache Whether the calculation may read the figures cached on `x`
#'   and cache its own there. Under `FALSE` it computes on a cache private to
#'   the call, so `x`'s cache keeps its entries, none read and none written;
#'   either way each figure its tables share is computed once.
#' @param sparse_threshold A whole number of at least 1, the effective count or
#'   denominator below which a row's figure is flagged sparse (API design
#'   §13.1.2); a lesser one is refused. Stored in the dataset's metadata, so
#'   every table this dataset builds and every [get_benchmark_data()] over it
#'   test the same threshold; it defaults to 16.
#'
#' @returns A NeoIPC reference data set, its report's withheld cells marked.
#' @export
calculate_reference_data <- function(x, edition = NULL, use_cache = TRUE,
                                     sparse_threshold = 16L) {
  ds <- .build_reference_data(x, edition = edition, use_cache = use_cache,
                              sparse_threshold = sparse_threshold)
  ds <- .withhold_usage_row_stays(ds, x, edition)
  ds <- .apply_reference_withholding(x, edition, ds)
  .settle_network_effects(ds)
}

#' Calculate a NeoIPC reference data set before its edition withholding
#'
#' This runs the same reference calculation as [calculate_reference_data()] and
#' returns it before that route applies a published edition's §13.11.2 joint
#' withholding and, with an edition or without, that of the usage rows that
#' stays with a blank day count leave (§13.1.6): each count, figure, and row a
#' published dataset would mark by these carries its own figures here. It does
#' not undo the §13.10.4
#' minimum-cell disclosure control, which belongs to the reference SSI rate table
#' and cascades over the SSI figures that leave with the withheld overall cell —
#' its counts, detection, resistance, and secondary-BSI figures, and its
#' contributors: over a dataset that stores the table, its suppressed cells and
#' every figure the cascade reaches stand blanked here and their coordinates
#' stand recorded in `withheld` (see [calculate_reference_data()]). It exists
#' for the audit of the reference report's edition withholding, which compares a
#' published, withheld dataset against what the same data would have printed
#' before that withholding; a blanked SSI cell stands blank on both sides of
#' that comparison. Nothing published reads this result: no report renders it,
#' no benchmark joins it, and it is never uploaded, since a Partner Report
#' benchmarked against it would print the very figures the edition withholds.
#' [calculate_reference_data()] is the route to a dataset a report or a
#' benchmark reads. It takes the same arguments as
#' [calculate_reference_data()] and returns the same dataset before that one
#' marks these cells. The dataset bears
#' `metadata$edition_withholding` `"unwithheld"`; [write_json()] writes such a
#' file, since the audit works from it, while the routes that read a reference
#' for published output — the `get_*_table()` accessors that take a reference,
#' [calculate_department_data()] reading it as its `ref`, and
#' [get_benchmark_data()] — refuse it (`neoipcr_unwithheld_reference`); the
#' `get_*_table()` accessors that take a dataset alone run
#' `check_neoipcr_ds()` first and refuse every reference dataset with a plain
#' type error, so the mark never reaches their published output.
#'
#' @inheritParams calculate_reference_data
#' @returns A NeoIPC reference data set with the cells of its edition's
#'   withholding and those of the usage rows of §13.1.6 restored and, where it
#'   stores the reference SSI rate table, its §13.10.4 cells and the cascade's
#'   SSI figures still blanked and recorded.
#' @export
calculate_unwithheld_reference_data <- function(x, edition = NULL,
                                                use_cache = TRUE,
                                                sparse_threshold = 16L) {
  ds <- .build_reference_data(x, edition = edition, use_cache = use_cache,
                              sparse_threshold = sparse_threshold,
                              fn_name = "calculate_unwithheld_reference_data",
                              published = FALSE) |>
    .settle_network_effects()
  # The mark tells an audit file from a published one wherever the dataset
  # stands, and `write_json()` writes it: the audit works from these files.
  # The publishing routes refuse a marked dataset — see
  # `.assert_publishable_reference()`.
  ds$metadata$edition_withholding <- "unwithheld"
  ds
}

# The reference build both `calculate_reference_data()` and
# `calculate_unwithheld_reference_data()` share. It applies the §13.10.4
# minimum-cell blanking of the reference SSI rate table and the cascade's
# withholding of the SSI figures that leave with its withheld overall cell, and
# returns the dataset before the withholding of §13.1.6 on the usage rows and
# the §13.11.2 edition withholding.
# `calculate_reference_data()` applies both on top of what this returns;
# `calculate_unwithheld_reference_data()` returns it without either,
# its §13.10.4 blanking standing as this build left it. `published` tells the
# two routes apart: only the published one refuses a run that bounds nothing
# over an import that carries a range bound. `call` reaches the refusals from
# the entry the caller used, so their banners name `calculate_reference_data()`
# or `calculate_unwithheld_reference_data()`, never this function.
.build_reference_data <- function(x, edition = NULL, use_cache = TRUE,
                                  sparse_threshold = 16L,
                                  fn_name = "calculate_reference_data",
                                  published = TRUE,
                                  call = rlang::caller_env()) {
  check_neoipcr_ds(x)
  # From here on the calculation reads its own cache: `x`'s, or one private to
  # the call under `use_cache = FALSE`.
  x <- with_call_cache(x, use_cache)
  use_cache <- TRUE
  # Three-valued gates all need to be non-"no" for the reference
  # pipeline: department grouping, per-patient / per-enrollment / per-
  # event denominators, and hierarchy metadata for the country-level
  # joins all feed into the computed reference data. The `"pseudo"` event
  # tier supplies the dates, types, and links these read, and the findings'
  # infectious-agent keys. The reference route additionally reads
  # `birth_weight` and `total_gestation_days` from the patient records on
  # every run, so `include_patient` cannot be `"no"`; the pseudonymized
  # tier carries both through `patient_columns` (reference-withholding.R).
  assert_options_for(x, required = list(
    include_department = c("pseudo", "full"),
    include_patient    = c("pseudo", "full"),
    include_enrollment = c("pseudo", "full"),
    include_event      = c("pseudo", "full")
  ), fn_name = fn_name, reasons = list(
    include_patient = gettext(
      "The reference calculation reads `birth_weight` and `total_gestation_days` from the patient records on every run.")
  ))
  assert_validation_summary(x, fn_name = fn_name)
  assert_reconciliation_summary(x, fn_name = fn_name)
  assert_hierarchy_pair(x, fn_name = fn_name)
  # A class or range edition runs the whole calculation over the import narrowed
  # to its bounds, on a fresh cache so the builders recompute the denominators
  # over the part rather than reuse the whole range's. The reference calculation
  # reads the birth-weight and gestational-age columns of the patient table on
  # every run, edition or no edition (reference-withholding.R).
  edition_bounds <- .edition_to_bounds(edition, call = call)
  .assert_reference_import_columns(x, fn_name = fn_name, call = call)
  .assert_fit_for_calculation(x, fn_name = fn_name, call = call)
  # The effective analysis period is the whole-range import's: the few
  # surveillance-end dates a small part holds must not shrink the period the
  # dataset states, so it is computed before the narrowing.
  effective_analysis_period <- get_effective_analysis_period(x)
  if (!is.null(edition_bounds)) {
    .assert_whole_range_import(x, fn_name = fn_name, call = call)
    x <- .narrow_edition_import(x, edition_bounds)
  } else if (published) {
    .assert_whole_range_import(x, fn_name = fn_name, edition_bounded = FALSE,
                               call = call)
  }
  # The unknown-code warning reads the findings the run answers for, so it
  # follows the narrowing: an edition answers for its part, not for codes the
  # whole import holds beside it.
  .warn_unknown_infectious_agent_codes(x)
  check_number_whole(sparse_threshold, min = 1, call = call)
  # The threshold every row's sparse-data flag of this dataset tests against
  # (§13.1.2), set before the first table is built so every builder reads it
  # from the dataset rather than its own argument. The cache keys the builders
  # write compose this threshold in (`cache.R`), so entries an earlier
  # calculation warmed under another cut answer nothing here.
  x$metadata$sparse_threshold <- sparse_threshold

  # `metadata$countries` is always a tibble under the three-mode schema
  # contract; gate on the key column instead of null-ness. Under "no" the
  # tibble is 0×0 so `country_key` is absent.
  if(!("country_key" %in% names(x$metadata$countries)))
    logger::log_warn(
      "Data is missing country metadata; the resulting dataset cannot be used to create reference reports.",
      namespace = "neoipcr")

  # The dataset's range decides which tables it stores (§13.11.2, at
  # `unprinted()` below).
  range_bound <- .import_has_range_bound(x)

  # The overview gives the totals of its counts alone: over the departments,
  # they would tell single departments' sizes (§13.2). A stay whose
  # surveillance-end form records no patient-days adds none, and leaves the
  # tables whose rates divide patient-days whole in their own builders
  # (§13.1.4 item 5).
  pd <- get_risk_time(x, use_cache = use_cache)$patient_days
  # The departments that enter the quartiles of a row over all patient-days. A
  # stay without a department counts in the totals and stands as no department
  # of its own (§13.10.4, §13.11.1), and a department whose stays record no
  # patient-days carries a missing total.
  pd_dept <- get_risk_time(
    x,
    group_cols = "enrollment_department_key",
    use_cache = use_cache) |>
    dplyr::filter(!is.na(.data$enrollment_department_key)) |>
    dplyr::pull("patient_days")

  rp <- x |>
    get_risk_population(use_cache = use_cache)

  # The dataset's surgical counts are those of the surgery table's overall row
  # (§13.9.4).
  surgery_counts <- x |>
    get_surgery_counts(use_cache = use_cache)
  # The grouped counts stand keyed by the stay leg's department, so a stay
  # recorded under none contributes a row the blank key alone identifies,
  # which is no department. The totals above keep such a stay's procedures.
  surgery_counts_by_dept <- x |>
    get_surgery_counts(
      group_cols = "enrollment_department_key",
      use_cache = use_cache) |>
    dplyr::filter(!is.na(.data$enrollment_department_key))

  ds_opts <- serializable_dataset_options(
    x$metadata$dataset_options, keep_department_filter = FALSE)
  assert_serializable_dataset_options(ds_opts, allow_department_filter = FALSE)

  # A class or range report prints the overview's counts (§13.2), the case-mix
  # figures (§13.11.1), and the tables of
  # §13.3, §13.4, and §13.6, so its reference dataset stores none of the tables
  # it leaves out (§13.11.2): each such slot stands as
  # `NULL`, which the benchmark reads as a table the reference lacks and leaves
  # the department's own table standing (§13.1.3). The whole-range reference builds
  # all of them. The gate is the import's own range bound, so it covers a
  # published edition and a bound import alike; a bound import run without a published edition (`edition =
  # NULL`) names no published part, so §13.11.2 stores no withheld marks for it
  # and the figures it keeps stand unmarked.
  unprinted <- function(build) if (range_bound) NULL else build()

  # The reference SSI rate table stands blanked of its suppressed cells when
  # it is built (§13.10.4); its withheld coordinates are recorded once the
  # dataset exists, so the index and the stored table agree from the first
  # serialization. A class or range dataset stores no SSI table (§13.11.2),
  # so the pair is computed only where that table stands, and nothing is
  # recorded for a dataset that stores none.
  ssi_rate_pair <- unprinted(function() .ref_ssi_rate_pair(x, use_cache))

  tables <- rlang::list2(
      birth_weight_figure = x|> get_birthweight_figure_data(reference = TRUE),
      gestational_age_figure = x|> get_gestational_age_figure_data(reference = TRUE),
      n_departments = x$enrollments$department_key[
        !is.na(x$enrollments$department_key)] |> unique() |> length(),
      n_patients = tibble::tibble(total = rp$n_patients),
      !!!.patients_without_birth_weight_slot(x),
      n_enrollments = tibble::tibble(total = rp$n_enrollments),
      n_patient_days = tibble::tibble(
        total = pd,
        quartile_departments = sum(
          pd_dept >= quartile_minimum_denominator[["days"]], na.rm = TRUE)),
      n_surgical_departments = nrow(surgery_counts_by_dept),
      n_surgical_patients =
        tibble::tibble(total = surgery_counts$n_patients_operated),
      n_surgical_procedures =
        tibble::tibble(total = surgery_counts$n_operations),
      # A class or range report prints none of these counts and withholds some of
      # the rows that hold them (§13.11.2), so its dataset has no such slot.
      !!!if (!range_bound) list(n_infections = .infection_totals(x, use_cache)),
      n_patients_with_severe_infection =
        .get_severe_infection_patient_count(x, use_cache),
      validationSummary = x$validationSummary,
      # NEOIPC-PERMANENT(dataset-format): `NULL` for a raw dataset written
      # before the slot existed; see `assert_reconciliation_summary()`.
      reconciliationSummary = x$reconciliationSummary,
      # The index of the cells this dataset's report withholds; empty in a
      # newly calculated dataset.
      withheld = withheld_index(),
      usage_density_rate_table =
        get_usage_density_rate_table(x, use_cache),
      patients_exposed_table =
        get_patients_exposed_table(x, use_cache),
      antibiotic_utilization_table =
        unprinted(function()
          get_antibiotic_utilization_table(x, use_cache)),
      surgery_rate_table =
        unprinted(function()
          get_ref_surgery_rate_table(x, use_cache)),
      ssi_rate_table =
        unprinted(function() ssi_rate_pair$table),
      incidence_density_rate_table =
        get_incidence_density_rate_table(x, use_cache),
      dev_ass_incidence_density_rate_table =
        get_dev_ass_incidence_density_rate_table(x, use_cache),
      infectious_agent_detection_rate_per_agent_table =
        unprinted(function()
          get_infectious_agent_detection_rate_per_agent_table(x, use_cache)),
      infectious_agent_detection_rate_per_agent_ontology_table =
        unprinted(function()
          get_infectious_agent_detection_rate_per_agent_table(
            x, use_cache, rows = "ontology")),
      abr_infection_rate_table =
        unprinted(function()
          get_abr_infection_rate_table(x, use_cache)),
      abr_infection_rate_ontology_table =
        unprinted(function()
          get_abr_infection_rate_table(x, use_cache, rows = "ontology")),
      infectious_agent_resistance_rate_table =
        unprinted(function()
          get_infectious_agent_resistance_rate_table(x, use_cache)),
      infectious_agent_resistance_rate_ontology_table =
        unprinted(function()
          get_infectious_agent_resistance_rate_table(
            x, use_cache, rows = "ontology")),
      secondary_bsi_rate_table =
        unprinted(function()
          get_secondary_bsi_rate_table(x, use_cache)),
      infectious_agent_detection_rate_per_inf_type_table =
        unprinted(function()
          get_infectious_agent_detection_rate_per_inf_type_table(x, use_cache)),
      resistance_test_rate_table =
        unprinted(function()
          get_resistance_test_rate_table(x, use_cache)),
      table_contributors = .table_contributors(x, use_cache)
  )
  # Before anything is withheld, so that a row, a column, or a table that leaves
  # takes its effects along. A usage row that loses its figure alone, for stays
  # with a blank day count (§13.1.6), keeps its effect, which tells nothing of
  # these stays. Which effects the dataset stores is settled once nothing more
  # leaves (.settle_network_effects()).
  tables <- .with_network_effects(tables, x)
  # The slot keeps no entry of a table the dataset leaves out, which would state
  # the departments and patients behind figures the report does not print.
  stored <- names(purrr::discard(tables, is.null))
  tables$table_contributors <- dplyr::filter(
    tables$table_contributors, .data$table %in% stored)
  # The stamping stamps each table the result carries (see the "Versions of
  # the rate definitions" section); `.carried_tables()` lists the tables a result
  # stores except those it stores as `NULL` (§13.11.2), and a table this
  # calculation does not store at all — the infections table of a range-bound
  # dataset — is stamped nowhere, so the stamping covers exactly the tables a
  # reader finds. The metadata stands first in the result, ahead of the tables
  # it describes.
  ref <- structure(
    c(
      list(
        metadata = c(
          list(
            calculated = lubridate::now("UTC"),
            neoipcr_version = .neoipcr_version(),
            rate_definitions = .rate_definitions(
              substances = x$metadata$antimicrobialSubstances,
              carried = .carried_tables(tables)),
            infectious_agent_tables = .infectious_agent_tables(),
            dataset_options = ds_opts,
            data_up_to = x$metadata$system$date,
            effective_analysis_period = effective_analysis_period),
          # An edition's stamped options are indistinguishable from an import
          # bound at the import; where the edition bounded at least one side,
          # this record is what tells the two apart, and the period above is
          # then the whole-range import's, computed before the narrowing. A
          # dataset without the record states its own span.
          if (!is.null(edition_bounds))
            list(effective_analysis_period_is_whole_range_import = TRUE),
          list(countries = get_countries_with_wb_class(x),
               sparse_threshold = sparse_threshold))),
      tables),
    class = c("neoipcr_ref_ds", "neoipcr_rep_ds", "list"))
  # The cells the reference SSI rate table suppressed are recorded and blanked
  # on the stored dataset here (§13.10.4): `withhold_cells` records the
  # coordinate before it blanks the cell's measures, and a dataset whose index
  # marks a cell still holding a value is refused wherever a calculated
  # dataset is checked and where it is serialized. A class or range dataset
  # stores no SSI table (§13.11.2), so its pair is `NULL` and nothing is
  # recorded on it.
  if (!is.null(ssi_rate_pair))
    for (i in seq_len(nrow(ssi_rate_pair$withheld)))
      ref <- withhold_cells(
        ref, "ssi_rate_table",
        keys = c(row_kind = ssi_rate_pair$withheld$row_kind[[i]],
                 level = ssi_rate_pair$withheld$level[[i]],
                 parent_group = ssi_rate_pair$withheld$parent_group[[i]]))
  ref
}

#' Calculate a NeoIPC department report data set
#'
#' The `metadata$dataset_options` the result carries are a serializable copy
#' of the dataset's: an exception list is replaced by the marker
#' `"exception_list_applied"`, while the department filter — the
#' department's own — is kept. `validationSummary` is the dataset's
#' validation summary (see [import_dhis2()]); a dataset without it is
#' refused. `reconciliationSummary` is the dataset's reconciliation summary
#' (see [import_dhis2()]), `NULL` for a dataset written before the summary
#' existed; a summary of another shape is refused. `withheld` is the dataset's
#' index of the cells its report withholds — the rows, counts, figures, and
#' numbers of patients it does not print — named by coordinate and never by
#' value; a dataset as calculated carries it empty.
#'
#' The dataset must have been imported with `include_department`,
#' `include_patient`, `include_enrollment`, and `include_event` each not
#' `"no"` (see [dhis2_dataset_options()]): the calculations group on the
#' department, weight on the patients and enrolments, and read the events'
#' dates, types, and links, and under the `"pseudo"` event tier the findings
#' carry the infectious-agent `pathogen_key`. A dataset below any of these
#' tiers is refused with an error of class `neoipcr_unmet_import_options`.
#' Every run, on any tier, likewise aborts with that class when the patient
#' table lacks `birth_weight` or `total_gestation_days`, which the department
#' calculation reads for every dataset it builds; the patient table decides,
#' not the options. A caller at the pseudonymized tier therefore selects
#' `birth_weight` and `gestational_age` in `patient_columns` (see
#' [dhis2_dataset_options()]), since only a selected attribute arrives there.
#'
#' The department's `ssi_rate_table` adds no further demand on the enrolment tier
#' beyond the four above: as the single-dataset table does, it reads the stay's
#' department and the enrolment `status` the cancelled-stay exclusion needs, and
#' both arrive at the pseudonymized tier (§13.10.1). As every calculation does,
#' this one refuses an import whose dataset still holds a kept cancelled stay, a
#' deleted record, or a patient without a stay with the same class, naming
#' `calculate_department_data` and the `filter_for_calculation()` that drops
#' them; the pseudonymized tier is not refused for its own sake. The shape an
#' earlier build left is closed the same way: a dataset that stored no enrolment
#' `status` under options that kept incomplete enrolments is refused on that
#' option shape, since its cancelled stay carries no status for the check to
#' read.
#'
#' Where the findings hold codes the NeoIPC infectious-agent list lacks, a
#' warning of class `neoipcr_unknown_infectious_agent_code` is raised once,
#' as [calculate_reference_data()] raises it. The result carries the versions
#' of its tables' rate definitions as [calculate_reference_data()] describes
#' them.
#'
#' The result carries `ssi_rate_table`: the department's own surgical site
#' infection rate of API design §13.10. It carries
#' `n_patients_without_birth_weight`, the number of its patient records without
#' a recorded birth weight, unless its import bounds birth weight or
#' gestational age, as in [calculate_reference_data()].
#'
#' @section The design effects of a reference:
#' A figure's interval divides its counts by a design effect, which corrects for
#' the clustering of events and days within patients. A small department cannot
#' estimate it well, so where `ref` is given, every table takes that reference's
#' (API design §13.1.4, item 4). A figure keeps its own design effect where it
#' rests on 8 or more degrees of freedom. Any other, a 0 and a share of 100%
#' included, takes the first of these that stands:
#'
#' 1. the reference's design effect for the row, over all its patients, whatever
#'    birth weights or gestational ages the import `x` is bounded to;
#' 2. where the reference holds it back, because the row's events are too few, or
#'    lie in too few departments or mostly in 1, its denominator is too small, or
#'    the row is withheld, and where it lacks the row, as that of an infectious
#'    agent which no other department found, that of the nearest row above it that
#'    has one, for the surgical site infection rate that of a pooled row naming the
#'    row's group first;
#' 3. what the figure takes without `ref`: the larger of its own design effect
#'    and a fallback, which is 1 but for a figure that counts days or operations.
#'
#' A share that counts each patient once takes a design effect of 1 whatever its
#' figure. The result names in `metadata$network_effects`, by a digest, the
#' reference that offered its figures these design effects, whether or not any
#' figure took one; `NA` stands without `ref`, and where that reference stores no
#' effect but the surgical site infection rate's.
#' [get_benchmark_data()] gives a 0 that it fills in for the department the same,
#' from that reference or from the only one over the whole range that it is
#' given, and where it has neither, what a 0 takes without a reference.
#'
#' @param x The neoipcr_ds object containing the data
#' @param use_cache Whether the calculation may read the figures cached on `x`
#'   and cache its own there. Under `FALSE` it computes on a cache private to
#'   the call, so `x`'s cache keeps its entries, none read and none written;
#'   either way each figure its tables share is computed once.
#' @param ref A whole-range `neoipcr_ref_ds` whose tables supply the network's
#'  design effects (see "The design effects of a reference"). `NULL`, the
#'  default, leaves each figure on its own design effect or its fallback. A
#'  table of a reference stored before it held the effects supplies none. A
#'  reference dataset
#'  that predates the surgical site infection table is refused, naming it and its
#'  recalculation. A reference whose stored withheld index is malformed is
#'  refused (`neoipcr_malformed_withheld_index`), since an index that lost a
#'  coordinate could hide a withheld effect. A reference whose
#'  import bounds birth weight or gestational
#'  age is refused too, naming the bound, as §13.1.4 item 4 needs the design
#'  effect the reference stores over its whole range.
#' @param sparse_threshold A whole number of at least 1, the effective count or
#'   denominator below which a row's figure is flagged sparse (API design
#'   §13.1.2); a lesser one is refused. Stored in the dataset's metadata, so
#'   every table this dataset builds and every [get_benchmark_data()] over it
#'   test the same threshold; it defaults to 16.
#'
#' @returns A NeoIPC department report data set
#' @export
calculate_department_data <- function(x, use_cache = TRUE, ref = NULL,
                                      sparse_threshold = 16L) {
  check_neoipcr_ds(x)
  # From here on the calculation reads its own cache: `x`'s, or one private to
  # the call under `use_cache = FALSE`.
  x <- with_call_cache(x, use_cache)
  use_cache <- TRUE
  check_neoipcr_ref_ds(ref, allow_null = TRUE)
  assert_whole_range_reference(ref, fn_name = "calculate_department_data")
  # Three-valued gates all need to be non-"no" for the department
  # pipeline: department grouping, per-patient / per-enrollment / per-
  # event denominators. The `"pseudo"` event tier supplies the dates, types,
  # and links these read, and the findings' infectious-agent keys.
  assert_options_for(x, required = list(
    include_department = c("pseudo", "full"),
    include_patient    = c("pseudo", "full"),
    include_enrollment = c("pseudo", "full"),
    include_event      = c("pseudo", "full")
  ), fn_name = "calculate_department_data")
  assert_validation_summary(x, fn_name = "calculate_department_data")
  assert_reconciliation_summary(x, fn_name = "calculate_department_data")
  assert_hierarchy_pair(x, fn_name = "calculate_department_data")
  # The department calculation reads the birth-weight and gestational-age
  # columns of the patient table on every run, as the reference calculation
  # does (reference-withholding.R).
  .assert_reference_import_columns(x, fn_name = "calculate_department_data")
  .assert_fit_for_calculation(x, fn_name = "calculate_department_data")
  .warn_unknown_infectious_agent_codes(x)
  check_number_whole(sparse_threshold, min = 1)
  # The threshold every row's sparse-data flag of this dataset tests against
  # (§13.1.2), set before the first table is built so every builder reads it
  # from the dataset rather than its own argument. The cache keys the builders
  # write compose this threshold in (`cache.R`), so entries an earlier
  # calculation warmed under another cut answer nothing here.
  x$metadata$sparse_threshold <- sparse_threshold
  # The reference's design effects, which every table's rows take by §13.1.4
  # item 4, reach the builders the same way (`R/network-effect.R`).
  if (!is.null(ref))
    x$metadata$network <- .network_reference(ref)

  rt <- x |>
    get_risk_time(use_cache = use_cache)
  rp <- x |>
    get_risk_population(use_cache = use_cache)
  surgery_counts <- x |>
    get_surgery_counts(use_cache = use_cache)
  surgery_counts_by_dept <- x |>
    get_surgery_counts(
      group_cols = "enrollment_department_key",
      use_cache = use_cache)

  # The department's own usage table: the wired builder's, whose rows carry
  # their own intervals over the department's patients; the report's shape
  # of it names the columns `days` and `rate` and keeps its own factor
  # order, so the builder's table is renamed and releveled onto it.
  usage_density_rate_table <-
    get_usage_density_rate_table(x, use_cache, include_quartiles = FALSE) |>
    dplyr::rename(days = "n", rate = "pooled") |>
    dplyr::arrange(.data$factor)

  ds_opts <- serializable_dataset_options(
    x$metadata$dataset_options, keep_department_filter = TRUE)
  # Kish's effective number of the department's patients over their
  # patient-days (API design §13.1.4 item 3), stored in the metadata so a
  # department's own rate row that falls to the Kish fallback can use it
  # (item 4), and so the benchmark's backfilled antibiotic zero of a department
  # side reads the same bound that row's own zero does (§13.1.3). A department
  # serialized before this member existed carries no number; its backfilled
  # zero keeps the raw-day Poisson (item 3). Without a known patient-day
  # total, whether recorded or left blank, there is no number to estimate.
  kish_effective_patients <- if (!is.na(rt$patient_days) && rt$patient_days > 0)
    .kish_effective_number(.known_day_totals(get_risk_time(
      x, group_cols = "patient_key", use_cache = use_cache)$patient_days))
  else
    NA_real_

  assert_serializable_dataset_options(ds_opts, allow_department_filter = TRUE)

  tables <- rlang::list2(
      birth_weight_figure = get_birthweight_figure_data(x),
      gestational_age_figure = get_gestational_age_figure_data(x),
      n_departments = if (!is.null(x$enrollments$department_key)) {
        x$enrollments$department_key |> unique() |> length()
      } else {
        1L
      },
      n_patients = list(total = rp$n_patients),
      !!!.patients_without_birth_weight_slot(x),
      n_enrollments = list(total = rp$n_enrollments),
      n_patient_days = list(total = rt$patient_days),
      n_infections = .infection_totals(x, use_cache),
      n_patients_with_severe_infection =
        .get_severe_infection_patient_count(x, use_cache),
      n_surgical_departments = nrow(surgery_counts_by_dept),
      n_surgical_procedures = list(total = surgery_counts$n_operations),
      n_surgical_patients = list(total = surgery_counts$n_patients_operated),
      validationSummary = x$validationSummary,
      # NEOIPC-PERMANENT(dataset-format): `NULL` for a raw dataset written
      # before the slot existed; see `assert_reconciliation_summary()`.
      reconciliationSummary = x$reconciliationSummary,
      # The index of the cells this dataset's report withholds; empty in a
      # newly calculated dataset.
      withheld = withheld_index(),
      usage_density_rate_table = usage_density_rate_table,
      patients_exposed_table =
        get_patients_exposed_table(x, use_cache, include_quartiles = FALSE),
      antibiotic_utilization_table =
        get_antibiotic_utilization_table(x, use_cache, include_quartiles = FALSE),
      surgery_rate_table =
        get_surgery_rate_table(
          x,
          use_cache),
      incidence_density_rate_table =
        get_incidence_density_rate_table(
          x,
          use_cache,
          include_quartiles = FALSE),
      dev_ass_incidence_density_rate_table =
        get_dev_ass_incidence_density_rate_table(x, use_cache, include_quartiles = FALSE),
      infectious_agent_detection_rate_per_agent_table =
        get_infectious_agent_detection_rate_per_agent_table(x, use_cache, include_quartiles = FALSE),
      infectious_agent_detection_rate_per_agent_ontology_table =
        get_infectious_agent_detection_rate_per_agent_table(
          x, use_cache, include_quartiles = FALSE, rows = "ontology"),
      abr_infection_rate_table =
        get_abr_infection_rate_table(x, use_cache, include_quartiles = FALSE),
      abr_infection_rate_ontology_table =
        get_abr_infection_rate_table(
          x, use_cache, include_quartiles = FALSE, rows = "ontology"),
      infectious_agent_resistance_rate_table =
        get_infectious_agent_resistance_rate_table(
          x, use_cache, include_quartiles = FALSE),
      infectious_agent_resistance_rate_ontology_table =
        get_infectious_agent_resistance_rate_table(
          x, use_cache, include_quartiles = FALSE, rows = "ontology"),
      secondary_bsi_rate_table =
        get_secondary_bsi_rate_table(x, use_cache, include_quartiles = FALSE),
      infectious_agent_detection_rate_per_inf_type_table =
        get_infectious_agent_detection_rate_per_inf_type_table(x, use_cache, include_quartiles = FALSE),
      resistance_test_rate_table =
        get_resistance_test_rate_table(x, use_cache, include_quartiles = FALSE),
      ssi_rate_table = .ssi_rate_department_table(x, ref, use_cache)
  )
  # The stamping stamps each table the result carries (see the "Versions of
  # the rate definitions" section); `ssi_rate_table` is a table of this result
  # and `.carried_tables()` stamps it like the others. The metadata stands
  # first in the result, ahead of the tables it describes.
  structure(
    c(
      list(
        metadata = list(
          calculated = lubridate::now("UTC"),
          neoipcr_version = .neoipcr_version(),
          rate_definitions = .rate_definitions(
            substances = x$metadata$antimicrobialSubstances,
            carried = .carried_tables(tables)),
          infectious_agent_tables = .infectious_agent_tables(),
          dataset_options = ds_opts,
          data_up_to = x$metadata$system$date,
          effective_analysis_period = get_effective_analysis_period(x),
          hospitals = x$metadata$hospitals,
          departments = x$metadata$departments,
          countries = get_countries_with_wb_class(x),
          kish_effective_patients = kish_effective_patients,
          sparse_threshold = sparse_threshold,
          # The reference that offered the figures its design effects, so that a 0
          # the benchmark fills in takes them too (§13.1.4 item 4). The surgical site
          # infection rate, which the benchmark fills with none, says nothing of
          # the other tables: a reference stored before these held effects has
          # its alone.
          network_effects = if (length(setdiff(
            names(x$metadata$network$tables), "ssi_rate_table")) > 0L)
            x$metadata$network$id
          else
            NA_character_)),
      tables),
    class = c("neoipcr_rep_ds", "list"))
}

#' Creates a NeoIPC benchmark data set from department report datasets and a
#'  reference data set
#'
#' @param ... A set of name-value pairs. Each of them should be either a
#'  neoipcr_rep_ds or a neoipcr_ref_ds (typically it's exactly one
#'  neoipcr_rep_ds and one neoipcr_ref_ds to benchmark department data against
#'  reference data but it can also be multiple neoipcr_rep_ds or multiple
#'  neoipcr_ref_ds to benchmark them against each other). Each name is appended
#'  to that dataset's column names in the resulting tables, so
#'  `get_benchmark_data(own = x, ref = y)` yields `n_own` and `n_ref`. At
#'  least one dataset is required; a call without any aborts with class
#'  `neoipcr_no_benchmark_datasets`. An unwithheld reference dataset — one
#'  bearing `metadata$edition_withholding` `"unwithheld"` — is refused
#'  (`neoipcr_unwithheld_reference`), since a benchmark joined against it would
#'  print the cells its published edition withholds.
#' @details
#' A table is joined only across datasets whose stamps of it match: the
#' version of its rate definitions, the digests of what it reads from the
#' infectious-agent list, and, for the exposure rates and the antibiotic use,
#' the digests of the AWaRe category and the ATC group each dataset's own
#' metadata gives its substances (see [calculate_reference_data()]). A later
#' dataset whose stamps of a table differ from those of the first dataset that
#' holds the table is not joined into it: the table keeps the rows of the datasets
#' joined, the table and the dataset are recorded in `not_comparable`, and
#' one warning of class `neoipcr_tables_not_comparable` is raised, whose
#' field `not_comparable` holds the same record; a figure takes none of that
#' dataset's rows, and any other table leaves that dataset's columns empty. A
#' stamp that a dataset lacks, such as one a later version of neoipcr adds,
#' counts as missing there, so that only the tables whose stamp in the other
#' dataset has a value in it are not joined. A dataset calculated before the
#' datasets carried these stamps counts, for every table, as calculated under
#' other definitions.
#'
#' The department's `ssi_rate_table` joins the reference's to the department's
#' on the row's public triple (`row_kind`, `level`, `parent_group`). Like the
#' other tables it is compared for stamps, and it is carried for a single
#' non-reference dataset: the table sets one department's surgical site
#' infection rates beside the reference's. Where the call holds more than one
#' non-reference dataset, the slot is left out of the result entirely, with no
#' entry in `not_comparable` and no warning: with more than one department
#' there is no single department's table to carry.
#'
#' The joined antibiotic utilization table holds each side's count of
#' patients given any antibiotic in `n_any_antibiotic`, the same in every
#' row of that side, the rows backfilled from the other side included; a
#' side whose antibiotic table holds no row reads 0 there. Where the table
#' holds rows and every count among them is withheld, the side shows no
#' count: the rows it lacks stand empty there, as their shares already do.
#' A row the other side holds alone reads a share of 0 over that count,
#' with Clopper-Pearson's bounds on a department's side and none on a
#' reference's.
#'
#' The tables whose rows are infectious agents are joined on `node_id`, within
#' the resistance category `abr` where they have one, and take the order of
#' the reference: the first reference dataset (a `neoipcr_ref_ds`) joined
#' into the table, or else the first dataset that holds the table. So
#' departments benchmarked against each other take the order of the first
#' one that holds the table, and a department passed before a reference
#' whose table is not joined keeps its own. Their rows are those of every
#' dataset joined, in the reference's order: in each block, its Total, then
#' the summary rows of the reporting groups, then the tree, each row after
#' its parent. A summary row is one whose `node_id`, `<attribute>|<value>`,
#' names an attribute of the bundled classification, such as
#' `gram_reaction`, whatever its value. The summary rows are laid out
#' attribute by attribute in the reference's order of the attributes and of
#' their values, which the benchmark takes from the reference's summary rows
#' of every block of the table, whether or not the bundled classification
#' holds their values:
#'
#' 1. The attributes are in the reference's order; an attribute of which the
#'    reference holds no row in the table comes directly after the last of
#'    the reference's attributes that the bundled classification orders
#'    before it, or first, several such attributes in the bundled
#'    classification's order.
#' 2. Within an attribute, the values the reference holds in the table are
#'    in its order, also in a block where it lacks some of their rows.
#' 3. A value the reference holds nowhere in the table comes directly after
#'    the reference's value of its attribute that the reference places last
#'    among those the bundled classification orders before its own, or,
#'    where there is none, directly before the reference's first value of
#'    its attribute; a value the bundled classification lacks comes last in
#'    its attribute's run.
#' 4. Rows that share a place are in the bundled classification's order,
#'    those whose value it lacks in their order in the joined table, so that
#'    each attribute's run stays contiguous.
#'
#' So the attributes, and the values that the reference holds in the table or
#' the bundled classification holds, follow one order in every block, while
#' the values that neither holds follow, in each block, their order in the
#' joined table, which can differ between blocks. Each block of the reference
#' holds its summary rows in the order of the release of the
#' infectious-agent list it was calculated from, and the reference's order
#' keeps the order of every block. Where the blocks leave it open, as for two
#' attributes, or two values, that the blocks order neither directly nor through
#' others, the bundled classification decides it as far as the blocks allow:
#' place by place, of the attributes or values the blocks let come next, the
#' first in its order, a value it lacks after those it holds, and two values it
#' lacks in the order in which the reference's table first shows them. The
#' joined table holds the rows of the datasets in the order in which they are
#' passed, the first dataset's first, each later one adding the rows the
#' earlier ones lack. A summary row of an attribute the bundled
#' classification lacks, which only a dataset calculated by another version
#' of neoipcr can hold, is placed as a top-level row of the tree. Siblings
#' keep the order the reference gives them, and a row the reference lacks
#' follows its siblings, in its order in the joined table, but precedes a
#' residual "n.o.s." (not otherwise specified) row, which stays last among
#' its node's children. A dataset has a row wherever it records an
#' infectious agent at or beneath the row's node, and in a resistance
#' category's block one to which the list applies the category or with a
#' result for it, so a dataset without a row has none of its events, and the
#' row gives it 0 events, with their interval, over its own denominator of
#' the row: its infections with an infectious agent in the tree (in total and
#' of each type) for the infectious agents detected; its patient-days for the
#' infections with resistant infectious agents; and none for the resistance
#' rates, which have no rate there. A 0 that is filled in for a department, here
#' or in the antibiotics' table, takes the network's design effect as its own
#' figures do in [calculate_department_data()], from the reference among the
#' datasets that offered them theirs or from the only one over the whole range;
#' without either, as where departments are compared without a reference, its
#' interval can be narrower than that of the same 0 in a row that a department
#' has. A table calculated before its rows had
#' `node_id`, whose dataset is joined with no other, keeps its rows as they
#' are; such a dataset holds its resistance rates per infectious agent as
#' `organism_resistance_rate_table`, which counts as its
#' `infectious_agent_resistance_rate_table`.
#'
#' The benchmark flags every figure against one sparse-data threshold, so each
#' dataset whose rows reach a comparable table must be calculated at the same
#' `sparse_threshold` (§13.1.2); `get_benchmark_data()` refuses datasets spanning
#' more than one threshold, naming each in a `neoipcr_benchmark_thresholds_differ`
#' error, and only a dataset that contributes no comparable row keeps its own. The
#' join carries the one threshold it flagged against as its `sparse_threshold`
#' member, so a reader tests the merged figures' flags against it without
#' re-deriving which datasets took part.
#'
#' @returns A neoipcr_bnch_ds. Each dataset's `metadata`,
#'  `validationSummary`, `reconciliationSummary`, and `withheld` index are
#'  carried under the dataset's name — a dataset serialized before a slot
#'  existed, or calculated from a raw dataset written before it existed,
#'  contributes no entry to it — and the counts and tables are merged with the
#'  names as column suffixes. `withheld` lists, under a dataset's name, the
#'  coordinates of the cells that dataset withholds and never their values, so
#'  a withheld cell is told from one the dataset lacks only by its standing in
#'  the index; a dataset that withholds nothing contributes no entry, so the
#'  slot serializes to `[]` when no dataset suppresses a cell and to an object
#'  keyed by dataset name otherwise, as `validationSummary` and
#'  `reconciliationSummary` do. `table_contributors` holds a dataset's
#'  contributors' entries (API design §13.1.6) under its name, carried
#'  unjoined and with their withholding marks, since §13.11.2 gives a Partner
#'  Report the reference's contributors without their patients where it
#'  withholds their number; only a reference dataset has the slot, so the
#'  others contribute no entry, and it serializes to `[]` where no dataset
#'  contributes one. A dataset carrying either its marks or its contributors
#'  must be named: the call refuses an unnamed one, whose entry would ride
#'  under the empty name no reader can retrieve. `not_comparable` holds one
#'  row per table and dataset not joined: `table`, the table's slot, and
#'  `dataset`, the dataset's name. `sparse_threshold` is the one sparse-data
#'  threshold the merged figures' flags were tested against, the shared
#'  threshold of the datasets that took part.
#' @export
get_benchmark_data <- function(...) {
  x <- list(...)
  if (length(x) == 0L)
    rlang::abort(
      gettext("No dataset to benchmark: pass at least one calculated dataset."),
      class = "neoipcr_no_benchmark_datasets")
  for (ds in x)
    .assert_publishable_reference(ds)
  ds_names = rlang::names2(x)
  # Which of the datasets are reference datasets: a backfilled 0 on one of
  # their sides takes no interval (API design §13.1.4 item 2), and the surgical
  # site infection rate joins where exactly one non-reference dataset is present,
  # with or without a reference beside it, the case `get_benchmark_data(own = …)`
  # of one caller's own import alone, whose departments that caller holds already.
  # Across more than one non-reference dataset the SSI counts would meet across
  # partners with no minimum cell to gate them (§13.10.4), so the slot is left out
  # of that comparison; a single dataset spanning several departments keeps its own.
  is_reference <- vapply(x, is_neoipcr_ref_ds, logical(1))
  joined_slots <- .benchmark_joined_slots()
  if (sum(!is_reference) != 1L)
    joined_slots <- setdiff(joined_slots, "ssi_rate_table")
  comparable <- .benchmark_comparability(x, joined_slots)
  # The threshold every merged row's sparse flag tests against. Datasets merge
  # into one set of tables, so their flags must ride one threshold: a benchmark
  # of datasets calculated at different thresholds is refused rather than
  # merged into a table whose flags disagree about what is sparse (§13.1.2).
  # Only the datasets whose rows stand in a joined table can clash: the counts
  # and the figures of the overview carry no flag (§13.2, §13.11.1). A dataset
  # calculated
  # before metadata carried the member takes the flag function's default.
  # NEOIPC-PERMANENT(sparse-threshold-from-metadata): a stored dataset predates
  # the member, so a benchmark reading its figures - flagged at the default when
  # it was calculated - must keep the default, not a threshold from a partner.
  ds_thresholds <- vapply(x, .dataset_threshold, numeric(1))
  flagged_slots <- names(comparable)[endsWith(names(comparable), "_table")]
  participates <- vapply(
    seq_along(x),
    \(i) any(vapply(comparable[flagged_slots], \(j) isTRUE(j[[i]]),
                    logical(1))),
    logical(1))
  threshold_values <- unique(ds_thresholds[participates])
  if (length(threshold_values) > 1L) {
    label <- function(name)
      ifelse(name == "", gettext("an unnamed dataset"), paste0("`", name, "`"))
    rlang::abort(
      c(gettextf(
        "The datasets given to `get_benchmark_data()` were calculated at different sparse-data thresholds (%s).",
        paste(label(ds_names[participates]), "=",
              ds_thresholds[participates], collapse = ", ")),
        i = gettext(
          "Give it datasets calculated at one `sparse_threshold`, so every figure is flagged against the same one.")),
      class = "neoipcr_benchmark_thresholds_differ")
  }
  sparse_threshold <- if (length(threshold_values)) threshold_values[1L] else 16
  output <- list(
    dataset_names = ds_names,
    sparse_threshold = sparse_threshold,
    metadata = list(),
    validationSummary = list(),
    reconciliationSummary = list(),
    withheld = list(),
    table_contributors = list(),
    not_comparable = .benchmark_not_comparable(comparable, ds_names))
  suffixes = ds_names |>
    sapply(\(x)ifelse(x=="",x,paste0("_",x)), USE.NAMES = FALSE)
  # The suffixes whose columns hold a reference dataset's figures: the
  # backfills below must tell the two sides of every merged table apart by
  # the class of the dataset each suffix came from.
  ref_suffixes <- suffixes[is_reference]
  # Each dataset's Kish effective number of its patients, which the repair of
  # a department side's antibiotic rows reads so a backfilled 0 takes the same
  # bound its own 0-event row of the column does (§13.1.3). A reference dataset
  # carries no such number; a department serialized before the member existed
  # gives no way to derive it, and its backfilled 0 keeps the exact Poisson over
  # the raw patient-days (NEOIPC-PERMANENT(kish-from-metadata), see
  # fix_zero_event_ci()).
  kish_patients <- vapply(
    x, \(d) {
      k <- d[["metadata"]][["kish_effective_patients"]]
      if (is.null(k)) NA_real_ else as.numeric(k)
    }, numeric(1))
  # What a 0 filled in for a dataset takes from the benchmark's references over
  # the whole range, as the dataset's own figures did where it was calculated
  # with one (§13.1.4 item 4).
  whole_range <- is_reference & !vapply(x, .import_has_range_bound, logical(1))
  networks <- lapply(x, .network_of_benchmark, references = x[whole_range])

  # The columns that each table holds of the datasets not joined into it,
  # which stay empty whatever a later dataset's join fills in.
  left_empty <- list()
  leave_empty <- function(slot, tbl, by = character()) {
    output[[slot]] <<- .benchmark_empty_columns(output[[slot]], tbl, by)
    left_empty[[slot]] <<- c(left_empty[[slot]], setdiff(names(tbl), by))
  }
  # For each table whose rows are infectious agents, the suffixes of the
  # datasets joined into it, and the rows of the dataset whose order it takes.
  agent_suffixes <- list()
  agent_order <- list()
  # Each dataset's own patients and patient-days, which a table joined
  # repairs its rows at 0 events over, whether or not the counts are joined,
  # and who contributes to its patient-days (`.patient_day_contributors()`).
  denominators <- list()
  day_contributors <- list()

  for (i in seq_along(x)) {
    ds <- .without_network_effects(x[[i]])
    suffix <- suffixes[i]
    ds_name <- ds_names[i]
    elements <- names(ds)
    # Whether the dataset joins each table: `TRUE`, `FALSE` where its stamps
    # of the table differ from those of the first dataset that holds it, and
    # `NA` where it does not hold the table.
    joins <- vapply(comparable, \(j) j[[i]], logical(1))

    # Extract metadata if present
    if ("metadata" %in% elements) {
      output$metadata[[ds_name]] <- ds$metadata
    }
    # The validation and reconciliation summaries are a dataset's own
    # account, like its metadata, so they ride under the dataset's name
    # rather than merged by suffix. A calculated dataset serialized before a
    # slot existed, or calculated from a raw dataset written before it
    # existed, carries `NULL` there, and assigning `NULL` adds no entry, so
    # such a dataset contributes none, as the return value's documentation
    # says, and its consumer renders without the summary.
    output$validationSummary[[ds_name]] <- ds[["validationSummary"]]
    output$reconciliationSummary[[ds_name]] <- ds[["reconciliationSummary"]]

    # The index of the cells a dataset withholds is its own account too, so it
    # rides under the dataset's name and not merged by suffix. A dataset that
    # withholds nothing contributes no entry, so `withheld` holds only the
    # datasets that suppress a cell and serializes to `[]` when none do.
    # NEOIPC-PERMANENT(dataset-format): a dataset serialized before it had a
    # `withheld` slot carries `NULL` there; both that and an empty index add no
    # entry, as the return value's documentation says, since a file on disk
    # outlives the code that wrote it.
    # A dataset's withheld marks and contributors ride under its name, so an
    # unnamed dataset carrying either would be filed under the empty name,
    # which no reader can retrieve: `[[""]]` reads back `NULL` whatever it
    # holds. The call refuses one rather than carry marks whose blanking and
    # check would never reach them; an unnamed dataset carrying neither slot
    # stays allowed, its columns taking no suffix.
    # Both slots are read through their validating readers, which refuse a
    # damaged one, marked or not, and read one without rows as absent.
    withheld <- ds[["withheld"]]
    has_marks <- length(.withheld_index_cells(withheld)) > 0L
    contributors <- .contributors_slot(ds[["table_contributors"]])
    if (ds_name == "" && (has_marks || !is.null(contributors)))
      rlang::abort(
        gettext(
          "A dataset carrying withheld marks or contributors must be named: the benchmark carries them under the dataset's name, and the empty name hides them from every reader."),
        class = "neoipcr_unnamed_benchmark_dataset")

    if (has_marks)
      output$withheld[[ds_name]] <- withheld

    # The join fills a row one dataset lacks with a zero and a zero-event
    # interval, which is what a withheld row must not be read as: its figures
    # are blanked here, so they join as missing and stay missing rather than
    # turning into a measure the dataset never reported.
    ds <- .withheld_blank_index(ds, ds[["withheld"]])
    day_contributors[[i]] <- .patient_day_contributors(ds)

    # The contributors' counts (§13.1.6) ride under the dataset's name too,
    # after the blanking so their marks ride with them: §13.11.2 gives the
    # Partner Report the reference's contributors without their patients where
    # it withholds their number. They join no table — a number of contributors
    # is a count, not a figure to compare across datasets — so the entry is
    # carried as it stands, and only the reference dataset has one. A stale
    # frame — one computed before the marks were set — is blanked by the
    # blanking above, which reads the slot at the carry; the masking and the
    # check over the merged tables below reach this carried frame under the
    # dataset's name as a guard against a miss of that blanking only, not as the
    # handler of a stale frame. The row-to-entry mapping itself rests on
    # `.contributors_row_of`, which no pass here checks — the per-row carry test
    # pins it.
    if (!is.null(contributors))
      output$table_contributors[[ds_name]] <- ds[["table_contributors"]]

    # The counts: one row, a column per count and dataset.
    for (slot in c("n_departments", "n_surgical_departments", "n_patients",
                   "n_patients_without_birth_weight", "n_enrollments",
                   "n_patient_days", "n_surgical_patients",
                   "n_surgical_procedures",
                   "n_patients_with_severe_infection")) {
      if (is.na(joins[[slot]]))
        next
      tbl <- ds[[slot]]
      if (!is.data.frame(tbl))
        tbl <- tibble::as_tibble(if (is.list(tbl)) tbl else list(n = tbl))
      tbl <- tbl |>
        dplyr::select(!tidyselect::any_of(overview_distribution_columns)) |>
        dplyr::rename_with(~ paste0(.x, suffix))

      if (joins[[slot]])
        output[[slot]] <- dplyr::bind_cols(output[[slot]], tbl)
      else
        leave_empty(slot, tbl)
      if (slot %in% c("n_patients", "n_patient_days"))
        denominators[[slot]] <- dplyr::bind_cols(denominators[[slot]], tbl)
    }
    # The figures hold a row per dataset and point, so a dataset whose figure
    # is not joined adds none of its rows.
    for (slot in c("birth_weight_figure", "gestational_age_figure")) {
      if (!isTRUE(joins[[slot]]))
        next
      for (tbl_name in names(ds[[slot]])) {
        tbl <- tibble::tibble(dataset = ds_name) |>
          dplyr::bind_cols(ds[[slot]][[tbl_name]])

        if (is.null(output[[slot]])) {
          output[[slot]] <- list()
        }
        output[[slot]][[tbl_name]] <- dplyr::bind_rows(
          output[[slot]][[tbl_name]], tbl)
      }
    }
    if (!is.na(joins[["usage_density_rate_table"]])) {
      tbl <- ds$usage_density_rate_table
      tbl <- tbl |>
        dplyr::rename_with(~ paste0(.x, suffix),
                           !dplyr::any_of("factor"))
      tbl <- .mark_withheld_measure_rows(
        tbl, suffix, ds[["withheld"]], "usage_density_rate_table")

      if (is.null(output$usage_density_rate_table)) {
        output$usage_density_rate_table <- tbl
      } else if (!joins[["usage_density_rate_table"]]) {
        leave_empty("usage_density_rate_table", tbl, "factor")
      } else {
        prev <- output$usage_density_rate_table
        joined <- dplyr::full_join(prev, tbl, dplyr::join_by("factor"))
        # A row that a side lacks reads 0 days there. A row that it holds
        # without a count, since every stay left it (§13.1.6), keeps its days
        # unknown. The contributing patients follow with the row's repair.
        for (side in list(prev, tbl)) {
          lacking <- !joined$factor %in% side$factor
          for (column in grep("^(days|n)(_|$)", names(side), value = TRUE))
            if (!startsWith(column, "n_contributing_patients"))
              joined[[column]][lacking] <- 0L
        }
        output$usage_density_rate_table <- joined |>
          dplyr::mutate(
            dplyr::across(
              c(tidyselect::matches("^rate$|^rate_"), tidyselect::matches("^pooled$|^pooled_"),
                dplyr::starts_with("q"),
                tidyselect::matches("^ci_lower$|^ci_lower_"), tidyselect::matches("^ci_upper$|^ci_upper_")),
              ~tidyr::replace_na(.x, NA_real_))
          )

        # The Access share counts substance-days over substance-days, so the
        # rate per 100 patient-days this fill computes does not belong in its
        # row: a side whose dataset predates the row keeps the empty state the
        # join leaves there (API design §13.6.1).
        udr <- output$usage_density_rate_table
        share_row <- as.character(udr$factor) %in%
          usage_density_access_share_level
        # The care rows share the patient-days' whole, take Clopper-Pearson,
        # and answer to its 100 as their cap; the rows tallying substance-days
        # - the AWaRe categories and the not-classified one - aggregate days
        # that a shared day stands in more than once, take the gamma interval,
        # and can pass 100 per 100 (§13.1.4 item 3).
        udr_factors <- as.character(udr$factor[!share_row])
        day_count_row <- udr_factors %in% c("a", "w", "r", "nc")
        filled <- fix_zero_event_ci(
          udr[!share_row, ], suffixes,
          denominator_tbl = denominators$n_patient_days,
          family = ifelse(day_count_row, "rate", "share"),
          multiplier = 100,
          cap = ifelse(day_count_row, NA_real_, 100),
          reference = is_reference, contributors = day_contributors,
          withheld_columns = paste0(neoipcr_withheld_measure_column, suffixes))
        udr[!share_row, ] <- filled
        output$usage_density_rate_table <- udr
      }
    }
    if (!is.na(joins[["patients_exposed_table"]])) {
      tbl <- ds$patients_exposed_table |>
        dplyr::rename_with(~ paste0(.x, suffix),
                           !tidyselect::any_of(c("factor", "measure")))

      if (is.null(output$patients_exposed_table)) {
        output$patients_exposed_table <- tbl
      } else if (!joins[["patients_exposed_table"]]) {
        leave_empty("patients_exposed_table", tbl, c("factor", "measure"))
      } else {
        output$patients_exposed_table <- output$patients_exposed_table |>
          dplyr::full_join(tbl, dplyr::join_by("factor", "measure")) |>
          dplyr::arrange(.data$factor, .data$measure)
      }
    }
    if (!is.na(joins[["antibiotic_utilization_table"]])) {
      structural <- c("row_id", "atc5_group", "row_type", "display_name", "aware")
      tbl <- ds$antibiotic_utilization_table |>
        dplyr::rename_with(~ paste0(.x, suffix),
                           !tidyselect::any_of(structural))
      tbl <- .mark_withheld_measure_rows(
        tbl, suffix, ds[["withheld"]], "antibiotic_utilization_table")

      if (is.null(output$antibiotic_utilization_table)) {
        output$antibiotic_utilization_table <- tbl
      } else if (!joins[["antibiotic_utilization_table"]]) {
        leave_empty("antibiotic_utilization_table", tbl, structural)
      } else {
        output$antibiotic_utilization_table <-
          output$antibiotic_utilization_table |>
          # The row of the group with no ATC5 code carries no `row_id`,
          # and each dataset holds that row once: the two NA keys join.
          dplyr::full_join(tbl, dplyr::join_by("row_id"),
                           na_matches = "na", suffix = c("", ".y")) |>
          dplyr::mutate(
            atc5_group = dplyr::coalesce(
              .data$atc5_group, .data$atc5_group.y),
            row_type = dplyr::coalesce(
              .data$row_type, .data$row_type.y),
            display_name = dplyr::coalesce(
              .data$display_name, .data$display_name.y),
            aware = dplyr::coalesce(
              .data$aware, .data$aware.y)) |>
          dplyr::select(!tidyselect::ends_with(".y")) |>
          dplyr::mutate(
            # A row that joined from one side keeps the other side's absent
            # contributing-patient count absent: a reference's pooled figure
            # stores none, and a department's comes with the row's repair.
            dplyr::across(
              c(tidyselect::matches("^n$|^n_"),
                -tidyselect::matches("^n_contributing_patients$|^n_contributing_patients_"),
                -tidyselect::starts_with("n_any_antibiotic")),
              ~ tidyr::replace_na(.x, 0L)),
            dplyr::across(
              c(tidyselect::matches("^pooled$|^pooled_"),
                dplyr::starts_with("q"),
                tidyselect::matches("^ci_lower$|^ci_lower_"),
                tidyselect::matches("^ci_upper$|^ci_upper_")),
              ~ tidyr::replace_na(.x, NA_real_)))

        # The patients given any antibiotic are the dataset's own count,
        # the same in every row of its side (§13.7), so the backfill of
        # the rows it lacks takes that count, not a 0: the value the
        # side's matched rows carry, or 0 where its table holds no row at
        # all, which is a dataset that gave no patient an antibiotic.
        # Where its table holds rows and every count among them is
        # withheld, none of them shows a count: the rows the side lacks
        # stay empty there, as their shares already are.
        for (i in seq_along(suffixes)) {
          sfx <- suffixes[[i]]
          any_col <- paste0("n_any_antibiotic", sfx)
          if (any_col %in% names(output$antibiotic_utilization_table)) {
            table <- output$antibiotic_utilization_table[[any_col]]
            held <- table[!is.na(table)]
            side <- x[[i]][["antibiotic_utilization_table"]]
            if (length(held) > 0L || is.null(side) || nrow(side) == 0L)
              output$antibiotic_utilization_table[[any_col]] <-
                tidyr::replace_na(
                  table, if (length(held) == 0L) 0L else held[[1]])
          }
        }

        # A row only the other side holds is a row whose patients
        # received nothing of its substance or group: 0 of the side's
        # patients given any antibiotic, which reads a share of 0 per
        # cent, not an empty share (§13.1.3). The department's side
        # takes Clopper-Pearson's interval on 0 of that count; a
        # reference's stores the 0 without bounds and flags itself, as
        # its pooled 0 leaves no design effect to estimate
        # (§13.1.4 item 2).
        for (i in seq_along(suffixes)) {
          sfx <- suffixes[[i]]
          n_col <- paste0("n_receiving", sfx)
          any_col <- paste0("n_any_antibiotic", sfx)
          share_col <- paste0("pooled_share", sfx)
          lo_col <- paste0("ci_lower_share", sfx)
          hi_col <- paste0("ci_upper_share", sfx)
          tbl <- output$antibiotic_utilization_table
          if (!all(c(n_col, any_col, share_col, lo_col, hi_col) %in%
                   names(tbl)))
            next
          marker <- paste0(neoipcr_withheld_measure_column, sfx)
          zero <- !is.na(tbl[[n_col]]) & tbl[[n_col]] == 0L &
            !is.na(tbl[[any_col]]) & tbl[[any_col]] > 0L &
            is.na(tbl[[share_col]])
          # A row whose share the side withholds reads like a row it lacks
          # once the join has set the blanked count to 0: the marker keeps
          # the fill off it, as in fix_zero_event_ci(), so its real bounds
          # the withholding left stand are not overwritten by a zero-event
          # fill the side's own table never carried.
          if (marker %in% names(tbl))
            zero <- zero & !(!is.na(tbl[[marker]]) & tbl[[marker]])
          flag_col <- paste0("no_interval_share", sfx)
          if (flag_col %in% names(tbl))
            zero <- zero & !(tbl[[flag_col]] %in% TRUE)
          if (!any(zero))
            next
          tbl[[share_col]][zero] <- 0
          # The repaired row's share columns take what the share builder gives a
          # zero over the side's patients given any antibiotic, so the row's
          # figure, its degrees of freedom, and its flags read as a genuine zero
          # share on that side does (§13.1.2, §13.1.4 items 2 and 4).
          ev_col <- paste0("effective_value_share", sfx)
          if (ev_col %in% names(tbl))
            tbl[[ev_col]][zero] <- tbl[[any_col]][zero]
          df_share_col <- paste0("ci_df_share", sfx)
          if (df_share_col %in% names(tbl))
            tbl[[df_share_col]][zero] <- NA_real_
          sparse_col <- paste0("sparse_data_share", sfx)
          df_low_share_col <- paste0("df_low_share", sfx)
          if (df_low_share_col %in% names(tbl))
            tbl[[df_low_share_col]][zero] <- FALSE
          few_share_col <- paste0("few_patients_share", sfx)
          n_contrib_share_col <- paste0("n_contributing_patients_share", sfx)
          # The side's own rows divide the same patients, so they say whether
          # too few departments contribute to them (§13.1.4 item 2).
          departments_col <- paste0("few_departments_share", sfx)
          if (departments_col %in% names(tbl))
            tbl[[departments_col]][zero] <- any(
              tbl[[departments_col]] %in% TRUE)
          if (!is_reference[[i]]) {
            tbl[[lo_col]][zero] <- 0
            tbl[[hi_col]][zero] <- vapply(
              tbl[[any_col]][zero],
              \(n) .clopper_pearson_ci(0L, n, scale = 100)$upper,
              numeric(1))
            if (flag_col %in% names(tbl))
              tbl[[flag_col]][zero] <- FALSE
            # The repaired row reads as the genuine zero share on its own side:
            # its effective value and contributing count are the patients given
            # any antibiotic that already bound the upper limit above, a share
            # counts each patient once at an effect of 1, so it takes the sparse
            # flag from `.figure_flags()` on that effective denominator, exactly
            # as the engine's own rows do, never a second literal that would
            # drift when the threshold is set; the few-patients flag stands aside
            # for it (§13.1.2). `.figure_flags()` is scalar, so each backfilled
            # row of the side is flagged in turn.
            if (sparse_col %in% names(tbl))
              tbl[[sparse_col]][zero] <- vapply(
                tbl[[any_col]][zero],
              \(n) .figure_flags(
                effective_value = n, counts_patients_once = TRUE,
                threshold = sparse_threshold)$sparse_data,
                logical(1))
            if (few_share_col %in% names(tbl))
              tbl[[few_share_col]][zero] <- FALSE
            if (n_contrib_share_col %in% names(tbl))
              tbl[[n_contrib_share_col]][zero] <- tbl[[any_col]][zero]
          } else {
            if (flag_col %in% names(tbl))
              tbl[[flag_col]][zero] <- TRUE
            # A reference's backfilled share has no design effect to estimate, so
            # it stands without an interval and is flagged sparse (§13.1.2).
            if (sparse_col %in% names(tbl))
              tbl[[sparse_col]][zero] <- TRUE
            if (few_share_col %in% names(tbl))
              tbl[[few_share_col]][zero] <- FALSE
            if (n_contrib_share_col %in% names(tbl))
              tbl[[n_contrib_share_col]][zero] <- NA_integer_
          }
          output$antibiotic_utilization_table <- tbl
        }

        # A row the join backfills onto a side that gave no patient any
        # antibiotic takes the no-denominator row the share builder gives it
        # (§13.1.4): with the patients given any antibiotic at 0, nothing
        # divides the count, so the row's share figure and its bounds stay
        # empty above and the row flags itself - no interval, sparse, no low
        # degrees of freedom, never few patients, which a share that counts
        # each patient once leaves to its effective denominator (§13.1.2) -
        # while a department's side takes a contributing count of 0 and a
        # reference's stores none. A row whose share the side withholds reads an
        # empty count, never a 0, so the marker keeps it out of this row.
        for (i in seq_along(suffixes)) {
          sfx <- suffixes[[i]]
          n_col <- paste0("n_receiving", sfx)
          any_col <- paste0("n_any_antibiotic", sfx)
          share_col <- paste0("pooled_share", sfx)
          flag_col <- paste0("no_interval_share", sfx)
          sparse_col <- paste0("sparse_data_share", sfx)
          df_low_col <- paste0("df_low_share", sfx)
          few_col <- paste0("few_patients_share", sfx)
          contrib_col <- paste0("n_contributing_patients_share", sfx)
          tbl <- output$antibiotic_utilization_table
          if (!all(c(n_col, any_col, share_col) %in% names(tbl)))
            next
          no_denom <- !is.na(tbl[[n_col]]) & tbl[[n_col]] == 0L &
            !is.na(tbl[[any_col]]) & tbl[[any_col]] == 0L &
            is.na(tbl[[share_col]])
          marker <- paste0(neoipcr_withheld_measure_column, sfx)
          if (marker %in% names(tbl))
            no_denom <- no_denom & !(!is.na(tbl[[marker]]) & tbl[[marker]])
          if (!any(no_denom))
            next
          if (flag_col %in% names(tbl))
            tbl[[flag_col]][no_denom] <- TRUE
          if (sparse_col %in% names(tbl))
            tbl[[sparse_col]][no_denom] <- TRUE
          if (df_low_col %in% names(tbl))
            tbl[[df_low_col]][no_denom] <- FALSE
          if (few_col %in% names(tbl))
            tbl[[few_col]][no_denom] <- FALSE
          departments_col <- paste0("few_departments_share", sfx)
          if (departments_col %in% names(tbl))
            tbl[[departments_col]][no_denom] <- FALSE
          if (contrib_col %in% names(tbl))
            tbl[[contrib_col]][no_denom] <-
              if (is_reference[[i]]) NA_integer_ else 0L
          output$antibiotic_utilization_table <- tbl
        }

        # A substance's rate shares the patient-days' whole and takes
        # Clopper-Pearson on it, capped at its 1000 per 1000 patient-days;
        # an ATC5 header sums substance-days into a ratio over them, takes
        # the gamma interval, and can pass the whole (§13.7, §13.1.4
        # item 4).
        substances <-
          output$antibiotic_utilization_table$row_type == "substance"
        output$antibiotic_utilization_table <- fix_zero_event_ci(
          output$antibiotic_utilization_table, suffixes,
          denominator_tbl = denominators$n_patient_days,
          family = ifelse(substances, "share", "rate"),
          multiplier = 1000,
          cap = ifelse(substances, 1000, NA_real_),
          reference = is_reference, contributors = day_contributors,
          kish = kish_patients, row_type = "row_type",
          effects = lapply(networks, \(network) if (!is.null(network)) {
            take <- .network_row_effect(network, "antibiotic_utilization_table")
            vapply(output$antibiotic_utilization_table$row_id,
                   \(id) take(list(row_id = id)), numeric(1))
          }),
          withheld_columns = paste0(neoipcr_withheld_measure_column, suffixes))

        # Re-sort after merge: ATC5 group, then header before substances
        output$antibiotic_utilization_table <-
          output$antibiotic_utilization_table |>
          dplyr::arrange(.data$atc5_group, .data$row_type, .data$row_id)
      }
    }
    if (!is.na(joins[["surgery_rate_table"]])) {
      tbl <- ds$surgery_rate_table
      tbl <- tbl |>
        dplyr::rename_with(~ paste0(.x, suffix), !"pro_cat")
      tbl <- .mark_withheld_measure_rows(
        tbl, suffix, ds[["withheld"]], "surgery_rate_table")

      if (is.null(output$surgery_rate_table)) {
        output$surgery_rate_table <- tbl
      } else if (!joins[["surgery_rate_table"]]) {
        leave_empty("surgery_rate_table", tbl, "pro_cat")
      } else {
        output$surgery_rate_table <- output$surgery_rate_table |>
          dplyr::full_join(tbl, dplyr::join_by("pro_cat")) |>
          # The counts backfill to 0; the measures and the interval
          # columns stay as the join left them, and the share fill below
          # reaches every side's backfilled rows, named or not, wherever
          # that side has patients of its own.
          dplyr::mutate(
            # A row that joined from one side keeps the other side's absent
            # contributing-patient count absent: a reference's pooled figure
            # stores none, and a department's comes with the row's repair.
            dplyr::across(
              c(tidyselect::matches("^n$|^n_"),
                -tidyselect::matches("^n_contributing_patients$|^n_contributing_patients_")),
              ~ tidyr::replace_na(.x, 0L)),
            dplyr::across(
              c(tidyselect::matches("^pooled$|^pooled_"), dplyr::starts_with("q"),
                tidyselect::matches("^ci_lower$|^ci_lower_"),
                tidyselect::matches("^ci_upper$|^ci_upper_")),
              ~ tidyr::replace_na(.x, NA_real_)))

        # The backfilled share rows: a row one side lacks is a share of 0
        # of no infant operated on over that side's patients, whose number
        # the row states as its denominator and whose upper limit the
        # department side keeps and the reference side leaves empty, as a
        # pooled 0 has no interval (§13.1.4 item 2). The operations
        # measure takes no fill: its empty row is no patient operated on,
        # a figure over no denominator rather than a zero event over a
        # known one (§13.9.3).
        for (j in seq_along(suffixes)) {
          sfx <- suffixes[j]
          n_col <- paste0("n_patients_operated", sfx)
          n_pat_col <- paste0("n_patients", sfx)
          share_col <- paste0("pooled_share", sfx)
          lo_col <- paste0("ci_lower_share", sfx)
          hi_col <- paste0("ci_upper_share", sfx)
          d_col <- paste0("total", sfx)
          tbl <- output$surgery_rate_table
          # NEOIPC-PERMANENT(dataset-format): the guard below skips a side
          # by name when its surgery table lacks any of these four columns.
          # A side serialized before that table held a share carries none of
          # them and keeps its share columns absent (the benchmark test of a
          # surgery table serialized before the share columns asserts that
          # absence); a side carrying only some of them must likewise not be
          # handed the rest, since an assignment below would write a missing
          # column into its table as 0s and `NA`s it never reported. Without
          # the guard, a side lacking all four would still skip the fill at
          # the zero test below: indexing the absent columns collapses that
          # test to `logical(0)`, whose `any()` is false. The name guard
          # makes the skip independent of the zero test, so that a later
          # change to that test cannot write share columns into a stored
          # table. A file on disk outlives the code that wrote it.
          if (!all(c(n_col, share_col, lo_col, hi_col) %in% names(tbl)) ||
              !(d_col %in% names(denominators$n_patients)))
            next
          zero <- !is.na(tbl[[n_col]]) & tbl[[n_col]] == 0L &
            is.na(tbl[[share_col]])
          # A row whose count and share the side withholds reads like a row
          # it lacks once the join has set the blanked count to 0: the
          # marker keeps the fill off it, as in the antibiotic fill above,
          # so the fill writes no zero-event bound over a real one the
          # withholding left standing.
          marker <- paste0(neoipcr_withheld_measure_column, sfx)
          if (marker %in% names(tbl))
            zero <- zero & !(!is.na(tbl[[marker]]) & tbl[[marker]])
          if (!any(zero) || !isTRUE(denominators$n_patients[[d_col]] > 0))
            next
          tbl[[share_col]][zero] <- 0
          if (n_pat_col %in% names(tbl))
            tbl[[n_pat_col]][zero] <- denominators$n_patients[[d_col]]
          # The repaired row takes the §13.1.2 columns of both measures that
          # every other wired table's repair writes, as the builders give them
          # for a 0 over the side's patients. The share counts each patient
          # once at an effect of 1, so its effective value is its patients, its
          # degrees of freedom stand empty, it is never few_patients, and a
          # department's side contributes its patients while a reference stores
          # none. The ratio rests on no infant operated on, a figure over no
          # denominator: it prints no interval, its effective value stands
          # empty, it is sparse, and its contributing count is the 0 operations
          # on a department and unknown on a reference. Its quartiles, where the
          # reference edition carries them, are open on every side with the
          # zero-note off (§13.1.2, §13.1.4 items 2 and 4).
          pat_val <- if (n_pat_col %in% names(tbl))
            denominators$n_patients[[d_col]] else NA_real_
          if (paste0("effective_value_share", sfx) %in% names(tbl))
            tbl[[paste0("effective_value_share", sfx)]][zero] <- pat_val
          if (paste0("ci_df_share", sfx) %in% names(tbl))
            tbl[[paste0("ci_df_share", sfx)]][zero] <- NA_real_
          if (paste0("df_low_share", sfx) %in% names(tbl))
            tbl[[paste0("df_low_share", sfx)]][zero] <- FALSE
          if (paste0("few_patients_share", sfx) %in% names(tbl))
            tbl[[paste0("few_patients_share", sfx)]][zero] <- FALSE
          if (paste0("effective_value_operations", sfx) %in% names(tbl))
            tbl[[paste0("effective_value_operations", sfx)]][zero] <- NA_real_
          if (paste0("ci_df_operations", sfx) %in% names(tbl))
            tbl[[paste0("ci_df_operations", sfx)]][zero] <- NA_real_
          if (paste0("no_interval_operations", sfx) %in% names(tbl))
            tbl[[paste0("no_interval_operations", sfx)]][zero] <- TRUE
          if (paste0("sparse_data_operations", sfx) %in% names(tbl))
            tbl[[paste0("sparse_data_operations", sfx)]][zero] <- TRUE
          if (paste0("df_low_operations", sfx) %in% names(tbl))
            tbl[[paste0("df_low_operations", sfx)]][zero] <- FALSE
          if (paste0("few_patients_operations", sfx) %in% names(tbl))
            tbl[[paste0("few_patients_operations", sfx)]][zero] <-
              !is_reference[[j]]
          # The side's own rows divide the same patients, so they say whether
          # too few departments contribute to the share; the ratio is no figure
          # (§13.1.4 item 2).
          departments_col <- paste0("few_departments_share", sfx)
          if (departments_col %in% names(tbl))
            tbl[[departments_col]][zero] <- any(
              tbl[[departments_col]] %in% TRUE)
          departments_col <- paste0("few_departments_operations", sfx)
          if (departments_col %in% names(tbl))
            tbl[[departments_col]][zero] <- FALSE
          if (paste0("n_contributing_patients_operations", sfx) %in% names(tbl))
            tbl[[paste0("n_contributing_patients_operations", sfx)]][zero] <-
              if (is_reference[[j]]) NA_integer_ else 0L
          for (open_base in c("q1_ci_lower_open", "q1_ci_upper_open",
                              "q2_ci_lower_open", "q2_ci_upper_open",
                              "q3_ci_lower_open", "q3_ci_upper_open"))
            for (measure in c("_share", "_operations")) {
              open_col <- paste0(open_base, measure, sfx)
              if (open_col %in% names(tbl))
                tbl[[open_col]][zero] <- TRUE
            }
          for (measure in c("_share", "_operations")) {
            note_col <- paste0("q1_zero_note", measure, sfx)
            if (note_col %in% names(tbl))
              tbl[[note_col]][zero] <- FALSE
          }
          if (!is_reference[[j]]) {
            tbl[[lo_col]][zero] <- 0
            tbl[[hi_col]][zero] <- .clopper_pearson_ci(
              0L, denominators$n_patients[[d_col]], scale = 100)$upper
            if (paste0("no_interval_share", sfx) %in% names(tbl))
              tbl[[paste0("no_interval_share", sfx)]][zero] <- FALSE
            if (paste0("sparse_data_share", sfx) %in% names(tbl))
              # The sparse flag rides the same configurable threshold the
              # engine's own rows take (.figure_flags()), never a second
              # literal that would drift when that threshold is set. The
              # share counts each patient once, so it is never few_patients.
              tbl[[paste0("sparse_data_share", sfx)]][zero] <- .figure_flags(
                effective_value = pat_val,
                counts_patients_once = TRUE,
                threshold = sparse_threshold)$sparse_data
            if (paste0("n_contributing_patients_share", sfx) %in% names(tbl))
              tbl[[paste0("n_contributing_patients_share", sfx)]][zero] <-
                as.integer(pat_val)
          } else {
            if (paste0("no_interval_share", sfx) %in% names(tbl))
              tbl[[paste0("no_interval_share", sfx)]][zero] <- TRUE
            if (paste0("sparse_data_share", sfx) %in% names(tbl))
              tbl[[paste0("sparse_data_share", sfx)]][zero] <- TRUE
            if (paste0("n_contributing_patients_share", sfx) %in% names(tbl))
              tbl[[paste0("n_contributing_patients_share", sfx)]][zero] <-
                NA_integer_
          }
          output$surgery_rate_table <- tbl
        }
      }
    }
    if (!is.na(joins[["incidence_density_rate_table"]])) {
      tbl <- ds$incidence_density_rate_table
      tbl <- tbl |>
        dplyr::rename_with(~ paste0(.x, suffix), !"inf")
      tbl <- .mark_withheld_measure_rows(
        tbl, suffix, ds[["withheld"]], "incidence_density_rate_table")

      if (is.null(output$incidence_density_rate_table)) {
        output$incidence_density_rate_table <- tbl
      } else if (!joins[["incidence_density_rate_table"]]) {
        leave_empty("incidence_density_rate_table", tbl, "inf")
      } else {
        output$incidence_density_rate_table <-
          output$incidence_density_rate_table |>
          dplyr::full_join(tbl, dplyr::join_by("inf")) |>
          dplyr::mutate(
            # A row that joined from one side keeps the other side's absent
            # contributing-patient count absent: a reference's pooled figure
            # stores none, and a department's comes with the row's repair.
            # `n_agent_unclassified` stands out too: its `NA` on the rows other
            # than the sepsis is documented, so the zero fill skips it.
            dplyr::across(
              c(tidyselect::matches("^n$|^n_"),
                -tidyselect::matches("^n_contributing_patients$|^n_contributing_patients_"),
                -tidyselect::matches("^n_agent_unclassified$|^n_agent_unclassified_")),
              ~tidyr::replace_na(.x, 0)),
            dplyr::across(
              c(tidyselect::matches("^pooled$|^pooled_"), dplyr::starts_with("q"),
                tidyselect::matches("^ci_lower$|^ci_lower_"), tidyselect::matches("^ci_upper$|^ci_upper_")),
              ~tidyr::replace_na(.x, NA_real_))
          )

        output$incidence_density_rate_table <- fix_zero_event_ci(
          output$incidence_density_rate_table, suffixes,
          denominator_tbl = denominators$n_patient_days,
          multiplier = 1000, family = "rate",
          reference = is_reference, contributors = day_contributors,
          withheld_columns = paste0(neoipcr_withheld_measure_column, suffixes))
      }
    }
    if (!is.na(joins[["dev_ass_incidence_density_rate_table"]])) {
      tbl <- ds$dev_ass_incidence_density_rate_table
      tbl <- tbl |>
        dplyr::rename_with(~ paste0(.x, suffix), !"dev")

      if (is.null(output$dev_ass_incidence_density_rate_table)) {
        output$dev_ass_incidence_density_rate_table <- tbl
      } else if (!joins[["dev_ass_incidence_density_rate_table"]]) {
        leave_empty("dev_ass_incidence_density_rate_table", tbl, "dev")
      } else {
        output$dev_ass_incidence_density_rate_table <-
          output$dev_ass_incidence_density_rate_table |>
          dplyr::full_join(tbl, dplyr::join_by("dev")) |>
          dplyr::mutate(
            # A row that joined from one side keeps the other side's absent
            # contributing-patient count absent: a reference's pooled figure
            # stores none, and a department's comes with the row's repair.
            dplyr::across(
              c(tidyselect::matches("^n$|^n_"),
                -tidyselect::matches("^n_contributing_patients$|^n_contributing_patients_")),
              ~tidyr::replace_na(.x, 0)),
            dplyr::across(
              c(tidyselect::matches("^pooled$|^pooled_"), dplyr::starts_with("q"),
                tidyselect::matches("^ci_lower$|^ci_lower_"), tidyselect::matches("^ci_upper$|^ci_upper_")),
              ~tidyr::replace_na(.x, NA_real_))
          )
      }
    }
    if ("ssi_rate_table" %in% names(joins) &&
        !is.na(joins[["ssi_rate_table"]])) {
      key_cols <- c("row_kind", "level", "parent_group")
      tbl <- ds$ssi_rate_table |>
        dplyr::rename_with(~ paste0(.x, suffix), !tidyselect::any_of(key_cols))
      tbl <- .mark_withheld_measure_rows(
        tbl, suffix, ds[["withheld"]], "ssi_rate_table")

      if (is.null(output$ssi_rate_table)) {
        output$ssi_rate_table <- tbl
      } else if (!joins[["ssi_rate_table"]]) {
        leave_empty("ssi_rate_table", tbl, key_cols)
      } else {
        # The overall, depth, and remainder rows carry a free `level` or
        # `parent_group` of `NA`, so the NA keys match. The two editions share
        # the fixed row set (every procedure group stands, the empty ones at 0),
        # so each shared row joins once; a stratum or remainder one side lacks
        # keeps that side's measures empty, never a 0 it never reported. The
        # join appends the rows only the new dataset holds at the bottom; the
        # table is returned in its nested order (§13.10.4) below.
        output$ssi_rate_table <- .order_ssi_rate_table(
          output$ssi_rate_table |>
            dplyr::full_join(
              tbl, dplyr::join_by("row_kind", "level", "parent_group"),
              na_matches = "na"))
      }
    }
    if (!is.na(joins[["n_infections"]])) {
      tbl <- ds$n_infections |>
        dplyr::select(!tidyselect::any_of(overview_distribution_columns)) |>
        dplyr::rename_with(~ paste0(.x, suffix), !"inf_type")

      if (is.null(output$n_infections)) {
        output$n_infections <- tbl
      } else if (!joins[["n_infections"]]) {
        leave_empty("n_infections", tbl, "inf_type")
      } else {
        output$n_infections <- output$n_infections |>
          dplyr::full_join(tbl, dplyr::join_by("inf_type"))
      }
    }
    # Both versions of each table whose rows are infectious agents join on
    # `node_id`, the resistance tables' within the resistance category; the
    # columns that place and label a row are the same in every dataset joined,
    # whose stamps match. The rows' order and the measures of a dataset
    # without a row are completed once every dataset is joined.
    for (tbl_name in .infectious_agent_table_slots()) {
      if (is.na(joins[[tbl_name]]))
        next
      tbl <- .benchmark_table(ds, tbl_name)
      # Carry a marker of the rows this dataset reports before any join, suffixed
      # with the rest below, so completion can tell a held row from an absent one.
      tbl[[neoipcr_row_present_column]] <- TRUE
      key_cols <- intersect(c("abr", "node_id"), names(tbl))
      row_cols <- intersect(
        c("abr", "level", "rank", "node_id", "parent_id", "group"),
        names(tbl))
      tbl <- tbl |>
        dplyr::rename_with(
          ~ paste0(.x, suffix), !tidyselect::any_of(row_cols))

      if (!joins[[tbl_name]]) {
        leave_empty(tbl_name, tbl, row_cols)
        next
      }
      if (is.null(output[[tbl_name]])) {
        output[[tbl_name]] <- tbl
      } else {
        output[[tbl_name]] <- output[[tbl_name]] |>
          dplyr::full_join(tbl, by = key_cols, suffix = c("", ".joined"))
        for (col in setdiff(row_cols, key_cols)) {
          joined_col <- paste0(col, ".joined")
          output[[tbl_name]][[col]] <- dplyr::coalesce(
            output[[tbl_name]][[col]], output[[tbl_name]][[joined_col]])
          output[[tbl_name]][[joined_col]] <- NULL
        }
      }
      agent_suffixes[[tbl_name]] <- c(agent_suffixes[[tbl_name]], suffix)
      if (is.null(agent_order[[tbl_name]]) ||
          (!agent_order[[tbl_name]]$reference && is_neoipcr_ref_ds(ds)))
        agent_order[[tbl_name]] <- list(
          rows = tbl[key_cols], reference = is_neoipcr_ref_ds(ds))
    }
    # The next three tables join only where they have rows (see
    # `.benchmark_carries()`).
    if (!is.na(joins[["secondary_bsi_rate_table"]])) {
      # Key column is event_type_key
      tbl <- ds$secondary_bsi_rate_table |>
        dplyr::rename_with(~ paste0(.x, suffix), !"event_type_key")

      if (is.null(output$secondary_bsi_rate_table)) {
        output$secondary_bsi_rate_table <- tbl
      } else if (!joins[["secondary_bsi_rate_table"]]) {
        leave_empty("secondary_bsi_rate_table", tbl, "event_type_key")
      } else {
        output$secondary_bsi_rate_table <- output$secondary_bsi_rate_table |>
          dplyr::full_join(tbl, dplyr::join_by("event_type_key")) |>
          dplyr::mutate(
            # A row that joined from one side keeps the other side's absent
            # contributing-patient count absent: a reference's pooled figure
            # stores none, and a department's comes with the row's repair.
            dplyr::across(
              c(tidyselect::matches("^n$|^n_"),
                -tidyselect::matches("^n_contributing_patients$|^n_contributing_patients_")),
              ~tidyr::replace_na(.x, 0)),
            dplyr::across(
              c(tidyselect::matches("^pooled$|^pooled_"), dplyr::starts_with("q"),
                tidyselect::matches("^ci_lower$|^ci_lower_"),
                tidyselect::matches("^ci_upper$|^ci_upper_")),
              ~tidyr::replace_na(.x, NA_real_))
          )
      }
    }
    if (!is.na(joins[["infectious_agent_detection_rate_per_inf_type_table"]])) {
      tbl <- ds$infectious_agent_detection_rate_per_inf_type_table |>
        dplyr::rename_with(~ paste0(.x, suffix), !"inf")

      if (is.null(
        output$infectious_agent_detection_rate_per_inf_type_table)) {
        output$infectious_agent_detection_rate_per_inf_type_table <- tbl
      } else if (
        !joins[["infectious_agent_detection_rate_per_inf_type_table"]]) {
        leave_empty("infectious_agent_detection_rate_per_inf_type_table",
                    tbl, "inf")
      } else {
        output$infectious_agent_detection_rate_per_inf_type_table <-
          output$infectious_agent_detection_rate_per_inf_type_table |>
          dplyr::full_join(tbl, dplyr::join_by("inf")) |>
          dplyr::mutate(
            # A row that joined from one side keeps the other side's absent
            # contributing-patient count absent: a reference's pooled figure
            # stores none, and a department's comes with the row's repair.
            dplyr::across(
              c(tidyselect::matches("^n$|^n_"),
                -tidyselect::matches("^n_contributing_patients$|^n_contributing_patients_")),
              ~tidyr::replace_na(.x, 0)),
            dplyr::across(
              c(tidyselect::matches("^pooled$|^pooled_"), dplyr::starts_with("q"),
                tidyselect::matches("^ci_lower$|^ci_lower_"),
                tidyselect::matches("^ci_upper$|^ci_upper_")),
              ~tidyr::replace_na(.x, NA_real_))
          )
      }
    }
    if (!is.na(joins[["resistance_test_rate_table"]])) {
      tbl <- ds$resistance_test_rate_table
      key_cols <- intersect(names(tbl), c("abr", "cond"))
      tbl <- tbl |>
        dplyr::rename_with(
          ~ paste0(.x, suffix), !tidyselect::any_of(key_cols))

      if (is.null(output$resistance_test_rate_table)) {
        output$resistance_test_rate_table <- tbl
      } else if (!joins[["resistance_test_rate_table"]]) {
        leave_empty("resistance_test_rate_table", tbl, key_cols)
      } else {
        output$resistance_test_rate_table <-
          output$resistance_test_rate_table |>
          dplyr::full_join(tbl, dplyr::join_by("abr", "cond")) |>
          dplyr::mutate(
            # A row that joined from one side keeps the other side's absent
            # contributing-patient count absent: a reference's pooled figure
            # stores none, and a department's comes with the row's repair.
            dplyr::across(
              c(tidyselect::matches("^n$|^n_"),
                -tidyselect::matches("^n_contributing_patients$|^n_contributing_patients_")),
              ~tidyr::replace_na(.x, 0)),
            dplyr::across(
              c(tidyselect::matches("^pooled$|^pooled_"), dplyr::starts_with("q"),
                tidyselect::matches("^ci_lower$|^ci_lower_"),
                tidyselect::matches("^ci_upper$|^ci_upper_")),
              ~tidyr::replace_na(.x, NA_real_))
          )
      }
    }
  }

  # NEOIPC-PERMANENT(dataset-format): see .rate_definition_stamps(). A
  # dataset calculated before these tables had `node_id` carries them with
  # `taxon` and `.ontology_path` instead, its resistance rates per infectious
  # agent in their earlier slot (`.benchmark_table()`); it joins with no other
  # dataset, so where it holds such a table first, or alone, the table keeps
  # its rows as they are, which no key orders or completes.
  for (tbl_name in names(agent_suffixes))
    if ("node_id" %in% names(output[[tbl_name]]))
      output[[tbl_name]] <- .complete_infectious_agent_table(
        output[[tbl_name]], tbl_name, agent_suffixes[[tbl_name]],
        agent_order[[tbl_name]]$rows, denominators$n_patient_days,
        ref_suffixes = ref_suffixes, threshold = sparse_threshold,
        contributors = rlang::set_names(day_contributors, suffixes),
        networks = rlang::set_names(networks, suffixes))
  # A later join may have filled in a column left empty, such as a count
  # set to 0 where a row lacked it.
  for (tbl_name in names(left_empty))
    for (col in left_empty[[tbl_name]])
      output[[tbl_name]][[col]][] <- NA
  # Strip the join's step markers from every merged table: the completion's
  # presence marker and the fills' withheld marker. Neither can do it itself:
  # completion skips a legacy table without `node_id`, and a dataset
  # left empty for a table brings a marker in without completing. One pass over
  # every table removes the head dataset's unsuffixed copy and each other
  # dataset's suffixed copy of both, wherever it stands.
  for (slot in names(output)) {
    if (is.data.frame(output[[slot]])) {
      internal <- startsWith(names(output[[slot]]), neoipcr_row_present_column) |
        startsWith(names(output[[slot]]), neoipcr_withheld_measure_column)
      output[[slot]][internal] <- NULL
    }
  }
  # Every later join refills a withheld row's blanked figures as it fills the
  # rows a dataset lacks, the zero-fill and the zero-event interval included:
  # each dataset's marks are masked over the merged columns once every join
  # has run, then checked.
  for (i in seq_along(x)) {
    output <- .withheld_mask_benchmark(output, x[[i]], suffixes[i], ds_names[i])
    .assert_benchmark_cells_blank(output, x[[i]], suffixes[i], ds_names[i])
  }
  .warn_tables_not_comparable(output$not_comparable, x)

  structure(output, class = c("neoipcr_bnch_ds", "list"))
}

# Mark the rows of the dataset's own table `tbl` (already suffixed by `suffix`)
# that the dataset's withheld index marks, in the slot `table`, on the rate's
# count or bounds, the antibiotic table's receiving count, or the share and
# share bounds the antibiotic and surgery tables share, so
# `fix_zero_event_ci()` and the antibiotic's and the surgery table's
# zero-event share fills leave those rows alone. The index's keys match the
# unsuffixed key columns the own table keeps through `rename_with()`; a
# whole-row or whole-table mark (an empty part) covers the count too. A row
# the dataset reports with a zero count — a level its builder backfilled, or
# a real zero — is not in the index, so it stays unmarked and keeps its
# zero-event interval. The join zero-fills a blanked `n` exactly as it fills
# a row the dataset lacks, and zeroes a blanked `n_receiving` or
# `n_patients_operated` just as freely; reading the mark from the index, not
# the blanked figure, is what tells a withheld count apart from that zero, so
# the withheld count keeps its real upper bound. The global pass in
# `get_benchmark_data()` strips the marker once every join has run.
.mark_withheld_measure_rows <- function(tbl, suffix, index, table) {
  # The parts whose marks mean a fill must leave the row alone: the rate's
  # count and bounds, the antibiotic table's receiving count, and the share
  # and share bounds the antibiotic and surgery tables share. The join
  # zeroes a blanked count and a blanked share reads as a row the side
  # lacks, and each fill overwrites the bounds beside the figure it
  # recomputes: the antibiotic's and the surgery table's zero-event share
  # fills.
  # n_any_antibiotic is not here: the backfill above restores the side's
  # own count into it before any fill. Neither is n_patients_operated: a
  # withheld count beside a share the table printed never passes the
  # surgery fill's zero test, which asks for an empty share.
  marked_parts <- c("n", "ci_lower", "ci_upper", "n_receiving",
                    "pooled_share", "ci_lower_share", "ci_upper_share")
  marker <- rep(FALSE, nrow(tbl))
  for (cell in .withheld_index_cells(index)) {
    if (!identical(cell$table, table))
      next
    if (!.withheld_mark_is_row_wide(cell$part) &&
        !(cell$part %in% marked_parts))
      next
    # Keys naming a column this table lacks match with a zero-length
    # logical, which would clear every mark accumulated into the marker.
    if (length(cell$keys) > 0L && !all(names(cell$keys) %in% names(tbl)))
      next
    marker <- marker | .withheld_row_matches(tbl, cell$keys)
  }
  tbl[[paste0(neoipcr_withheld_measure_column, suffix)]] <- marker
  tbl
}

# A named logical over the merged-table columns `columns`: TRUE for one the mask
# blanks, a measure of the dataset at `suffix` under a withheld whole-row or
# whole-table mark. A measure is a column that is neither part of the row's layout
# nor one of the dataset's declared key columns `slot_keys`, whatever its type: the
# shared join keys stand unsuffixed and are named in `slot_keys`, so they are spared
# by name and not by their type. A merged result table carries no figure x column, so
# unlike a figure the mask blanks the whole row, not its numeric row.
# This is the mask's OWN rule, written apart from the benchmark check
# `.withheld_benchmark_must_be_blank()`: the two agree on what a measure is, but a
# regression in one alone still leaves the other to catch a withheld cell standing.
.withheld_mask_measure_columns <- function(columns, suffix, slot_keys) {
  drop <- (.withheld_base_names(columns, suffix) %in%
    .withheld_row_layout_columns) |
    (.withheld_base_names(columns, suffix) %in% slot_keys)
  stats::setNames(!drop, columns)
}

# A named logical over the merged-table columns `columns`, TRUE for one a withheld
# whole-row or whole-table mark requires to be missing: a column whose base name is
# neither a declared key `slot_keys` nor part of the row's layout, whatever its type.
# Built from the columns' base names as the benchmark's own statement of the same
# invariant, written apart from the mask's rule `.withheld_mask_measure_columns()` —
# a second, separately written rule, so a regression in one leaves the other to
# refuse a withheld cell that still holds a value — and the benchmark counterpart of
# `.withheld_must_be_blank_columns()`.
.withheld_benchmark_must_be_blank <- function(columns, suffix, slot_keys) {
  base <- .withheld_base_names(columns, suffix)
  keep <- (base %in% .withheld_row_layout_columns) | (base %in% slot_keys)
  stats::setNames(!keep, columns)
}

# `columns`, each with the literal suffix `suffix` removed from its end. Every
# caller passes columns already known to end with the suffix; the suffix is a
# dataset's name, so it is cut by length, never matched as a regular expression —
# a name such as `ref (2025)` carries characters a regular expression would read
# as grouping.
.withheld_strip_suffix <- function(columns, suffix) {
  if (suffix == "")
    return(columns)
  substring(columns, 1L, nchar(columns) - nchar(suffix))
}

# The columns of the merged table `tbl` that hold the dataset whose columns are
# `slot_columns`, suffixed with `suffix` (unsuffixed where the dataset stands at
# the head of the table): a column belongs to that dataset when stripping its
# suffix names one of its columns.
.withheld_benchmark_columns <- function(tbl, slot_columns, suffix) {
  if (suffix == "") {
    return(names(tbl)[names(tbl) %in% slot_columns])
  }
  columns <- names(tbl)[endsWith(names(tbl), suffix)]
  columns[.withheld_strip_suffix(columns, suffix) %in% slot_columns]
}

# The base names of `columns`, the suffix `suffix` stripped from each.
.withheld_base_names <- function(columns, suffix) {
  .withheld_strip_suffix(columns, suffix)
}

# The rows that the mask blanks for a keyless removal in the merged table `tbl`:
# every row of a table the cascade removed whole, since the join fills an
# emptied table with zeros, and no row of a table whose rows it may take.
# A detection table's keyless removal stands on every cascade and names no
# row, so it reaches none: the take removes a row only where its counts of
# the other infection types all stand at 0, so the zeros the join fills for a
# row this side lacks are true for the taken row and for one this side never
# printed alike, and nothing tells the two apart.
# This is the mask's own rule: `.assert_benchmark_cells_blank()` names the
# tables itself, so that an error here leaves a standing value to be refused.
.withheld_removal_mask_rows <- function(tbl, cell) {
  rep(cell$table %in% .withheld_whole_removed_slots, nrow(tbl))
}

# `benchmark` with each coordinate `ds$withheld` marked as one whose figures the
# joins refilled, masked over the merged table: the dataset's columns, named
# with `suffix` (unsuffixed where the dataset's columns stand at the head of the
# table), blanked under the mark's rows. The joins refill blanked figures as
# they fill rows a dataset lacks; this is the pass that undoes their fills.
# A part coordinate blanks its one named measure; a row or table coordinate
# blanks the dataset's whole row but its keys and layout columns, whatever their type.
# The contributors' frame is the dataset's own account carried under its name,
# joined into nothing: the mark reaches that frame by the slot's own keys.
.withheld_mask_benchmark <- function(benchmark, ds, suffix, ds_name) {
  for (cell in .withheld_index_cells(ds[["withheld"]])) {
    if (identical(cell$table, "table_contributors")) {
      carried <- benchmark$table_contributors[[ds_name]]
      if (is.null(carried))
        next
      blanked <- if (cell$part == "")
        c("n_departments", "n_patients") else cell$part
      blanked <- blanked[blanked %in% names(carried)]
      if (length(blanked) == 0L)
        next
      rows <- if (length(cell$keys) == 0L)
        rep(TRUE, nrow(carried))
      else
        .withheld_row_matches(carried, cell$keys)
      carried[rows, blanked] <- NA
      benchmark$table_contributors[[ds_name]] <- carried
      next
    }
    tbl <- benchmark[[cell$table]]
    if (is.null(tbl) || !is.data.frame(tbl))
      next
    slot <- ds[[cell$table]]
    slot_columns <- if (is.data.frame(slot)) names(slot) else character()
    slot_keys <- .withheld_slot_keys(cell$table)
    base_cols <- .withheld_benchmark_columns(tbl, slot_columns, suffix)
    is_measure <- .withheld_mask_measure_columns(base_cols, suffix, slot_keys)
    blanked <- if (.withheld_mark_is_row_wide(cell$part)) {
      base_cols[is_measure]
    } else {
      base_cols[is_measure &
        .withheld_base_names(base_cols, suffix) == cell$part]
    }
    if (length(blanked) == 0L)
      next
    # Keys naming a column the merged table lacks match with a zero-length
    # logical, blanking no row and hiding a standing value from the check.
    if (length(cell$keys) > 0L && !all(names(cell$keys) %in% names(tbl)))
      next
    rows <- if (length(cell$keys) == 0L) {
      if (identical(cell$part, .withheld_removed_row_part))
        .withheld_removal_mask_rows(tbl, cell)
      else
        rep(TRUE, nrow(tbl))
    } else {
      .withheld_row_matches(tbl, cell$keys)
    }
    tbl[rows, blanked] <- NA
    benchmark[[cell$table]] <- tbl
  }
  benchmark
}

# `benchmark` with an error where a coordinate `ds$withheld` marks a merged
# table that, joined with the column `suffix`, still shows a value after
# `.withheld_mask_benchmark` blanked it: a check that the masking pass did not
# miss a column. It runs once every join has completed, so a later join's
# zero-fill that refilled a blanked figure — the head dataset's unsuffixed
# columns included — is caught here for every dataset, the head's own columns
# included. A withheld count or figure is not a merged table: it is blanked in
# the dataset before any join by `.withheld_blank_index`, so this pass and the
# masking pass skip a slot that is not a data frame. The contributors' frame
# is not a merged table either, but it is a carried account of figures, so the
# two passes read the dataset's frame under its name there too.
.assert_benchmark_cells_blank <- function(benchmark, ds, suffix, ds_name) {
  for (cell in .withheld_index_cells(ds[["withheld"]])) {
    if (identical(cell$table, "table_contributors")) {
      carried <- benchmark$table_contributors[[ds_name]]
      if (is.null(carried))
        next
      held <- if (cell$part == "")
        c("n_departments", "n_patients") else cell$part
      held <- held[held %in% names(carried)]
      if (length(held) == 0L)
        next
      rows <- if (length(cell$keys) == 0L)
        rep(TRUE, nrow(carried))
      else
        .withheld_row_matches(carried, cell$keys)
      values <- unlist(carried[rows, held, drop = FALSE], use.names = FALSE)
      if (any(!is.na(values)))
        rlang::abort(
          c(gettextf("The benchmark still holds a value for the withheld coordinate %s.",
                     paste0("`", cell$table, "`")),
            "i" = gettext("The carried contributors frame still holds a marked count; it must stay missing.")),
          class = "neoipcr_withheld_value")
      next
    }
    tbl <- benchmark[[cell$table]]
    if (is.null(tbl) || !is.data.frame(tbl))
      next
    slot <- ds[[cell$table]]
    slot_columns <- if (is.data.frame(slot)) names(slot) else character()
    slot_keys <- .withheld_slot_keys(cell$table)
    base_cols <- .withheld_benchmark_columns(tbl, slot_columns, suffix)
    must_be_blank <- .withheld_benchmark_must_be_blank(base_cols, suffix, slot_keys)
    held <- if (.withheld_mark_is_row_wide(cell$part)) {
      base_cols[must_be_blank]
    } else {
      base_cols[must_be_blank &
        .withheld_base_names(base_cols, suffix) == cell$part]
    }
    if (length(held) == 0L)
      next
    # Keys naming a column the merged table lacks match with a zero-length
    # logical, reading no value and so refusing nothing.
    if (length(cell$keys) > 0L && !all(names(cell$keys) %in% names(tbl)))
      next
    # A keyless mark holds every row blank, but for the removal of rows from a
    # table that keeps others, whose filled zeros are true. Stated apart from
    # the mask's `.withheld_removal_mask_rows()`.
    rows <- if (length(cell$keys) == 0L) {
      rep(!identical(cell$part, .withheld_removed_row_part) ||
            cell$table %in% .withheld_whole_removed_slots, nrow(tbl))
    } else {
      .withheld_row_matches(tbl, cell$keys)
    }
    values <- unlist(tbl[rows, held, drop = FALSE], use.names = FALSE)
    if (any(!is.na(values)))
      rlang::abort(
        c(gettextf("The benchmark still holds a value for the withheld coordinate %s.",
                   paste0("`", cell$table, "`")),
          "i" = gettext("The join filled a blanked withheld cell; it must stay missing.")),
        class = "neoipcr_withheld_value")
  }
  invisible(NULL)
}

#' Prettify the names of a neoipcr object
#'
#' @param x an object used to select a method.
#' @param ... further arguments passed to or from other methods.
#'
#' @returns the same object as x but with pretty and potentially translated
#'  names
#' @export
pretty_names <- function(x, ...) {
  UseMethod("pretty_names")
}

#' @export
pretty_names.default <- function(x, ...) x

#' @export
pretty_names.neoipcr_tbl_sr_ref <- function(x, ...) {
  col_names <- stats::setNames(
    gettext(
      "Procedure category", "Patients", "Patients operated on",
      "Operations", "Patients operated on (%)",
      "Operations per patient operated on",
      "Q1 patients operated on (%)", "Q2 patients operated on (%)",
      "Q3 patients operated on (%)",
      "Q1 operations per patient operated on",
      "Q2 operations per patient operated on",
      "Q3 operations per patient operated on"),
    c("pro_cat", "n_patients", "n_patients_operated", "n_operations",
      "pooled_share", "pooled_operations",
      "q1_share", "q2_share", "q3_share",
      "q1_operations", "q2_operations", "q3_operations"))

  pairs <- x |>
    dplyr::select("pro_cat") |>
    dplyr::mutate(
      pretty_name = get_procedure_category_pretty(.data$pro_cat))

  row_names <- stats::setNames(pairs$pretty_name, pairs$pro_cat)

  attr(x, "names.pretty") <- col_names
  attr(x, "row.names.pretty") <- row_names

  x |>
    dplyr::inner_join(pairs, dplyr::join_by("pro_cat")) |>
    dplyr::mutate(pro_cat = .data$pretty_name, .keep = "unused") |>
    dplyr::rename_with(
      ~ dplyr::recode_values(
        .x,
        "pro_cat" ~ col_names[["pro_cat"]],
        "n_patients" ~ col_names[["n_patients"]],
        "n_patients_operated" ~ col_names[["n_patients_operated"]],
        "n_operations" ~ col_names[["n_operations"]],
        "pooled_share" ~ col_names[["pooled_share"]],
        "pooled_operations" ~ col_names[["pooled_operations"]],
        "q1_share" ~ col_names[["q1_share"]],
        "q2_share" ~ col_names[["q2_share"]],
        "q3_share" ~ col_names[["q3_share"]],
        "q1_operations" ~ col_names[["q1_operations"]],
        "q2_operations" ~ col_names[["q2_operations"]],
        "q3_operations" ~ col_names[["q3_operations"]],
        default = .x))
}

#' Withhold cells of a calculated dataset
#'
#' Records a withheld coordinate in the dataset's withheld index and blanks the
#' cell's figures to `NA`, so the dataset and anything serialized from it carry
#' only the coordinate: a withheld cell is told from one the dataset lacks by
#' its standing in the index, and a suppressed count cannot leave the package
#' through a stored or serialized dataset. A whole-table coordinate (empty
#' `part` and empty `keys`) blanks the slot's every measure; a whole-row
#' coordinate (empty `part`) blanks the named row's every measure; a part
#' coordinate blanks the one measure it names. A figure's density and frequency
#' lose their rows, whose x values and number would tell between which values the
#' records lie. A mark of the birth-weight figure, whole or of its
#' `location_parameters`, withholds `n_patients_without_birth_weight` too, which
#' beside `n_patients` would give the number of records in the figure back. The
#' figure's bars and curve give that number as well (a department's bars add up
#' to it, and a reference's curve stands at a height over all its records), so
#' only a mark of the whole figure hides it. Otherwise, a mark blanks exactly the
#' coordinate it is given and widens nothing to the wider row that would hide it,
#' except that a whole-row or whole-table mark of a pooled table reaches that
#' table's contributors entries in `table_contributors` too (§13.1.6): its
#' statement of who stands behind a figure withholds with the row whose figure it
#' describes. A `Total` or overall row's figures also stand in the rows beneath it
#' wherever those rows ride its counts, so a caller withholding that `Total` or
#' overall row marks the rows beneath it too; a withheld row's contributors entry
#' follows the marks on its own rows, not the `Total` or overall mark above them
#' (a shared entry such as the exposed-patients table's, which two rows name, is
#' blanked by either). A
#' part coordinate of a table widens nothing at all — it names one figure, which
#' is no withheld row, so it carries no contributors mark and leaves the figure
#' recoverable from the row's other columns wherever those carry it: a part mark on
#' a count hides nothing on its own, and the caller marks the whole row when a
#' reader could otherwise recover the part from the rest. To state a reference's
#' departments without its patients (§13.11.2) a report marks `n_patients` with
#' the coordinate naming `table` alone, which blanks the whole-table entry and
#' every row entry of the table at once — a mark on one row's `n_patients` leaves
#' the number standing in its siblings. `get_benchmark_data()` keeps a withheld
#' reference row that stands blanked figureless, so its count is never read as
#' the zero of a row the reference lacks. A row the SSI cascade took reads
#' alike with a row the reference lacks: the take removes a row only once its
#' counts of the other infection types all stand at 0, so the zeros the join
#' fills are true for it, and the withheld index names no removed row either. A
#' calculated reference stores some design effects only because a number of
#' departments, in this row or in one of any table that counts the same events or
#' some of them, tells that at least 5 departments have these (§13.1.4 item 4),
#' and such an effect would still tell so. A caller who marks a number of
#' departments, or a row that holds one, after the calculation therefore marks
#' the `design_effect` of all these rows as well.
#'
#' A mark of the SSI rate table's overall row, or of the whole table, carries
#' the edition's other SSI figures with it (§13.10.4): the SSI rows of the
#' tables of microbiological testing, secondary BSI, and infection counts, and
#' the infection counts' row over all infection types, are marked and blanked
#' beside it, as are the SSI columns and the columns over all infection types
#' of both tables of the infectious agents detected — their measures, the
#' quartiles with the intervals and the number of departments entering them,
#' and the infectious agents counted in the Total only. A row of the
#' infectious-agent tables whose other infection types' counts all stand
#' recorded at 0 is, once the withheld part is blank, told from none that stood
#' on SSI detections alone, and it is taken out of its detection table and
#' recorded as removed under no keys, a coordinate told from the row-wide mark
#' of a standing blanked row by its `part`. The record of each detection table
#' stands on every cascade, whether or not the take removed a row: a keyed
#' coordinate would name the taken nodes, and the presence or absence of a
#' keyless one may not say instead whether the withheld SSIs grew an
#' infectious agent no other infection grew. Whenever the overall cell
#' stands withheld, the two resistance-rate tables, the two
#' antibiotic-resistance infection tables, and the table of the completeness
#' of antimicrobial susceptibility testing go whole: every row leaves each of
#' them, recorded as the removal of the whole table under no keys, which leaves
#' the taken rows unnamed in them — the resistant counts beside the printed
#' detections of the other infection types state the SSI the withheld cell
#' hides, row taken or not. A mark of another
#' row of the table, or of one measure of the overall cell, starts no
#' cascade. The take reads the detection tables' counts and the cascade
#' removes the four paired tables whole, so any mark of the
#' six infectious-agent tables the caller placed before the overall cell
#' would exempt a node the take reaches or stand on a row the edition no
#' longer has: marking the overall cell, or the whole table, is refused with
#' `neoipcr_withheld_order` over an earlier mark of those tables, row-wide,
#' of a part, or whole-table alike. Withhold the overall cell first and
#' place the marks of those tables after it. A mark of the completeness
#' table placed before the overall cell is allowed: its blanking covers no
#' removal, and the cascade removes that table over it all the same. A mark
#' of one of that table's rows by its keys, placed before the overall cell, is
#' allowed as well: it records its own coordinate, which the whole-table removal
#' leaves standing beside it, since the whole-table removal never retracts a
#' coordinate the dataset already recorded; it only covers a later mark of that
#' table. A slot or
#' column the dataset
#' lacks gains no coordinate; a mark of a coordinate the index already covers
#' — a row the take removed, a table the cascade removed whole, or the whole
#' table under an earlier whole-table mark — is absorbed and records nothing.
#' A keyed mark so absorbed names no standing row and warns with the class of
#' the refusal, `neoipcr_withheld_no_row`, in the same words the refusal
#' speaks: a key that mistypes a row cannot be told from one naming a row the
#' take removed, and the warning says nothing of the take. Once the cascade
#' has run, a repeated mark of the overall cell by its full key records its
#' coordinate and starts no second cascade.
#'
#' The rows of both tables of the infectious agents detected stand in the order
#' their figures give: the build ordered them by the rate over every infection
#' type, and a mark that blanks that rate — or the SSI cascade, which blanks it
#' everywhere — re-reads them in the order the standing figures give, the
#' standing rate first and the label where none stands, each row's children
#' with it; no other mark moves a row. A blanked rate therefore leaves no bound
#' on its row's position; `get_benchmark_data()` reads the reference's stored
#' order, so its rows follow the same order. The order of
#' the summary block follows the classification's order of its attributes and
#' their values, which no mark touches.
#'
#' @param ds A calculated dataset, a report or a reference dataset.
#' @param table A single string naming the slot: a result table, a figure, or a
#'   summary count. `validationSummary` and `reconciliationSummary` are refused.
#' @param part The measure or figure part withheld, `""` for the whole row
#'   under `keys`, or the whole slot where `keys` is empty as well.
#' @param keys A named character vector of key columns and values, each a column
#'   of the slot, named once each; empty for a cell with no row key. A subset of
#'   the slot's key columns names every row that carries those values, which are
#'   all blanked; the full set narrows it to one row. A key's value may be `NA`,
#'   which names the row whose key is unrecorded. A factor is taken by its label.
#' @returns `ds` with the coordinate recorded in `ds$withheld` and the cell's
#'   figures blanked, together with the count a mark of the birth-weight figure
#'   takes along, and with the coordinates and figures a mark of the
#'   SSI rate table's overall row, or of the whole table, carries with it
#'   (§13.10.4) — the rows such a mark takes whole removed from their tables
#'   and the resistance and completeness tables removed whole on every such
#'   mark.
#' @export
withhold_cells <- function(ds, table, part = "", keys = character()) {
  check_neoipcr_rep_ds(ds)
  table <- .withheld_scalar(table, "table")
  part <- .withheld_scalar(part, "part")
  keys <- .withheld_keys(keys)
  # Only the report's figures, tables, and counts may be withheld. The two
  # summaries carry no figure to blank, so a mark on one would blank its id and
  # leave a row naming nothing; they are refused, as an unknown slot is.
  allowed_slots <- setdiff(names(ds),
                           c("withheld", "metadata",
                             "validationSummary", "reconciliationSummary"))
  if (!table %in% allowed_slots)
    rlang::abort(
      if (table %in% c("validationSummary", "reconciliationSummary"))
        gettextf("%s is not a figure, table, or count and cannot be withheld.",
                 paste0("`", table, "`"))
      else
        gettextf("The calculated dataset has no slot %s.",
                 paste0("`", table, "`")),
      class = "neoipcr_withheld_table")
  slot <- ds[[table]]
  if (is.data.frame(slot)) {
    # A table's part names a measure the coordinate can blank: a numeric or
    # logical column that is not part of the row's identity. A key or
    # row-layout column names the row and is never blanked, so it is not a
    # withholdable part.
    if (part != "" &&
        !(part %in% names(slot) &&
          (is.numeric(slot[[part]]) || is.logical(slot[[part]])) &&
          !(part %in% .withheld_row_layout_columns)))
      rlang::abort(
        gettextf("%s has no measure %s.", paste0("`", table, "`"),
                 paste0("`", part, "`")),
        class = "neoipcr_withheld_part")
    slot_keys <- .withheld_slot_keys(table)
    if (length(keys) > 0L && !all(names(keys) %in% slot_keys))
      rlang::abort(
        gettextf("A withheld coordinate of %s must name its row by key columns among %s.",
                 paste0("`", table, "`"),
                 paste0("`", paste(slot_keys, collapse = "`, `"), "`")),
        class = "neoipcr_withheld_keys")
    # A key that names no row records a mark that blanks nothing, so the row
    # meant keeps its figures while the index claims a cell is withheld. The
    # index's own coverage is read where the coordinate names no row: a row
    # the cascade took out is recorded as removed there, and a mark of its
    # coordinate asks for no figure the edition does not already withhold and
    # stands nowhere to blank — it is absorbed, records nothing, and warns
    # with the class the refusal carries: a key that mistypes a standing row
    # cannot be told from one naming a taken row, so every coordinate naming
    # no row hears the same words, which say nothing of the take. A keyless
    # mark meets the same coverage in its own branch: only a keyless
    # coordinate of the same slot answers a keyless query, so a mark of a row
    # never absorbs a whole-table mark, while a whole-table blanking or
    # removal absorbs the keyless marks of that table — a keyless removal only
    # where it left no row standing, since it names no row and an absorbed
    # mark of standing rows would drop their blanking unseen. A keyed mark of
    # a standing row is recorded afresh each time.
    if (length(keys) > 0L) {
      if (!any(.withheld_row_matches(slot, keys))) {
        if (withheld_is_withheld(ds$withheld, table, part = part,
                                 keys = keys)) {
          rlang::warn(
            gettextf("The withheld coordinate of %s names no row of that slot.",
                     paste0("`", table, "`")),
            class = "neoipcr_withheld_no_row")
          return(ds)
        }
        rlang::abort(
          gettextf("The withheld coordinate of %s names no row of that slot.",
                   paste0("`", table, "`")),
          class = "neoipcr_withheld_no_row")
      }
    } else if (withheld_is_withheld(ds$withheld, table, part = part,
                                    keys = keys) &&
               (nrow(slot) == 0L ||
                withheld_is_withheld(ds$withheld, table, part = part,
                                     keys = keys,
                                     ignore_keyless_removals = TRUE))) {
      # A keyless mark meets the coverage answer, the cascade's removal record
      # among them. A keyless removal absorbs it only where the removal
      # emptied the table: the record names no row and says nothing of the
      # rows that stand, so an absorbed mark of a table with standing rows
      # would drop the blanking of those rows unseen. Where the table is
      # empty, nothing stands that the mark could miss.
      return(ds)
    }
  } else if (is.list(slot)) {
    if (part != "" && !part %in% names(slot))
      rlang::abort(
        gettextf("%s has no part %s.", paste0("`", table, "`"),
                 paste0("`", part, "`")),
        class = "neoipcr_withheld_part")
    slot_keys <- .withheld_slot_keys(table)
    if (length(keys) > 0L && !all(names(keys) %in% slot_keys))
      rlang::abort(
        gettextf("A withheld coordinate of %s names its rows by key columns among %s.",
                 paste0("`", table, "`"),
                 paste0("`", paste(slot_keys, collapse = "`, `"), "`")),
        class = "neoipcr_withheld_keys")
    if (length(keys) > 0L) {
      if (!any(vapply(slot, function(piece)
        all(names(keys) %in% names(piece)) &&
          any(.withheld_row_matches(piece, keys)),
        logical(1)))) {
        if (withheld_is_withheld(ds$withheld, table, part = part,
                                 keys = keys))
          return(ds)
        rlang::abort(
          gettextf("The withheld coordinate of %s names no row of that figure.",
                   paste0("`", table, "`")),
          class = "neoipcr_withheld_no_row")
      }
    } else if (withheld_is_withheld(ds$withheld, table, part = part,
                                    keys = keys)) {
      return(ds)
    }
  } else {
    if (length(keys) > 0L)
      rlang::abort(
        gettextf("%s has no rows to key a withheld cell by.",
                 paste0("`", table, "`")),
        class = "neoipcr_withheld_keys")
    if (part != "" && !identical(part, "n"))
      rlang::abort(
        gettextf("%s holds a single count; it has no part %s.",
                 paste0("`", table, "`"), paste0("`", part, "`")),
        class = "neoipcr_withheld_part")
    if (withheld_is_withheld(ds$withheld, table, part = part,
                             keys = keys))
      return(ds)
  }
  # The take reads the detection tables' counts and the cascade removes the
  # two resistance-rate tables, the two antibiotic-resistance infection
  # tables, and the completeness table whole. A mark of the two detection
  # tables before this cell would exempt a node the take reaches, its counts
  # blanked; a mark of the other four tables would stand on a row of a table
  # the cascade removes whole. An earlier mark of the completeness table is
  # allowed: a blanking covers no removal, so the cascade removes that table
  # all the same and its whole-table cell then covers the coordinate the
  # caller marked first when that mark was a whole-table one. An earlier keyed
  # mark of one of the table's rows records its own coordinate, which the
  # whole-table cell leaves standing beside it rather than retracting; that cell
  # covers any later mark of the table, keyed or keyless, so such a later mark
  # records no new cell. The refusal
  # covers every earlier mark of those tables — row-wide, of a part, keyed
  # or unkeyed — over the full-key call of this cell and the whole-table
  # call alike. The legal order withholds this cell first and marks those
  # tables after it. The refusal guards the cascade's first run only: the
  # take records this cell before it marks anywhere else, so once it has
  # run, a repeated mark of this cell by its full key records its own fresh
  # cell and starts no second cascade, and a repeated whole-table mark is
  # absorbed by the whole-table cell the earlier whole-table mark recorded.
  if (identical(table, "ssi_rate_table") && part == "" &&
      .withheld_ssi_trigger_hit(ds[["ssi_rate_table"]], keys) &&
      !.withheld_ssi_overall_marked(ds[["ssi_rate_table"]], ds$withheld) &&
      .withheld_mark_on_agent_tables(ds$withheld))
    rlang::abort(
      c(gettext("The withheld overall SSI cell cannot follow a mark of the infectious-agent tables."),
        "i" = gettext("Withhold the overall cell first and place the marks of those tables after it.")),
      class = "neoipcr_withheld_order")
  ds <- .withheld_blank_mark(ds, table, part = part, keys = keys)
  # The detection tables' rows re-read only on a mark that can move the rate
  # over every infection type they were ordered by: a `pooled` or whole-table
  # mark of one of the two tables, or the SSI cascade, which blanks that rate
  # everywhere. The build shares the re-read's comparator with the layout, so
  # a table built here already stands in the order its printed figures give,
  # and a mark leaving the rate standing re-reads rows that would not move —
  # on a dataset saved by an older build it would, and it would rest the
  # stored order for a mark of another table.
  blanked_rate <- table %in% unname(infectious_agent_detection_table_names) &&
    (identical(part, "") || identical(part, "pooled"))
  triggered_cascade <- identical(table, "ssi_rate_table") &&
    identical(part, "") &&
    .withheld_ssi_trigger_hit(ds[["ssi_rate_table"]], keys)
  if (blanked_rate || triggered_cascade)
    ds <- .withheld_reorder_agent_tables(ds)
  .assert_withheld_cells_blank(ds)
  ds
}

quartile_probs <- c(0.25,0.5,0.75)

# The slot `n_infections` of a calculated dataset: the infections of all types
# together ("overall") and of each type.
.infection_totals <- function(x, use_cache = TRUE)
  dplyr::bind_rows(
    dplyr::mutate(get_infection_counts(x, use_cache = use_cache),
                  event_type_key = "overall"),
    get_infection_counts(x, group_cols = "event_type_key",
                         use_cache = use_cache)) |>
    dplyr::select(inf_type = "event_type_key", total = "n")

# The columns by which an overview count can hold its distribution over the
# departments, which would tell single departments' sizes (§13.2), so that the
# benchmark leaves them behind.
# NEOIPC-PERMANENT(dataset-format): never drop them from the benchmark's reading.
# A reference dataset stored before its overview gave totals alone holds them
# and outlives every deployment.
overview_distribution_columns <- c("pooled_mean", "q1", "q2", "q3")

# Who contributes to the patient-days of the calculated dataset `ds`, which a
# row the benchmark repairs over them takes as the dataset's own rows over them
# do (§13.1.2, §13.1.4 item 2): `n_patients`, the patients of a department's
# dataset, and `few_departments`, whether a reference's departments are too few
# for an interval. Read from the incidence densities, whose every row divides
# all the patient-days; the number is `NA` where the dataset holds none.
.patient_day_contributors <- function(ds) {
  rows <- ds[["incidence_density_rate_table"]]
  n_patients <- stats::na.omit(rows[["n_contributing_patients"]])
  list(
    n_patients = if (length(n_patients) > 0L) n_patients[[1L]] else NA_integer_,
    few_departments = any(rows[["few_departments"]] %in% TRUE))
}

# Store the open-row state on a row a benchmark join repaired: its quartile
# bounds stand unknown, which the open-side flags say for its rate and, where
# the table carries them, for its share quartiles, with no zero-department note
# and no degrees-of-freedom flag. A department's row (`n_patients`, `NULL` for
# a reference's) takes its number of contributing patients and the few-patients
# flag on it, both `NA` where the number is unknown; a reference's row takes
# `few_departments`.
mark_repaired_row_flags <- function(tbl, sfx, rows, n_patients = NULL,
                                    few_departments = FALSE) {
  for (open_base in c("q1_ci_lower_open", "q1_ci_upper_open",
                      "q2_ci_lower_open", "q2_ci_upper_open",
                      "q3_ci_lower_open", "q3_ci_upper_open"))
    for (col in paste0(open_base, c("", "_share"), sfx))
      if (col %in% names(tbl))
        tbl[[col]][rows] <- TRUE
  for (note_base in paste0("q1_zero_note", c("", "_share"))) {
    note_col <- paste0(note_base, sfx)
    if (note_col %in% names(tbl))
      tbl[[note_col]][rows] <- FALSE
  }
  df_col <- paste0("df_low", sfx)
  if (df_col %in% names(tbl))
    tbl[[df_col]][rows] <- FALSE
  few_col <- paste0("few_patients", sfx)
  if (few_col %in% names(tbl))
    tbl[[few_col]][rows] <- !is.null(n_patients) &&
      .few_patients(n_patients)
  contributing_col <- paste0("n_contributing_patients", sfx)
  if (contributing_col %in% names(tbl))
    tbl[[contributing_col]][rows] <-
      if (is.null(n_patients)) NA_integer_ else as.integer(n_patients)
  departments_col <- paste0("few_departments", sfx)
  if (departments_col %in% names(tbl))
    tbl[[departments_col]][rows] <- few_departments
  tbl
}

# Repair a row a benchmark backfills: `full_join` or an upstream missing-level
# fill leaves a row one dataset holds with no count on the other's side.
# Where that side's own denominator of the row is known and above 0, the row
# is a rate or share of 0 over it, not an empty cell, on either side's
# (§13.1.3, API design §13.1.4 item 2), and the fill stores that 0 in the
# row's `pooled`. Which interval a repaired row prints is the row's family
# and the side's role. The `family`, per row as a scalar or a vector standing
# to the table's rows: the exact Clopper-Pearson bounds for a share of the
# denominator, the exact gamma bounds for a rate over it, and the exact
# Poisson ones for the count tables that use it. A department's 0 takes its
# family's exact bounds over the denominator that its own 0-event row stands on:
# the raw one divided by the design effect of a reference where `effects` gives
# one, else the side's Kish effective number of its patients for an antibiotic
# row and the raw denominator for every other table, with the exact Poisson over
# it standing where no Kish number was stored (§13.1.3); a reference's
# pooled 0 has no interval, since it leaves no design effect to estimate
# (§13.1.4 item 2), and keeps its limits `NA` while it flags itself
# `no_interval` and `sparse_data`. `cap` is the measure's whole, which a
# share's upper cannot pass, given per row likewise; an `NA` whole leaves the
# upper free for a row that is no share - an AWaRe or ATC5 aggregate of
# substance-days, which count a shared day once per substance. `reference`
# says per suffix which side is a reference dataset's, a side it leaves out
# counting as a department's; an unnamed dataset's side carries the empty
# suffix and joins under its bare column names, standing by its role like a
# named side. A denominator left empty, where the dataset's counts were not
# joined, gives no figure at all: a 0 rate would claim an exposure not there,
# and the row flags itself `no_interval` instead, on either side. A row whose
# table already decided it prints no interval keeps that: the flag says the
# row has no interval on purpose, and a recomputed bound here would
# contradict it. A department's repaired row that stands over a known
# denominator stores its effective value too: a 0 over any design effect, with
# no degrees of freedom. Every repaired row states its quartiles, and who
# contributes to it, with mark_repaired_row_flags(), `contributors` holding
# the `.patient_day_contributors()` of each suffix's dataset. `effects` holds,
# per suffix, the design effect each row of `tbl` takes from a reference
# (`.network_row_effect()`), `NA` where it takes none, or `NULL` for a dataset
# calculated without one.
#
# `withheld_columns` are the withheld markers, one per suffix, marking the rows
# whose count, bounds, receiving count, share, or share bounds that dataset's
# withheld index marks. A row reported with a withheld count reads as `n` 0
# with a missing lower bound once the join zero-fills it, exactly like a row it
# lacks; the marker keeps the fill off that row alone, so its real upper bound
# is not overwritten with the zero-event one. Everywhere else a present `n` 0
# row with a missing lower bound — a row one side lacks, or a level its
# builder backfilled with a zero count — is a genuine zero-event row and the
# fill above treats it as one.
fix_zero_event_ci <- function(tbl, suffixes, denominator_tbl,
                              denom_prefix = "total",
                              n_prefix = "n",
                              family = c("poisson", "rate", "share"),
                              multiplier = 100,
                              cap = NULL,
                              reference = NULL,
                              contributors = NULL,
                              row_type = NULL, kish = NULL, effects = NULL,
                              withheld_columns = NULL) {
  # A table of no rows holds no zero-event row to repair; the per-row
  # arguments a caller derives from its columns are empty with it.
  if (nrow(tbl) == 0L)
    return(tbl)
  family <- rep_len(rlang::arg_match(family, multiple = TRUE), nrow(tbl))
  multiplier <- rep_len(multiplier, nrow(tbl))
  if (!is.null(cap) && length(cap) > 1L && length(cap) != nrow(tbl))
    rlang::abort("`cap` must be a single whole or one whole per row of `tbl`.",
                 .internal = TRUE)
  if (is.null(reference))
    reference <- rep_len(FALSE, length(suffixes))
  for (i in seq_along(suffixes)) {
    sfx <- suffixes[i]
    n_col  <- paste0(n_prefix, sfx)
    pooled_col <- paste0("pooled", sfx)
    ci_lo  <- paste0("ci_lower", sfx)
    ci_hi  <- paste0("ci_upper", sfx)
    d_col  <- paste0(denom_prefix, sfx)
    if (all(c(n_col, ci_lo) %in% names(tbl)) &&
        d_col %in% names(denominator_tbl)) {
      zero <- !is.na(tbl[[n_col]]) & tbl[[n_col]] == 0 & is.na(tbl[[ci_lo]])
      flag_col <- paste0("no_interval", sfx)
      if (flag_col %in% names(tbl)) {
        zero <- zero & !(tbl[[flag_col]] %in% TRUE)
      }
      # A row a coordinate withholds reads as a zero-event row once the join
      # zero-fills it; its real upper bound must not be overwritten.
      if (!is.null(withheld_columns)) {
        marker <- withheld_columns[suffixes == sfx]
        if (length(marker) == 1L && marker %in% names(tbl))
          zero <- zero & !(!is.na(tbl[[marker]]) & tbl[[marker]])
      }
      if (!any(zero))
        next
      denom <- denominator_tbl[[d_col]]
      # The rows of the side's own tables over this denominator say how many
      # patients contribute to it, or whether too few departments do.
      side <- if (i <= length(contributors)) contributors[[i]] else
        list(n_patients = NA_integer_, few_departments = FALSE)
      n_patients <- if (!reference[[i]])
        if (isTRUE(denom == 0)) 0L else side$n_patients
      if (!isTRUE(denom > 0)) {
        # No positive denominator to figure over: neither figure nor
        # interval stands - a 0 rate would claim an exposure not there -
        # and the row flags itself so on either side.
        if (flag_col %in% names(tbl))
          tbl[[flag_col]][zero] <- TRUE
        sparse_col <- paste0("sparse_data", sfx)
        if (sparse_col %in% names(tbl))
          tbl[[sparse_col]][zero] <- TRUE
        tbl <- mark_repaired_row_flags(tbl, sfx, zero, n_patients = n_patients)
        next
      }
      if (pooled_col %in% names(tbl))
        tbl[[pooled_col]][zero] <- 0
      if (reference[[i]]) {
        # The reference's pooled 0 leaves no design effect to estimate
        # from: its limits stay `NA` and the row says it prints no
        # interval (§13.1.4, item 2).
        if (flag_col %in% names(tbl))
          tbl[[flag_col]][zero] <- TRUE
        sparse_col <- paste0("sparse_data", sfx)
        if (sparse_col %in% names(tbl))
          tbl[[sparse_col]][zero] <- TRUE
        tbl <- mark_repaired_row_flags(
          tbl, sfx, zero, few_departments = side$few_departments)
        next
      }
      # The department's repaired row prints its family's exact bounds. Where
      # the caller names the row kinds and gives the side's Kish effective
      # number of its patients (the antibiotic table), a 0 prints those bounds
      # over that number - the denominator its own 0-event row of the column
      # rests on - so the backfilled 0 reads the one bound its own 0 does
      # (§13.1.3). A department serialized before its metadata carried that
      # member gives no way to derive it, and its repaired rows keep the exact
      # Poisson over the raw denominator: collected datasets outlive every
      # deployment, so nothing removes that branch
      # (NEOIPC-PERMANENT(kish-from-metadata)). Every other table, which names
      # no row kinds,
      # keeps its row's own family over the raw denominator.
      side_kish <- if (!is.null(row_type) && !is.null(kish) &&
                        row_type %in% names(tbl) && i <= length(kish))
        kish[[i]]
      else
        NA_real_
      if (isTRUE(side_kish > 0)) {
        den <- side_kish
        poisson_only <- FALSE
      } else if (!is.null(row_type) && !is.null(kish)) {
        den <- denom
        poisson_only <- TRUE
      } else {
        den <- denom
        poisson_only <- FALSE
      }
      rows <- which(zero)
      effect <- if (i <= length(effects)) effects[[i]]
      bounds <- vapply(rows, \(row) {
        # The network's effect of the row stands before every fallback, as in
        # the side's own rows (§13.1.4 item 4).
        if (!is.null(effect) && !is.na(effect[[row]])) {
          den <- denom / effect[[row]]
          poisson_only <- FALSE
        }
        fam <- if (poisson_only) "poisson" else family[[row]]
        ci <- switch(
          fam,
          share = .clopper_pearson_ci(0, den, scale = multiplier[[row]]),
          rate = .gamma_rate_ci(0, den, multiplier = multiplier[[row]]),
          neoipc_poisson_ci(0, den, multiplier = multiplier[[row]]))
        upper <- ci$upper
        if (!is.null(cap)) {
          # `cap` stands per row: an `NA` row whole leaves the upper free,
          # for a row - an AWaRe or ATC5 aggregate of substance-days, which
          # count a shared day once per substance - that answers to no whole.
          whole <- rep_len(cap, nrow(tbl))[[row]]
          if (!is.na(whole))
            upper <- min(upper, whole)
        }
        c(ci$lower, upper)
      }, numeric(2))
      tbl[[ci_lo]][zero] <- bounds[1, ]
      tbl[[ci_hi]][zero] <- bounds[2, ]
      if (flag_col %in% names(tbl))
        tbl[[flag_col]][zero] <- FALSE
      # A 0 is an effective count of 0 over any design effect, and leaves no
      # degrees of freedom to store.
      ev_col <- paste0("effective_value", sfx)
      if (ev_col %in% names(tbl))
        tbl[[ev_col]][zero] <- 0
      df_col <- paste0("ci_df", sfx)
      if (df_col %in% names(tbl))
        tbl[[df_col]][zero] <- NA_real_
      sparse_col <- paste0("sparse_data", sfx)
      if (sparse_col %in% names(tbl))
        tbl[[sparse_col]][zero] <- TRUE
      tbl <- mark_repaired_row_flags(tbl, sfx, zero, n_patients = n_patients)
    }
  }
  tbl
}

get_countries_with_wb_class <- function(x) {
  # `metadata$countries` is always a tibble under the three-mode schema
  # contract. Gate on `displayName` presence — it only appears under
  # `include_country == "full"`. The helper's name-based output only
  # makes sense under "full" where labels exist.
  if ("displayName" %in% names(x$metadata$countries)) {
    countries_data <- x$enrollments |>
      dplyr::inner_join(
        x$metadata$countries |>
          dplyr::select("country_key", "displayName"),
        dplyr::join_by("country_key")) |>
        dplyr::select(name = "displayName", tidyselect::any_of("world_bank_class_key")) |>
        dplyr::distinct()

    # Join with worldBankClasses to get stable `class` label. Gate on
    # column presence rather than null-ness: under the three-mode schema
    # contract `worldBankClasses` is always a tibble, but `class` only
    # appears under `include_world_bank_class == "full"`.
    if ("class" %in% names(x$metadata$worldBankClasses) &&
        "world_bank_class_key" %in% names(countries_data)) {
      countries_data |>
        dplyr::left_join(
          x$metadata$worldBankClasses |>
            dplyr::select("world_bank_class_key", wb_class = "class"),
          dplyr::join_by("world_bank_class_key")) |>
        dplyr::select("name", "wb_class") |>
        dplyr::distinct() |>
        dplyr::arrange(.data$name)
    } else {
      countries_data |>
      dplyr::select("name") |>
      dplyr::arrange(.data$name)
    }
  } else {
  NULL
  }
}

# Calculates effective analysis period from actual surveillance end dates
get_effective_analysis_period <- function(x) {
  surveillance_end_dates <- x$events |>
    dplyr::filter(.data$event_type_key == "end") |>
    dplyr::pull(.data$occurredAt)

  if (length(surveillance_end_dates) > 0) {
    return(
      list(
        from = min(surveillance_end_dates, na.rm = TRUE),
        to = max(surveillance_end_dates, na.rm = TRUE)))
  }

  return(NULL)
}

# ---- Versions of the rate definitions ------------------------------------

# The version of the definitions of the rates of each table a calculated
# dataset carries, by the table's slot. A change to what a table counts, over
# what, on what scale, with what interval and sparse-data flag, or which
# departments enter its quartiles raises its version and no other, so that
# get_benchmark_data() joins the table only with one computed under the same
# definitions. The two versions of a table whose rows are infectious agents
# share its definitions.
rate_definition_versions <- c(
  n_departments = 1L,
  n_surgical_departments = 1L,
  n_patients = 1L,
  n_patients_without_birth_weight = 1L,
  n_enrollments = 1L,
  n_patient_days = 1L,
  n_surgical_patients = 1L,
  n_surgical_procedures = 1L,
  n_patients_with_severe_infection = 1L,
  birth_weight_figure = 3L,
  gestational_age_figure = 3L,
  usage_density_rate_table = 1L,
  patients_exposed_table = 1L,
  antibiotic_utilization_table = 1L,
  surgery_rate_table = 1L,
  ssi_rate_table = 2L,
  incidence_density_rate_table = 1L,
  dev_ass_incidence_density_rate_table = 1L,
  n_infections = 1L,
  infectious_agent_detection_rate_per_agent_table = 1L,
  infectious_agent_detection_rate_per_agent_ontology_table = 1L,
  abr_infection_rate_table = 1L,
  abr_infection_rate_ontology_table = 1L,
  infectious_agent_resistance_rate_table = 1L,
  infectious_agent_resistance_rate_ontology_table = 1L,
  secondary_bsi_rate_table = 1L,
  infectious_agent_detection_rate_per_inf_type_table = 1L,
  resistance_test_rate_table = 1L)

# The columns of `metadata$rate_definitions`: the table's slot, the version of
# its rate definitions, the stamps of what it reads from the bundled
# infectious-agent list, each digest named after the digest of the
# provenance (`internal_infectious_agent_ontology`) it carries, and the
# digests of what the two antibiotic tables read from the dataset's own
# metadata.
rate_definition_columns <- c(
  "table", "version", "common_commensal_digest", "concept_mapping_digest",
  "groups_tree_digest", "ontology_tree_digest", "layout",
  "applicability_digest", "aware_category_digest", "atc5_group_digest")

# The version the procedure placement and the surgical counts carry into the
# keys of the caches they fill. A cached result computed under another
# version is a different number, and a cache restored with its dataset must
# not answer for the current definitions after a version of those counts
# rises; the tag retires the entries of the old version with it. Each of the
# four surgical definitions that read the placement leaves its own version in
# the tag, so the entries retire whichever of them rises alone.
.surgical_definitions_version <- function() {
  paste(unname(rate_definition_versions[
    c("n_surgical_departments", "n_surgical_patients",
      "n_surgical_procedures", "surgery_rate_table")]), collapse = ".")
}

# The slots of the tables whose rows are infectious agents, both versions of
# each.
.infectious_agent_table_slots <- function()
  unname(c(infectious_agent_detection_table_names,
           abr_infection_rate_table_names,
           infectious_agent_resistance_rate_table_names))

# What each table reads from the bundled infectious-agent list, by the stamps
# that cover it, for the tables that read it:
#   1. the common-commensal flags, on which the rate definitions of the
#      incidence densities split the kinds of sepsis
#      (`common_commensal_digest`);
#   2. the concept each Id names, by which the tables whose rows are
#      infectious agents and the completeness of antimicrobial susceptibility
#      testing count an infectious agent once per infection
#      (`concept_mapping_digest`);
#   3. the tree of the version a table whose rows are infectious agents is
#      laid out over (`groups_tree_digest` or `ontology_tree_digest`), and the
#      `layout` of its rows;
#   4. to which infectious agents each resistance category applies
#      (`applicability_digest`), which the tables of the resistance categories
#      read.
# A table carries the digests of what it reads and no other, so that a
# release of the list that changes only what it does not read leaves it
# comparable.
.infectious_agent_list_reads <- function() {
  tree <- function(rows)
    c("concept_mapping_digest", paste0(rows, "_tree_digest"), "layout")
  applicability <- "applicability_digest"
  reads <- list(incidence_density_rate_table = "common_commensal_digest")
  for (rows in names(infectious_agent_detection_table_names)) {
    reads[[infectious_agent_detection_table_names[[rows]]]] <- tree(rows)
    for (slot in c(abr_infection_rate_table_names[[rows]],
                   infectious_agent_resistance_rate_table_names[[rows]]))
      reads[[slot]] <- c(tree(rows), applicability)
  }
  reads$resistance_test_rate_table <- c("concept_mapping_digest",
                                        applicability)
  reads
}

# The digests by which the exposure rates and the antibiotic use compare the
# substance assignments of two datasets' metadata: of the AWaRe category the
# metadata gives every substance of the antimicrobial substances option set,
# and of the ATC group it gives them. A substance without a category, or
# without a group, stands in its own text, so metadata that classifies what
# the other leaves unclassified differs as much as metadata that moves a
# substance from one category to another. Each digest is taken over the
# canonical text `infectious_agent_digest_text()` writes, as the digests of
# the bundled infectious-agent list are.
.antimicrobial_digests <- function(substances) {
  # Metadata whose option set stands in no group of one set leaves that
  # group column out of the wide table entirely; the substances then carry
  # no group just as a column of nothing but missing values would say.
  assignment <- function(column) {
    group <- if (column %in% names(substances))
      as.character(substances[[column]])
      else rep(NA_character_, nrow(substances))
    tibble::tibble(code = as.character(substances$code), group = group)
  }
  digest <- function(column)
    unname(tools::sha256sum(bytes = charToRaw(infectious_agent_digest_text(
      list(assignment = assignment(column))))))
  list(aware = digest("WHO_AWARE"), atc5 = digest("ATC5"))
}

# The stamps of the tables of a calculated dataset, its
# `metadata$rate_definitions`: one row per table, with the columns
# `rate_definition_columns` name, each digest taken from `provenance`, the
# provenance of the bundled infectious-agent list, and each stamp of the list
# `NA` for a table that does not read what it covers. The two digests of the
# substance metadata are taken from `substances`, that dataset's
# `metadata$antimicrobialSubstances`, and `NA` — as for a simulated release
# that brings no substance metadata — for want of assignments to digest.
# `carried`, the slots of the tables a calculated result holds, keeps one row
# per table the result carries and nothing else: a table carried by one
# calculation function alone is stamped only there, so the other side never
# answers its comparison from a row for a table it lacks.
.rate_definitions <- function(provenance = internal_infectious_agent_ontology,
                              substances = NULL, carried = NULL) {
  tables <- names(rate_definition_versions)
  if (!is.null(carried))
    tables <- tables[tables %in% carried]
  version <- unname(rate_definition_versions[tables])
  reads <- .infectious_agent_list_reads()
  read <- function(stamp)
    tables %in% names(reads)[vapply(reads, \(r) stamp %in% r, logical(1))]
  digest <- function(stamp)
    dplyr::if_else(read(stamp), provenance[[stamp]], NA_character_)
  antimicrobials <- if (is.null(substances))
    list(aware = NA_character_, atc5 = NA_character_)
    else .antimicrobial_digests(substances)
  tibble::tibble(
    table = tables,
    version = version,
    common_commensal_digest = digest("common_commensal_digest"),
    concept_mapping_digest = digest("concept_mapping_digest"),
    groups_tree_digest = digest("groups_tree_digest"),
    ontology_tree_digest = digest("ontology_tree_digest"),
    layout = dplyr::if_else(
      read("layout"), infectious_agent_table_layout, NA_integer_),
    applicability_digest = digest("applicability_digest"),
    aware_category_digest = dplyr::if_else(
      tables %in% c("usage_density_rate_table",
                    "antibiotic_utilization_table"),
      antimicrobials$aware, NA_character_),
    atc5_group_digest = dplyr::if_else(
      tables == "antibiotic_utilization_table",
      antimicrobials$atc5, NA_character_))
}

# The slot names that are not tables of a calculated dataset: its metadata,
# the import's summaries, the index of the cells it withholds, and the frame of
# every pooled table's contributors, which carries no rate definitions of its
# own (§13.1.6). The stamping keeps these off.
.calc_non_table_slots <- c("metadata", "validationSummary",
                           "reconciliationSummary", "withheld",
                           "table_contributors")

# The tables a calculated dataset carries: its stored table slots, every slot
# except the names in `.calc_non_table_slots` and except those it stores as
# `NULL` (§13.11.2 leaves a class or range report's unprinted tables absent, and
# an absent table is stamped nowhere). The stamping stamps exactly these tables.
.carried_tables <- function(result)
  setdiff(names(result)[!vapply(result, is.null, logical(1))],
          .calc_non_table_slots)

# The release of the bundled infectious-agent list a calculated dataset was
# built from, and the layout of its tables whose rows are infectious agents,
# its `metadata$infectious_agent_tables`. The digests of what each table reads
# from the list are its stamps in `metadata$rate_definitions`.
.infectious_agent_tables <- function() {
  provenance <- internal_infectious_agent_ontology
  list(
    version = provenance$version,
    commit = provenance$commit,
    layout = infectious_agent_table_layout)
}

# The version of neoipcr that calculates a dataset.
.neoipcr_version <- function()
  as.character(getNamespaceVersion("neoipcr"))

# Warn once where the findings of `x` hold codes the bundled
# infectious-agent list lacks, which the infectious-agent tables count in
# their Totals only. The stored attribution's carried findings name codes
# the tables count the same way (`.counted_infectious_agent_findings()`), so
# this reads them too; a carried code the list lacks warns like an in-period
# one.
.warn_unknown_infectious_agent_codes <- function(x) {
  carry <- .ssi_carried_findings(x)
  codes <- as.integer(c(
    x$infectiousAgentFindings$pathogen_key,
    if (!is.null(carry) && nrow(carry)) carry$pathogen_key))
  codes <- sort(unique(codes[
    !is.na(codes) &
      !codes %in% internal_infectious_agent_classification$input_id]))
  if (length(codes) == 0L)
    return(invisible(x))
  rlang::warn(
    c(sprintf(ngettext(length(codes),
                       "The findings hold %d code that is not in the NeoIPC infectious-agent list.",
                       "The findings hold %d codes that are not in the NeoIPC infectious-agent list."),
              length(codes)),
      "x" = gettextf("Not in the list: %s.", paste(codes, collapse = ", ")),
      "i" = gettext("The infectious-agent tables count such a code in their Totals only, and no resistance category applies to it.")),
    class = "neoipcr_unknown_infectious_agent_code",
    codes = codes)
  invisible(x)
}

# The stamps a calculated dataset carries of its tables, or `NULL` where it
# carries none: it has no `metadata$rate_definitions` data frame, or one
# without the columns `table` and `version`.
#
# NEOIPC-PERMANENT(dataset-format): never treat a dataset without the stamps
# as comparable, nor refuse it, nor count a dataset as without them for
# lacking a stamp column that a later release added. A calculated dataset
# serialized before the stamps existed has no `metadata$rate_definitions`,
# one serialized before a release added a stamp column lacks that column, and
# a file on disk outlives the code that wrote it, so no condition retires
# this. `NULL` makes every table of a dataset without stamps count as computed
# under other definitions, which get_benchmark_data() does not join, where
# without it the benchmark would abort on the missing stamps or join rates of
# two definitions. A stamp column a dataset lacks reads as `NA`
# (`.rate_definition_stamp()`), so that only the tables whose stamp in the
# other dataset has a value there are not joined, where counting the dataset
# as without stamps would leave every table of it unjoined, those whose
# definitions the release left as they were among them.
.rate_definition_stamps <- function(ds) {
  stamps <- ds$metadata$rate_definitions
  if (!is.data.frame(stamps) ||
      !all(c("table", "version") %in% names(stamps)))
    return(NULL)
  stamps
}

# The stamps of the table `slot` of the calculated dataset `ds`, as text in
# the order of `rate_definition_columns`, a column the dataset lacks as `NA`
# (NEOIPC-PERMANENT(dataset-format): see .rate_definition_stamps()), or `NULL`
# where it carries none of that table.
.rate_definition_stamp <- function(ds, slot) {
  stamps <- .rate_definition_stamps(ds)
  if (is.null(stamps))
    return(NULL)
  row <- stamps[stamps$table %in% slot, , drop = FALSE]
  if (nrow(row) != 1L)
    return(NULL)
  vapply(rate_definition_columns, function(column)
    if (column %in% names(row)) as.character(row[[column]]) else NA_character_,
    character(1))
}

# The table `slot` of the calculated dataset `ds` that get_benchmark_data()
# joins, `NULL` where it holds none.
#
# NEOIPC-PERMANENT(dataset-format): see .rate_definition_stamps(). A dataset
# calculated before the stamps holds its resistance rates per infectious
# agent in the slot `organism_resistance_rate_table`, which counts as its
# `infectious_agent_resistance_rate_table`; without it the benchmark would
# hold no resistance rates of such a dataset placed first or alone, and,
# placed later, would neither join nor list them as not comparable, so that a
# department's resistance rates would show without the reference's columns
# and without a warning.
.benchmark_table <- function(ds, slot) {
  if (slot == "infectious_agent_resistance_rate_table" &&
      is.null(ds[[slot]]) && is.null(.rate_definition_stamps(ds)))
    return(ds[["organism_resistance_rate_table"]])
  ds[[slot]]
}

# Whether the dataset `ds` holds the table `slot` that get_benchmark_data()
# joins (`.benchmark_table()`): a table of the secondary-BSI rates, the testing
# by infection type, or the completeness of antimicrobial susceptibility testing
# counts as none without rows, and a table whose rows are infectious agents
# counts as none without columns. The empty completeness table is the one
# exception: where the edition removed it whole under the SSI cascade, the
# dataset's withheld index records that removal, and the benchmark reads the
# table as carried, so its reference columns join as missing rather than the
# table vanishing from the output.
.benchmark_carries <- function(ds, slot) {
  value <- .benchmark_table(ds, slot)
  if (is.null(value))
    return(FALSE)
  if (slot %in% c("secondary_bsi_rate_table",
                  "infectious_agent_detection_rate_per_inf_type_table",
                  "resistance_test_rate_table")) {
    if (nrow(value) > 0L)
      return(TRUE)
    # An empty completeness table is a table the edition removed whole, not a
    # dataset that carries none, only where its whole removal stands in the
    # dataset's withheld index as the keyless removal the cascade writes. A
    # table of secondary-BSI rates or of testing by infection type without
    # rows, and a completeness table empty for any other reason, keep the
    # empty-means-absent rule.
    return(slot == "resistance_test_rate_table" &&
             .withheld_removal_recorded(ds$withheld, slot, character()))
  }
  if (slot %in% .infectious_agent_table_slots())
    return(ncol(value) > 0L)
  TRUE
}

# The slots get_benchmark_data() compares: every stamped table, each of which the
# function joins into an output slot. `ssi_rate_table` joins a single non-reference
# dataset's view, with or without a reference beside it; `get_benchmark_data()` drops
# it from the slots across more than one non-reference dataset, so it reaches neither
# the join nor `not_comparable` across partners.
# A table stamped later that the benchmark does not join must be excluded from
# this set, or its stamp would reach the comparison the join never makes.
.benchmark_joined_slots <- function()
  names(rate_definition_versions)

# For each table get_benchmark_data() joins, by its slot, whether each dataset
# of `x` joins it: `NA` where the dataset does not hold the table, `TRUE` for
# the first dataset that holds it and for each later one whose stamps of the
# table match that dataset's, and `FALSE` for the others.
.benchmark_comparability <- function(x, slots = .benchmark_joined_slots()) {
  purrr::map(
    rlang::set_names(slots),
    function(slot) {
      holds <- vapply(x, .benchmark_carries, logical(1), slot = slot,
                      USE.NAMES = FALSE)
      joins <- rep(NA, length(x))
      if (!any(holds))
        return(joins)
      first <- which(holds)[1]
      stamp <- .rate_definition_stamp(x[[first]], slot)
      for (i in which(holds))
        joins[i] <- i == first ||
          (!is.null(stamp) &&
             identical(stamp, .rate_definition_stamp(x[[i]], slot)))
      joins
    })
}

# The tables get_benchmark_data() does not join, by `comparable`
# (`.benchmark_comparability()`): one row per table and dataset not joined,
# with the table's slot and the dataset's name, in the order of the tables
# and then of the datasets.
.benchmark_not_comparable <- function(comparable, ds_names)
  purrr::list_rbind(c(
    list(tibble::tibble(table = character(), dataset = character())),
    unname(purrr::imap(comparable, \(joins, table)
      tibble::tibble(table = table,
                     dataset = ds_names[joins %in% FALSE])))))

# `prev`, the benchmark's table so far, with the columns of `tbl`, a later
# dataset's table, beyond `by` added and left empty.
.benchmark_empty_columns <- function(prev, tbl, by = character()) {
  added <- tbl[rep(NA_integer_, nrow(prev)), setdiff(names(tbl), by),
               drop = FALSE]
  dplyr::bind_cols(prev, added)
}

# `tbl`, the benchmark's `ssi_rate_table`, returned in the nested order the table
# is built in (§13.10.4): the overall row and its three depths first, then every
# procedure group in `.procedure_group_levels` order with its strata in
# `.ssi_stratum_levels` order and its remainder beneath the group row. A
# benchmark `full_join()` keeps the rows already in place and appends at the
# bottom those only the dataset being joined holds, detaching a stratum or
# remainder from its group, so the join's order cannot stand.
.order_ssi_rate_table <- function(tbl) {
  # The pooled row of §13.10.2 item 3 stands ahead of its earliest member in
  # §13.9.2 order, as the reference builder places it. Its members are the
  # group levels its `pooled_groups` names. Only a reference edition holds a
  # pooled row, and a benchmark join brings one `pooled_groups` column per
  # reference edition, suffixed and all-NA from an edition that pooled
  # nothing, the columns standing in argument order; the row's members are
  # read from whichever of these columns carries them. A rate column of a
  # dataset named to collide with the name stands out as numeric, the member
  # columns being character. Where two editions each pool, their pooled rows
  # share the row key and the join merges them, and the row then stands ahead
  # of the earliest member of the earlier edition's pool. The earliest member
  # is read by its §13.9.2 rank, not by the list's order.
  pg_cols <- grep("^pooled_groups", names(tbl))
  pg_cols <- pg_cols[vapply(tbl[pg_cols], is.character, logical(1))]
  first_member <- rep(NA_character_, nrow(tbl))
  if (length(pg_cols) > 0L) {
    members <- tbl[[pg_cols[[1L]]]]
    if (length(pg_cols) > 1L) {
      for (col in pg_cols[-1L]) {
        members[is.na(members)] <- tbl[[col]][is.na(members)]
      }
    }
    first_member <- vapply(members, function(members_cell) {
      if (is.na(members_cell)) return(NA_character_)
      toks <- strsplit(members_cell, ",", fixed = TRUE)[[1L]]
      toks[[which.min(match(toks, .procedure_group_levels))]]
    }, character(1))
  }
  group <- dplyr::case_when(
    tbl$row_kind == "group" ~ tbl$level,
    tbl$row_kind %in% c("stratum", "remainder") ~ tbl$parent_group,
    tbl$row_kind == "pooled" ~ first_member,
    .default = NA_character_)
  block <- dplyr::case_when(
    tbl$row_kind %in% c("overall", "depth") ~ 0L,
    .default = match(group, .procedure_group_levels))
  rank_in_block <- dplyr::case_when(
    tbl$row_kind == "overall" ~ 0L,
    tbl$row_kind == "pooled" ~ 0L,
    tbl$row_kind %in% c("depth", "group") ~ 1L,
    tbl$row_kind == "stratum" ~ 2L,
    tbl$row_kind == "remainder" ~ 3L)
  level_rank <- dplyr::case_when(
    tbl$row_kind == "depth" ~ match(tbl$level, .ssi_depth_levels),
    tbl$row_kind == "stratum" ~ match(tbl$level, .ssi_stratum_levels),
    .default = 0L)
  dplyr::arrange(tbl, block, rank_in_block, level_rank)
}

# Warn once about the tables of `not_comparable`
# (`.benchmark_not_comparable()`) of the datasets `x`.
.warn_tables_not_comparable <- function(not_comparable, x) {
  if (nrow(not_comparable) == 0L)
    return(invisible())
  ds_names <- rlang::names2(x)
  label <- function(name)
    if (name == "") gettext("the unnamed dataset") else paste0("`", name, "`")
  datasets <- unique(not_comparable$dataset)
  left_empty <- vapply(datasets, function(name)
    gettextf("Left empty for %s: %s.", label(name),
             paste0("`", not_comparable$table[not_comparable$dataset == name],
                    "`", collapse = ", ")),
    character(1), USE.NAMES = FALSE)
  unstamped <- ds_names[vapply(
    x, \(ds) is.null(.rate_definition_stamps(ds)), logical(1),
    USE.NAMES = FALSE)]
  recalculate <- vapply(unique(unstamped), function(name)
    gettextf("%s was calculated before calculated datasets carried the versions of their rate definitions; calculate it again from its raw dataset to compare it.",
             label(name)),
    character(1), USE.NAMES = FALSE)
  n <- length(unique(not_comparable$table))
  rlang::warn(
    c(sprintf(ngettext(n,
                       "%d table was calculated under other rate definitions, or from another release of the NeoIPC infectious-agent list, than in the first dataset that holds it, and is not joined.",
                       "%d tables were calculated under other rate definitions, or from another release of the NeoIPC infectious-agent list, than in the first dataset that holds them, and are not joined."),
              n),
      rlang::set_names(left_empty, rep("x", length(left_empty))),
      rlang::set_names(recalculate, rep("i", length(recalculate))),
      "i" = gettext("Each such table keeps the rows of the datasets joined into it; a figure takes no rows from a dataset for which it is left empty, and any other such table leaves that dataset's columns empty.")),
    class = "neoipcr_tables_not_comparable",
    not_comparable = not_comparable)
}

# ---- The benchmark's tables whose rows are infectious agents -------------

# The benchmark's table `tbl` whose rows are infectious agents, held in the
# slot `slot` and joined from the datasets whose columns carry `suffixes`,
# completed: its rows in the order `.benchmark_row_order()` gives them by
# `reference`, and the measures of each dataset on a row it lacks set to 0
# events over its own denominator of the row, with the interval of 0 events;
# `patient_days` holds each dataset's patient-days, a column `total` per
# suffix.
# A dataset lacks a row only where it records no infectious agent at or
# beneath the row's node (for a residual row, at its parent's node), and in a
# resistance category's block none to which the list applies the category or
# that has a result for it; whether it has the row depends on nothing else
# (`.infectious_agent_memberships()`, `.infectious_agent_block_nodes()`). So
# the dataset has none of the row's events, over the denominator its own rows
# share:
#   1. the infectious agents detected: its infections with an infectious agent
#      in the tree, in total and of each type, the denominator of every row
#      but the Total, which every row's quartile departments share too;
#   2. the infections with resistant infectious agents: all its patient-days,
#      with its departments of at least 50 patient-days entering the
#      quartiles, both of which `patient_days` gives, since each of its
#      departments enters the row at 0, none having a detection there that
#      could leave it untested, while a row it holds, a Total included, can
#      leave departments out;
#   3. the resistance rates: none, since no infection has a result for the
#      category in an infectious agent of the row's node, nor one to which
#      the category applies, so that the row has neither a rate nor a Tested
#      share, and no department enters its quartiles.
# The quartiles of a row a dataset lacks stay empty, its pooled rate being 0
# or missing. The Totals are in every dataset.
#
# A backfilled 0 stands by its side's role (§13.1.4 item 2): a reference's
# zero row over a positive denominator prints no limits and says so with
# `no_interval` and `sparse_data`, while a department's zero keeps its
# interval; a row without a denominator stores neither figure nor limits
# either way. `ref_suffixes` names, among `suffixes`, the datasets of the
# reference's side. A row a dataset lacks likewise leaves its quartiles
# unknown, which the open-bound columns state rather than bare `NA`.
#
# A column each dataset's infectious-agent table carries into the benchmark join,
# suffixed like its measures, marking every row that dataset reports. Completion
# reads it to tell a row a dataset holds but has withheld from one it does not
# report at all; the measures alone cannot, since a row withheld whole is missing
# them exactly as an absent one is. It is stripped from every merged table in
# `get_benchmark_data()` once the joins are done, so it is never a figure there.
neoipcr_row_present_column <- "neoipcr_withheld_row_present"

# A column the usage, antibiotic, surgery, and incidence tables carry into the
# benchmark join, suffixed like their measures, marking the rows whose count,
# bounds, receiving count, share, or share bounds that dataset's withheld index
# marks. Unlike the presence marker above, it marks a WITHHELD row, not a
# reported one: `fix_zero_event_ci()` and the antibiotic's and the surgery
# table's zero-event share fills skip their fills on the rows it marks alone,
# so a withheld count keeps its real upper bound while a row the dataset
# reports with a zero count — a level its builder backfilled — still gets its
# zero-event bounds. The global pass in `get_benchmark_data()` strips it once
# every join has run.
neoipcr_withheld_measure_column <- "neoipcr_withheld_measure_row"

.complete_infectious_agent_table <- function(tbl, slot, suffixes, reference,
                                             patient_days,
                                             ref_suffixes = character(),
                                             threshold = 16,
                                             contributors = list(),
                                             networks = list()) {
  tbl <- tbl[.benchmark_row_order(tbl, reference), ]
  for (suffix in suffixes) {
    col <- function(name) paste0(name, suffix)
    # By position: an unnamed dataset's suffix is empty, which no name lookup
    # finds.
    of_suffix <- function(values)
      if (!is.na(at <- match(suffix, names(values)))) values[[at]]
    reference_side <- suffix %in% ref_suffixes
    # A row the dataset reports, whether or not its measures survive a withhold;
    # `shared()` draws a lacking row's denominator from these. A withheld row is
    # held, so it keeps its rate rather than being rewritten as a zero-event one.
    held <- !is.na(tbl[[col(neoipcr_row_present_column)]])
    # A row the benchmark fills with 0 events: its node in the merged table, this
    # dataset's marker absent. A present row, its marker set, is never lacking,
    # however much of it a coordinate has withheld.
    lacking <- is.na(tbl[[col(neoipcr_row_present_column)]]) & !is.na(tbl$node_id)
    if (!any(lacking))
      next
    # The value the dataset's rows `rows` share, `default` where it has none.
    # The held rows include a row withheld whole, whose measures are missing; the
    # shared value is the first one the dataset actually reports, not that row's.
    shared <- function(name, rows = held & !is.na(tbl$node_id),
                       default = 0L) {
      values <- tbl[[col(name)]][rows]
      values <- values[!is.na(values)]
      if (length(values) > 0L) values[[1]] else default
    }
    # Who contributes to the denominator the dataset's rows share, over all
    # infection types or of the type `suffix` names.
    row_contributors <- function(suffix = "") {
      few <- tbl[[col(paste0("few_departments", suffix))]]
      list(
        n_patients = shared(paste0("n_contributing_patients", suffix),
                            default = NA_integer_),
        few_departments = any(few[held & !is.na(tbl$node_id)] %in% TRUE))
    }
    # The design effects the dataset's filled rows take from the reference, over
    # all infection types or of the type `type` names.
    network <- of_suffix(networks)
    row_effects <- function(type = "") {
      if (is.null(network))
        return(rep(NA_real_, sum(lacking)))
      take <- .network_row_effect(network, slot)
      keys <- tbl[lacking, intersect(c("abr", "node_id"), names(tbl))]
      vapply(seq_len(nrow(keys)), \(row) take(as.list(keys[row, ]),
                                              suffix = type), numeric(1))
    }
    quartile_departments <- col("quartile_departments")
    if (slot %in% infectious_agent_detection_table_names) {
      tbl <- .zero_event_measures(tbl, lacking, col, shared("total"),
                                  100, "share", reference_side,
                                  threshold = threshold,
                                  contributors = row_contributors(),
                                  effects = row_effects())
      for (type in infectious_agent_infection_types)
        tbl <- .zero_event_measures(
          tbl, lacking, \(name) col(paste0(name, "_", type)),
          shared(paste0("total_", type)), 100, "share", reference_side,
          threshold = threshold,
          contributors = row_contributors(paste0("_", type)),
          effects = row_effects(paste0("_", type)))
      if (quartile_departments %in% names(tbl))
        tbl[[quartile_departments]][lacking] <- shared("quartile_departments")
    } else if (slot %in% abr_infection_rate_table_names) {
      tbl <- .zero_event_measures(
        tbl, lacking, col, as.integer(patient_days[[col("total")]]), 1000,
        "rate", reference_side, contributors = of_suffix(contributors),
        effects = row_effects())
      if (quartile_departments %in% names(tbl)) {
        # NEOIPC-PERMANENT(dataset-format): never remove the `NULL` branch. A
        # reference dataset serialized before its patient-days counted the
        # departments that enter their quartiles has no such count, and a
        # file on disk outlives the code that wrote it; without the branch
        # the assignment below fails on such a dataset.
        departments <- patient_days[[quartile_departments]]
        tbl[[quartile_departments]][lacking] <-
          if (is.null(departments)) NA_integer_ else as.integer(departments)
      }
    } else {
      tbl <- .zero_event_measures(tbl, lacking, col, 0L, 100, "share",
                                  reference_side, threshold = threshold)
      tbl <- .zero_event_measures(
        tbl, lacking, \(name) col(paste0("tested_", name)), 0L, 100,
        "share", reference_side, threshold = threshold)
      if (quartile_departments %in% names(tbl))
        tbl[[quartile_departments]][lacking] <- 0L
    }
    # The quartiles of the lacking rows stay unknown: open bounds, no
    # zero-note, and no department counts.
    if (col("q1") %in% names(tbl)) {
      open <- intersect(
        col(paste0("q", rep(1:3, each = 2L), "_ci_",
                   rep(c("lower", "upper"), 3L), "_open")),
        names(tbl))
      limits <- intersect(
        col(paste0("q", rep(1:3, each = 2L), "_ci_",
                   rep(c("lower", "upper"), 3L))),
        names(tbl))
      for (name in open)
        tbl[[name]][lacking] <- TRUE
      for (name in limits)
        tbl[[name]][lacking] <- NA_real_
      for (name in intersect(col(c("q1", "q2", "q3")), names(tbl)))
        tbl[[name]][lacking] <- NA_real_
      if (col("q1_zero_note") %in% names(tbl))
        tbl[[col("q1_zero_note")]][lacking] <- FALSE
      for (name in intersect(
                 col(c("zero_departments", "entering_departments")),
                 names(tbl)))
        tbl[[name]][lacking] <- NA_integer_
    }
  }
  # The presence marker is left on the table for the caller to strip once from
  # every merged table: it rides a dataset left empty for this table, and a legacy
  # table without `node_id` never reaches here, so a strip inside completion alone
  # would leave it in both.
  tbl
}

# `tbl` with the measures named by `name` (a function of the measure: `n`,
# `total`, `pooled`, `ci_lower`, or `ci_upper`) set, on the rows `rows`, to 0
# events over `denominator` on the scale `scale`, with the interval of 0
# events in the row's own `family`, and no rate without a denominator: the
# exact Clopper-Pearson bounds for a share and the exact gamma ones for a
# rate over the effective denominator, `denominator` divided by the design
# effect the row takes, as the wired table gives its own 0 in the row (§13.1.3).
# `effects` gives that of a department's side per row of `rows`, a reference's
# or `NA` for the 1 a 0 takes without one. Where `reference` marks the side of a
# reference, the zero row
# instead stores no limits at all and flags itself with `no_interval` and
# `sparse_data`, as §13.1.4 item 2 gives a reference's pooled 0;
# `effective_value` of a share's 0 is the effective denominator, so the
# department's own side flags sparse only where that is below the threshold; a
# rate's 0 has the effective value 0 over any design
# effect. A 0 holds no degrees of freedom, so `df_low` is FALSE.
# `contributors` says who contributes to the denominator, as
# `.patient_day_contributors()` returns it, `NULL` for a denominator nobody
# holds: a department's side takes its number of patients and the few-patients
# flag on it, a reference's its `few_departments`, as their own rows over the
# denominator do.
.zero_event_measures <- function(tbl, rows, name, denominator, scale,
                                 family = c("share", "rate"),
                                 reference = FALSE, threshold = 16,
                                 contributors = NULL,
                                 effects = rep(NA_real_, sum(rows))) {
  family <- rlang::arg_match(family)
  if (!name("n") %in% names(tbl))
    return(tbl)
  keeps_interval <- !reference && isTRUE(denominator > 0)
  effective_denominator <- denominator / dplyr::coalesce(effects, 1)
  limit <- function(side)
    vapply(effective_denominator, \(d)
      if (!keeps_interval) NA_real_
      else if (family == "share") .clopper_pearson_ci(0, d, scale = scale)[[side]]
      else .gamma_rate_ci(0, d, multiplier = scale)[[side]], numeric(1))
  tbl[[name("n")]][rows] <- 0L
  tbl[[name("total")]][rows] <- denominator
  tbl[[name("pooled")]][rows] <- if (isTRUE(denominator > 0)) 0 else NA_real_
  tbl[[name("ci_lower")]][rows] <- limit("lower")
  tbl[[name("ci_upper")]][rows] <- limit("upper")
  if (name("no_interval") %in% names(tbl))
    tbl[[name("no_interval")]][rows] <- !keeps_interval
  share <- family == "share"
  # A backfilled 0 of a share stands over the denominator its rows share: the
  # engine flags a detection table's own share on its effective denominator
  # (basis `denominator`), so a 0 over a denominator at or above the threshold
  # is not sparse, and a share backfilled to match it must not disagree. A
  # rate's 0 keeps the effective value of a 0, 0 over any design effect. The
  # department side of a share takes its sparse flag from `.figure_flags()` on
  # that denominator; a reference's pooled 0 is sparse on its own (§13.1.4
  # item 2), so its flag stays set whatever the denominator.
  effective_value <- if (!isTRUE(denominator > 0)) NA_real_ else
    if (share) effective_denominator else 0
  if (name("sparse_data") %in% names(tbl))
    tbl[[name("sparse_data")]][rows] <-
      if (share && !reference)
        vapply(effective_value, \(value)
          .figure_flags(effective_value = value,
                        threshold = threshold)$sparse_data, logical(1))
      else TRUE
  if (name("df_low") %in% names(tbl))
    tbl[[name("df_low")]][rows] <- FALSE
  n_patients <- if (!isTRUE(denominator > 0)) 0L else contributors$n_patients
  if (name("few_patients") %in% names(tbl))
    tbl[[name("few_patients")]][rows] <- !reference && .few_patients(n_patients)
  if (name("n_contributing_patients") %in% names(tbl))
    tbl[[name("n_contributing_patients")]][rows] <-
      if (reference) NA_integer_ else as.integer(n_patients)
  if (name("few_departments") %in% names(tbl))
    tbl[[name("few_departments")]][rows] <- reference &&
      isTRUE(denominator > 0) && contributors$few_departments
  if (name("effective_value") %in% names(tbl))
    tbl[[name("effective_value")]][rows] <- effective_value
  tbl
}

# The order of the rows of the benchmark's table `tbl` whose rows are
# infectious agents, by `reference`, the rows (`node_id`, within `abr` where
# the table has resistance categories) of the dataset whose order it takes:
# the categories in their order, and within each, its Total, then the summary
# block of the reporting groups, then the tree, each row after its parent.
#   1. A summary row is one whose `node_id` names, before its `|`, an
#      attribute of the bundled classification, whatever its value
#      (`.is_summary_row()`). Every block's summary rows are laid out
#      attribute by attribute in the order of `reference`, read from its
#      summary rows of every block (`.benchmark_reference_summary()`,
#      `.benchmark_summary_order()`): the attributes, and the values that
#      `reference` or the bundled classification holds, in one order for
#      every block, and the values that neither holds in their order in
#      `tbl`, which can differ between blocks.
#   2. Siblings keep the order of `reference`, any other row `reference`
#      lacks following its siblings, in its order in `tbl`, which is the
#      order in which the datasets were joined.
#   3. A residual row stays last among its node's children.
# Each dataset lays out its summary rows in its own bundle's order of the
# attributes and their values. No digest covers that order, so a reference
# calculated under another release of the list can hold them in another
# order than this bundle's and still be joined. A dataset calculated under a
# release that adds or renames a value can hold a value this bundle lacks;
# the digest of the tree over the reporting groups covers the values' keys,
# so such a dataset is joined only with datasets calculated under that
# release, or benchmarked alone. So `reference` orders the attributes and
# values it holds in any block of the table, each block showing its
# release's order of those the block holds, and this bundle's order places
# the others and decides place by place what the blocks leave open
# (`.benchmark_reference_summary()`). A summary row of an attribute this
# bundle lacks, which only a dataset calculated by a version of neoipcr whose
# bundle has that attribute can hold, is not recognized as one and is placed
# as a top-level row of the tree.
.benchmark_row_order <- function(tbl, reference) {
  blocks <- "abr" %in% names(tbl)
  key <- function(d)
    if (blocks) paste(d$abr, d$node_id, sep = "\u001f") else d$node_id
  block <- if (blocks)
    match(as.character(tbl$abr), infectious_agent_resistance_categories)
  else
    rep(1L, nrow(tbl))
  summary <- .is_summary_row(tbl$node_id)
  position <- match(key(tbl), key(reference))
  # A summary row's position is its rank in its block's summary rows, which
  # their section keeps apart from the other rows' positions.
  reference_order <- .benchmark_reference_summary(reference)
  for (b in unique(block[summary])) {
    rows <- which(summary & block == b)
    position[rows] <- .benchmark_summary_order(tbl$node_id[rows],
                                               reference_order)
  }
  unplaced <- is.na(position)
  position[unplaced] <- nrow(reference) + seq_len(sum(unplaced))
  section <- dplyr::case_when(
    is.na(tbl$node_id) ~ 1L,
    summary ~ 2L,
    .default = 3L)
  residual <- endsWith(dplyr::coalesce(tbl$node_id, ""),
                       infectious_agent_residual_suffix)

  sorted <- order(block, section, residual, position)
  self <- paste(block, tbl$node_id, sep = "\u001f")[sorted]
  parent <- paste(block, tbl$parent_id, sep = "\u001f")[sorted]
  top <- is.na(tbl$parent_id[sorted]) | !parent %in% self
  children <- split(
    which(!top), factor(parent[!top], levels = unique(parent[!top])))
  visited <- integer()
  visit <- function(i) {
    visited <<- c(visited, i)
    for (child in children[[self[i]]])
      visit(child)
  }
  for (i in which(top))
    visit(i)
  sorted[visited]
}

# Whether each `node_id` is that of a summary row: one that names, before
# its `|`, an attribute of the bundled classification, whatever its value.
# The attributes are neoipcr's column names, `gram_reaction` and
# `oxygen_requirement`, which no group's key, lower-case words joined by
# hyphens, can be.
.is_summary_row <- function(node_id)
  .summary_row_attribute(node_id) %in%
    internal_infectious_agent_attribute_values$attribute

# The attribute a summary row's `node_id`, `<attribute>|<value>`, names.
.summary_row_attribute <- function(node_id)
  sub("\\|.*$", "", node_id)

# The order of the attributes and their values that `reference`, the rows
# (`node_id`, within `abr` where the table has resistance categories) of the
# dataset whose order the benchmark's table takes, gives its summary rows:
# their `node_id`s, each once, attribute by attribute. Each block of
# `reference` holds its summary rows in the order of the release of the list
# it was calculated from, so this order keeps the order of every block: an
# attribute, or a value of one, comes after those a block places before it.
# Where the blocks leave the order open, as for two attributes, or two values,
# that the blocks order neither directly nor through others, the bundled
# classification decides it place by place as far as the blocks allow, a
# value it lacks after those it holds, and such values in their order in
# `reference` (`.merge_chains()`).
.benchmark_reference_summary <- function(reference) {
  values <- internal_infectious_agent_attribute_values
  attributes <- unique(values$attribute)
  bundled <- paste0(values$attribute, "|", values$key)
  summary <- .is_summary_row(reference$node_id)
  block <- if ("abr" %in% names(reference))
    as.character(reference$abr)
  else
    rep("", nrow(reference))
  chains <- unname(split(
    reference$node_id[summary],
    factor(block[summary], levels = unique(block[summary]))))
  ordered <- .merge_chains(
    lapply(chains, \(chain) unique(.summary_row_attribute(chain))),
    \(a) match(a, attributes))
  as.character(unlist(lapply(ordered, \(a)
    .merge_chains(
      lapply(chains, \(chain) chain[.summary_row_attribute(chain) == a]),
      \(node_id) match(node_id, bundled)))))
}

# The elements of the character vectors `chains`, each once, in an order that
# keeps the order of every chain: each in turn, of the elements no chain
# places after one not yet placed, the first by `fallback`, a function giving
# the elements their ranks in another order, `NA` last, ties by their first
# appearance in `chains`. Chains that contradict one another, which no single
# order lays out, leave no element free at some turn; the first unplaced one
# by `fallback` then comes next, so that every element is placed.
.merge_chains <- function(chains, fallback) {
  elements <- as.character(unique(unlist(chains, use.names = FALSE)))
  priority <- order(order(fallback(elements), seq_along(elements)))
  before <- lapply(elements, \(element) unlist(lapply(chains, \(chain)
    chain[seq_len(max(0L, match(element, chain, nomatch = 0L) - 1L))])))
  placed <- logical(length(elements))
  merged <- integer()
  while (!all(placed)) {
    free <- !placed &
      vapply(before, \(b) all(b %in% elements[placed]), logical(1))
    candidates <- which(if (any(free)) free else !placed)
    next_element <- candidates[which.min(priority[candidates])]
    placed[next_element] <- TRUE
    merged <- c(merged, next_element)
  }
  elements[merged]
}

# The ranks of the summary rows of one block of the benchmark's table, given
# their `node_id`s, in their order in the table, and `reference_order`, the
# order of the attributes and their values that the reference gives
# (`.benchmark_reference_summary()`): the rows are laid out attribute by
# attribute, the attributes, and the values that the reference or the
# classification holds, in one order for every block, and the values that
# neither holds in their order in the table, which can differ between
# blocks.
#   1. The attributes are in the reference's order; an attribute of which the
#      reference holds no row in any block comes directly after the
#      reference's attribute that the reference places last among those the
#      classification orders before it, or first.
#   2. Within an attribute, the values the reference holds in any block are
#      in its order, whether or not the classification holds them, and so in
#      a block where the reference lacks some of their rows.
#   3. A value the reference holds in no block comes directly after the
#      reference's value of its attribute that the reference places last
#      among those the classification orders before its own, or, where there
#      is none, directly before the reference's first value of its
#      attribute; a value the classification lacks comes last in its
#      attribute's run.
#   4. Rows that share a place are in the classification's order, those
#      whose value it lacks in their order in the table, which is the order
#      in which the datasets were joined, and so are attributes that share
#      one, so that each attribute's run stays contiguous, the rows of the
#      earlier run's attribute first where two runs meet between two of the
#      reference's values.
.benchmark_summary_order <- function(node_id, reference_order) {
  values <- internal_infectious_agent_attribute_values
  attributes <- unique(values$attribute)
  bundled <- paste0(values$attribute, "|", values$key)
  attribute <- .summary_row_attribute(node_id)
  value <- match(node_id, bundled)
  reference_attribute <- .summary_row_attribute(reference_order)
  theirs <- unique(reference_attribute)

  # Each attribute's place: the reference's attributes at 1, 2, and so on, in
  # its order, and an attribute the reference holds no row of at the place of
  # the attribute it follows, or 0, after that one.
  attribute_place <- match(attribute, theirs)
  attribute_tie <- integer(length(node_id))
  for (lacking in setdiff(attribute, theirs)) {
    rows <- attribute == lacking
    attribute_rank <- match(lacking, attributes)
    attribute_place[rows] <-
      max(c(0L, which(match(theirs, attributes) < attribute_rank)))
    attribute_tie[rows] <- attribute_rank
  }

  # Each row's place within its attribute's run: the reference's values at 1,
  # 2, and so on, in its order, a value the reference holds in no block at
  # the place of the value it follows, or 0, after that one, and a value the
  # classification lacks after the reference's last.
  row_place <- integer(length(node_id))
  row_tie <- integer(length(node_id))
  for (a in unique(attribute)) {
    rows <- which(attribute == a)
    held <- reference_order[reference_attribute == a]
    row_place[rows] <- match(node_id[rows], held)
    for (i in rows[is.na(row_place[rows])]) {
      if (is.na(value[i])) {
        row_place[i] <- length(held) + 1L
        row_tie[i] <- i
      } else {
        row_place[i] <- max(c(0L, which(match(held, bundled) < value[i])))
        row_tie[i] <- value[i]
      }
    }
  }
  order(order(attribute_place, attribute_tie, row_place, row_tie))
}

# ---- The withheld-figure representation --------------------------------------

# A withheld cell of a calculated dataset is named by its coordinate, never by
# its value, and a withheld coordinate carries no value: `withhold_cells()`
# blanks the cell's figures as it records the coordinate, so a serialized
# dataset cannot carry what its report withholds. The index is one row per key
# column of each withheld cell, and its columns hold only coordinates:
#   1. `cell` identifies the withheld cell; every row of one cell shares it;
#   2. `table` is the slot of the dataset the cell belongs to;
#   3. `part` is the measure or figure part withheld, empty for a whole row, or
#      for a whole figure or table when `keys` is empty as well;
#   4. `key_column` and `key_value` name the row the cell sits on, one column
#      and its value per row. A cell with no row key is one row carrying an
#      `NA` `key_column`; a key whose value is missing — an unrecorded
#      category, say — keeps its `key_column` and carries an `NA` `key_value`,
#      so a cell keyed on a missing value is named apart from one that has no
#      key at all.
# A mark covers what its coordinate names: a whole-table mark answers every
# query for that table; a whole-row mark (empty `part`) answers every part of its
# row, and a keyless one every row of that part; and a part mark answers that part
# in each row its keys match. A mark on a subset of the key columns thus answers
# a fuller key of any row it matched.
# Two whole-row takes are told apart by `part`. The empty one leaves the row in
# its table, blanked. The token of `.withheld_removed_row_part` records a row
# taken out of the table entirely — which only the SSI cascade (§13.10.4) does —
# and reaches every query under its keys like the empty one, since the row's
# figures are gone with the row.
# `withheld_is_withheld()` applies that coverage, so no reader hears "not
# withheld" about a figure inside a withheld row. A cell the dataset withholds
# and a cell it lacks are told apart only by whether the index holds the
# coordinate. The check that no marked coordinate still covers a value runs
# wherever a calculated dataset is checked and serialized.

# The empty index of a dataset's withheld cells.
#' @returns A 0-row tibble carrying the coordinate columns.
#' @noRd
withheld_index <- function() {
  tibble::tibble(
    cell = integer(),
    table = character(),
    part = character(),
    key_column = character(),
    key_value = character()
  )
}

# `index`, the withheld index of a dataset, with one cell added at the
# coordinate `table`, `part`, and the named character `keys`: one row per key
# column, or one row carrying no key where `keys` is empty.
#' @param index A withheld index, or `NULL` to begin from an empty one.
#' @param table A single non-missing string naming the slot.
#' @param part A single non-missing string naming the measure or figure part
#'   withheld, `""` for the whole row under `keys`.
#' @param keys A character vector naming every element with its key column, or
#'   empty for a cell with no row key. A key's value may be `NA`. A factor is
#'   taken by its label; any other type is a user error, since its coercion
#'   would store a code or an exponent form where the row shows a name.
#' @returns `index` with one more cell recorded.
#' @noRd
withheld_mark <- function(index = withheld_index(), table, part = "",
                          keys = character()) {
  if (is.null(index))
    index <- withheld_index()
  table <- .withheld_scalar(table, "table")
  part <- .withheld_scalar(part, "part")
  keys <- .withheld_keys(keys)
  key_column <- names(keys)
  n <- length(key_column)
  cell <- if (nrow(index) == 0L) 1L else max(index$cell) + 1L
  dplyr::bind_rows(index, tibble::tibble(
    cell = rep(cell, max(n, 1L)),
    table = rep(table, max(n, 1L)),
    part = rep(part, max(n, 1L)),
    key_column = if (n == 0L) NA_character_ else key_column,
    key_value = if (n == 0L) NA_character_ else unname(keys)
  ))
}

# Whether `index` holds a withheld coordinate covering `table`, `part`, and the
# named character `keys`. A mark answers the query when it names no part the query
# does not (an empty part answers every part of its row) and constrains no key the
# query leaves open: its key pairs are a subset of the query's. So a whole-row or
# whole-table mark answers every query under it, a part mark answers its part in
# every row it matched, a keyless mark answers every row, and a mark on a subset of
# the keys answers a fuller key of any row it matched — whatever the order of the
# key columns. A query for a slot or part the index holds no coordinate for
# matches nothing.
#' @param index A withheld index, or `NULL`.
#' @param table A single string naming the slot.
#' @param part A single string naming the part withheld, `""` for the whole row
#'   under `keys`.
#' @param keys As for `withheld_mark()`.
#' @param ignore_keyless_removals Whether the table's keyless removed-row
#'   record answers nothing on its own: the caller who holds the table asks
#'   whether anything besides the cascade's removal covers the query.
#' @returns `TRUE` where a withheld coordinate covers the query, `FALSE`
#'   otherwise.
#' @noRd
withheld_is_withheld <- function(index, table, part = "",
                                 keys = character(),
                                 ignore_keyless_removals = FALSE) {
  # An index without rows marks nothing, an empty list from JSON among them.
  if (NROW(index) == 0L)
    return(FALSE)
  if (length(table) != 1L || length(part) != 1L || is.na(table) || is.na(part))
    return(FALSE)
  keys <- .withheld_keys(keys)
  wanted <- .withheld_signature(names(keys), unname(keys))
  rows <- !is.na(index$table) & index$table == table
  for (cell in unique(index$cell[rows])) {
    held <- index$cell == cell
    mark_part <- index$part[held][1]
    # A restored index row with a missing part or table names no coordinate
    # and answers no query.
    if (is.na(mark_part))
      next
    # The mark reaches the queried row when it constrains no key the query
    # leaves open: its key pairs are a subset of the query's. A mark on a
    # whole column (empty keys) reaches every row, and one on a subset of the
    # keys reaches each row it blanked; a query naming no key is answered only
    # by a mark that names none either.
    mark_keys <- .withheld_signature(index$key_column[held],
                                     index$key_value[held])
    # A whole-row mark reaches every part of its row; a part mark reaches only
    # its own part. A removed-row mark reaches every part like a whole-row
    # mark, because the row's figures are gone with the row. The one it must
    # not answer alone is a query that would blank the rows standing under a
    # keyless removal: that record names no row and says nothing of the
    # standing ones, so `ignore_keyless_removals` lets a caller with the table
    # in hand ask whether anything else covers the query.
    if (ignore_keyless_removals &&
        identical(mark_part, .withheld_removed_row_part) &&
        length(mark_keys) == 0L)
      next
    if (identical(mark_part, "") ||
        identical(mark_part, .withheld_removed_row_part) ||
        mark_part == part) {
      if (all(mark_keys %in% wanted))
        return(TRUE)
    }
  }
  FALSE
}

# `value` as a single non-missing string, or a user error: a coordinate names
# one concrete slot and part, and a caller who passes a missing or vector one
# gave the argument wrong.
#' @noRd
.withheld_scalar <- function(value, what) {
  if (length(value) != 1L || is.na(value))
    rlang::abort(
      if (length(value) == 0L)
        gettextf("A withheld coordinate's `%s` must be one string, not nothing.", what)
      else
        gettextf("A withheld coordinate's `%s` must be one string, not a vector.", what),
      class = "neoipcr_withheld_coordinate")
  as.character(value)
}

# The key columns of `keys`, a user error where a non-empty `keys` leaves any
# element unnamed: an unnamed value cannot name the row it identifies, so it
# must not be mistaken for the empty coordinate that stands for no key.
#' @noRd
.withheld_key_names <- function(keys) {
  if (length(keys) == 0L)
    return(character())
  key_names <- names(keys)
  if (is.null(key_names) || anyNA(key_names) || any(key_names == ""))
    rlang::abort(
      gettext("Every `keys` element must name its key column, or `keys` must be empty."),
      class = "neoipcr_withheld_keys")
  if (anyDuplicated(key_names))
    rlang::abort(
      gettext("Each key column may be named once in `keys`."),
      class = "neoipcr_withheld_keys_duplicate")
  as.character(key_names)
}

# `keys`, a named vector of key values, as a named character vector: a factor
# by its label, which is what the row shows; any other non-character type is a
# user error, since its coercion would store an integer code or an exponent
# form where the row shows a name. An unnamed element is the same user error as
# in `withheld_mark()`.
#' @noRd
.withheld_keys <- function(keys) {
  if (length(keys) == 0L)
    return(keys)
  .withheld_key_names(keys)
  if (is.factor(keys))
    return(stats::setNames(as.character(unname(keys)), names(keys)))
  # `c(inf_type = NA)` arrives logical: every value missing is a key with a
  # missing value, a real coordinate, and becomes the NA of the character
  # index column.
  if (is.logical(keys) && all(is.na(keys)))
    return(stats::setNames(
      rep(NA_character_, length(keys)), names(keys)))
  if (!is.character(keys))
    rlang::abort(
      gettextf("A withheld key value must be character, not %s.",
               obj_type_friendly(keys)),
      class = "neoipcr_withheld_keys")
  keys
}

# The signature of a coordinate's key columns and values: its key pairs, sorted,
# so two coordinates name one cell when their key sets agree in any order. A
# coordinate with no key has the empty signature. Each pair is self-delimiting:
# the lengths of the column and the value come before them, so a value may hold
# any character — a carriage return or the string "NA" among them — and one
# coordinate can never encode the string another does. A missing value is a real
# coordinate, not the absence of a key, so it carries the length `-1`, which no
# value has, rather than a sentinel a value could also be. The signature's order
# is collation-dependent, so it is a comparison value within one process only.
.withheld_signature <- function(key_column, key_value) {
  keep <- !is.na(key_column)
  kc <- key_column[keep]
  if (length(kc) == 0L)
    return(character())
  kv <- key_value[keep]
  n <- ifelse(is.na(kv), -1L, nchar(kv))
  sort(sprintf("%d:%d:%s:%s", nchar(kc), n, kc, ifelse(is.na(kv), "", kv)))
}

# The columns a withheld row keeps because they place or name the row: its
# identity columns and its layout columns, none of which a `part` withholds.
.withheld_row_layout_columns <- c(
  "abr", "level", "rank", "node_id", "parent_id", "group",
  "row_id", "aware", "atc5_group", "row_type", "display_name")

# The `part` of a whole-row mark whose row is taken out of its table and
# recorded withheld by the SSI cascade (§13.10.4), told apart from the empty
# whole-row part of a row that stands blanked. It is no column of any table,
# which `withhold_cells()` requires of every part of a table, so no caller can
# place such a mark; only the cascade mints it. A dataset slot of this name is
# refused as an unknown slot by the same check, so the token cannot collide
# with a slot either.
.withheld_removed_row_part <- "row_removed"

# The tables the SSI cascade empties whole when its take runs, each recorded as
# a keyless removal under no keys. The cascade marks these tables, and
# `.assert_withheld_cells_blank()` reads their keyless removals as admitting no
# row: one set names the family on both sides, so the marks and the check
# cannot drift apart.
.withheld_whole_removed_slots <- c("infectious_agent_resistance_rate_table",
                                   "infectious_agent_resistance_rate_ontology_table",
                                   "abr_infection_rate_table",
                                   "abr_infection_rate_ontology_table",
                                   "resistance_test_rate_table")

# Whether a mark's `part` is a whole-row one, covering every measure of its
# row: the empty part of a row left standing blanked, or `.withheld_removed_row_part`
# of a row taken out. A benchmark mask, its check, and the fill marker treat the
# two alike, since the row's measures are gone under either; what differs is
# whether the row itself stays, which only `.assert_withheld_cells_blank()` weighs.
.withheld_mark_is_row_wide <- function(part) {
  identical(part, "") || identical(part, .withheld_removed_row_part)
}

# Whether the withheld coordinate `keys` over the SSI rate table `ssi` marks
# its overall row, the cascade's trigger (§13.10.4): the whole table, the
# overall row by its full key, or any key that selects that row. A part mark
# of one measure and a mark of another row set the cascade off nowhere.
.withheld_ssi_trigger_hit <- function(ssi, keys) {
  if (is.null(ssi) || !is.data.frame(ssi))
    return(FALSE)
  hit <- if (length(keys) == 0L) rep(TRUE, nrow(ssi))
         else .withheld_row_matches(ssi, keys)
  # An unrecorded row_kind of a damaged stored table reads NA; the cascade
  # and the refusal below run on FALSE rather than error under `if`.
  isTRUE(any(hit & as.character(ssi$row_kind) == "overall"))
}

# The tables whose earlier marks the whole-row take's order refusal guards:
# the two versions of the table of infectious agents detected and, for each
# version, the resistance-rate and antibiotic-resistance infection tables
# its detection table is paired with. The completeness table is not in the
# set: a mark of it blanks no count the take reads, and a blanking covers no
# removal, so the cascade removes that table over an earlier mark all the same.
.withheld_agent_take_slots <- function()
  c("infectious_agent_detection_rate_per_agent_table",
    "infectious_agent_detection_rate_per_agent_ontology_table",
    "infectious_agent_resistance_rate_table",
    "infectious_agent_resistance_rate_ontology_table",
    "abr_infection_rate_table",
    "abr_infection_rate_ontology_table")

# Whether `index` records any mark — row-wide, of a part, keyed or unkeyed —
# on one of the six infectious-agent tables the whole-row take reads and the
# cascade removes or blanks. `withhold_cells()` refuses the withheld overall
# SSI cell over such
# a mark: on the detection tables it blanks the counts the take reads, and on
# the other four tables it would stand on a row of a table the cascade removes
# whole; the order of the calls would
# show in the edition either way.
.withheld_mark_on_agent_tables <- function(index) {
  if (is.null(index) || !is.data.frame(index) || nrow(index) == 0L)
    return(FALSE)
  any(!is.na(index$part) & index$table %in% .withheld_agent_take_slots())
}

# Whether `index` records the whole-row mark of an overall row of the SSI
# rate table `ssi`. The take records this cell before it marks anything
# else, so such a mark means the take has run; a whole-table key reaches the
# overall row, and so does any key that hits it.
.withheld_ssi_overall_marked <- function(ssi, index) {
  if (is.null(ssi) || !is.data.frame(ssi) || is.null(index) ||
      !is.data.frame(index) || nrow(index) == 0L)
    return(FALSE)
  rows <- !is.na(index$table) & index$table == "ssi_rate_table" &
    !is.na(index$part) & index$part == ""
  for (cell in unique(index$cell[rows])) {
    held <- index$cell == cell
    sel <- held & !is.na(index$key_column)
    keys <- stats::setNames(index$key_value[sel], index$key_column[sel])
    if (.withheld_ssi_trigger_hit(ssi, keys))
      return(TRUE)
  }
  FALSE
}

# The key columns of each table slot, named rather than read off the columns'
# types. The tables whose rows are infectious agents, resistance categories, or
# antibiotics are keyed by their identity columns; a simple table by its one
# grouping column, the antibiotic table by the two that locate a row. A figure
# and a count name their rows by none, and a slot absent here has no row key.
# Naming each column rather than reading the keys off the columns' types keeps a
# logical or character measure out of the keys, so the withheld-value check never
# mistakes it for a key and exempts it from requiring it missing.
.withheld_key_columns <- list(
  n_infections = "inf_type",
  usage_density_rate_table = "factor",
  surgery_rate_table = "pro_cat",
  ssi_rate_table = c("row_kind", "level", "parent_group"),
  incidence_density_rate_table = "inf",
  infectious_agent_detection_rate_per_inf_type_table = "inf",
  dev_ass_incidence_density_rate_table = "dev",
  secondary_bsi_rate_table = "event_type_key",
  antibiotic_utilization_table = c("row_id", "atc5_group"),
  infectious_agent_detection_rate_per_agent_table = c("node_id", "group"),
  infectious_agent_detection_rate_per_agent_ontology_table = c("node_id", "group"),
  abr_infection_rate_table = c("abr", "node_id", "group"),
  abr_infection_rate_ontology_table = c("abr", "node_id", "group"),
  infectious_agent_resistance_rate_table = c("abr", "node_id", "group"),
  infectious_agent_resistance_rate_ontology_table = c("abr", "node_id", "group"),
  patients_exposed_table = c("factor", "measure"),
  resistance_test_rate_table = c("cond", "abr"),
  # The contributors' own entries: a §13.11.2 report marks a table's row to
  # withhold its number of patients and keep its number of departments.
  table_contributors = c("table", "abr", "row")
)

# How a matched row of a pooled table names its entry in the `table_contributors`
# slot, so a withheld row carries its mark across to that entry: the column whose
# value the slot keeps in `row`, the token a blank row id takes (`na_row`), and
# whether the entry carries `abr` beside `row` (`abr`). A whole-table mark needs
# none of this and reaches every entry of its table; a row mark reads its entry
# from the row's own values, since a coordinate may name only part of the table's
# key. A table the slot keeps no per-row entries for is absent here.
.contributors_row_of <- list(
  incidence_density_rate_table = list(row = "inf"),
  infectious_agent_detection_rate_per_inf_type_table = list(row = "inf"),
  usage_density_rate_table = list(row = "factor"),
  patients_exposed_table = list(row = "factor"),
  surgery_rate_table = list(row = "pro_cat"),
  ssi_rate_table = list(row = "row_id"),
  dev_ass_incidence_density_rate_table = list(row = "dev"),
  secondary_bsi_rate_table = list(row = "event_type_key"),
  resistance_test_rate_table = list(row = "cond", abr = TRUE),
  infectious_agent_detection_rate_per_agent_table =
    list(row = "node_id", na_row = "Total"),
  infectious_agent_detection_rate_per_agent_ontology_table =
    list(row = "node_id", na_row = "Total"),
  abr_infection_rate_table =
    list(row = "node_id", abr = TRUE, na_row = "Total"),
  abr_infection_rate_ontology_table =
    list(row = "node_id", abr = TRUE, na_row = "Total"),
  infectious_agent_resistance_rate_table =
    list(row = "node_id", abr = TRUE),
  infectious_agent_resistance_rate_ontology_table =
    list(row = "node_id", abr = TRUE),
  antibiotic_utilization_table = list(row = "row_id", na_row = "no_atc_group")
)

# The logical vector of the rows of `tbl` the key coordinate `keys` names: a
# row whose every key column holds the key's value, an `NA` key value matching
# an `NA` cell.
.withheld_row_matches <- function(tbl, keys) {
  hit <- rep(TRUE, nrow(tbl))
  for (column in names(keys)) {
    values <- as.character(tbl[[column]])
    key_value <- unname(keys)[[match(column, names(keys))]]
    hit <- hit & if (is.na(key_value)) is.na(values) else
      !is.na(values) & values == key_value
  }
  hit
}

# Whether a dataset slot is a list of figure parts (every element a tibble),
# as opposed to a summary count stored as a named list of scalars: the report
# dataset keeps its counts that way, the reference dataset as one-row tibbles.
.withheld_is_figure_slot <- function(slot) {
  is.list(slot) && !is.data.frame(slot) && length(slot) > 0L &&
    all(vapply(slot, is.data.frame, logical(1)))
}

# The key columns of the dataset slot `table`, named in `.withheld_key_columns`
# rather than read off the columns' types, so a logical or character measure is
# never counted as a key and exempted from the withheld-value check. The keys are
# a property of each table, not of a dataset. A figure, a count, and any slot not
# listed have none: `character()`.
.withheld_slot_keys <- function(table) {
  keys <- .withheld_key_columns[[table]]
  if (is.null(keys)) character() else keys
}

# The figure pieces with a row per grid point of a curve or per bar. Withheld,
# such a piece loses its rows: its x values would tell between which values the
# records lie, and the number of its rows in how many bins. The other pieces
# (location_parameters, scale) have one row of measures, which stands blanked.
.withheld_figure_point_pieces <- c("density", "frequency")

# The measure columns a whole-row or whole-table coordinate of the tibble `tbl`
# blanks, for the dataset slot `table`: every column that is not a key and not
# part of the row's layout, whatever its type. A key column is excluded by name
# so a logical key is never blanked; the key columns come from the same list the
# withheld-value check reads. A part coordinate blanks its one named measure,
# numeric or logical, the logical flags (the sparse, degrees-of-freedom, and
# no-interval marks) no less than the figures they qualify.
.withheld_blankable_columns <- function(tbl, part = "", table = NULL) {
  if (part != "")
    return((vapply(tbl, is.numeric, logical(1)) |
            vapply(tbl, is.logical, logical(1))) & names(tbl) == part)
  !(names(tbl) %in% .withheld_row_layout_columns |
      names(tbl) %in% .withheld_slot_keys(table))
}

# The columns a whole-row or whole-slot withheld mark of the tibble `tbl` requires
# to be missing: every column that is neither a key (`keys`) nor part of the row's
# reported layout, whatever its
# type. The build-time check selects its columns with THIS rule, not with
# `.withheld_blankable_columns()`, so it stays an independent statement of the
# invariant: the blanking blanks the same columns now, but a regression in either
# one alone leaves the other to refuse a withheld cell that still holds a value.
# It is defined apart from the blanking on purpose — the two agreeing only by
# sharing a call site is what let a withheld figure keep its first quartile and
# minimum unnoticed.
.withheld_must_be_blank_columns <- function(tbl, keys = character())
  !(names(tbl) %in% .withheld_row_layout_columns | names(tbl) %in% keys)

# Blank the `table_contributors` entries the mark at `table`, `part` and `keys`
# covers (§13.1.6): a whole-row or whole-table mark carries across to
# `table_contributors`; a part mark names one figure and withholds no whole
# row, so it carries nothing. The carry runs for every mark the blanking
# reaches, a whole-table mark over a table the dataset itself lacks included:
# the check resolves the same mark's entries through
# `.contributors_rows_marked()` and refuses the dataset while they hold their
# numbers, so a pass that let them stand would hand the benchmark a withheld
# count. A keyed mark names its entry by the table's own row and finds none
# without it: `withhold_cells()` writes no such mark over an absent table, and
# the calculation drops the entries of a table it does not store. That reader validates the slot on its
# way through, so a damaged one is refused even where the mark names no entry.
.withheld_carry_contributors_marks <- function(ds, table, part, keys) {
  marked <- .contributors_rows_marked(ds, table, part, keys)
  if (!length(marked))
    return(ds)
  contrib <- ds[["table_contributors"]]
  contrib[marked, c("n_departments", "n_patients")] <- NA
  ds[["table_contributors"]] <- contrib
  ds
}

# `ds`, a calculated dataset, with the figures of the cell at `table`, `part`,
# and the named character `keys` taken out: the coordinate must already
# stand in `ds$withheld`. A figure loses the rows of its curve and its bars and
# blanks its other parts' measures to `NA`; a table blanks the named rows'
# measures; a count blanks its value or its named element. Every path but the
# figure's then blanks the covered `table_contributors` entries through
# `.withheld_carry_contributors_marks()`.
.withheld_blank_cell <- function(ds, table, part, keys) {
  if (.withheld_covers_birth_weight_count(table, part) &&
      !is.null(ds[[.birth_weight_count_slot]]))
    ds[[.birth_weight_count_slot]] <- NA_integer_
  slot <- ds[[table]]
  if (.withheld_is_figure_slot(slot)) {
    pieces <- if (part == "") names(slot) else intersect(part, names(slot))
    for (piece_name in pieces) {
      piece <- slot[[piece_name]]
      rows <- .withheld_piece_rows(piece, keys)
      if (piece_name %in% .withheld_figure_point_pieces)
        piece <- piece[!rows, ]
      else
        piece[rows, .withheld_blankable_columns(piece, "", table)] <- NA
      slot[[piece_name]] <- piece
    }
    ds[[table]] <- slot
    return(ds)
  }
  if (is.data.frame(slot)) {
    if (identical(table, "table_contributors"))
      # The key match and the blanking below read this slot's own columns: a
      # slot that lost its `table` column answers a `logical(0)` to the match,
      # and the blanking then fails on the tibble's row subscript with a
      # `vctrs_error_subscript_size`, not a refusal. Validating the slot here
      # is what raises the classed `neoipcr_malformed_contributors_slot`
      # instead, before that subscript runs.
      .contributors_slot(slot)
    rows <- if (length(keys) == 0L) rep(TRUE, nrow(slot)) else
      .withheld_row_matches(slot, keys)
    blank <- .withheld_blankable_columns(slot, part, table)
    if (any(blank))
      slot[rows, blank] <- NA
    ds[[table]] <- slot
    return(.withheld_carry_contributors_marks(ds, table, part, keys))
  }
  # A slot the dataset lacks holds no figure to blank, and a value written here
  # would stand in it as a slot of a shape no reader of a table expects.
  if (is.null(slot))
    return(.withheld_carry_contributors_marks(ds, table, part, keys))
  # A summary count: a named list blanks the named element or all of them, a
  # scalar blanks its one value. A count has no rows, so `keys` must be empty.
  if (length(keys) != 0L)
    return(ds)
  if (is.list(slot)) {
    elements <- if (part == "") names(slot) else part
    for (element in intersect(elements, names(slot)))
      slot[[element]] <- NA_integer_
    ds[[table]] <- slot
  } else if (part == "" || identical(part, "n")) {
    ds[[table]] <- NA_integer_
  }
  .withheld_carry_contributors_marks(ds, table, part, keys)
}

# `ds`, with the rows of the two detection tables of infectious agents re-read
# in the order their standing figures give. The build ordered those rows by the
# rate over every infection type; a withheld mark that blanks a row's rate, the
# SSI cascade's first of them, leaves the row in the place that rate won, so a
# sibling's position still bounds the figure the edition withheld. The rows of
# each sibling set therefore stand again by the comparator the build used — by
# the rate as it prints now, the label where none prints — through the one
# comparator the build shares (`.infectious_agent_sibling_order()`); a table
# with no blanked rate is already in that order, and the re-read changes
# nothing. The summary block stands by the classification's order of its
# attributes, which no rate touches, and keeps its place. A dataset serialized
# before this re-read may hold a marked table still in the build's order; the
# next mark re-reads it, and a serialized edition is written by a
# `withhold_cells()` call carrying the re-read.
.withheld_reorder_agent_tables <- function(ds) {
  for (slot in c("infectious_agent_detection_rate_per_agent_table",
                 "infectious_agent_detection_rate_per_agent_ontology_table")) {
    tbl <- ds[[slot]]
    if (is.null(tbl) || !is.data.frame(tbl) || nrow(tbl) == 0L ||
        !all(c("node_id", "parent_id", "group", "rank", "pooled") %in%
             names(tbl)))
      next
    # The Total row holds its place, and so does the reporting groups' summary
    # block, which the build lays out before the tree under the keys
    # `<attribute>|<value>`; only the tree block re-reads. The ontology table
    # holds no summary block — its keys all carry a catalogue prefix — so every
    # row but the Total's is tree.
    tree_rows <- which(!is.na(tbl$node_id))
    if (slot == "infectious_agent_detection_rate_per_agent_table")
      tree_rows <- tree_rows[!tbl$node_id[tree_rows] %in%
        paste0(internal_infectious_agent_attribute_values$attribute, "|",
               internal_infectious_agent_attribute_values$key)]
    tree <- tbl[tree_rows, , drop = FALSE]
    # The preorder below walks a well-formed tree: a damaged stored table
    # whose tree rows carry a duplicated node_id loops the walk forever, and
    # rows caught in a parent cycle fall out of it. Such a table stands as
    # stored rather than reorders from a walk over an incomplete permutation.
    if (anyDuplicated(as.character(tree$node_id)) > 0L)
      next
    ordered <- .infectious_agent_tree_preorder(
      tibble::tibble(
        node_id = as.character(tree$node_id),
        parent_id = as.character(tree$parent_id),
        group = as.character(tree$group),
        residual = endsWith(as.character(tree$node_id),
                            infectious_agent_residual_suffix),
        value = tree$pooled))
    if (length(ordered) != nrow(tree))
      next
    reordered <- tbl
    reordered[tree_rows, ] <- tree[ordered, , drop = FALSE]
    ds[[slot]] <- reordered
  }
  ds
}

# `ds`, with the figures the withholding of the SSI rate table's overall cell
# carries with it (§13.10.4) marked and blanked beside that mark: the SSI rows
# of the tables of microbiological testing, secondary BSI, and infection
# counts, that last table's row over all infection types, the SSI columns and
# the columns over all infection types of the tables of the infectious agents
# detected — their measures, the quartiles with their intervals and the number
# of departments entering them, and the infectious agents counted in the Total
# only — and any row of those tables whose counts of the other infection types
# all stand recorded at 0. The all-types figures hold the SSIs themselves, and
# the other types' columns, which keep printing, give the SSIs back through
# them. Such a row of the infectious-agent tables is blank of the withheld part
# like every other, and nothing then tells it from one standing on SSI
# detections alone; it states an SSI with that infectious agent by standing at
# all, and leaves the detection table under the removed-row mark — blanked
# columns would still say the node was counted. The two resistance-rate tables,
# the two
# antibiotic-resistance infection tables, and the table of the completeness of
# antimicrobial susceptibility testing go whole on every withholding of the
# overall cell, each recorded under the removed-row mark with no keys: the
# resistant counts of the taken rows stand on the rows above them with no
# other agent they can belong to, and where no row is taken a category's
# counts state an SSI beside the agent's printed detections of the other
# infection types, exceeding what those account for. All of these would else
# leave the suppressed cell readable. Called after the mark that triggered
# it, so it only adds.
# NEOIPC-PERMANENT(dataset-format): a dataset serialized before a table or a
# column joined the edition holds no slot or column for it, and serialized
# datasets outlive every deployment. A row is marked only where the dataset
# holds one the keys name, a column only where its table holds the column, a
# row target is sought only where the table holds the columns it reads, and a
# whole table only where the dataset holds the slot. Without the skips a mark
# would name figures the dataset holds nowhere, which consumers read as
# suppression, and a row target whose key column the table lacks would collapse
# to the group alone and remove that group's whole rows;
# a coordinate the index already covers is left single, so marking the overall
# cell twice leaves one set of cascade marks. A part mark of the SSI table
# withholds one measure, not a cell, and sets the cascade off nowhere.
.withheld_ssi_cascade <- function(ds, table, part, keys) {
  if (!identical(table, "ssi_rate_table") || part != "")
    return(ds)
  if (!.withheld_ssi_trigger_hit(ds[["ssi_rate_table"]], keys))
    return(ds)
  # A row of the infectious-agent tables whose other types' counts all stand
  # recorded at 0 stands on its SSI part alone — or, once that part is blank,
  # on nothing its printout could still state: nothing then tells such a row
  # from one that stood on SSI detections alone, and printed, it would state
  # that at least one SSI grew this infectious agent, the very disclosure the
  # withheld overall cell exists to prevent. Such a row leaves the detection
  # table with its own take — no column mark does this, and blanked columns of
  # a standing row would still state that the node was tested at all. A row
  # beside a detection of another type stands: the other types' columns print,
  # and its rows state nothing of the SSI part the withheld cell hides. These
  # rows are read as the tables stand here, before this pass marks or removes
  # anything.
  # One keyless record per touched table, with the rows computed here and
  # carried to the removal separately: an index keyed by the taken rows' nodes
  # names which infectious agents the edition's SSIs alone grew, the very
  # disclosure this cascade withholds. The record stands whether or not a row
  # left, so it says nothing of the take; the check before serializing reads
  # from the standing table which rows a returned take would be
  # (`.assert_withheld_cells_blank()`).
  take_targets <- list()
  for (slot in c("infectious_agent_detection_rate_per_agent_table",
                 "infectious_agent_detection_rate_per_agent_ontology_table")) {
    agents <- ds[[slot]]
    if (is.null(agents) || !is.data.frame(agents))
      next
    if (!all(c("n_ssi", "n_bsi", "n_hap", "n_nec", "node_id", "group") %in%
             names(agents)))
      next
    zero_other_types <- !is.na(agents$n_bsi) & agents$n_bsi == 0L &
      !is.na(agents$n_hap) & agents$n_hap == 0L &
      !is.na(agents$n_nec) & agents$n_nec == 0L
    # The record is written whether or not a row leaves: the keyless removal
    # of a detection table stands on every cascade, so its presence and
    # absence cannot tell an edition whose withheld SSIs grew an infectious
    # agent no other infection grew from one whose SSIs shared agents or
    # grew none. `rows` is FALSE throughout where the take took no node, and
    # a removal of no row takes nothing out and records the coordinate.
    taken <- which(zero_other_types)
    rows <- seq_len(nrow(agents)) %in% taken
    take_targets[[length(take_targets) + 1L]] <- list(
      table = slot, part = .withheld_removed_row_part, keys = character(),
      remove = TRUE, rows = rows)
  }
  # Whenever the overall cell is withheld, the two resistance-rate tables, the
  # two antibiotic-resistance infection tables, and the table of the
  # completeness of antimicrobial susceptibility testing state nothing and
  # leave the edition whole. Where the take ran, the resistant counts of the
  # nodes it took stand on the rows above them and the standing detection rows
  # hold no other agent those counts can belong to. Where the take took no
  # node, a category's counts still stand beside the agent's printed
  # detections of the other infection types: MRSA detections more than those
  # account for state an SSI with MRSA, and every figure of the completeness
  # table counts detections of every infection type. Every row therefore
  # leaves each of the five tables, recorded as the removal of the whole table
  # under no keys — which also leaves the taken nodes unnamed in them. The
  # marks that follow are for the tables the edition keeps.
  targets <- list()
  for (slot in .withheld_whole_removed_slots)
    targets[[length(targets) + 1L]] <-
      list(table = slot, part = .withheld_removed_row_part,
           keys = character(), remove = TRUE)
  targets[[length(targets) + 1L]] <-
    list(table = "infectious_agent_detection_rate_per_inf_type_table",
         part = "", keys = c(inf = "ssi"))
  targets[[length(targets) + 1L]] <-
    list(table = "secondary_bsi_rate_table",
         part = "", keys = c(event_type_key = "ssi"))
  targets[[length(targets) + 1L]] <-
    list(table = "n_infections", part = "", keys = c(inf_type = "ssi"))
  targets[[length(targets) + 1L]] <-
    list(table = "n_infections", part = "", keys = c(inf_type = "overall"))
  # Every contributors entry of the two infectious-agent detection tables
  # leaves with the withheld overall cell: the whole-table and Total entries
  # count the edition's confirmed infections table-wide, and a keyed entry of
  # a standing detection row counts the departments and patients contributing
  # to that row's detections, whose SSI part the cascade hides. Left standing,
  # any of them gives back a figure the withheld cell takes away — the
  # difference from an edition without the SSI. An entry of a standing
  # detection row therefore leaves with the table's withheld denominator, not
  # because its row is withheld; the keyed entries of the per-infection-type
  # and secondary-BSI tables read per row and stand, while their whole-table
  # entries count over every infection type and go below. Each detection
  # table's mark is keyed by that table's name alone, which covers every entry
  # of it: the index names no node, so two editions whose withheld SSIs grew
  # different agents index alike; entries keyed by rows the take removes leave
  # through the removal's own carry. A department dataset carries no
  # contributors frame, and the marks of a slot the dataset lacks are absorbed.
  for (slot in c("infectious_agent_detection_rate_per_agent_table",
                 "infectious_agent_detection_rate_per_agent_ontology_table"))
    targets[[length(targets) + 1L]] <-
      list(table = "table_contributors", part = "", keys = c(table = slot))
  for (entry in list(c(table =
                         "infectious_agent_detection_rate_per_inf_type_table",
                       abr = NA, row = NA),
                     c(table = "secondary_bsi_rate_table",
                       abr = NA, row = NA)))
    targets[[length(targets) + 1L]] <-
      list(table = "table_contributors", part = "", keys = entry)
  # The withheld columns of the two detection tables are read from the table as
  # it stands rather than named from a list: every numeric or logical column of
  # the SSI block, told by the `_ssi` suffix, and every numeric or logical
  # column of the all-types block — none of the keys, none of the row's
  # layout, none carrying any infection type's suffix. A measure or flag that
  # joins either block joins the withheld set with it, and a stored table
  # without a column is marked without it.
  for (slot in c("infectious_agent_detection_rate_per_agent_table",
                 "infectious_agent_detection_rate_per_agent_ontology_table")) {
    tbl <- ds[[slot]]
    if (is.null(tbl) || !is.data.frame(tbl))
      next
    blankable <- (vapply(tbl, is.numeric, logical(1)) |
                    vapply(tbl, is.logical, logical(1))) &
      !names(tbl) %in% c(.withheld_slot_keys(slot),
                         .withheld_row_layout_columns)
    is_type <- rep(FALSE, ncol(tbl))
    for (type in infectious_agent_infection_types)
      is_type <- is_type | endsWith(names(tbl), paste0("_", type))
    for (column in names(tbl)[blankable &
                               (endsWith(names(tbl), "_ssi") | !is_type)])
      targets[[length(targets) + 1L]] <-
        list(table = slot, part = column, keys = character())
  }
  # The taken rows leave their detection tables last: the column marks above
  # blank the standing rows first, and the removed rows carry no figure for
  # those marks to reach.
  targets <- c(targets, take_targets)
  for (target in targets) {
    slot <- ds[[target$table]]
    if (is.null(slot) || !is.data.frame(slot))
      next
    if (length(target$keys) > 0L) {
      if (!all(names(target$keys) %in% names(slot)) ||
          !any(.withheld_row_matches(slot, target$keys)))
        next
    } else if (!isTRUE(target$remove) && target$part != "" &&
               (!target$part %in% names(slot) ||
                !(is.numeric(slot[[target$part]]) ||
                  is.logical(slot[[target$part]]))))
      next
    if (isTRUE(target$remove)) {
      # A second pass finds the removal already recorded and mints no
      # duplicate cell. A blanking stands over no removal — a blanked row
      # still states the agent the edition hides — so only a recorded
      # removal answers a removal target.
      if (.withheld_removal_recorded(ds$withheld, target$table,
                                      target$keys))
        next
      ds <- .withheld_remove_rows(ds, target$table, rows = target$rows)
    } else {
      if (withheld_is_withheld(ds$withheld, target$table,
                               part = target$part, keys = target$keys))
        next
      ds <- .withheld_blank_mark(ds, target$table, part = target$part,
                                 keys = target$keys)
    }
  }
  ds
}

# Whether a `table_contributors` key column (`row` or `abr`), which the slot stores
# as character with `NA` for the tables that carry no marker, names the value
# `value`: an `NA` value names the blank cell, as elsewhere in the withheld keys.
.withheld_key_eq <- function(column, value) {
  column <- as.character(column)
  if (is.na(value))
    is.na(column)
  else
    !is.na(column) & column == value
}

# The (`abr`, `row`) a single matched row of pooled table `table` names in the
# `table_contributors` slot, read from that row's own columns: `node_id` or the
# table's simple key column to `row`, `cond` to `row` with `abr`, and the antibiotic
# table's blank `row_id` to `no_atc_group`, as the slot names them. `NULL` for a
# table the slot keeps no per-row entries for.
.contributors_key_for_row <- function(table, row) {
  spec <- .contributors_row_of[[table]]
  if (is.null(spec))
    return(NULL)
  # A slot written before the table carried the column naming its entries names
  # no row, as it cannot locate one; the mark itself is refused by
  # `.assert_withheld_cells_blank()` before that could pass unchecked.
  needed <- c(spec$row, if (isTRUE(spec$abr)) "abr")
  if (any(!needed %in% names(row)))
    return(NULL)
  value <- row[[spec$row]]
  value <- if (is.na(value) && !is.null(spec$na_row)) spec$na_row else as.character(value)
  abr <- if (isTRUE(spec$abr)) row[["abr"]] else NA
  list(abr = abr, row = value)
}

# The `table_contributors` rows a mark of pooled table `table` covers: every entry
# of the table for a whole-table mark, and the entry each data row the coordinate
# matches names for a row mark. `NULL` when the mark names a single figure (`part`,
# which withholds no whole row), the dataset carries no contributors slot, or the
# table is the slot itself; the slot is validated by `.contributors_slot()`
# before any of these returns, so a stored slot of a malformed shape is refused
# even where the mark names no entry, not read as none. The blanking and the
# check both resolve the entries through this one route, so they never name
# different ones —
# which keeps a mark from being checked against other entries than it blanks, but
# also means neither can tell a right entry from a wrong one: a wrong
# `.contributors_row_of` moves both together. The per-row carry test pins that
# mapping.
.contributors_rows_marked <- function(ds, table, part, keys) {
  # The validation runs before the returns below, so the blanking pass refuses a
  # damaged slot on every pass through here, even where the mark names no entry.
  contrib <- .contributors_slot(ds[["table_contributors"]])
  if (part != "" || identical(table, "table_contributors"))
    return(NULL)
  if (is.null(contrib))
    return(NULL)
  if (length(keys) == 0L)
    return(which(contrib$table == table))
  slot <- ds[[table]]
  if (is.null(slot) || !is.data.frame(slot) || nrow(slot) == 0L)
    return(NULL)
  hit <- .withheld_row_matches(slot, keys)
  sel <- rep(FALSE, nrow(contrib))
  for (i in which(hit)) {
    key <- .contributors_key_for_row(table, slot[i, , drop = FALSE])
    if (is.null(key))
      next
    sel <- sel | (contrib$table == table &
                    .withheld_key_eq(contrib$row, key$row) &
                    .withheld_key_eq(contrib$abr, key$abr))
    # The whole-table entry goes with a withheld row whose scope it states
    # (§13.1.6). The SSI rate table's entry is the overall row's own scope:
    # the table rests on that row's denominator (§13.1.4), so a withheld
    # overall row takes the table's own entry down beside its keyed one. A
    # depth row's mark does not: the entry states the overall row's scope,
    # and §13.10.4 has a suppressed overall row withhold every row beneath it,
    # which its depths ride; the pipeline marks a depth only together with
    # that row, whose own mark takes the entry down.
    # The per-agent tables' entry counts the departments and patients of every
    # microbiologically confirmed infection — the infections the Total row
    # (the table's one blank `node_id`) divides — so its mark carries too.
    # A node row's mark does not reach the entry: the node rows divide the
    # in-tree infections only. Everywhere else the whole-table entry counts
    # the exposed population, which says nothing about a withheld row's
    # infections — the §13.8.5 density tables' Total rows keep the entry
    # standing: their entry counts every patient-day contributor, while their
    # row divides only what that category's leave-out lets stand. The
    # resistance-rate tables of §13.8.6 print no Total row at all.
    if ((identical(table, "ssi_rate_table") && identical(key$row, "overall")) ||
        (table %in% c("infectious_agent_detection_rate_per_agent_table",
                      "infectious_agent_detection_rate_per_agent_ontology_table") &&
         identical(key$row, "Total")))
      sel <- sel | (contrib$table == table &
                      is.na(contrib$row) & is.na(contrib$abr))
  }
  which(sel)
}

# `index`, with the coordinate `table`, `part`, `keys` marked and, in `ds`, its
# figures blanked and, where the coordinate matches an overall row of the SSI
# rate table — by its full key, by any key that selects the overall row, or by
# the empty key of the whole table —,
# the figures the minimum cell carries with it, and, with the birth-weight
# figure, the count that gives its records back: the
# operation behind `withhold_cells()`, usable on a dataset-like list in the
# tests without the checks.
.withheld_blank_mark <- function(ds, table, part = "", keys = character()) {
  ds$withheld <- withheld_mark(ds$withheld, table, part = part, keys = keys)
  ds <- .withheld_blank_cell(ds, table, part, keys)
  ds <- .withheld_carry_birth_weight_count(ds, table, part)
  .withheld_ssi_cascade(ds, table, part, keys)
}

# Whether a mark at `table` and `part` covers the number of records in the
# birth-weight figure. `n_patients` less the count of the records without a
# birth weight, the slot `.birth_weight_count_slot`, gives that number back, so
# such a mark covers the count as well, whether or not the index holds a
# coordinate of the count's own (§13.2).
.birth_weight_count_slot <- "n_patients_without_birth_weight"
.withheld_covers_birth_weight_count <- function(table, part) {
  identical(table, "birth_weight_figure") &&
    part %in% c("", "location_parameters")
}

# `ds`, with a coordinate of the count of the records without a birth weight
# recorded beside a mark that covers it, so that the index names every slot that
# stands withheld; `.withheld_blank_cell()` blanks the count.
.withheld_carry_birth_weight_count <- function(ds, table, part) {
  if (.withheld_covers_birth_weight_count(table, part) &&
      !is.null(ds[[.birth_weight_count_slot]]) &&
      !withheld_is_withheld(ds$withheld, .birth_weight_count_slot))
    ds$withheld <- withheld_mark(ds$withheld, .birth_weight_count_slot)
  ds
}

# `ds` with the rows taken out of `table` recorded withheld as removed. The
# record always stands under no keys: the cascade computes the taken rows from
# the table's counts, and keys naming them would name the very agents this
# cascade withholds. `rows`, where given, is a logical naming the rows that
# leave; where it is missing, the whole table leaves. A whole-row take removes
# rather than blanks: a row standing with its every measure blanked still
# states that the node was counted at all, which is the disclosure
# §13.10.4 withholds the row for. The mark carries `.withheld_removed_row_part`,
# told apart from the empty whole-row part of a row that stands blanked; the
# check before serializing refuses a row that returns under such a mark, so the
# take cannot return through a later recalculation of a stored index.
.withheld_remove_rows <- function(ds, table, rows = NULL) {
  slot <- ds[[table]]
  if (is.null(rows)) {
    # §13.1.6, read as the whole-row take applies it: a row removed from its
    # table leaves no contributors entry standing for it. The keyed entries
    # partition the rows a table still prints, so an entry for a row taken out
    # would count a contribution no printed figure rests on; the whole-table
    # entry states a denominator the removed table no longer divides. The set
    # is the one a blanking of the same rows carries, resolved through
    # `.contributors_rows_marked` at the empty part (a removal covers whole
    # rows, whatever part records it), so a taken row and a blanked one carry
    # the very same entries, and the benchmark joins none of them.
    marked <- .contributors_rows_marked(ds, table, "", character())
    take <- rep(TRUE, nrow(slot))
  } else {
    stopifnot(length(rows) == nrow(slot))
    take <- rows
    # The set is read before the rows go, since a keyed entry is named by a
    # data row that the removal is about to take away.
    slot_keys <- .withheld_slot_keys(table)
    marked <- integer(0)
    for (i in which(rows)) {
      row_keys <- stats::setNames(
        as.character(unlist(slot[i, slot_keys, drop = FALSE],
                            use.names = FALSE)),
        slot_keys)
      marked <- union(marked,
                      .contributors_rows_marked(ds, table, "", row_keys))
    }
  }
  if (length(marked))
    ds[["table_contributors"]] <-
      ds[["table_contributors"]][-marked, , drop = FALSE]
  ds$withheld <- withheld_mark(ds$withheld, table,
                               part = .withheld_removed_row_part,
                               keys = character())
  ds[[table]] <- slot[!take, , drop = FALSE]
  ds
}

# Whether `index` already records the removal of the rows `keys` names in
# `table`: a removed-row cell of that table whose key pairs are a subset of
# `keys`, so the whole-table cell covers every removal of its table and a
# repeated cascade pass records the removal nowhere twice. A blanking marks
# no removal and answers no query here.
.withheld_removal_recorded <- function(index, table, keys) {
  # An index without rows marks nothing, an empty list from JSON among them.
  if (NROW(index) == 0L)
    return(FALSE)
  rows <- !is.na(index$table) & index$table == table &
    !is.na(index$part) & index$part == .withheld_removed_row_part
  if (!any(rows))
    return(FALSE)
  wanted <- .withheld_signature(names(keys), unname(keys))
  for (cell in unique(index$cell[rows])) {
    held <- index$cell == cell
    mark_keys <- .withheld_signature(index$key_column[held],
                                     index$key_value[held])
    if (all(mark_keys %in% wanted))
      return(TRUE)
  }
  FALSE
}

# Whether a naming column `x` of a stored slot can name what it keys: it holds
# names, or nothing at all, as a column of missing values reads back from JSON.
# A code or a list element matches no name and is no `NA` either.
.names_or_missing <- function(x)
  is.character(x) || is.factor(x) || (is.atomic(x) && all(is.na(x)))

# The cells `index` marks in `ds`, as the coordinate triples a blanking pass
# takes: one row per marked cell. An index that holds no cell marks nothing and
# returns none, whatever its shape; the blanking pass, the benchmark mask, and
# the check before `write_json()` all read a non-empty index through here, so a
# stored one of a foreign shape, whose rows lost a coordinate, table, or part, or
# one of whose naming columns holds codes rather than the names the package
# writes, is refused at this one point: split by `cell` would drop a row and read
# it as marking nothing, and a code reads no table and no row, letting a withheld
# figure stand.
.withheld_index_cells <- function(index) {
  if (is.null(index))
    return(NULL)
  if (is.data.frame(index)) {
    if (nrow(index) == 0L)
      return(NULL)
  } else if (length(index) == 0L) {
    return(NULL)
  }
  declared <- c("cell", "table", "part", "key_column", "key_value")
  if (!is.data.frame(index) || !identical(names(index), declared) ||
      !is.character(index$table) || !is.character(index$part) ||
      !.names_or_missing(index$key_column) ||
      !.names_or_missing(index$key_value))
    rlang::abort(c(
      gettext("The withheld index is malformed: it is not the index the package writes."),
      "x" = if (!is.data.frame(index))
        gettext("It is not a data frame.")
      else if (!identical(names(index), declared))
        gettextf("It has the columns %s.",
                 paste0("`", names(index), "`", collapse = ", "))
      else if (!is.character(index$table) || !is.character(index$part))
        gettext("Its `table` or `part` column is not character.")
      else
        gettext("Its `key_column` or `key_value` column holds no names."),
      "i" = gettextf("A withheld index has %s.",
                     paste0("`", declared, "`", collapse = ", "))),
      class = "neoipcr_malformed_withheld_index")
  if (any(is.na(index$cell) | is.na(index$table) | is.na(index$part)))
    rlang::abort(c(
      gettext("The withheld index is malformed: a marked cell has no coordinate, table, or part."),
      "x" = gettext("A row is missing `cell`, `table`, or `part`."),
      "i" = gettext("`withheld_mark()` records all three, so a stored index that lost one was edited or damaged after it was written.")),
      class = "neoipcr_malformed_withheld_index")
  lapply(split(index, index$cell), \(rows) {
    keyed <- !is.na(rows$key_column)
    list(
      table = rows$table[1], part = rows$part[1],
      keys = stats::setNames(rows$key_value[keyed], rows$key_column[keyed]))
  })
}

# The `table_contributors` slot of a dataset, validated as `.withheld_index_cells()`
# validates the index. The check before `write_json()` and the write-time backstop
# reach a mark's entries through the slot's `table` column: `which()` drops a row
# whose table name is missing, and a slot lacking that column answers `NULL` to
# reading it, so either reads a damaged slot as one holding no entry of any table
# and lets a withheld mark pass with its entry unchecked while the entry's number
# stands. The check, the write-time backstop, and the blanking pass all come
# through here, so a stored one of a foreign shape, or whose rows lost their
# table name or its character type, is refused at this one point: an integer code
# or a JSON `[]` read back as a list element matches no table name by `==` and is
# no `NA` either, so the name and `NA` checks alone would pass such a slot while
# every entry hides. A slot of no rows holds no entry that could state a withheld
# number and passes whatever its shape; an absent slot reads as the files saved
# before it existed always have, owed to the dataset-format tolerance stated in
# `.assert_withheld_cells_blank()` (NEOIPC-PERMANENT(dataset-format): see there).
# A missing `abr` or `row` is no damage: both store `NA` as the builder's own
# meanings — a whole table's entry, an entry without a marker.
.contributors_slot <- function(contrib) {
  if (is.null(contrib))
    return(NULL)
  if (is.data.frame(contrib)) {
    if (nrow(contrib) == 0L)
      return(NULL)
  } else if (length(contrib) == 0L) {
    return(NULL)
  }
  declared <- c("table", "abr", "row", "n_departments", "n_patients")
  if (!is.data.frame(contrib) || !identical(names(contrib), declared) ||
      !is.character(contrib$table) ||
      !.names_or_missing(contrib$abr) || !.names_or_missing(contrib$row))
    rlang::abort(c(
      gettext("The contributors slot is malformed: it is not the slot the package writes."),
      "x" = if (!is.data.frame(contrib))
        gettext("It is not a data frame.")
      else if (!identical(names(contrib), declared))
        gettextf("It has the columns %s.",
                 paste0("`", names(contrib), "`", collapse = ", "))
      else if (!is.character(contrib$table))
        gettext("Its `table` column is not character.")
      else
        gettext("Its `abr` or `row` column holds no names."),
      "i" = gettextf("A `table_contributors` slot has %s.",
                     paste0("`", declared, "`", collapse = ", "))),
      class = "neoipcr_malformed_contributors_slot")
  if (any(is.na(contrib$table) | contrib$table == ""))
    rlang::abort(c(
      gettext("The contributors slot is malformed: an entry names no table."),
      "x" = gettext("A row is missing `table`."),
      "i" = gettext("The package writes the table name on every entry, so a stored slot whose row lost one was edited or damaged after it was written.")),
      class = "neoipcr_malformed_contributors_slot")
  contrib
}

# Blank every figure the marks in `index` cover, wherever they sit in `ds`: the
# pass `get_benchmark_data()` runs over each dataset's contribution before
# joining, so a withheld row joins as one without figures rather than as one
# the table lacks, whose measures the join fills with a zero and its
# zero-event interval.
.withheld_blank_index <- function(ds, index) {
  for (cell in .withheld_index_cells(index))
    ds <- .withheld_blank_cell(ds, cell$table, cell$part, cell$keys)
  ds
}

# `ds` with an error where any coordinate `ds$withheld` marks still covers a
# value: the invariant that a withheld coordinate carries none, asserted by
# `withhold_cells()`, by the reporting-dataset check `check_neoipcr_rep_ds()`,
# and before `write_json()` serializes. The dataset's `table_contributors` slot
# is validated first, before the empty-index return, so the refusal reaches every
# dataset these three take, marked or not: a damaged slot hides entries from the
# marks' entry checks below.
.assert_withheld_cells_blank <- function(ds, call = rlang::caller_env()) {
  .contributors_slot(ds[["table_contributors"]])
  for (cell in .withheld_index_cells(ds[["withheld"]])) {
    # Every removal the cascade records stands under no keys -- a keyed one
    # would name the infectious agents its SSIs alone grew -- and none of the
    # package's code writes a keyed removal, so one could only state a taken
    # node through the index: the check refuses it wherever the named slot
    # stands, for a slot that is absent or holds no table names a row no more
    # than a standing one does.
    if (identical(cell$part, .withheld_removed_row_part) && length(cell$keys) > 0L)
      rlang::abort(
        c(gettextf(
            "The withheld index records a removal of %s under keys.",
            paste0("`", cell$table, "`")),
          "i" = gettext("A removal's coordinate stands under no keys; keys on one would name the withheld infectious agents. Drop the coordinate.")),
        class = "neoipcr_withheld_value", call = call)
    slot <- ds[[cell$table]]
    key_cols <- .withheld_slot_keys(cell$table)
    values <- NULL
    if (.withheld_is_figure_slot(slot)) {
      pieces <- if (cell$part == "") names(slot) else
        intersect(cell$part, names(slot))
      for (piece_name in pieces) {
        piece <- slot[[piece_name]]
        rows <- .withheld_piece_rows(piece, cell$keys)
        # Of a curve and of bars every row must be gone, a blanked one still
        # counting among the points; of another piece every measure be missing.
        values <- c(
          values,
          if (piece_name %in% c("density", "frequency"))
            rows[rows]
          else
            unlist(piece[rows, .withheld_must_be_blank_columns(piece, key_cols),
                         drop = FALSE], use.names = FALSE))
      }
    } else if (is.data.frame(slot)) {
      # A removed-row mark holds no column. A keyless one names no row, so it
      # is read off the standing table: §13.10.4's own condition, no row of a
      # touched table may hold the other infection types' counts all recorded
      # at 0, whatever its SSI count reads. A table of
      # `.withheld_whole_removed_slots` is one the take removed whole, where no
      # row may stand at all; the cascade's marks and this check read the same
      # set. A recalculation or a join that brings such a row back leaves the
      # figures the edition took out, so a standing row is the leaked value.
      if (identical(cell$part, .withheld_removed_row_part)) {
        refused <- FALSE
        if (!(cell$table %in% .withheld_whole_removed_slots) &&
            all(c("n_bsi", "n_hap", "n_nec") %in% names(slot))) {
          other_zero <- rep(TRUE, nrow(slot))
          for (column in c("n_bsi", "n_hap", "n_nec"))
            other_zero <- other_zero & !is.na(slot[[column]]) &
              slot[[column]] == 0L
          refused <- any(other_zero)
          if (refused)
            rlang::abort(
              c(gettextf(
                  "The calculated dataset holds a row of %s whose counts of the other infection types all stand at 0, under a withheld removal: such a row states a withheld SSI through its presence.",
                  paste0("`", cell$table, "`")),
                "i" = gettext("Drop the rows of that table whose counts of the other infection types all stand at 0, or recalculate the dataset with `withhold_cells()`.")),
              class = "neoipcr_withheld_value", call = call)
        } else {
          refused <- nrow(slot) > 0L
        }
        if (refused)
          rlang::abort(
            c(gettextf(
                "The calculated dataset still holds a row removed under the withheld coordinate %s.",
                paste0("`", cell$table, "`")),
              "i" = gettext("Drop the rows the withheld index records as removed from the dataset's tables, or recalculate the dataset with `withhold_cells()`.")),
            class = "neoipcr_withheld_value", call = call)
        next
      }
      rows <- if (length(cell$keys) == 0L)
        rep(TRUE, nrow(slot))
      else
        .withheld_row_matches(slot, cell$keys)
      blank <- if (cell$part == "")
        .withheld_must_be_blank_columns(slot, key_cols)
      else
        names(slot) == cell$part
      kept <- slot[rows, blank, drop = FALSE]
      values <- unlist(kept, use.names = FALSE)
    } else if (length(cell$keys) == 0L) {
      elements <- if (is.list(slot)) {
        if (cell$part == "") names(slot) else intersect(cell$part, names(slot))
      } else if (cell$part == "" || identical(cell$part, "n")) {
        ""
      } else {
        character()
      }
      for (element in elements)
        values <- c(values, if (element == "") slot else slot[[element]])
    }
    if (any(!is.na(values)))
      rlang::abort(
        c(gettextf(
            "The calculated dataset still holds a value under the withheld coordinate %s.",
            paste0("`", cell$table, "`")),
          "i" = gettext("Drop the stale coordinate from the dataset's `withheld` index, or recalculate the dataset and blank the cell with `withhold_cells()`.")),
        class = "neoipcr_withheld_value", call = call)
    # The count that the birth-weight figure's mark covers is checked from that
    # mark, not from the count's own coordinate: an index that lost the latter
    # would let the count pass beside the withheld figure.
    if (.withheld_covers_birth_weight_count(cell$table, cell$part) &&
        any(!is.na(ds[[.birth_weight_count_slot]])))
      rlang::abort(
        c(gettextf(
            "The withheld coordinate of %s leaves %s holding a number.",
            paste0("`", cell$table, "`"),
            paste0("`", .birth_weight_count_slot, "`")),
          "i" = gettext("The number of patients less this count is the number of records in the withheld figure. Recalculate the dataset and blank the figure with `withhold_cells()`, which blanks the count too.")),
        class = "neoipcr_withheld_value", call = call)
    # The carried check: a whole-row or whole-table mark must not leave the matched
    # contributors entry holding a number. `withhold_cells()` blanks the row and its
    # entry together; a coordinate on a dataset whose data cell was blanked by other
    # means (an index built by hand) still has to find the entry blank, so this
    # refuses the mark when the entry holds a number. A slot that lacks the column
    # naming its entries — a table written before it carried one — cannot name
    # which entry the mark reaches; it is refused wherever the slot holds entries
    # of the table, whose numbers the check could not find. A dataset holding no
    # entry of the table — a file saved before the slot existed — has no entry
    # that could state a withheld number, and passes; reading such a file is owed
    # to a persisted artefact (NEOIPC-PERMANENT(dataset-format): a file on disk
    # outlives the code that wrote it). `na.rm` is belt and braces: the slot is
    # validated by `.contributors_slot()` before this comparison runs, and a
    # validated slot never brings an `NA` in `table` to it.
    spec <- .contributors_row_of[[cell$table]]
    contrib_tbl <- ds[["table_contributors"]]
    has_entries <- is.data.frame(contrib_tbl) &&
      any(contrib_tbl[["table"]] == cell$table, na.rm = TRUE)
    if (!is.null(spec) && cell$part == "" && length(cell$keys) && has_entries) {
      slot_tbl <- ds[[cell$table]]
      if (is.data.frame(slot_tbl)) {
        needed <- c(spec$row, if (isTRUE(spec$abr)) "abr")
        missing <- needed[!needed %in% names(slot_tbl)]
        if (length(missing))
          rlang::abort(
            c(gettextf(
                "The withheld coordinate of %s cannot be checked against the dataset's `table_contributors` entries: the table carries no %s column to name its row.",
                paste0("`", cell$table, "`"),
                paste0("`", missing, "`", collapse = "`, `")),
              "i" = gettext("Recalculate the dataset, or drop the stale coordinate from the dataset's `withheld` index.")),
            class = "neoipcr_withheld_value", call = call)
      }
    }
    marked <- .contributors_rows_marked(ds, cell$table, cell$part, cell$keys)
    if (length(marked)) {
      held <- unlist(
        ds[["table_contributors"]][marked, c("n_departments", "n_patients")],
        use.names = FALSE)
      if (any(!is.na(held)))
        rlang::abort(
          c(gettextf(
              "The withheld coordinate of %s leaves its contributors entry holding a number.",
              paste0("`", cell$table, "`")),
            "i" = gettext("A whole-row or whole-table mark reaches the dataset's `table_contributors` entries; drop the stale coordinate from the dataset's `withheld` index, or recalculate the dataset.")),
          class = "neoipcr_withheld_value", call = call)
    }
  }
  invisible(NULL)
}

# The rows of a figure part `keys` names, all rows where the part carries no
# row key.
.withheld_piece_rows <- function(piece, keys) {
  if (length(keys) == 0L)
    return(rep(TRUE, nrow(piece)))
  .withheld_row_matches(piece, keys)
}
