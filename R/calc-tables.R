get_birthweight_figure_data <- function(x) {
  # Birth weight is an optional attribute (mandatory = false); the
  # distribution figure covers only patients with a recorded value.
  birth_weight <- x$patients$birth_weight
  birth_weight <- birth_weight[!is.na(birth_weight)]

  bw_quartiles <- birth_weight |>
    stats::quantile(names = FALSE) |>
    as.integer()

  bw_mean = birth_weight |>
    mean() |>
    as.integer()

  bw_scale_min <- as.integer(bw_quartiles[1] / 50L) * 50L - 50L
  bw_scale_max <- as.integer(bw_quartiles[5] / 50L) * 50L + 100L

  # density.default needs at least two points
  if (length(birth_weight) > 1) {
    bw_density <- birth_weight |>
      stats::density(from = bw_scale_min, to = bw_scale_max)

    density_bw <- bw_density$x
    density_val <-  bw_density$y / sum(bw_density$y)
  } else {
    density_bw <- double()
    density_val <-  double()
  }

  list(
    density = tibble::tibble(
      birth_weight = density_bw,
      density = density_val
    ),
    frequency = tibble::tibble(
      birth_weight_cat = birth_weight |>
        bw50(as_factor = F)
    ) |>
      dplyr::group_by(.data$birth_weight_cat) |>
      dplyr::summarise(n = dplyr::n()),
    location_parameters = tibble::tibble(
      q1 = bw_quartiles[2],
      q2 = bw_quartiles[3],
      q3 = bw_quartiles[4],
      mean = bw_mean),
    scale = tibble::tibble(
      min = bw_scale_min,
      max = bw_scale_max
    )
  )
}

get_gestational_age_figure_data <- function(x) {
  # Gestational age is an optional attribute (mandatory = false); the
  # distribution figure covers only patients with a recorded value. A
  # program rule guarantees birth weight or gestational age is present,
  # but either one alone can be missing.
  total_gestation_days <- x$patients$total_gestation_days
  total_gestation_days <- total_gestation_days[!is.na(total_gestation_days)]

  ga_quartiles <- total_gestation_days |>
    stats::quantile(names = FALSE) |>
    as.integer()

  ga_mean = total_gestation_days |>
    mean() |>
    as.integer()

  ga_scale_min = as.integer(ga_quartiles[1] / 7L) * 7L - 7L
  ga_scale_max = as.integer(ga_quartiles[5] / 7L) * 7L + 14L

  # density.default needs at least two points
  if (length(total_gestation_days) > 1) {
    ga_density <- total_gestation_days |>
      stats::density(from = ga_scale_min, to = ga_scale_max)

    density_ga <- ga_density$x
    density_val <-  ga_density$y / sum(ga_density$y)
  } else {
    density_ga <- double()
    density_val <-  double()
  }

  list(
    density = tibble::tibble(
      gestational_age = density_ga,
      density = density_val
    ),
    frequency = tibble::tibble(
      gestational_age_cat = total_gestation_days |>
        ga7()
    ) |>
      dplyr::group_by(.data$gestational_age_cat) |>
      dplyr::summarise(n = dplyr::n()),
    location_parameters = tibble::tibble(
      q1 = ga_quartiles[2],
      q2 = ga_quartiles[3],
      q3 = ga_quartiles[4],
      mean = ga_mean),
    scale = tibble::tibble(
      min = ga_scale_min,
      max = ga_scale_max
    )
  )
}

# The departments' quartiles of a rate or share as `.department_quartiles()`
# gives them: the quartiles, their order-statistic intervals with their open
# sides and zero-note, the department counts, and the number of departments
# that enter them.
department_quartile_cols <- c(
  "q1", "q2", "q3",
  "q1_ci_lower", "q1_ci_upper", "q2_ci_lower", "q2_ci_upper",
  "q3_ci_lower", "q3_ci_upper",
  "q1_ci_lower_open", "q1_ci_upper_open",
  "q2_ci_lower_open", "q2_ci_upper_open",
  "q3_ci_lower_open", "q3_ci_upper_open",
  "q1_zero_note", "zero_departments", "entering_departments",
  "quartile_departments")

# The columns a table without quartiles leaves out: the departments'
# quartiles, the secondary-BSI table's quartiles of the departments'
# follow-up shares, and the departments' quartiles of the shares tested in the
# table by infection type.
quartile_cols <- c(
  department_quartile_cols,
  "followup_q1", "followup_q2", "followup_q3",
  paste0("tested_", department_quartile_cols))

# `include_event` is the event tiers the table accepts: the infectious-agent
# tables read the findings' `pathogen_key`, which only the full tier carries.
check_ds_and_try_get_table <- function(
    x, table_name, use_cache, include_quartiles,
    include_event = c("pseudo", "full")) {
  # Only the reference dataset contains quartiles, so we have to be strict here
  if (include_quartiles) {
    check_neoipcr_ds_or_ref_ds(x)
  } else {
    check_neoipcr_ds_or_rep_ds(x)
  }

  # When x is a raw neoipcr_ds (not a pre-computed neoipcr_rep_ds /
  # neoipcr_ref_ds), the caller will compute the table from scratch via
  # the calc pipeline. That pipeline needs the link-privacy gates
  # non-"no" — check them here so every get_*_table() caller gets the
  # same uniform precondition without repeating the assertion 11 times.
  if (is_neoipcr_ds(x) && !is_neoipcr_rep_ds(x))
    assert_options_for(x, required = list(
      include_department = c("pseudo", "full"),
      include_patient    = c("pseudo", "full"),
      include_enrollment = c("pseudo", "full"),
      include_event      = include_event
    ), reasons = if (identical(include_event, "full"))
      calculation_option_reasons() else list(),
    fn_name = table_name)

  # First try, if it's a report dataset because in that case it already contains
  # the table and we can just return it (potentially after removing the quartile
  # columns). A stored dataset's tables are of its own kind - a reference
  # dataset holds the pooled figures, a report dataset the department's own -
  # so the dataset type, not `include_quartiles`, says which clustering role
  # the stored table answers; `include_quartiles` only asks a stored reference
  # table for its figures without the quartile columns. The quartile refusal
  # above keeps a report dataset from ever answering a reference request.
  if(is_neoipcr_rep_ds(x))
  {
    # NEOIPC-PERMANENT(dataset-format): never drop this refusal. A calculated
    # dataset serialized before one of its tables existed has no slot for it,
    # and a file on disk outlives the code that wrote it; the dataset holds
    # nothing the table could be computed from, so without the refusal the
    # builder fails far from the cause.
    if (is.null(x[[table_name]]))
      rlang::abort(
        c(gettextf("The calculated dataset has no table %s.",
                   paste0("`", table_name, "`")),
          "i" = gettext("It was calculated by a version of neoipcr that did not compute this table; calculate it again from its raw dataset.")),
        class = "neoipcr_table_not_in_dataset")

    if(!include_quartiles && is_neoipcr_ref_ds(x))
      return(
        x[[table_name]] |>
          dplyr::select(!tidyselect::any_of(quartile_cols)))

    return(x[[table_name]])
  }

  # Then try if we can find a cached table we can use.
  # The quartile columns mark the clustering role the table was built for:
  # only the reference builder computes them, and the two roles' figures
  # differ, so a cached table serves its own role and never the other - the
  # reference figures stripped of their quartiles are not a department's own
  # table. On a role mismatch the caller recomputes, and the cache keeps the
  # role most recently asked for.
  if(use_cache && !is.null(r <- get_cached(x, table_name))) {
    has_quartiles <- all(c("q1", "q2", "q3") %in% rlang::names2(r))
    if(include_quartiles == has_quartiles)
      return(r)
  }

  # The hierarchy-pair refusal guards recomputation, not a stored
  # result: every cache path above returns, so a table already
  # computed for the dataset — even one stored before the pair —
  # keeps being served.
  assert_hierarchy_pair(x, fn_name = table_name)

  return(NULL)
}

# The reading §13.1.4 item 5 gives a stay whose patient-days are missing:
# the stay leaves whole - its events, its surveillance-end forms, and the
# substance slots of those forms - before any sum is taken, so both clustering
# roles divide the same figures and neither the count nor the figure carries
# the stay's days. Rule 18 reports such a stay as an error and the import
# removes the flagged patient; an exempted stay or an import that ran no
# removal pass still brings one here.
# The copy keeps a cache of its own: figures summed without the stay are
# never served to the data set that holds it, and a data set with nothing to
# drop is returned unchanged, cache and all.
.without_unmeasurable_stays <- function(x) {
  if (!"patient_days" %in% names(x$surveillanceEndData))
    return(x)
  end <- x$surveillanceEndData
  if (!anyNA(end$patient_days))
    return(x)
  unmeasurable_end_events <- end$event_key[is.na(end$patient_days)]
  stays <- x$events |>
    dplyr::filter(.data$event_key %in% unmeasurable_end_events) |>
    dplyr::distinct(.data$enrollment_key)
  # One key set for all three drops: every event of the affected enrolments,
  # which takes their every surveillance-end form and those forms' substance
  # slots with it - and the missing forms themselves, which leave even when
  # no event of theirs stands in x$events.
  stay_events <- union(
    unmeasurable_end_events,
    x$events$event_key[x$events$enrollment_key %in% stays$enrollment_key])
  x$events <- x$events |>
    dplyr::filter(!.data$event_key %in% stay_events)
  x$surveillanceEndData <- end |>
    dplyr::filter(!.data$event_key %in% stay_events)
  if (!is.null(x$substanceDays))
    x$substanceDays <- x$substanceDays |>
      dplyr::filter(!.data$event_key %in% stay_events)
  x$.cache <- new.env(parent = emptyenv())
  x
}

#' Get the table with usage density rates of the time dependent risk factors
#'
#' @param x The data set which can be either a neoipcr_ds or a neoipcr_rep_ds
#'  object. In case of a neoipcr_rep_ds it has to be a neoipcr_ref_ds if
#'  include_quartiles is TRUE.
#' @param use_cache Use the cache. Ignored if x is a neoipcr_rep_ds object
#' @param include_quartiles Choose the table's clustering: TRUE builds the
#'  reference table, whose figures are pooled over the departments and whose
#'  quartile columns (q1, q2, and q3) rest on them; FALSE builds a department's
#'  own table, pooled over its stays and clustered by patient, without those
#'  columns. FALSE is what a department-level report asks for.
#'
#' @returns A table with a row for each time dependent risk factor
#'  (`factor`): `n`, the recorded days of the factor, and the wired figure
#'  for the chosen clustering - `pooled`, the rate per 100 patient-days; its
#'  interval `ci_lower` and `ci_upper`, the exact Clopper-Pearson bounds on
#'  effective days for the share rows of days and the exact gamma bounds for
#'  the AWaRe rows, `NA` with `no_interval` TRUE where the figure carries
#'  none; `effective_value`, the days divided by the row's design effect, the
#'  quantity the flags test; `ci_df`; and the flags `sparse_data` and
#'  `df_low`, and `few_patients` and `n_contributing_patients`, which are
#'  only meaningful in a department's own table - `FALSE` and `NA` in a
#'  reference's. With `include_quartiles` the departments' quartiles `q1`,
#'  `q2`, and `q3`, their order-statistic intervals
#'  `q1_ci_lower` to `q3_ci_upper` (an open side `NA` with its flag among
#'  `q1_ci_lower_open` to `q3_ci_upper_open` TRUE), the `q1_zero_note`, and
#'  the department counts `zero_departments` and `entering_departments`.
#' @export
get_usage_density_rate_table <- function(
    x, use_cache = TRUE, include_quartiles = TRUE){
  cache_key <- "usage_density_rate_table"
  if(!is.null(r <- x |> check_ds_and_try_get_table(
    cache_key, use_cache, include_quartiles)))
    return(r)

  x <- .without_unmeasurable_stays(x)
  risk_time <- get_risk_time(x, use_cache = use_cache)
  # The clusters of every row's figure: the departments for a reference
  # table, whose figures are pooled over departments and whose quartiles
  # rest on them, and the patients for a department's own table, whose
  # clustering the interval corrects for is the days within its patients.
  # A reference pooled from a single department is pooled still, so the
  # reference table decides, not how many departments the data holds.
  reference <- include_quartiles
  # A department of no risk time enters nothing: its rate is 0/0, which the
  # quartiles refuse, and the engine drops a zero denominator anyway.
  departments <- get_risk_time(
    x, group_cols = "enrollment_department_key", use_cache = use_cache) |>
    dplyr::filter(.data$patient_days > 0)
  clusters <- if (reference)
    departments
    else get_risk_time(x, group_cols = "patient_key", use_cache = use_cache) |>
      # Stays whose patient-days are missing left with
      # .without_unmeasurable_stays() before either role was built; a stay of
      # no risk time enters no figure here as in the reference role, and the
      # engine drops a zero denominator anyway.
      dplyr::filter(.data$patient_days > 0)
  cluster_days <- clusters$patient_days
  kish <- if (!reference && any(cluster_days > 0))
    .kish_effective_number(cluster_days[cluster_days > 0]) else NULL
  wired_role <- if (reference) "reference" else "own"

  r <- risk_time |>
    dplyr::select(!"patient_days" & tidyselect::ends_with("_days")) |>
    tidyr::pivot_longer(
      cols = tidyselect::ends_with("_days"),
      names_to = "factor",
      values_to = "n") |>
    dplyr::mutate(
      factor = stringr::str_remove(.data$factor, "_days$"),
      .before = 1)
  cluster_rows <- clusters |>
    dplyr::select(!"patient_days" & tidyselect::ends_with("_days")) |>
    tidyr::pivot_longer(
      cols = tidyselect::ends_with("_days"),
      names_to = "factor",
      values_to = "y") |>
    dplyr::mutate(factor = stringr::str_remove(.data$factor, "_days$"))
  facs <- unique(cluster_rows$factor)
  # A device or care row is present on a day or it is not - and the invasive
  # and non-invasive ventilation tallies are exclusive, a day counted in
  # both being the data error the surveillance-end rules flag - while the
  # total antibiotic day counts a day once however many substances ran on it,
  # so those rows answer to the 100 per 100 patient-days' whole and take the
  # share family: the binomial design effect and the Clopper-Pearson
  # interval, whose bounds stand inside that whole (§13.1.4 item 3). The
  # AWaRe rows do not: the reporting aggregates substance-days into the
  # categories, and a shared day stands in each substance's tally, so an
  # `a`, `w` or `r` figure can pass the whole; they keep the day-count
  # family, the Poisson design effect and the gamma interval over effective
  # days, free to pass it.
  aware_facs <- c("a", "w", "r")
  wired <- if (length(facs) > 0L)
    dplyr::bind_cols(
      tibble::tibble(factor = facs),
      dplyr::bind_rows(lapply(facs, \(f)
        .wired_rate_figure(cluster_rows$y[cluster_rows$factor == f],
                           cluster_days,
                           multiplier = 100, role = wired_role,
                           counts_days = TRUE, kish = kish,
                           family = if (f %in% aware_facs) "poisson" else "binomial"))))
    else .wired_figure_columns("factor")
  r <- r |>
    dplyr::full_join(wired, dplyr::join_by("factor")) |>
    add_class("neoipcr_tbl_udr")

  if(include_quartiles) {
    dept_risk_time <- departments
    n_deps <- length(dept_risk_time$patient_days)
    median_patient_days <- stats::median(dept_risk_time$patient_days)

    # Pivot dept-level data to long format for the order-statistic intervals
    dept_rates <- dept_risk_time |>
      dplyr::select("enrollment_department_key", "patient_days",
                     tidyselect::ends_with("_days") & !"patient_days") |>
      tidyr::pivot_longer(
        cols = !c("enrollment_department_key", "patient_days"),
        names_to = "factor",
        values_to = "events") |>
      dplyr::mutate(
        factor = stringr::str_remove(.data$factor, "_days$"))

    r <- r |>
      dplyr::inner_join(
        dept_risk_time |>
          dplyr::select(tidyselect::ends_with("_rate")) |>
          dplyr::reframe(
            dplyr::across(
              tidyselect::everything(),
              ~list(stats::quantile(.x, probs = quartile_probs, names = FALSE)))) |>
          tidyr::pivot_longer(
            cols = tidyselect::ends_with("_rate"),
            names_to = "factor",
            values_to = "q") |>
          tidyr::unnest_wider(q, names_sep = "") |>
          dplyr::mutate(factor = stringr::str_remove(.data$factor, "_rate$")),
        dplyr::join_by("factor")) |>
      ensure_quartile_cols() |>
      dplyr::mutate(
        drop_quartiles = tidyr::replace_na(
          n_deps < 5 | round(100 / .data$pooled) >= median_patient_days,
          TRUE),
        q1 = dplyr::if_else(
          .data$drop_quartiles,
          NA,
          .data$q1),
        q2 = dplyr::if_else(
          .data$drop_quartiles,
          NA,
          .data$q2),
        q3 = dplyr::if_else(
          .data$drop_quartiles,
          NA,
          .data$q3))

    # Order-statistic intervals for the quartiles: the bounds are ranks of
    # the entering departments' rates, open where the rank does not exist.
    q_na <- .open_quartile_storage()
    q_cis <- dplyr::bind_cols(
      tibble::tibble(factor = r$factor),
      if (nrow(r) > 0L)
        dplyr::bind_rows(lapply(seq_len(nrow(r)), function(i) {
          if (isTRUE(r$drop_quartiles[i])) {
            q_na
          } else {
            d <- dept_rates |> dplyr::filter(.data$factor == r$factor[i])
            .order_statistic_quartile_ci(d$events, d$patient_days,
                                         multiplier = 100)
          }
        }))
      else dplyr::slice(q_na, 0L))

    r <- r |>
      dplyr::left_join(q_cis, by = "factor") |>
      dplyr::select(!"drop_quartiles") |>
      add_class("neoipcr_tbl_udr_ref")
  }

  expected_levels <- c(
    "cvc","pvc",
    "vs","inv","niv",
    "ab","a","w","r",
    "human_milk","probiotic","kangaroo_care")

  missing <- setdiff(expected_levels, r$factor)
  if(length(missing) > 0) {
    # Every level absent from the data still prints its row: a 0 over the
    # denominator that is the same for every level of this table, wired as
    # its sibling would be - the AWaRe rows on the day-count family, the
    # others on the share family. The row was not there to be given the
    # quartiles, so it carries the open bounds and the no-note of a row
    # without them.
    r <- r |>
    dplyr::bind_rows(
      dplyr::bind_cols(
        tibble::tibble(factor = missing, n = 0L),
        dplyr::bind_rows(lapply(missing, \(f)
          .wired_rate_figure(rep(0, length(cluster_days)), cluster_days,
                             multiplier = 100, role = wired_role,
                             counts_days = TRUE, kish = kish,
                             family = if (f %in% aware_facs) "poisson" else "binomial")))))
    if (include_quartiles)
      r <- r |>
        dplyr::mutate(
          q1_ci_lower_open = tidyr::replace_na(.data$q1_ci_lower_open, TRUE),
          q1_ci_upper_open = tidyr::replace_na(.data$q1_ci_upper_open, TRUE),
          q2_ci_lower_open = tidyr::replace_na(.data$q2_ci_lower_open, TRUE),
          q2_ci_upper_open = tidyr::replace_na(.data$q2_ci_upper_open, TRUE),
          q3_ci_lower_open = tidyr::replace_na(.data$q3_ci_lower_open, TRUE),
          q3_ci_upper_open = tidyr::replace_na(.data$q3_ci_upper_open, TRUE),
          q1_zero_note = tidyr::replace_na(.data$q1_zero_note, FALSE))
  }

  r |>
    dplyr::mutate(factor = factor(.data$factor, levels = expected_levels)) |>
    dplyr::arrange(.data$factor) |>
    cache(x, cache_key)
}

#' Get the antibiotic utilization table with ATC5/substance-level rates
#'
#' @param x The data set which can be either a neoipcr_ds or a neoipcr_rep_ds
#'  object. In case of a neoipcr_rep_ds it has to be a neoipcr_ref_ds if
#'  include_quartiles is TRUE.
#' @param use_cache Use the cache. Ignored if x is a neoipcr_rep_ds object
#' @param include_quartiles Choose the table's clustering: TRUE builds the
#'  reference table, whose figures are pooled over the departments and whose
#'  quartile columns (q1, q2, and q3) rest on them; FALSE builds a department's
#'  own table, pooled over its stays and clustered by patient, without those
#'  columns. FALSE is what a department-level report asks for.
#'
#' @returns A table with a row for each substance and, above its substances,
#'  one for each ATC5 group (`row_id`, `row_type`, `atc5_group`, AWaRe
#'  `aware`): `n`, the recorded days, and the wired figure for the chosen
#'  clustering - `pooled`, the rate per 100 patient-days; its interval
#'  `ci_lower` and `ci_upper`, the exact Clopper-Pearson bounds on effective
#'  days for the substance rows and the exact gamma bounds for the ATC5
#'  headers, which count a shared day once per substance and answer to no
#'  whole, `NA` with `no_interval` TRUE where the figure carries none;
#'  `effective_value`, the days divided by the row's design effect, the
#'  quantity the flags test; `ci_df`; and the flags `sparse_data` and
#'  `df_low`, and `few_patients` and `n_contributing_patients`, which are
#'  only meaningful in a department's own table - `FALSE` and `NA` in a
#'  reference's. With `include_quartiles` the departments' quartiles `q1`,
#'  `q2`, and `q3`, their order-statistic intervals
#'  `q1_ci_lower` to `q3_ci_upper` (an open side `NA` with its flag among
#'  `q1_ci_lower_open` to `q3_ci_upper_open` TRUE), the `q1_zero_note`, and
#'  the department counts `zero_departments` and `entering_departments`.
#' @export
get_antibiotic_utilization_table <- function(
    x, use_cache = TRUE, include_quartiles = TRUE) {
  cache_key <- "antibiotic_utilization_table"
  if (!is.null(r <- x |> check_ds_and_try_get_table(
    cache_key, use_cache, include_quartiles)))
    return(r)

  x <- .without_unmeasurable_stays(x)
  # ATC5-level totals
  atc5_totals <- summarise_substance_days(x, level = "atc5", use_cache = use_cache) |>
    dplyr::rename(n = "days") |>
    dplyr::mutate(
      row_id = .data$code,
      atc5_group = .data$code,
      row_type = factor("atc5", levels = c("atc5", "substance")),
      aware = factor(NA_character_,
                     levels = c("WHO_AWARE_ACCESS", "WHO_AWARE_WATCH",
                                "WHO_AWARE_RESERVE")))

  # Substance-level totals
  substance_totals <- summarise_substance_days(
    x, level = "substance", use_cache = use_cache) |>
    dplyr::rename(n = "days") |>
    dplyr::inner_join(
      x$metadata$antimicrobialSubstances |>
        dplyr::select(tidyselect::all_of(c("code", "WHO_AWARE", "ATC5"))),
      dplyr::join_by("code")) |>
    dplyr::mutate(
      row_id = .data$code,
      atc5_group = as.character(.data$ATC5),
      row_type = factor("substance", levels = c("atc5", "substance")),
      aware = .data$WHO_AWARE) |>
    dplyr::select(!c("WHO_AWARE", "ATC5"))

  # The clusters of every row's figure: the departments for a reference
  # table, whose figures are pooled over departments and whose quartiles
  # rest on them, and the patients for a department's own table, whose
  # clustering the interval corrects for is the days within its patients.
  # A reference pooled from a single department is pooled still, so the
  # reference table decides, not how many departments the data holds.
  reference <- include_quartiles
  # A department of no risk time enters nothing: its rate is 0/0, which the
  # quartiles refuse, and the engine drops a zero denominator anyway.
  departments <- get_risk_time(
    x, group_cols = "enrollment_department_key", use_cache = use_cache) |>
    dplyr::filter(.data$patient_days > 0)
  cluster_col <- if (reference) "enrollment_department_key" else "patient_key"
  clusters <- if (reference)
    departments
    else get_risk_time(x, group_cols = "patient_key", use_cache = use_cache) |>
      # Stays whose patient-days are missing left with
      # .without_unmeasurable_stays() before either role was built; a stay of
      # no risk time enters no figure here as in the reference role, and the
      # engine drops a zero denominator anyway.
      dplyr::filter(.data$patient_days > 0)
  cluster_days <- clusters$patient_days
  kish <- if (!reference && any(cluster_days > 0))
    .kish_effective_number(cluster_days[cluster_days > 0]) else NULL
  wired_role <- if (reference) "reference" else "own"

  # Combine, compute rates over the wired engine per row
  totals <- dplyr::bind_rows(atc5_totals, substance_totals) |>
    dplyr::filter(.data$n > 0L)
  rows <- unique(totals$row_id)

  # The numerator per cluster and row, zero where a cluster used none.
  # Substance codes and ATC5 group codes never collide - a substance code is
  # its group's code plus two more characters - so a row arrives once per
  # cluster, which the grouping pins rather than merges.
  cluster_num <- dplyr::bind_rows(
    summarise_substance_days(
      x, level = "atc5", group_cols = cluster_col, use_cache = use_cache) |>
      dplyr::rename(y = "days", row_id = "code"),
    summarise_substance_days(
      x, level = "substance", group_cols = cluster_col, use_cache = use_cache) |>
      dplyr::rename(y = "days", row_id = "code")) |>
    dplyr::group_by(.data$row_id,
                    dplyr::across(tidyselect::all_of(cluster_col))) |>
    dplyr::summarise(y = dplyr::first(.data$y), .groups = "drop")
  grid <- if (length(rows) > 0L)
    tidyr::expand_grid(row_id = rows,
                       !!cluster_col := clusters[[cluster_col]]) |>
      dplyr::left_join(cluster_num, by = c("row_id", cluster_col)) |>
      dplyr::mutate(y = tidyr::replace_na(.data$y, 0L))
  # A single substance runs at most on every patient-day, so its row answers
  # to the 100 per 100 patient-days' whole and takes the share family: the
  # binomial design effect and the Clopper-Pearson interval, whose bounds
  # stand inside that whole (§13.1.4 item 3). An ATC5 header sums its
  # substances' days, which count a shared day once per substance, so the
  # header's figure can pass the whole; it keeps the day-count family, the
  # Poisson design effect and the gamma interval, free to pass it.
  atc5_rows <- unique(atc5_totals$row_id)
  wired <- if (length(rows) > 0L)
    dplyr::bind_cols(
      tibble::tibble(row_id = rows),
      dplyr::bind_rows(lapply(rows, \(id)
        .wired_rate_figure(grid$y[grid$row_id %in% id], cluster_days,
                           multiplier = 100, role = wired_role,
                           counts_days = TRUE, kish = kish,
                           family = if (id %in% atc5_rows) "poisson" else "binomial"))))
    else .wired_figure_columns("row_id")

  r <- totals |>
    dplyr::full_join(wired, dplyr::join_by("row_id"))

  if (include_quartiles) {
    # Department-level aggregation for quartiles: every department enters
    # every row, at zero use where it used none.
    dept_substance <- summarise_substance_days(
      x, level = "substance", group_cols = "enrollment_department_key",
      use_cache = use_cache) |>
      dplyr::rename(n = "days", row_id = "code")

    dept_atc5 <- summarise_substance_days(
      x, level = "atc5", group_cols = "enrollment_department_key",
      use_cache = use_cache) |>
      dplyr::rename(n = "days", row_id = "code")

    dept_rates <- tidyr::expand_grid(
        row_id = rows,
        enrollment_department_key = departments$enrollment_department_key) |>
      dplyr::left_join(
        dplyr::bind_rows(dept_substance, dept_atc5) |>
          dplyr::select("row_id", "enrollment_department_key", "n") |>
          dplyr::group_by(.data$row_id, .data$enrollment_department_key) |>
          dplyr::summarise(n = dplyr::first(.data$n), .groups = "drop"),
        by = c("row_id", "enrollment_department_key")) |>
      dplyr::mutate(n = tidyr::replace_na(.data$n, 0L))

    dept_patient_days <- departments |>
      dplyr::select("enrollment_department_key", "patient_days")

    dept_rates <- dept_rates |>
      dplyr::inner_join(
        dept_patient_days, dplyr::join_by("enrollment_department_key")) |>
      dplyr::mutate(rate = .data$n / .data$patient_days * 100)

    n_deps <- nrow(dept_patient_days)
    median_patient_days <- stats::median(dept_patient_days$patient_days)

    # Compute quartiles per row_id
    quartiles <- dept_rates |>
      dplyr::group_by(.data$row_id) |>
      dplyr::reframe(
        q = list(stats::quantile(.data$rate, probs = quartile_probs,
                                 names = FALSE))) |>
      tidyr::unnest_wider("q", names_sep = "") |>
      ensure_quartile_cols()

    r <- r |>
      dplyr::left_join(quartiles, dplyr::join_by("row_id")) |>
      dplyr::mutate(
        drop_quartiles = tidyr::replace_na(
          n_deps < 5 | round(100 / .data$pooled) >= median_patient_days,
          TRUE),
        q1 = dplyr::if_else(.data$drop_quartiles, NA, .data$q1),
        q2 = dplyr::if_else(.data$drop_quartiles, NA, .data$q2),
        q3 = dplyr::if_else(.data$drop_quartiles, NA, .data$q3))

    # Order-statistic intervals for the quartiles: the bounds are ranks of
    # the entering departments' rates, open where the rank does not exist.
    q_na <- .open_quartile_storage()
    q_cis <- dplyr::bind_cols(
      tibble::tibble(row_id = r$row_id),
      if (nrow(r) > 0L)
        dplyr::bind_rows(lapply(seq_len(nrow(r)), function(i) {
          if (isTRUE(r$drop_quartiles[i])) {
            q_na
          } else {
            d <- dept_rates |> dplyr::filter(.data$row_id %in% r$row_id[i])
            .order_statistic_quartile_ci(d$n, d$patient_days,
                                         multiplier = 100)
          }
        }))
      else dplyr::slice(q_na, 0L))

    r <- r |>
      dplyr::left_join(q_cis, by = "row_id") |>
      dplyr::select(!"drop_quartiles")
  }

  # Sort: by ATC5 group, then ATC5 header before substances, then by code
  r |>
    dplyr::arrange(.data$atc5_group, .data$row_type, .data$row_id) |>
    dplyr::select("row_id", "atc5_group", "row_type", "display_name", "aware",
                  "n", "pooled", "ci_lower", "ci_upper", "effective_value",
                  "ci_df", "no_interval", "sparse_data", "df_low",
                  "few_patients", "n_contributing_patients",
                  tidyselect::any_of(c("q1", "q2", "q3",
                    "q1_ci_lower", "q1_ci_upper",
                    "q2_ci_lower", "q2_ci_upper",
                    "q3_ci_lower", "q3_ci_upper",
                    "q1_ci_lower_open", "q1_ci_upper_open",
                    "q2_ci_lower_open", "q2_ci_upper_open",
                    "q3_ci_lower_open", "q3_ci_upper_open",
                    "q1_zero_note", "zero_departments",
                    "entering_departments"))) |>
    cache(x, cache_key)
}

# The surgical counts of `x`: one row `overall` over every placed
# procedure, then one row per procedure category the dataset places.
.surgery_counts <- function(x, use_cache = TRUE) {
  tibble::tibble(
    pro_cat = "overall",
    n = get_procedures(x, use_cache = use_cache) |>
      dplyr::pull()) |>
    dplyr::bind_rows(
      get_procedures(
        x,
        group_cols = "pro_cat",
        use_cache = use_cache)
    )
}

#' Get the table with rates of surgical procedures
#'
#' @param x A `neoipcr_ds` dataset.
#' @param use_cache Use the per-dataset cache to short-circuit recomputation.
#'
#' @returns A tibble of surgical-procedure rates per category (`pro_cat`):
#'  `n`, the procedures counted - the dataset filter's orphan cascade ties
#'  every procedure to a surviving event, its event to a surviving
#'  enrollment, so this is exactly the set of procedures the figure divides -
#'  and the wired figure for a department's own table, clustered by patient -
#'  `pooled`, the procedures per 100 patients;
#'  its exact gamma interval `ci_lower` and `ci_upper` (`NA` on a row whose
#'  figure carries no interval, which `no_interval` then says);
#'  `effective_value`, the procedures divided by the row's design effect,
#'  the quantity the flags test; `ci_df`; the flag `no_interval`; and the
#'  flags `sparse_data`, `df_low`, and `few_patients` with
#'  `n_contributing_patients`, the patients that contribute a positive
#'  denominator of the row.
#' @export
get_surgery_rate_table <- function(x, use_cache = TRUE) {
  # ToDo: Class for unit dataset
  check_neoipcr_ds(x)

  # if(is_neoipcr_ref_ds(x))
  #   return(x$surgery_rate_table)

  cache_key <- paste0("surgery_rate_table.v", .surgical_definitions_version())
  if(use_cache && !is.null(r <- get_cached(x, cache_key)))
    return(r)

  # Behind the cache lookup, as the refusal in
  # check_ds_and_try_get_table() is: the refusal guards
  # recomputation, not a stored result, so a table already computed
  # for the dataset is served even when its events lack the pair.
  assert_hierarchy_pair(x, fn_name = "get_surgery_rate_table")

  r <- .surgery_counts(x, use_cache)
  # The printed count and the figure's numerator divide the same procedures:
  # the import's orphan cascade in apply_postfilter() ties every surgery form
  # to a surviving event and every event to a surviving enrollment and
  # patient, so a procedure's patient holds an enrollment and is of the risk
  # population the figure clusters over. The table divides patients, not
  # patient-days, so the exclusion of unmeasurable stays that the
  # day-denominator tables apply stands nowhere in its pipeline and cannot
  # pull the two counts apart.
  # The clusters of a department's own figure: its patients, each holding
  # one patient of the row's denominator - the procedures cluster within the
  # patient operated on more than once.
  patients <- get_risk_population(
    x, group_cols = "patient_key", use_cache = use_cache)
  pat_keys <- patients$patient_key
  cluster_weight <- patients$n_patients
  proc_by_patient <- get_procedures(
    x, group_cols = "patient_key", use_cache = use_cache)
  proc_by_patient_cat <- get_procedures(
    x, group_cols = c("patient_key", "pro_cat"), use_cache = use_cache)
  y_of <- function(pro_cat) {
    if (identical(pro_cat, "overall")) {
      held <- stats::setNames(proc_by_patient$n, proc_by_patient$patient_key)
    } else {
      rows <- proc_by_patient_cat[
        as.character(proc_by_patient_cat$pro_cat) == pro_cat, ]
      held <- stats::setNames(rows$n, rows$patient_key)
    }
    v <- held[as.character(pat_keys)]
    as.numeric(ifelse(is.na(v), 0L, v))
  }
  # `.surgery_counts()` always carries the `overall` row, so there is a
  # figure to compute for every row.
  r <- r |>
    dplyr::bind_cols(
      dplyr::bind_rows(lapply(as.character(r$pro_cat), \(k)
        .wired_rate_figure(y_of(k), cluster_weight, multiplier = 100,
                           role = "own", family = "poisson")))) |>
    add_class("neoipcr_tbl_sr") |>
    cache(x, cache_key)
  r
}


#' Get the reference table with rates of surgical procedures
#'
#' @param ref The reference data set which can be either a neoipcr_ref_ds or a
#'  neoipcr_ds object
#' @param use_cache Use the cache. Ignored if ref is a neoipcr_ref_ds object
#'
#' @returns A table containing the reference rates of surgical procedures:
#'  `n`, the procedures counted, and the wired pooled figure clustered by
#'  department - `pooled`, `ci_lower` and `ci_upper` (a pooled 0 stores no
#'  limits and says so with `no_interval`), `effective_value`, `ci_df`, and
#'  the flags `no_interval`, `sparse_data` and `df_low`, with `few_patients`
#'  and `n_contributing_patients` `FALSE` and `NA`; the departments' quartiles
#'  `q1`, `q2`, and `q3` with their order-statistic intervals
#'  `q1_ci_lower` to `q3_ci_upper` (an open side `NA` with its flag among
#'  `q1_ci_lower_open` to `q3_ci_upper_open` TRUE), the `q1_zero_note`, and
#'  the department counts `zero_departments` and `entering_departments`.
#' @export
get_ref_surgery_rate_table <- function(ref, use_cache = TRUE) {
  check_neoipcr_ds_or_ref_ds(ref)

  if(is_neoipcr_ref_ds(ref))
    return(ref$surgery_rate_table)

  cache_key <- paste0("ref_surgery_rate_table.v",
                      .surgical_definitions_version())
  if(use_cache && !is.null(r <- get_cached(ref, cache_key)))
    return(r)

  assert_hierarchy_pair(ref, fn_name = "get_ref_surgery_rate_table")

  pats_per_dept <- ref |>
    get_risk_population(
      group_cols = "enrollment_department_key",
      use_cache = use_cache) |>
    dplyr::select("enrollment_department_key", "n_patients")

  n_deps <- nrow(pats_per_dept)
  median_patients <- stats::median(dplyr::pull(pats_per_dept, "n_patients"))

  r <- .surgery_counts(ref, use_cache)

  # Department-level procedure data: one row per department and category.
  # A category a department never operated counts in that department with
  # no procedure of its own: the category's figure divides by its patients
  # too, and the quartiles and their interval rank one and the same set of
  # departments, every one that holds patients.
  observed <- get_procedures(
    ref,
    group_cols = c("enrollment_department_key", "pro_cat"),
    use_cache = use_cache) |>
    dplyr::mutate(pro_cat = as.character(.data$pro_cat))
  dept_rates <- tidyr::expand_grid(
      pats_per_dept,
      pro_cat = unique(c(observed$pro_cat, "overall"))) |>
    dplyr::left_join(
      dplyr::bind_rows(
        observed,
        get_procedures(
          ref,
          group_cols = "enrollment_department_key",
          use_cache = use_cache) |>
          dplyr::mutate(pro_cat = "overall")),
      dplyr::join_by("enrollment_department_key", "pro_cat")) |>
    dplyr::mutate(
      n = tidyr::replace_na(.data$n, 0L),
      pooled = .data$n / .data$n_patients * 100)

  # `.surgery_counts()` always carries the `overall` row, so there is a
  # figure to compute for every row. The printed `n` is what the pooled
  # figure divides, for the reason stated in get_surgery_rate_table().
  r <- r |>
    dplyr::bind_cols(
      dplyr::bind_rows(lapply(as.character(r$pro_cat), \(k) {
        d <- dept_rates |>
          dplyr::filter(.data$pro_cat == k, .data$n_patients > 0)
        .wired_rate_figure(as.numeric(d$n), d$n_patients,
                           multiplier = 100, role = "reference",
                           family = "poisson")
      })))

  # Open-sided quartile storage for every row the gate below drops, for the
  # rows the department-level path never reaches, and for a dataset whose
  # departments hold no patient.
  q_na <- .open_quartile_storage(with_values = TRUE)

  # The pivot chain below names a quartile column after its procedure
  # category, `<category>_q1`, but `pivot_wider()` names a single-column
  # `values_from` result by the `names_from` values alone: with one category
  # - an untested dataset's lone overall row - the quartile pivot would
  # yield bare `q1` columns without the category prefix, and the following
  # `pivot_longer()` would match nothing. Those quartiles go to the
  # open-sided storage instead.
  if (n_deps > 0L && dplyr::n_distinct(dept_rates$pro_cat) > 1L) {
    # Compute quartiles from dept-level rates
    quartiles <- dept_rates |>
      dplyr::select(!c("n","n_patients")) |>
      tidyr::pivot_wider(
        names_from = "pro_cat",
        values_from = "pooled",
        values_fill = 0) |>
      dplyr::select(!"enrollment_department_key") |>
      dplyr::reframe(
        dplyr::across(
          tidyselect::everything(),
          ~stats::quantile(.x, prob = c(.25,.5,.75), na.rm = TRUE))) |>
      dplyr::bind_cols(tibble::tibble(name = c("q1","q2","q3"))) |>
      tidyr::pivot_wider(values_from = !"name") |>
      tidyr::pivot_longer(
        tidyselect::everything(),
        names_pattern = "^(.+)_(q(?:1|2|3))$",
        names_to = c("pro_cat",".value"))

    r <- r |>
      dplyr::left_join(quartiles, dplyr::join_by("pro_cat")) |>
      dplyr::mutate(
        drop_quartiles = tidyr::replace_na(
          n_deps < 5 | round(100 / .data$pooled) >= median_patients,
          TRUE),
        q1 = dplyr::if_else(
          .data$drop_quartiles,
          NA,
          .data$q1),
        q2 = dplyr::if_else(
          .data$drop_quartiles,
          NA,
          .data$q2),
        q3 = dplyr::if_else(
          .data$drop_quartiles,
          NA,
          .data$q3))

    # Order-statistic intervals for the quartiles: the bounds are ranks of
    # the entering departments' rates, open where the rank does not exist.
    q_cis <- dplyr::bind_cols(
      tibble::tibble(pro_cat = r$pro_cat),
      if (nrow(r) > 0L)
        dplyr::bind_rows(lapply(seq_len(nrow(r)), function(i) {
          if (isTRUE(r$drop_quartiles[i])) {
            q_na |> dplyr::select(!c("q1", "q2", "q3"))
          } else {
            d <- dept_rates |>
              dplyr::filter(.data$pro_cat == r$pro_cat[i],
                            .data$n_patients > 0)
            .order_statistic_quartile_ci(as.numeric(d$n), d$n_patients,
                                         multiplier = 100)
          }
        }))
      else dplyr::slice(q_na, 0L))

    r <- r |>
      dplyr::left_join(q_cis, by = "pro_cat") |>
      dplyr::select(!"drop_quartiles")
  } else {
    r <- r |>
      dplyr::bind_cols(
        if (nrow(r) > 0L) q_na else dplyr::slice(q_na, 0L))
  }

  r |>
    add_class("neoipcr_tbl_sr_ref") |>
    cache(ref, cache_key)
}

#' Get the table with incidence density rates of the infections with time
#'  dependent risks
#'
#' @param x The data set which can be either a neoipcr_ds or a neoipcr_rep_ds
#'  object. In case of a neoipcr_rep_ds it has to be a neoipcr_ref_ds if
#'  include_quartiles is TRUE.
#' @param use_cache Use the cache. Ignored if x is a neoipcr_rep_ds object
#' @param include_quartiles Choose the table's clustering: TRUE builds the
#'  reference table, whose figures are pooled over the departments and whose
#'  quartile columns (q1, q2, and q3) rest on them; FALSE builds a department's
#'  own table, pooled over its stays and clustered by patient, without those
#'  columns. FALSE is what a department-level report asks for.
#'
#' @returns A table with a row for each infection type (`inf`: `si`, `bsi`,
#'  `hap`, `nec`): `n`, the infections counted, and the wired figure for the
#'  chosen clustering - `pooled`, the density per 1000 patient-days; its
#'  exact gamma interval `ci_lower` and `ci_upper`, `NA` with `no_interval`
#'  TRUE where the figure carries none; `effective_value`, the infections
#'  divided by the row's design effect, the quantity the flags test;
#'  `ci_df`; and the flags `sparse_data` and `df_low`, with `few_patients`
#'  and `n_contributing_patients` only meaningful in a department's own
#'  table - `FALSE` and `NA` in a reference's. With `include_quartiles` the
#'  departments' quartiles `q1`, `q2`, and `q3`, their
#'  order-statistic intervals `q1_ci_lower` to `q3_ci_upper` (an open side
#'  `NA` with its flag among `q1_ci_lower_open` to `q3_ci_upper_open` TRUE),
#'  the `q1_zero_note`, and the department counts `zero_departments` and
#'  `entering_departments`.
#' @export
get_incidence_density_rate_table <- function(
    x, use_cache = TRUE, include_quartiles = TRUE) {
  cache_key <- "incidence_density_rate_table"
  if(!is.null(r <- x |> check_ds_and_try_get_table(
    cache_key, use_cache, include_quartiles)))
    return(r)

  x <- .without_unmeasurable_stays(x)
  expected_levels <- c("si","bsi","hap","nec")
  # The clusters of every row's figure, as in the usage table: departments
  # for a reference table, whose figures are pooled even from a single
  # department, and patients for a department's own one.
  reference <- include_quartiles
  # A department of no risk time enters nothing: its rate is 0/0, which the
  # quartiles refuse, and the engine drops a zero denominator anyway.
  departments <- get_risk_time(
    x, group_cols = "enrollment_department_key", use_cache = use_cache) |>
    dplyr::filter(.data$patient_days > 0)
  group_col <- if (reference) "enrollment_department_key" else "patient_key"
  days_by_cluster <- if (reference)
    departments
    else get_risk_time(x, group_cols = "patient_key", use_cache = use_cache)
  wired_role <- if (reference) "reference" else "own"

  events_by_cluster <- x |>
    get_incidence_density_rates(group_cols = group_col,
                                use_cache = use_cache) |>
    dplyr::filter(!is.na(.data$inf)) |>
    dplyr::select(tidyselect::all_of(c(group_col, "inf", "n")))
  # Every cluster times every infection type, the clusters that hold no
  # infection of a type entered for it at 0.
  rates_by_cluster <- tidyr::expand_grid(
      !!group_col := days_by_cluster[[group_col]],
      inf = expected_levels) |>
    dplyr::left_join(events_by_cluster, by = c(group_col, "inf")) |>
    dplyr::mutate(
      n = as.integer(tidyr::replace_na(.data$n, 0L))) |>
    dplyr::inner_join(
      days_by_cluster |>
        dplyr::select(tidyselect::all_of(c(group_col, "patient_days"))),
      by = group_col)

  infs <- unique(rates_by_cluster$inf)
  wired <- if (length(infs) > 0L)
    dplyr::bind_cols(
      tibble::tibble(inf = infs),
      dplyr::bind_rows(lapply(infs, \(i) {
        j <- rates_by_cluster$inf == i
        # The figure, and the count beside it, cover exactly the clusters
        # with a denominator to divide by: the count of a cluster with no
        # risk time divides nothing, so it enters the row no more than its
        # zero days do.
        kept <- j & rates_by_cluster$patient_days > 0
        dplyr::bind_cols(
          tibble::tibble(
            n_row = as.integer(sum(rates_by_cluster$n[kept]))),
          .wired_rate_figure(as.numeric(rates_by_cluster$n[kept]),
                             rates_by_cluster$patient_days[kept],
                             multiplier = 1000, role = wired_role))
      })))
    else if (nrow(events_by_cluster) > 0L)
      # No cluster holds any risk time, so no figure has a denominator:
      # the types with events take the engine's figure-less state and the
      # count beside it, like the clusters of zero days in the branch
      # above - their events stand on nothing to divide by.
      dplyr::bind_cols(
        tibble::tibble(inf = unique(events_by_cluster$inf), n_row = 0L),
        dplyr::slice(
          .wired_rate_figure(numeric(0), numeric(0),
                             multiplier = 1000, role = wired_role),
          rep(1L, length(unique(events_by_cluster$inf)))))
    else dplyr::bind_cols(
      .wired_figure_columns("inf"),
      tibble::tibble(n_row = integer(0)))

  r <- x |>
    get_incidence_density_rates(use_cache = use_cache) |>
    dplyr::select(!"rate") |>
    dplyr::full_join(wired, dplyr::join_by("inf")) |>
    dplyr::select(!"patient_days") |>
    # A type the data holds none of still prints its row: its count is 0,
    # not missing, over the wired figure the grid gave it.
    dplyr::mutate(n = as.integer(dplyr::coalesce(.data$n_row, .data$n, 0L))) |>
    dplyr::select(-"n_row") |>
    add_class("neoipcr_tbl_idr")

  if(include_quartiles) {
    # Calculate quartiles only when needed; they rest on the departments,
    # whether or not the row figures cluster by them.
    pat_days <- departments$patient_days
    n_deps <- length(pat_days)
    median_patient_days <- stats::median(pat_days)

    dept_rates <- tidyr::expand_grid(
        enrollment_department_key = departments$enrollment_department_key,
        inf = expected_levels) |>
      dplyr::left_join(
        x |>
          get_incidence_density_rates(
            group_cols = "enrollment_department_key",
            use_cache = use_cache) |>
          dplyr::filter(!is.na(.data$inf)) |>
          dplyr::select(tidyselect::all_of(
            c("enrollment_department_key", "inf", "n"))),
        by = c("enrollment_department_key", "inf")) |>
      dplyr::mutate(
        n = as.integer(tidyr::replace_na(.data$n, 0L))) |>
      dplyr::inner_join(
        departments |>
          dplyr::select("enrollment_department_key", "patient_days"),
        by = "enrollment_department_key") |>
      dplyr::mutate(rate = .data$n / .data$patient_days * 1000)

    r <- r |>
      dplyr::full_join(
        dept_rates |>
          dplyr::group_by(.data$inf) |>
          dplyr::summarise(
            q = list(
              stats::quantile(
                .data$rate,
                probs = quartile_probs,
                names = FALSE))) |>
          tidyr::unnest_wider("q", names_sep = ""),
        dplyr::join_by("inf")) |>
      ensure_quartile_cols() |>
      dplyr::mutate(
        drop_quartiles = tidyr::replace_na(
          n_deps < 5 | round(1000 / .data$pooled) >= median_patient_days,
          TRUE),
        q1 = dplyr::if_else(
          .data$drop_quartiles,
          NA,
          .data$q1),
        q2 = dplyr::if_else(
          .data$drop_quartiles,
          NA,
          .data$q2),
        q3 = dplyr::if_else(
          .data$drop_quartiles,
          NA,
          .data$q3))

    # Order-statistic intervals for the quartiles: the bounds are ranks of
    # the entering departments' rates, open where the rank does not exist.
    q_na <- .open_quartile_storage()
    q_cis <- dplyr::bind_cols(
      tibble::tibble(inf = r$inf),
      if (nrow(r) > 0L)
        dplyr::bind_rows(lapply(seq_len(nrow(r)), function(i) {
          if (isTRUE(r$drop_quartiles[i])) {
            q_na
          } else {
            d <- dept_rates |> dplyr::filter(.data$inf == r$inf[i])
            .order_statistic_quartile_ci(d$n, d$patient_days,
                                         multiplier = 1000)
          }
        }))
      else dplyr::slice(q_na, 0L))

    r <- r |>
      dplyr::left_join(q_cis, by = "inf") |>
      dplyr::select(!"drop_quartiles") |>
      add_class("neoipcr_tbl_idr_ref")
  }

  missing <- setdiff(expected_levels, r$inf)
  if(length(missing) > 0) {
    # Every infection type absent from the data still prints its row: a 0
    # over the denominator that is the same for every type.
    zero_figure <- .wired_rate_figure(
      rep(0, length(days_by_cluster$patient_days)),
      days_by_cluster$patient_days,
      multiplier = 1000, role = wired_role)
    r <- r |>
    dplyr::bind_rows(
      dplyr::bind_cols(
        tibble::tibble(inf = missing, n = 0L),
        dplyr::slice(zero_figure, rep(1L, length(missing)))))
    if (include_quartiles)
      # The absent type's quartiles stand unknown, which the open-side
      # flags say rather than bare NA, as elsewhere in these tables.
      r <- r |>
        dplyr::mutate(
          dplyr::across(
            tidyselect::any_of(c("q1_ci_lower_open", "q1_ci_upper_open",
                                 "q2_ci_lower_open", "q2_ci_upper_open",
                                 "q3_ci_lower_open", "q3_ci_upper_open")),
            ~tidyr::replace_na(.x, TRUE)),
          dplyr::across(
            tidyselect::any_of("q1_zero_note"),
            ~tidyr::replace_na(.x, FALSE)))
  }

  r |>
    dplyr::mutate(
      inf = factor(.data$inf, levels = expected_levels)) |>
    dplyr::arrange(.data$inf) |>
    cache(x, cache_key)
}

#' Get the table with device associated incidence density rates of the
#'  infections with device associated risks
#'
#' @param x The data set which can be either a neoipcr_ds or a neoipcr_rep_ds
#'  object. In case of a neoipcr_rep_ds it has to be a neoipcr_ref_ds if
#'  include_quartiles is TRUE.
#' @param use_cache Use the cache. Ignored if x is a neoipcr_rep_ds object
#' @param include_quartiles Choose the table's clustering: TRUE builds the
#'  reference table, whose figures are pooled over the departments and whose
#'  quartile columns (q1, q2, and q3) rest on them; FALSE builds a department's
#'  own table, clustered by patient, without those columns. FALSE is what
#'  a department-level report asks for.
#'
#' @returns A table containing device associated incidence density rates of the
#'  infections with device associated risks: `n`, the device-associated
#'  infections counted, and the wired figure for the row's role - `pooled`,
#'  the infections per 1000 device-days, its exact interval `ci_lower` and
#'  `ci_upper`, `effective_value`, `ci_df`, and the flags `no_interval`,
#'  `sparse_data`, and `df_low`, with `few_patients` and
#'  `n_contributing_patients` only
#'  meaningful in a department's own table - `FALSE` and `NA` in a
#'  reference's. With `include_quartiles` the departments' quartiles `q1`,
#'  `q2`, and `q3`, their order-statistic intervals `q1_ci_lower` to
#'  `q3_ci_upper` (an open side `NA` with its flag among
#'  `q1_ci_lower_open` to `q3_ci_upper_open` TRUE), the `q1_zero_note`, and
#'  the department counts `zero_departments` and `entering_departments`.
#' @export
get_dev_ass_incidence_density_rate_table <- function(
    x, use_cache = TRUE, include_quartiles = TRUE) {
  cache_key <- "dev_ass_incidence_density_rate_table"
  if(!is.null(r <- x |> check_ds_and_try_get_table(
    cache_key, use_cache, include_quartiles)))
    return(r)

  x <- .without_unmeasurable_stays(x)
  # The clusters of every row's figure, as in the usage table: departments
  # for a reference table, whose figures are pooled even from a single
  # department, and patients for a department's own one. A device row
  # counts events over device-days, so each cluster enters with its days of
  # that device; clusters with none of it hold nothing of the row, and the
  # engine drops them. Its numerator counts events, not days, so its design
  # effect without one of its own to rest on is 1 (§13.1.4 item 4).
  reference <- include_quartiles
  wired_role <- if (reference) "reference" else "own"
  cluster_col <- if (reference) "enrollment_department_key" else "patient_key"
  rates_by_cluster <- x |>
    get_dev_ass_incidence_density_rates(
      group_cols = cluster_col, use_cache = use_cache)

  r <- x |>
    get_dev_ass_incidence_density_rates(use_cache = use_cache)

  devs <- unique(rates_by_cluster$dev)
  wired <- if (length(devs) > 0L)
    dplyr::bind_cols(
      tibble::tibble(dev = devs),
      dplyr::bind_rows(lapply(devs, \(d) {
        j <- rates_by_cluster$dev == d
        # The figure covers exactly the clusters with device-days to divide
        # by: an infection of a cluster without any enters no rate.
        kept <- rates_by_cluster$days[j] > 0
        cluster_days <- rates_by_cluster$days[j][kept]
        .wired_rate_figure(
          as.numeric(rates_by_cluster$n[j][kept]), cluster_days,
          multiplier = 1000, role = wired_role)
      })))
    else .wired_figure_columns("dev")

  # The printed count covers exactly the clusters the figure divides -
  # those with device-days to divide by, as [.wired_rate_figure()] takes
  # them - so an infection of a cluster without any enters neither the rate
  # nor the count, as in [.infectious_agent_rate_columns()].
  n_kept <- rates_by_cluster |>
    dplyr::filter(.data$days > 0) |>
    dplyr::summarise(n_kept = sum(.data$n), .by = "dev")
  r <- r |>
    dplyr::select(!c("rate", "days")) |>
    dplyr::full_join(wired, dplyr::join_by("dev")) |>
    dplyr::mutate(n = dplyr::coalesce(
      n_kept$n_kept[match(as.character(.data$dev), n_kept$dev)], 0L)) |>
    add_class("neoipcr_tbl_daidr")

  if(include_quartiles) {
    dev_days <- x |>
      get_risk_time(
        group_cols = "enrollment_department_key",
        use_cache = use_cache) |>
      dplyr::select(
        tidyselect::any_of(
          c("enrollment_department_key","cvc"="cvc_days","pvc"="pvc_days",
            "vs"="vs_days","inv"="inv_days","niv"="niv_days")))

    dep_stats <- dev_days |>
      tidyr::pivot_longer(
        cols = !"enrollment_department_key", names_to = "dev") |>
      dplyr::filter(.data$value > 0) |>
      dplyr::group_by(.data$dev) |>
      dplyr::summarise(n_deps = dplyr::n()) |>
      dplyr::inner_join(
        dev_days |>
          dplyr::select(!"enrollment_department_key") |>
          dplyr::summarise(dplyr::across(tidyselect::everything(), stats::median)) |>
          tidyr::pivot_longer(
            cols = tidyselect::everything(),
            names_to = "dev",
            values_to = "median"),
        dplyr::join_by("dev")
      )

    dept_rates <- x |>
      get_dev_ass_incidence_density_rates(
        group_cols = "enrollment_department_key",
        use_cache = use_cache) |>
      dplyr::mutate(
        rate = tidyr::replace_na(.data$rate, 0))

    r <- r |>
      dplyr::full_join(
        dept_rates |>
          dplyr::group_by(.data$dev) |>
          dplyr::summarise(
            q = list(
              stats::quantile(
                .data$rate,
                probs = quartile_probs,
                names = FALSE))) |>
          tidyr::unnest_wider("q", names_sep = ""),
        dplyr::join_by("dev")) |>
      dplyr::full_join(dep_stats, dplyr::join_by("dev")) |>
      ensure_quartile_cols() |>
      dplyr::mutate(
        drop_quartiles = tidyr::replace_na(
          .data$n_deps < 5 | round(1000 / .data$pooled) >= .data$median,
          TRUE),
        q1 = dplyr::if_else(
          .data$drop_quartiles,
          NA,
          .data$q1),
        q2 = dplyr::if_else(
          .data$drop_quartiles,
          NA,
          .data$q2),
        q3 = dplyr::if_else(
          .data$drop_quartiles,
          NA,
          .data$q3))

    # Order-statistic intervals for the quartiles: the bounds are ranks of
    # the rates of the departments with days of the device to divide by,
    # open where the rank does not exist.
    q_na <- .open_quartile_storage()
    q_cis <- dplyr::bind_cols(
      tibble::tibble(dev = r$dev),
      if (nrow(r) > 0L)
        dplyr::bind_rows(lapply(seq_len(nrow(r)), function(i) {
          if (isTRUE(r$drop_quartiles[i])) {
            q_na
          } else {
            d <- dept_rates |>
              dplyr::filter(.data$dev == r$dev[i], .data$days > 0)
            .order_statistic_quartile_ci(as.numeric(d$n), d$days,
                                         multiplier = 1000)
          }
        }))
      else dplyr::slice(q_na, 0L))

    r <- r |>
      dplyr::left_join(q_cis, by = "dev") |>
      dplyr::select(!c("drop_quartiles","n_deps","median")) |>
      add_class("neoipcr_tbl_daidr_ref")
  }

  expected_levels <- c("cvc","pvc","vs","inv","niv")
  missing <- setdiff(expected_levels, r$dev)
  if(length(missing) > 0) {
    # A device the dataset tracks nowhere still prints its row: no cluster
    # carries a day of it, so the engine's figure-less row stands for it.
    zero_figure <- .wired_rate_figure(
      numeric(0), numeric(0), multiplier = 1000, role = wired_role)
    r <- r |>
      dplyr::bind_rows(
        dplyr::bind_cols(
          tibble::tibble(dev = missing, n = 0L),
          dplyr::slice(zero_figure, rep(1L, length(missing))))) |>
      dplyr::mutate(
        dplyr::across(
          tidyselect::any_of(c("q1_ci_lower_open", "q1_ci_upper_open",
                               "q2_ci_lower_open", "q2_ci_upper_open",
                               "q3_ci_lower_open", "q3_ci_upper_open")),
          ~tidyr::replace_na(.x, TRUE)),
        dplyr::across(
          tidyselect::any_of("q1_zero_note"),
          ~tidyr::replace_na(.x, FALSE)))
  }

  r |>
    dplyr::mutate(dev = factor(.data$dev, expected_levels)) |>
    dplyr::arrange(.data$dev) |>
    cache(x, cache_key)
}

#' Get the table with the cumulative incidence of infection per admission window
#'
#' The cumulative incidence is the share of the patients (or admissions)
#' admitted to a department within a calendar window who acquired at least one
#' infection of the given types within that same window. It complements the
#' incidence density tables, which relate infections to patient days rather
#' than to the admitted cohort, and is the measure a trial asks for when its
#' study periods are calendar windows per site.
#'
#' The default `event_types`, primary sepsis/BSI plus pneumonia, is the
#' "severe infection" composite (`si`) that
#' [get_incidence_density_rate_table()] reports. The confidence interval is the
#' Wilson score interval, the house method for a proportion of discrete
#' entities.
#'
#' @param x A `neoipcr_ds` object imported with `include_enrollment = "full"`
#'  and `include_event = "full"`, and with `include_patient` and
#'  `include_department` not `"no"`: the admission date, the event date and
#'  the department link are what this computation reads. The admission date
#'  is the enrollment date (`enrolledAt`): in the NeoIPC data model the
#'  enrollment is the admission, and an admission event dated differently is
#'  a validation error (rule 3) that a validation-clean import does not
#'  contain. Under `include_invalid_patients = TRUE` such an admission is
#'  placed by its enrollment date, and an infection dated before its
#'  admission — another validation error — does not count.
#' @param windows A data frame with one row per window: `department_key`
#'  (integer, never `NA`), `window` (a label such as `"baseline"`), and the
#'  inclusive `start` and `end` dates (`Date`). Windows may overlap; an
#'  admission is counted in every window it falls into. Grouping is ignored
#'  and further columns are dropped. An admission without an admission date,
#'  or an infection without an event date (possible under
#'  `include_incomplete`), falls into no window.
#' @param event_types The event types that count as an infection, a subset of
#'  `"bsi"`, `"nec"`, `"hap"` and `"ssi"`.
#' @param unit Whether `n` and `n_infected`, and with them the proportion,
#'  count distinct `"patients"` (the default: a patient admitted twice in one
#'  window counts once) or `"enrollments"` (admissions).
#' @param conf.level Confidence level of the Wilson interval. Default 0.95.
#'
#' @returns A tibble with one row per row of `windows`: `department_key`,
#'  `window`, `start`, `end`, the four counts `n_patients`, `n_enrollments`,
#'  `n_infected_patients` and `n_infected_enrollments`, then `n` and
#'  `n_infected` for the chosen `unit`, `proportion` (per 100; `NA` when `n`
#'  is 0) and its `ci_lower` and `ci_upper`.
#' @export
get_cumulative_incidence_table <- function(
    x, windows, event_types = c("bsi", "hap"),
    unit = c("patients", "enrollments"), conf.level = 0.95)
{
  check_neoipcr_ds(x)
  assert_options_for(x, required = list(
    include_patient    = c("pseudo", "full"),
    include_enrollment = "full",
    include_event      = "full",
    include_department = c("pseudo", "full")
  ), fn_name = "get_cumulative_incidence_table")
  assert_hierarchy_pair(x, fn_name = "get_cumulative_incidence_table")
  require_cols(x$patients, "patient_key", "patients")
  require_cols(
    x$enrollments,
    c("enrollment_key", "patient_key", "department_key", "enrolledAt"),
    "enrollments")
  require_cols(
    x$events,
    c("event_key", "enrollment_key", "event_type_key", "occurredAt"),
    "events")

  if (!is.data.frame(windows))
    rlang::abort(gettextf("%s must be a data frame.", "`windows`"))
  missing_cols <- setdiff(c("department_key", "window", "start", "end"), names(windows))
  if (length(missing_cols) > 0L)
    rlang::abort(c(
      if (length(missing_cols) == 1L)
        gettextf("%s lacks a required column:", "`windows`")
      else
        gettextf("%s lacks required columns:", "`windows`"),
      "x" = paste(missing_cols, collapse = ", ")))
  if (!inherits(windows$start, "Date") || !inherits(windows$end, "Date"))
    rlang::abort(gettextf(
      "%s and %s must be %s columns.", "`windows$start`", "`windows$end`", "`Date`"))
  if (any(is.na(windows$start) | is.na(windows$end) | windows$start > windows$end))
    rlang::abort(gettextf(
      "Every window needs %s, with neither date missing.", "`start <= end`"))
  if (any(is.na(windows$department_key)))
    rlang::abort(gettextf(
      "Every window must have a non-missing %s.", "`department_key`"))

  event_types <- rlang::arg_match(
    event_types, c("bsi", "nec", "hap", "ssi"), multiple = TRUE)
  unit <- rlang::arg_match(unit)
  check_number_decimal(
    conf.level, min = .Machine$double.eps, max = 1 - .Machine$double.eps)

  r <- x |>
    get_cumulative_incidence(windows, event_types)

  if (unit == "patients")
    r <- r |>
      dplyr::mutate(
        n = .data$n_patients,
        n_infected = .data$n_infected_patients)
  else
    r <- r |>
      dplyr::mutate(
        n = .data$n_enrollments,
        n_infected = .data$n_infected_enrollments)

  r |>
    dplyr::mutate(
      proportion = dplyr::if_else(
        .data$n > 0L, .data$n_infected / .data$n * 100, NA_real_)) |>
    dplyr::bind_cols(
      wilson_ci_cols(r$n_infected, r$n, scale = 100, conf.level = conf.level)) |>
    dplyr::select(
      "department_key", "window", "start", "end",
      "n_patients", "n_enrollments",
      "n_infected_patients", "n_infected_enrollments",
      "n", "n_infected", "proportion", "ci_lower", "ci_upper") |>
    add_class("neoipcr_tbl_cuminc")
}

#' Get the table of microbiological testing by infection type
#'
#' Each row, one for primary sepsis/BSI, pneumonia, and SSI, gives two
#' shares, in percent: how often the infection's site was tested
#' microbiologically, which the treating team decides and the laboratory
#' available to it allows, and how often a test recorded an infectious agent,
#' the yield of the testing. Neither tells a true from a false result.
#'
#' 1. **Tested:** the pneumonias whose microbiological test, and the SSIs
#'    whose culture at the depth their infection type records, is recorded
#'    positive or negative, over every infection of the type. A test recorded
#'    "Not tested" or left blank counts as not tested, and so does an SSI
#'    without an infection type.
#' 2. **Positive:** the tested infections whose test is recorded positive (for
#'    an SSI, at its own depth) with at least one own slot naming an
#'    infectious agent, over the tested infections.
#'
#' Primary sepsis/BSI has only the positive share, over every episode,
#' clinical sepsis included, sampled or not: its form's single item "No
#' positive blood culture" cannot tell a blood culture never taken from a
#' negative one. An episode counts where an own slot names an infectious agent
#' and the form is not recorded culture-negative. A slot names an infectious
#' agent where it holds one, "Not listed", "Unidentifiable", and a code the
#' infectious-agent list lacks included; a slot holding only a source, a
#' resistance category, or a name does not. A secondary-BSI slot counts in
#' neither share, and the follow-up for a secondary BSI moves neither:
#' [get_secondary_bsi_rate_table()] gives both. NEC has no row, since it has
#' no test of its own and its infectious agents are recorded only for a
#' secondary BSI; nor do all types together, whose share would depend on each
#' department's mix of infection types.
#'
#' A department enters a share's quartiles where at least 5 infections are in
#' its denominator of the share, at 0 where none of them is in its numerator.
#' A share shows its quartiles where at least 5 departments enter and their
#' median denominator exceeds the number of infections in which the pooled
#' share gives 1 infection; the order statistics of their intervals take the
#' same departments.
#'
#' @param x The data set which can be either a neoipcr_ds or a neoipcr_rep_ds
#'  object. In case of a neoipcr_rep_ds it has to be a neoipcr_ref_ds if
#'  include_quartiles is TRUE.
#' @param use_cache Use the cache. Ignored if x is a neoipcr_rep_ds object
#' @param include_quartiles Choose the table's clustering: TRUE builds the
#'  reference table, whose figures are pooled over the departments and whose
#'  quartile columns of both shares rest on them; FALSE builds a department's
#'  own table, clustered by patient, without those columns. FALSE is what
#'  a department-level report asks for.
#'
#' @returns A table with a row for each of `"bsi"`, `"hap"`, and `"ssi"`
#'  (`inf`), in that order:
#'
#'  * the positive share: `n`, the positive infections; `tested`, its
#'    denominator, the tested infections, every episode for `"bsi"`;
#'    `pooled`, the wired share, `NA` without a denominator; its exact
#'    Clopper-Pearson interval `ci_lower` and `ci_upper`, `effective_value`,
#'    `ci_df`, and the flags `no_interval`, `sparse_data`, and `df_low`,
#'    with `few_patients` and `n_contributing_patients` only meaningful in a
#'    department's own table; and with `include_quartiles` the departments'
#'    quartiles (`q1`, `q2`, and `q3`), their order-statistic intervals
#'    (`q1_ci_lower` to
#'    `q3_ci_upper`, an open side `NA` with its flag among
#'    `q1_ci_lower_open` to `q3_ci_upper_open` TRUE), the `q1_zero_note`,
#'    the department counts `zero_departments` and `entering_departments`,
#'    and `quartile_departments`, the number of departments that enter the
#'    quartiles, given whether or not the quartiles are shown;
#'  * the tested share: `total`, every infection of the type, its
#'    denominator; `tested_pooled`, the wired share, with the same wired
#'    columns under its `tested_` prefix, the quartiles among them; and
#'    `tested_quartile_departments`. The share and all its columns but
#'    `total` are `NA` for `"bsi"`, whose `total` counts every episode.
#' @export
get_infectious_agent_detection_rate_per_inf_type_table <- function(
    x, use_cache = TRUE, include_quartiles = TRUE) {
  cache_key <- "infectious_agent_detection_rate_per_inf_type_table"
  if(!is.null(r <- x |> check_ds_and_try_get_table(
    cache_key, use_cache, include_quartiles, include_event = "full")))
    return(r)

  x <- .without_unmeasurable_stays(x)
  types <- testing_infection_types
  # The clusters of every figure: the departments of a reference table, the
  # patients of a department's own one, as in the usage table.
  counts <- get_infectious_agent_detection_rates_per_inf_type(
    x, use_cache = use_cache,
    cluster_col = if (include_quartiles) "enrollment_department_key"
                  else "patient_key")
  # The measures of the share of the infections of `share_types` counted in
  # the column `events` among those counted in `denominator`.
  share <- function(share_types, events, denominator)
    .infectious_agent_rate_columns(
      counts[counts$event_type_key %in% share_types, ] |>
        dplyr::mutate(
          event_type_key = .data$event_type_key,
          department_key = .data$department_key,
          n = .data[[events]],
          total = .data[[denominator]],
          .keep = "none"),
      keys = tibble::tibble(event_type_key = share_types),
      by = "event_type_key",
      scale = 100,
      interval = "wilson",
      denominator = "count",
      include_quartiles = include_quartiles)

  # Primary sepsis/BSI has no tested share, its form not recording whether a
  # blood culture was taken.
  tested <- share(setdiff(types, "bsi"), "tested", "total") |>
    dplyr::select(!c("n", "total")) |>
    dplyr::rename_with(\(name) paste0("tested_", name), !"event_type_key")
  r <- share(types, "positive", "tested") |>
    dplyr::rename("tested" = "total") |>
    dplyr::left_join(
      dplyr::summarise(counts, total = sum(.data$total),
                       .by = "event_type_key"),
      dplyr::join_by("event_type_key")) |>
    dplyr::left_join(tested, dplyr::join_by("event_type_key")) |>
    dplyr::mutate(
      inf = factor(.data$event_type_key, levels = types),
      total = dplyr::coalesce(.data$total, 0L)) |>
    dplyr::select(tidyselect::any_of(c(
      "inf", "n", "tested", "pooled", "ci_lower", "ci_upper",
      "effective_value", "ci_df", "no_interval", "sparse_data", "df_low",
      "few_patients", "n_contributing_patients",
      department_quartile_cols, "total", "tested_pooled", "tested_ci_lower",
      "tested_ci_upper",
      paste0("tested_",
             c("effective_value", "ci_df", "no_interval", "sparse_data",
               "df_low", "few_patients", "n_contributing_patients")),
      paste0("tested_", department_quartile_cols)))) |>
    add_class("neoipcr_tbl_iadrpit")
  if (include_quartiles)
    r <- add_class(r, "neoipcr_tbl_iadrpit_ref")

  cache(r, x, cache_key)
}

#' Get the table of the infectious agents detected in nosocomial infections
#'
#' Counts the infectious agents that the slots of the infection forms record,
#' each once per infection, and only in a slot the form asks for: a sepsis
#' form's slots unless it is recorded culture-negative, a pneumonia's own slots
#' where its test is positive, an SSI's own slots where a depth is tested
#' positive, and the secondary-BSI slots where the follow-up is answered Yes.
#' A slot holding only a source, a resistance category, or a name records
#' none. An infection is microbiologically confirmed where such a slot records
#' an infectious agent; two codes of one concept, a synonym and the code it
#' stands for, count as one infectious agent.
#'
#' The first row, the Total, gives the infectious agents per 100 confirmed
#' infections, "Not listed", "Unidentifiable", and the codes the
#' infectious-agent list lacks included, over the confirmed infections,
#' clustered by department or by the department's own patients as the wired
#' engine gives it;
#' `n_total_only` gives how many of them no row counts. Every other row
#' gives the share of the confirmed infections with an infectious agent in the
#' tree in which an infectious agent at or beneath the row's node was found,
#' with the same clustering. An infection counts once in each row, so a parent's
#' share need not be the sum of its children's, and the shares can add up to
#' more than 100%. A table has a row for each node at or above an infectious
#' agent found; each row's children follow it, siblings by their share,
#' descending.
#'
#' Over the reporting groups (`rows = "groups"`), the rows are the groups of
#' the reporting classification of the NeoIPC infectious-agent list, nested as
#' it nests them, below a summary block of the bacteria by Gram reaction and by
#' oxygen requirement, a row per value found, keyed `"<attribute>|<value>"`.
#' Over the full ontology (`rows = "ontology"`), the rows are every node of an
#' infectious agent's path through the list, from its top-level row, Bacteria,
#' Fungi, Protozoa, or Viruses, to the node at which it is recorded, a concept
#' beneath a species (a subspecies, a serotype, or a group such as the
#' polioviruses) counting in its species; where infectious agents are recorded
#' at a node that has nodes beneath it in the full ontology (a species has
#' none), a residual row labelled "n.o.s." (not otherwise specified), last
#' among the node's children, counts them, whether or not the table has a row
#' beneath the node, so that a department's rows are those a reference
#' holding it gives the department.
#'
#' Beside the column of all infection types, each row has the same measures
#' among the confirmed infections of each type, without quartiles. A
#' department enters a row's quartiles where at least 5 confirmed infections
#' are in its denominator of the row, at 0 where none of them is the row's; a
#' row shows its quartiles where at least 5 departments enter and their median
#' denominator exceeds the number of infections in which the pooled rate gives
#' 1 event; the order statistics of their intervals take the same departments.
#'
#' @param x The data set which can be either a neoipcr_ds or a neoipcr_rep_ds
#'  object. In case of a neoipcr_rep_ds it has to be a neoipcr_ref_ds if
#'  include_quartiles is TRUE.
#' @param use_cache Use the cache. Ignored if x is a neoipcr_rep_ds object
#' @param include_quartiles Choose the table's clustering: TRUE builds the
#'  reference table, whose figures are pooled over the departments and whose
#'  quartile columns (q1, q2, and q3) rest on them; FALSE builds a department's
#'  own table, clustered by patient, without those columns. FALSE is what
#'  a department-level report asks for.
#' @param rows The rows of the table: `"groups"`, the default, over the
#'  reporting groups, or `"ontology"`, over the full ontology. A calculated
#'  dataset carries both.
#'
#' @returns A table with one row per row described above: `level`, 0 for the
#'  Total, 1 for a summary row and a top-level node, and one more for each
#'  level below; `rank`, the node's concept type, `NA` for the Total, a summary
#'  row, a reporting group, and a residual row; `node_id`, the row's key, `NA`
#'  for the Total, which stays the same for a node across releases of the list
#'  that keep it; `parent_id`, the `node_id` of the row's parent, `NA` for a
#'  top-level row; `group`, the row's label; `n`, the infectious agents (the
#'  Total) or the infections (every other row) counted; `total`, the
#'  denominator; `pooled`, the wired rate per 100, `NA` without a denominator;
#'  its exact interval `ci_lower` and `ci_upper`, `effective_value`, `ci_df`,
#'  and the flags `no_interval`, `sparse_data`, and `df_low`, with
#'  `few_patients` and `n_contributing_patients` only meaningful in a
#'  department's own table;
#'  with `include_quartiles`, the departments' quartiles `q1`, `q2`, and `q3`,
#'  their order-statistic intervals `q1_ci_lower` to `q3_ci_upper` (an open
#'  side `NA` with its flag among `q1_ci_lower_open` to `q3_ci_upper_open`
#'  TRUE), the `q1_zero_note`, the department counts `zero_departments` and
#'  `entering_departments`, and `quartile_departments`, the number of
#'  departments that enter them; `n_total_only`, on the Total only; and, for
#'  each infection type (`bsi`, `hap`, `nec`, and `ssi`), the same measures
#'  under a `_<type>` suffix - `n_<type>`, `total_<type>`, `pooled_<type>`,
#'  `ci_lower_<type>`, and the rest - without quartiles.
#' @export
get_infectious_agent_detection_rate_per_agent_table <- function(
    x, use_cache = TRUE, include_quartiles = TRUE,
    rows = c("groups", "ontology")) {
  rows <- rlang::arg_match(rows)
  cache_key <- infectious_agent_detection_table_names[[rows]]
  if(!is.null(r <- x |> check_ds_and_try_get_table(
    cache_key, use_cache, include_quartiles, include_event = "full")))
    return(r)

  x <- .without_unmeasurable_stays(x)
  # The clusters of every figure: the departments of a reference table, the
  # patients of a department's own one, as in the usage table.
  d <- get_infectious_agent_detection_rates(
    x, rows = rows, use_cache = use_cache,
    cluster_col = if (include_quartiles) "enrollment_department_key"
                  else "patient_key")

  total <- .infectious_agent_rate_columns(
    dplyr::mutate(d$total, .row = "total"),
    keys = tibble::tibble(.row = "total"),
    by = ".row",
    scale = 100,
    interval = "poisson",
    denominator = "count",
    include_quartiles = include_quartiles,
    types = infectious_agent_infection_types)
  node_rows <- .infectious_agent_rate_columns(
    d$rows,
    keys = d$layout["node_id"],
    by = "node_id",
    scale = 100,
    interval = "wilson",
    denominator = "count",
    include_quartiles = include_quartiles,
    types = infectious_agent_infection_types)

  r <- dplyr::bind_rows(
    tibble::tibble(
      level = 0L,
      rank = NA_character_,
      node_id = NA_character_,
      parent_id = NA_character_,
      group = "Total",
      n_total_only = d$n_total_only) |>
      dplyr::bind_cols(dplyr::select(total, !".row")),
    d$layout |>
      dplyr::left_join(node_rows, dplyr::join_by("node_id"))) |>
    dplyr::relocate("n_total_only", .before = "n_bsi") |>
    add_class("neoipcr_tbl_iadrpa")
  if (include_quartiles)
    r <- add_class(r, "neoipcr_tbl_iadrpa_ref")

  cache(r, x, cache_key)
}

# The slots of a calculated dataset, and the cache keys, of the two versions of
# the table of the infectious agents detected.
infectious_agent_detection_table_names <- c(
  groups = "infectious_agent_detection_rate_per_agent_table",
  ontology = "infectious_agent_detection_rate_per_agent_ontology_table")

#' Get the table of the nosocomial infections with resistant infectious agents
#'
#' For each resistance category, third-generation cephalosporin resistance
#' (3GCR), carbapenem resistance, colistin resistance, methicillin-resistant
#' *Staphylococcus aureus* (MRSA), and vancomycin-resistant *Enterococcus*
#' (VRE), a block gives the density of the infections with a resistant
#' infectious agent per 1000 patient-days, the exact gamma interval of the
#' wired engine on the effective count, every infant being at risk: first the
#' category's Total, the infections with at least one infectious agent recorded
#' resistant in the category,
#' then the rows on the paths of the infectious agents to which the NeoIPC
#' infectious-agent list applies the category, each with the infections in
#' which an infectious agent at or beneath its node is recorded resistant in
#' it. A block has each such row that lies at or above an infectious agent
#' found to which the list applies the category or that has a result for
#' it, so that whether a row is there depends only on the infectious agents
#' at or beneath it. An infection counts once in each row, so a parent's
#' density need not be the sum of its children's. The patient-days are those
#' of the departments a row describes (below), as the incidence densities
#' count them.
#'
#' The infectious agents are those that
#' [get_infectious_agent_detection_rate_per_agent_table()] counts, each once
#' per infection and only in a slot the form asks for, and one is resistant
#' where a slot naming it records it resistant. "Not listed",
#' "Unidentifiable", and a code the list lacks count in a Total only. A value
#' recorded for a category that the list does not apply to its infectious
#' agent counts as any other, in the Total and in the block's rows at or
#' above the infectious agent's node, which it gives the block; on a fungus,
#' beneath no row of a block whose category the list applies to bacteria
#' alone, it counts in the Total only. `n_total_only` gives a Total's
#' infections that no row of its block counts, so that it never exceeds the
#' Total.
#'
#' Over the reporting groups (`rows = "groups"`), the rows of a block below
#' its Total are a summary block of the bacteria by Gram reaction and by
#' oxygen requirement, a row per value found that an infectious agent the
#' list applies the category to has, keyed `"<attribute>|<value>"`, and then
#' the groups of the reporting classification, nested as it nests them. Over
#' the full ontology (`rows = "ontology"`), they are the nodes of the paths
#' through the list, from the top-level row, Bacteria, Fungi, Protozoa, or
#' Viruses, to the node at which an infectious agent is recorded, a concept
#' beneath a species (a subspecies, a serotype, or a group such as the
#' polioviruses) counting in its species; where infectious agents are
#' recorded at a node that has a node of those paths beneath it in the full
#' ontology (a species has none), a residual row labelled "n.o.s." (not
#' otherwise specified), last among the node's children, counts them, whether
#' or not the block has a row beneath the node. Each row's children follow
#' it, siblings by their density, descending.
#'
#' A department enters a row's quartiles with at least 50 patient-days, at 0
#' where it has none of the row's infections, unless it detected infectious
#' agents of the row's node to which the list applies the category and none
#' of them has a result for it, the row's Tested share in
#' [get_infectious_agent_resistance_rate_table()] being 0: its 0 would dilute
#' the row, so it leaves the row's pooled density, interval, and count as
#' well, and the pooled and quartile figures describe the same departments. A
#' Total tests all of a department's detections to which the list applies its
#' category, as [get_resistance_test_rate_table()] counts them. A department
#' without such detections stays in the row or Total. A row shows its
#' quartiles where at least 5 departments enter and their median patient-days
#' exceed the patient-days in which the pooled density gives 1 infection; the
#' order statistics of their intervals take the same departments.
#'
#' @param x The data set which can be either a neoipcr_ds or a neoipcr_rep_ds
#'  object. In case of a neoipcr_rep_ds it has to be a neoipcr_ref_ds if
#'  include_quartiles is TRUE.
#' @param use_cache Use the cache. Ignored if x is a neoipcr_rep_ds object
#' @param include_quartiles Choose the table's clustering: TRUE builds the
#'  reference table, whose figures are pooled over the departments and whose
#'  quartile columns (q1, q2, and q3) rest on them; FALSE builds a department's
#'  own table, clustered by patient, without those columns. FALSE is what
#'  a department-level report asks for.
#' @param rows The rows of the table: `"groups"`, the default, over the
#'  reporting groups, or `"ontology"`, over the full ontology. A calculated
#'  dataset carries both.
#'
#' @returns A table with the blocks described above, in the order of `abr`,
#'  the resistance category, a factor with the levels `"3gcr"`, `"car"`,
#'  `"cor"`, `"mrsa"`, and `"vre"`; then `level`, 0 for a Total, 1 for a
#'  summary row and a top-level node, and one more for each level below;
#'  `rank`, the node's concept type, `NA` for a Total, a summary row, a
#'  reporting group, and a residual row; `node_id`, the row's key, `NA` for a
#'  Total; `parent_id`, the `node_id` of the row's parent, `NA` for a
#'  top-level row; `group`, the row's label; `n`, the infections counted;
#'  `total`, the patient-days; `pooled`, the wired density per 1000
#'  patient-days, `NA` without patient-days; its exact gamma interval
#'  `ci_lower` and `ci_upper`, `effective_value`, `ci_df`, and the flags
#'  `no_interval`, `sparse_data`, and `df_low`, with `few_patients` and
#'  `n_contributing_patients` only meaningful in a department's own table;
#'  with `include_quartiles`, the departments' quartiles `q1`, `q2`, and `q3`,
#'  their order-statistic intervals `q1_ci_lower` to `q3_ci_upper` (an open
#'  side `NA` with its flag among `q1_ci_lower_open` to `q3_ci_upper_open`
#'  TRUE), the `q1_zero_note`, the department counts `zero_departments` and
#'  `entering_departments`, and `quartile_departments`, the number of
#'  departments that enter them; and `n_total_only`, on a Total only.
#' @export
get_abr_infection_rate_table <- function(
    x, use_cache = TRUE, include_quartiles = TRUE,
    rows = c("groups", "ontology")) {
  rows <- rlang::arg_match(rows)
  cache_key <- abr_infection_rate_table_names[[rows]]
  if(!is.null(r <- x |> check_ds_and_try_get_table(
    cache_key, use_cache, include_quartiles, include_event = "full")))
    return(r)

  x <- .without_unmeasurable_stays(x)
  # The clusters of every figure and the leave-out of untested ones: the
  # departments of a reference table, the patients of a department's own
  # one, as in the usage table.
  cluster_col <- if (include_quartiles) "enrollment_department_key"
                 else "patient_key"
  d <- get_infectious_agent_resistance_rates(
    x, rows = rows, use_cache = use_cache, cluster_col = cluster_col)
  # The stay leg, renamed to the plain name the resistance counts carry.
  patient_days <- get_risk_time(
    x, group_cols = cluster_col, use_cache = use_cache) |>
    dplyr::select("department_key" = tidyselect::all_of(cluster_col),
                  "patient_days")
  # A Total tests all of a department's detections to which the list applies
  # its category, as the plain row of the testing's completeness counts them.
  untested <- get_resistance_test_counts(
    x, use_cache = use_cache, cluster_col = cluster_col) |>
    dplyr::filter(.data$cond == "routine", .data$total > 0L, .data$n == 0L)

  # Each department's patient-days for each row of `keys`, with the row's
  # infections `n` there, 0 where it has none.
  over_patient_days <- function(counts, keys)
    keys |>
    dplyr::cross_join(patient_days) |>
    dplyr::full_join(counts, by = c(names(keys), "department_key")) |>
    dplyr::mutate(
      n = dplyr::coalesce(.data$n, 0L),
      total = dplyr::coalesce(.data$patient_days, 0L)) |>
    dplyr::select(!"patient_days")

  block <- function(category) {
    outside <- tibble::tibble(
      .row = "total",
      department_key = untested$department_key[untested$abr == category])
    totals <- d$total[d$total$abr == category, ]
    total_key <- tibble::tibble(.row = "total")
    total <- .infectious_agent_rate_columns(
      over_patient_days(
        tibble::tibble(
          .row = "total",
          department_key = totals$department_key,
          n = totals$resistant),
        total_key),
      keys = total_key,
      by = ".row",
      scale = 1000,
      interval = "poisson",
      denominator = "days",
      include_quartiles = include_quartiles,
      outside = outside)

    # A row tests a department's detections of its own infectious agents to
    # which the list applies the category, its Tested share's.
    counts <- d$rows[d$rows$abr == category, ]
    keys <- tibble::tibble(node_id = unique(counts$node_id))
    node_rows <- .infectious_agent_rate_columns(
      over_patient_days(
        tibble::tibble(
          node_id = counts$node_id,
          department_key = counts$department_key,
          n = counts$resistant),
        keys),
      keys = keys,
      by = "node_id",
      scale = 1000,
      interval = "poisson",
      denominator = "days",
      include_quartiles = include_quartiles,
      outside = counts[counts$untested, c("node_id", "department_key")])
    layout <- .infectious_agent_layout(
      tibble::tibble(node_id = node_rows$node_id, rate = node_rows$pooled),
      rows)

    dplyr::bind_rows(
      tibble::tibble(
        abr = category,
        level = 0L,
        rank = NA_character_,
        node_id = NA_character_,
        parent_id = NA_character_,
        group = "Total") |>
        dplyr::bind_cols(dplyr::select(total, !".row")) |>
        dplyr::mutate(n_total_only = sum(
          totals$n_total_only[
            !totals$department_key %in% outside$department_key])),
      layout |>
        dplyr::left_join(node_rows, dplyr::join_by("node_id")) |>
        dplyr::mutate(abr = category, .before = 1))
  }

  r <- purrr::map(infectious_agent_resistance_categories, block) |>
    purrr::list_rbind() |>
    dplyr::mutate(
      abr = factor(.data$abr, levels = infectious_agent_resistance_categories)) |>
    add_class("neoipcr_tbl_abr_ir")
  if (include_quartiles)
    r <- add_class(r, "neoipcr_tbl_abr_ir_ref")

  cache(r, x, cache_key)
}

# The slots of a calculated dataset, and the cache keys, of the two versions of
# the table of the infections with resistant infectious agents.
abr_infection_rate_table_names <- c(
  groups = "abr_infection_rate_table",
  ontology = "abr_infection_rate_ontology_table")

#' Get the table of the resistance rates per infectious agent
#'
#' For each resistance category, third-generation cephalosporin resistance
#' (3GCR), carbapenem resistance, colistin resistance, methicillin-resistant
#' *Staphylococcus aureus* (MRSA), and vancomycin-resistant *Enterococcus*
#' (VRE), a block gives the rows on the paths of the infectious agents to
#' which the NeoIPC infectious-agent list applies the category, each that
#' lies at or above an infectious agent found to which the list applies the
#' category or that has a result for it, so that whether a row is there
#' depends only on the infectious agents at or beneath it. A row's rate is
#' the share, in percent as the wired engine gives it, of the infections in which
#' an infectious agent at or beneath the row's node has a result for the
#' category, recorded resistant or not, in which one is recorded resistant.
#' Beside it, the Tested share gives, of the infections
#' with an infectious agent at or beneath the node to which the list applies
#' the category, those in which one has a result, so that an infectious agent
#' the category cannot apply to does not lower a parent row's share; "Not
#' tested" and a blank count as no result.
#'
#' The infectious agents are those that
#' [get_infectious_agent_detection_rate_per_agent_table()] counts, each once
#' per infection and only in a slot the form asks for: one that two slots of
#' an infection name has a result where either has one and is resistant where
#' either records it resistant. An infection counts once in each row,
#' resistant where an infectious agent of the row's node is, so every
#' infection counts, not only an infant's first isolate. A value recorded for
#' a category that the list does not apply to its infectious agent counts in
#' the rate as any other, in the block's rows at or above the infectious
#' agent's node, which it gives the block. "Not listed", "Unidentifiable", and
#' a code the list lacks have no row.
#'
#' Over the reporting groups (`rows = "groups"`), a block's rows are a summary
#' block of the bacteria by Gram reaction and by oxygen requirement, a row per
#' value found that an infectious agent the list applies the category to
#' has, keyed `"<attribute>|<value>"`, and then the groups of the reporting
#' classification, nested as it nests them. Over the full ontology
#' (`rows = "ontology"`), they are the nodes of the paths through the list,
#' from the top-level row, Bacteria, Fungi, Protozoa, or Viruses, to the node
#' at which an infectious agent is recorded, a concept beneath a species (a
#' subspecies, a serotype, or a group such as the polioviruses) counting in
#' its species; where infectious agents are recorded at a node that has a
#' node of those paths beneath it in the full ontology (a species has none),
#' a residual row labelled "n.o.s." (not otherwise specified), last among the
#' node's children, counts them, whether or not the block has a row beneath
#' the node. Each row's children follow it, siblings by their rate,
#' descending.
#'
#' A department enters a row's quartiles where at least 5 infections are in
#' its denominator of the row, at 0 where none of them is resistant; a row
#' shows its quartiles where at least 5 departments enter and their median
#' denominator exceeds the number of infections in which the pooled rate
#' gives 1 resistant one; the order statistics of their intervals take the same
#' departments. The Tested share has no quartiles.
#'
#' @param x The data set which can be either a neoipcr_ds or a neoipcr_rep_ds
#'  object. In case of a neoipcr_rep_ds it has to be a neoipcr_ref_ds if
#'  include_quartiles is TRUE.
#' @param use_cache Use the cache. Ignored if x is a neoipcr_rep_ds object
#' @param include_quartiles Choose the table's clustering: TRUE builds the
#'  reference table, whose figures are pooled over the departments and whose
#'  quartile columns (q1, q2, and q3) rest on them; FALSE builds a department's
#'  own table, clustered by patient, without those columns. FALSE is what
#'  a department-level report asks for.
#' @param rows The rows of the table: `"groups"`, the default, over the
#'  reporting groups, or `"ontology"`, over the full ontology. A calculated
#'  dataset carries both.
#'
#' @returns A table with the blocks described above, in the order of `abr`,
#'  the resistance category, a factor with the levels `"3gcr"`, `"car"`,
#'  `"cor"`, `"mrsa"`, and `"vre"`; then `level`, 1 for a summary row and a
#'  top-level node, and one more for each level below; `rank`, the node's
#'  concept type, `NA` for a summary row, a reporting group, and a residual
#'  row; `node_id`, the row's key; `parent_id`, the `node_id` of the row's
#'  parent, `NA` for a top-level row; `group`, the row's label; `n`, the
#'  infections with a resistant infectious agent; `total`, those with a
#'  result; `pooled`, the wired rate in percent, `NA` without a result; its
#'  exact Clopper-Pearson interval `ci_lower` and `ci_upper`,
#'  `effective_value`, `ci_df`, and the flags `no_interval`, `sparse_data`,
#'  and `df_low`, with `few_patients` and `n_contributing_patients` only
#'  meaningful in a department's own table; with `include_quartiles`, the departments'
#'  quartiles `q1`, `q2`, and `q3`, their order-statistic intervals
#'  `q1_ci_lower` to `q3_ci_upper` (an open side `NA` with its flag among
#'  `q1_ci_lower_open` to `q3_ci_upper_open` TRUE), the `q1_zero_note`, the
#'  department counts `zero_departments` and `entering_departments`, and
#'  `quartile_departments`, the number of departments that enter them; and
#'  the Tested share: `tested_n`, the infections with a result
#'  for an infectious agent the category applies to, `tested_total`, those
#'  with such an infectious agent, and its wired share `tested_pooled` with
#'  the same wired columns under its `tested_` prefix.
#' @export
get_infectious_agent_resistance_rate_table <- function(
    x, use_cache = TRUE, include_quartiles = TRUE,
    rows = c("groups", "ontology")) {
  rows <- rlang::arg_match(rows)
  cache_key <- infectious_agent_resistance_rate_table_names[[rows]]
  if(!is.null(r <- x |> check_ds_and_try_get_table(
    cache_key, use_cache, include_quartiles, include_event = "full")))
    return(r)

  x <- .without_unmeasurable_stays(x)
  # The clusters of every figure: the departments of a reference table, the
  # patients of a department's own one, as in the usage table.
  d <- get_infectious_agent_resistance_rates(
    x, rows = rows, use_cache = use_cache,
    cluster_col = if (include_quartiles) "enrollment_department_key"
                  else "patient_key")

  block <- function(category) {
    counts <- d$rows[d$rows$abr == category, ]
    keys <- tibble::tibble(node_id = unique(counts$node_id))
    rate <- .infectious_agent_rate_columns(
      tibble::tibble(
        node_id = counts$node_id,
        department_key = counts$department_key,
        n = counts$resistant,
        total = counts$tested),
      keys = keys,
      by = "node_id",
      scale = 100,
      interval = "wilson",
      denominator = "count",
      include_quartiles = include_quartiles)
    tested <- .infectious_agent_rate_columns(
      tibble::tibble(
        node_id = counts$node_id,
        department_key = counts$department_key,
        n = counts$applicable_tested,
        total = counts$applicable),
      keys = keys,
      by = "node_id",
      scale = 100,
      interval = "wilson",
      denominator = "count",
      include_quartiles = include_quartiles) |>
      dplyr::rename_with(\(name) paste0("tested_", name), !"node_id") |>
      dplyr::select(!dplyr::starts_with(
        paste0("tested_", department_quartile_cols)))
    layout <- .infectious_agent_layout(
      tibble::tibble(node_id = rate$node_id, rate = rate$pooled), rows)

    layout |>
      dplyr::left_join(rate, dplyr::join_by("node_id")) |>
      dplyr::left_join(tested, dplyr::join_by("node_id")) |>
      dplyr::mutate(abr = category, .before = 1)
  }

  r <- purrr::map(infectious_agent_resistance_categories, block) |>
    purrr::list_rbind() |>
    dplyr::mutate(
      abr = factor(.data$abr, levels = infectious_agent_resistance_categories)) |>
    add_class("neoipcr_tbl_iarr")
  if (include_quartiles)
    r <- add_class(r, "neoipcr_tbl_iarr_ref")

  cache(r, x, cache_key)
}

# The slots of a calculated dataset, and the cache keys, of the two versions of
# the table of the resistance rates per infectious agent.
infectious_agent_resistance_rate_table_names <- c(
  groups = "infectious_agent_resistance_rate_table",
  ontology = "infectious_agent_resistance_rate_ontology_table")

#' Get the table of the completeness of antimicrobial susceptibility testing
#'
#' For each resistance category, third-generation cephalosporin resistance
#' (`"3gcr"`), carbapenem resistance (`"car"`), colistin resistance
#' (`"cor"`), methicillin-resistant *Staphylococcus aureus* (`"mrsa"`), and
#' vancomycin-resistant *Enterococcus* (`"vre"`), a row gives the share, in
#' percent as the wired engine gives it, of the detections of an infectious agent to
#' which the NeoIPC infectious-agent list applies the category that have a
#' result for it, recorded resistant or not. A detection is an infectious
#' agent in an infection, counted once per infection and only in a slot the
#' form asks for, with a result where either slot naming it has one; "Not
#' tested" and a blank count as undocumented, in the denominator and not the
#' numerator. "Not listed", to which the list applies every category, counts
#' in every row; "Unidentifiable" and a code the list lacks, to which it
#' applies none, in no row. A value recorded for a category that the list
#' does not apply to its infectious agent counts in no row, since its
#' detection is in no denominator of the category.
#'
#' Two conditional rows hold only the detections recorded resistant to 3GCR:
#' carbapenem resistance in case of 3GCR (`cond = "if_3gcr"`), and colistin
#' resistance in case of 3GCR and carbapenem resistance
#' (`cond = "if_3gcr&car"`), whose detections are also recorded resistant to
#' carbapenems. An infectious agent to which the list does not apply 3GCR,
#' such as *Acinetobacter*, counts in the plain rows (`cond = "routine"`)
#' only.
#'
#' A department enters a row's quartiles where at least 5 detections are in
#' its denominator of the row, at 0 where none of them has a result; a row
#' shows its quartiles where at least 5 departments enter and their median
#' denominator exceeds the number of detections in which the pooled share
#' gives 1 with a result; the order statistics of their intervals take the same
#' departments.
#'
#' @param x The data set which can be either a neoipcr_ds or a neoipcr_rep_ds
#'  object. In case of a neoipcr_rep_ds it has to be a neoipcr_ref_ds if
#'  include_quartiles is TRUE.
#' @param use_cache Use the cache. Ignored if x is a neoipcr_rep_ds object
#' @param include_quartiles Choose the table's clustering: TRUE builds the
#'  reference table, whose figures are pooled over the departments and whose
#'  quartile columns (q1, q2, and q3) rest on them; FALSE builds a department's
#'  own table, clustered by patient, without those columns. FALSE is what
#'  a department-level report asks for.
#'
#' @returns A table with seven rows: `abr`, the resistance category, a factor
#'  with the levels above; `cond`, the row, a factor with the levels
#'  `"routine"`, `"if_3gcr"`, and `"if_3gcr&car"`; `n`, the detections with a
#'  result; `total`, the detections the row holds; `pooled`, their wired
#'  share in percent, `NA` without a detection; its exact Clopper-Pearson
#'  interval `ci_lower` and `ci_upper`, `effective_value`, `ci_df`, and the
#'  flags `no_interval`, `sparse_data`, and `df_low`, with `few_patients`
#'  and `n_contributing_patients` only meaningful in a department's own
#'  table; and with `include_quartiles` the departments' quartiles `q1`,
#'  `q2`, and
#'  `q3`, their order-statistic intervals `q1_ci_lower` to `q3_ci_upper` (an
#'  open side `NA` with its flag among `q1_ci_lower_open` to
#'  `q3_ci_upper_open` TRUE), the `q1_zero_note`, the department counts
#'  `zero_departments` and `entering_departments`, and
#'  `quartile_departments`, the number of departments that enter them.
#' @export
get_resistance_test_rate_table <- function(
    x, use_cache = TRUE, include_quartiles = TRUE) {
  cache_key <- "resistance_test_rate_table"
  if(!is.null(r <- x |> check_ds_and_try_get_table(
    cache_key, use_cache, include_quartiles, include_event = "full")))
    return(r)

  x <- .without_unmeasurable_stays(x)
  r <- .infectious_agent_rate_columns(
    # The clusters of every figure: the departments of a reference table,
    # the patients of a department's own one, as in the usage table.
    get_resistance_test_counts(
      x, use_cache = use_cache,
      cluster_col = if (include_quartiles) "enrollment_department_key"
                    else "patient_key"),
    keys = resistance_test_rows,
    by = c("abr", "cond"),
    scale = 100,
    interval = "wilson",
    denominator = "count",
    include_quartiles = include_quartiles) |>
    dplyr::mutate(
      abr = factor(.data$abr, levels = infectious_agent_resistance_categories),
      cond = factor(.data$cond,
                    levels = c("routine", "if_3gcr", "if_3gcr&car"))) |>
    add_class("neoipcr_tbl_rtr")
  if (include_quartiles)
    r <- add_class(r, "neoipcr_tbl_rtr_ref")

  cache(r, x, cache_key)
}

#' Get the table secondary BSI rates of the recorded infections
#'
#' Each row is the share of the NECs, pneumonias, or SSIs followed up for a
#' secondary BSI (their secondary-BSI item answered Yes or No) in which one
#' was found: a follow-up answered Yes with a secondary-BSI slot naming an
#' infectious agent. A slot holding only a source, a resistance category, or a
#' name names none, and an infectious agent left in the slots under another
#' answer, which only a validation exception or an import without the
#' validation pass lets through, does not count, so the rate is a share of its
#' denominator. Beside the rate, each row shows the share of the type's
#' infections that were followed up.
#'
#' @param x The data set which can be either a neoipcr_ds or a neoipcr_rep_ds
#'  object. In case of a neoipcr_rep_ds it has to be a neoipcr_ref_ds if
#'  include_quartiles is TRUE.
#' @param use_cache Use the cache. Ignored if x is a neoipcr_rep_ds object
#' @param include_quartiles Choose the table's clustering: TRUE builds the
#'  reference table, whose figures are pooled over the departments and whose
#'  quartile columns (q1, q2, and q3) rest on them; FALSE builds a department's
#'  own table, clustered by patient, without those columns. FALSE is what
#'  a department-level report asks for.
#'
#' @returns A table containing secondary BSI rates, a row per infection type
#'  (`event_type_key`): `n`, the infections with a secondary BSI; `pooled`,
#'  their wired share of the infections followed up, in percent - its exact
#'  Clopper-Pearson interval `ci_lower` and `ci_upper` (a pooled share that
#'  reaches its whole stores no limits and says so with `no_interval`, while
#'  a department's own full share keeps its limits),
#'  `effective_value`, `ci_df`, and the flags `no_interval`, `sparse_data`
#'  and `df_low`,
#'  with `few_patients` and `n_contributing_patients` only meaningful in a
#'  department's own table; with `include_quartiles` the quartiles of the
#'  rate over the departments with some infection of the type followed up
#'  (`q1`, `q2`, and `q3`) and their order-statistic
#'  intervals `q1_ci_lower` to `q3_ci_upper` (an open side `NA` with its
#'  flag among `q1_ci_lower_open` to `q3_ci_upper_open` TRUE), the
#'  `q1_zero_note`, and the department counts `zero_departments` and
#'  `entering_departments`; `followup_n`, the infections followed up;
#'  `total_n`, all infections of the type; `followup_pooled`, the share
#'  followed up, in percent; and with `include_quartiles` the quartiles of
#'  the departments' follow-up shares (`followup_q1`, `followup_q2`,
#'  `followup_q3`) over the departments with at least 5 infections of the
#'  type - one that followed none up enters at share 0 -, `NA` with fewer
#'  than 5 such departments.
#' @export
get_secondary_bsi_rate_table <- function(
    x, use_cache = TRUE, include_quartiles = TRUE) {
  cache_key <- "secondary_bsi_rate_table"
  if(!is.null(r <- x |> check_ds_and_try_get_table(
    cache_key, use_cache, include_quartiles, include_event = "full")))
    return(r)

  x <- .without_unmeasurable_stays(x)
  # Calculate pooled rates
  rates <- x |>
    get_secondary_bsi_rates(use_cache = use_cache)

  # The clusters of every row's figure, as in the usage table: departments
  # for a reference table, whose figures are pooled even from a single
  # department, and patients for a department's own one. A department of no
  # followed-up infection of a type holds nothing of its row, and the
  # engine drops it.
  reference <- include_quartiles
  wired_role <- if (reference) "reference" else "own"
  cluster_col <- if (reference) "enrollment_department_key" else "patient_key"
  rates_by_cluster <- x |>
    get_secondary_bsi_rates(
      group_cols = cluster_col, use_cache = use_cache)

  # `get_secondary_bsi_rates()` answers all three types pooled, followed-up
  # or not, so every row has a figure to compute.
  r <- rates |>
    # The follow-up counts and share join in at the end, once.
    dplyr::select("event_type_key", "n") |>
    dplyr::bind_cols(
      dplyr::bind_rows(lapply(seq_len(nrow(rates)), function(i) {
        j <- rates_by_cluster$event_type_key == rates$event_type_key[i]
        .wired_rate_figure(
          as.numeric(rates_by_cluster$n[j]),
          as.numeric(rates_by_cluster$followup_n[j]),
          multiplier = 100, role = wired_role, family = "binomial")
      }))) |>
    add_class("neoipcr_tbl_sec_bsi")

  # Calculate quartiles if needed
  if(include_quartiles) {
    dept_all <- x |>
      get_secondary_bsi_rates(
        group_cols = "enrollment_department_key",
        use_cache = use_cache)
    # The rate's quartiles take the departments that followed up infections
    # of the type; the follow-up shares' take those with at least 5
    # infections of the type, below.
    dept_rates <- dept_all |>
      dplyr::filter(.data$followup_n > 0L)

    # Check if we have enough departments
    n_deps <- dept_rates |>
      dplyr::pull("enrollment_department_key") |>
      dplyr::n_distinct()

    # Calculate median infections with sec BSI per department
    median_n <- dept_rates |>
      dplyr::group_by(.data$enrollment_department_key) |>
      dplyr::summarise(total_n = sum(.data$n), .groups = "drop") |>
      dplyr::pull("total_n") |>
      stats::median()

    # Open-sided quartile storage for every row the gate below drops and
    # for a dataset whose departments followed up nothing.
    q_na <- .open_quartile_storage(with_values = TRUE)

    if (nrow(dept_rates) < 1) {
      r <- r |>
        dplyr::bind_cols(
          if (nrow(r) > 0L) q_na else dplyr::slice(q_na, 0L)) |>
        add_class("neoipcr_tbl_sec_bsi_ref")
    } else {
      # Calculate quartiles for each infection type
      quartiles <- dept_rates |>
        tidyr::pivot_wider(
          id_cols = "enrollment_department_key",
          names_from = "event_type_key",
          values_from = "rate") |>
        dplyr::select(!"enrollment_department_key") |>
        dplyr::reframe(
          dplyr::across(
            tidyselect::everything(),
            ~stats::quantile(.x, prob = c(.25, .5, .75), na.rm = TRUE))) |>
        dplyr::bind_cols(tibble::tibble(Q = c("q1", "q2", "q3"))) |>
        tidyr::pivot_longer(!"Q", names_to = "event_type_key") |>
        tidyr::pivot_wider(names_from = "Q", values_from = "value")

      # Determine if quartiles should be dropped
      r <- r |>
        dplyr::mutate(
          drop_quartiles = tidyr::replace_na(
            n_deps < 5 | round(100 / .data$pooled) >= median_n,
            TRUE)) |>
        dplyr::left_join(quartiles, dplyr::join_by("event_type_key")) |>
        dplyr::mutate(
          dplyr::across(
            c("q1", "q2", "q3"),
            ~dplyr::if_else(.data$drop_quartiles, NA_real_, .x)))

      # Order-statistic intervals for the quartiles: the bounds are ranks
      # of the entering departments' shares, open where the rank does not
      # exist.
      if (nrow(r) > 0L) {
        q_cis <- dplyr::bind_cols(
          tibble::tibble(event_type_key = r$event_type_key),
          dplyr::bind_rows(lapply(seq_len(nrow(r)), function(i) {
            if (isTRUE(r$drop_quartiles[i])) {
              q_na |> dplyr::select(!c("q1", "q2", "q3"))
            } else {
              d <- dept_rates |>
                dplyr::filter(
                  .data$event_type_key == r$event_type_key[i])
              .order_statistic_quartile_ci(
                as.numeric(d$n), as.numeric(d$followup_n),
                multiplier = 100)
            }
          })))

        r <- r |> dplyr::left_join(q_cis, by = "event_type_key")
      }

      r <- r |>
          dplyr::select(!"drop_quartiles") |>
        add_class("neoipcr_tbl_sec_bsi_ref")
    }
  }

  # The share of each type's infections followed up for a secondary BSI,
  # with its counts, and in the reference table the quartiles of the
  # departments' shares.
  r <- r |>
    dplyr::left_join(
      rates |>
        dplyr::select(
          "event_type_key", "followup_n", "total_n",
          "followup_pooled" = "followup_rate"),
      dplyr::join_by("event_type_key"))
  if(include_quartiles)
    r <- r |>
    dplyr::left_join(
      followup_share_quartiles(dept_all, r$event_type_key),
      dplyr::join_by("event_type_key"))

  # Ensure all expected infection types are present
  expected_types <- c("nec", "hap", "ssi")
  missing <- setdiff(expected_types, r$event_type_key)
  if(length(missing) > 0) {
    # A type the dataset holds no followed-up infection of still prints its
    # row: no cluster carries a share of it, so the engine's figure-less
    # row stands for it.
    zero_figure <- .wired_rate_figure(
      numeric(0), numeric(0), multiplier = 100, role = wired_role,
      family = "binomial")
    missing_rows <- dplyr::bind_cols(
      tibble::tibble(event_type_key = missing, n = 0L),
      dplyr::slice(zero_figure, rep(1L, length(missing))))
    r <- r |>
      dplyr::bind_rows(missing_rows) |>
      dplyr::mutate(
        dplyr::across(
          tidyselect::any_of(c("q1_ci_lower_open", "q1_ci_upper_open",
                               "q2_ci_lower_open", "q2_ci_upper_open",
                               "q3_ci_lower_open", "q3_ci_upper_open")),
          ~tidyr::replace_na(.x, TRUE)),
        dplyr::across(
          tidyselect::any_of("q1_zero_note"),
          ~tidyr::replace_na(.x, FALSE)))
  }

  # Convert to factor and sort
  r |>
    dplyr::mutate(
      event_type_key = factor(.data$event_type_key, levels = expected_types)) |>
    dplyr::arrange(.data$event_type_key) |>
    cache(x, cache_key)
}

# The quartiles of the departments' shares of infections followed up for a
# secondary BSI (`followup_q1`, `followup_q2`, `followup_q3`) for each of
# `event_type_keys`, from `dept_rates`, the secondary-BSI rates by
# `department_key`. A department enters a type's quartiles with at least 5
# infections of the type, and the quartiles need at least 5 such departments;
# otherwise they are `NA`.
followup_share_quartiles <- function(dept_rates, event_type_keys)
  purrr::map(as.character(event_type_keys), \(type) {
    shares <- dept_rates$followup_rate[
      dept_rates$event_type_key == type & dept_rates$total_n >= 5L]
    q <- if (length(shares) < 5L) rep(NA_real_, 3L) else
      stats::quantile(shares, probs = quartile_probs, names = FALSE)
    tibble::tibble(
      event_type_key = type,
      followup_q1 = q[1],
      followup_q2 = q[2],
      followup_q3 = q[3])
  }) |>
  purrr::list_rbind(
    ptype = tibble::tibble(
      event_type_key = character(),
      followup_q1 = numeric(),
      followup_q2 = numeric(),
      followup_q3 = numeric()))
