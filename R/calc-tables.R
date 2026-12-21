get_birthweight_figure_data <- function(x, reference = FALSE) {
  # Birth weight is an optional attribute (mandatory = false); the
  # distribution figure covers only patients with a recorded value.
  birth_weight_all <- x$patients$birth_weight
  birth_weight <- birth_weight_all[!is.na(birth_weight_all)]
  n_unrecorded <- length(birth_weight_all) - length(birth_weight)
  ref_records <- if (reference) .figure_record_departments(x, birth_weight_all) else NULL

  bw_quartiles <- birth_weight |>
    stats::quantile(names = FALSE) |>
    as.integer()

  bw_mean = birth_weight |>
    mean() |>
    as.integer()

  # A department's axis runs from the last multiple of 50 g at least 50 g below
  # its lowest record to the first multiple of 50 g more than 50 g above its
  # highest, so its outermost bars stand clear of both ends. A reference axis
  # runs from the edges of its outermost bins, so no figure singles out an
  # infant closer than its bin: the lowest bin's first gram to the gram past
  # the highest bin.
  if (reference) {
    if (length(birth_weight) == 0L) {
      bw_scale_min <- NA_real_
      bw_scale_max <- NA_real_
    } else {
      bw_bin_centre <- birth_weight |> bw50(as_factor = FALSE)
      bw_scale_min <- min(bw_bin_centre, na.rm = TRUE) - 25L
      bw_scale_max <- max(bw_bin_centre, na.rm = TRUE) + 25L
    }
  } else {
    bw_scale_min <- as.integer(bw_quartiles[1] / 50L) * 50L - 50L
    bw_scale_max <- as.integer(bw_quartiles[5] / 50L) * 50L + 100L
  }

  # density.default needs at least two points. A department's curve is computed
  # from the exact values; a reference curve is computed from the binned values
  # at their bin centres, with a bandwidth of at least one bin, since a curve from
  # exact values peaks at a lone infant's exact value. A
  # reference curve is stored only between its trim points, beyond each end of
  # which its records pass the §13.10.4 department test; where they do not pass
  # near either end, no curve is stored.
  bw_edges <- if (reference && length(birth_weight) > 0L) {
    centre <- birth_weight |> bw50(as_factor = FALSE)
    sort(unique(c(centre - 25L, centre + 25L)))
  }
  density_bw <- double()
  density_val <- double()
  if (length(birth_weight) > 1) {
    if (reference) {
      bw_binned <- birth_weight |> bw50(as_factor = FALSE)
      bw_bandwidth <- if (length(unique(bw_binned)) > 1L) {
        max(stats::bw.nrd0(bw_binned), 50)
      } else {
        50
      }
      bw_density <- stats::density(bw_binned, bw = bw_bandwidth,
                                   from = bw_scale_min, to = bw_scale_max)
      trim <- .density_trim_points(ref_records, bw_edges)
      trimmed <- .density_in_trim(bw_density$x, bw_density$y,
                                  trim$lower, trim$upper)
      if (length(trimmed$x)) {
        # Stored as the mass on its grid point, the density times the grid
        # step, over the whole curve's span: a kept value stands at the
        # height the whole curve has there, and the kept values sum to the
        # mass their grid points cover. Drawn beside the department's
        # records, the curve stands at its true height over the kept span.
        # Each tail beyond the trim points passes the department test, and
        # the kept mass is a smoothed function of all the records, so it
        # discloses nothing the test withholds.
        density_bw <- trimmed$x
        density_val <- trimmed$y * (bw_density$x[2] - bw_density$x[1])
      }
    } else {
      # Two ways the fallback rule misplaces the curve beside the bars: over
      # a single distinct value it widens to 0.9 times that value times
      # n^-0.2, hundreds of grams here, and the curve flattens far below its
      # bar; over near-equal values it narrows to well under a gram, and a
      # Gaussian that fine stands tens of times above the bar it smooths. As
      # the reference branch keeps its width at one bin's floor, the
      # department takes one bin's width over a single distinct value and
      # never less than 50 g elsewhere.
      bw_density <- birth_weight |>
        stats::density(
          bw = if (length(unique(birth_weight)) == 1L) 50
               else max(stats::bw.nrd0(birth_weight), 50),
          from = bw_scale_min, to = bw_scale_max)
      density_bw <- bw_density$x
      # The mass on its grid point, as on the reference side. The kept width
      # is never below the axis's grid step, so the midpoint-rule values sum
      # to the mass their grid points cover; the axis clears the records by
      # 50 to 100 g and the kernel spreads past that clearance, so that mass
      # stays below one and the curve stands beside the reference's at
      # its true height.
      density_val <- bw_density$y * (bw_density$x[2] - bw_density$x[1])
    }
  }

  # A department's own figure holds its counts per bin; a reference dataset stores
  # none, so its frequency piece is removed below while a department keeps all
  # four pieces in their original order.
  # A department's marks are the exact quartiles. A reference mark keeps its
  # exact value only where the bin it falls in holds records of at least 3
  # departments, else it takes that bin's centre.
  if (reference && length(birth_weight) > 0L) {
    passes <- .department_records_per_bin(ref_records, \(v) bw50(v, as_factor = FALSE))
    passes <- stats::setNames(passes$passes, as.character(passes$bin))
    bw_q <- unname(c(bw_quartiles[2], bw_quartiles[3], bw_quartiles[4], bw_mean))
    bw_q <- unname(.reference_mark_or_bin(bw_q, \(v) bw50(v, as_factor = FALSE), passes))
  } else {
    bw_q <- unname(c(bw_quartiles[2], bw_quartiles[3], bw_quartiles[4], bw_mean))
  }

  figure <- list(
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
      q1 = bw_q[1],
      q2 = bw_q[2],
      q3 = bw_q[3],
      mean = bw_q[4],
      n = length(birth_weight),
      n_unrecorded = n_unrecorded),
    scale = tibble::tibble(
      min = bw_scale_min,
      max = bw_scale_max
    )
  )
  if (reference) figure[["frequency"]] <- NULL
  figure
}

get_gestational_age_figure_data <- function(x, reference = FALSE) {
  # Gestational age is an optional attribute (mandatory = false); the
  # distribution figure covers only patients with a recorded value. A
  # program rule guarantees birth weight or gestational age is present,
  # but either one alone can be missing. The figure reads the gestational
  # age the way the filter judges it (filter.R): the stored total, and
  # where it is missing the total a text in the required format gives, so
  # that a record a gestational-age range keeps also counts in its figure.
  total_gestation_days <- x$patients$total_gestation_days
  if ("gest_age" %in% names(x$patients)) {
    total_gestation_days <- dplyr::coalesce(
      total_gestation_days,
      .gestation_days_from_text(x$patients$gest_age))
  }
  ga_all <- total_gestation_days
  n_all <- length(total_gestation_days)
  total_gestation_days <- total_gestation_days[!is.na(total_gestation_days)]
  n_unrecorded <- n_all - length(total_gestation_days)
  ref_records <- if (reference) .figure_record_departments(x, ga_all) else NULL

  ga_quartiles <- total_gestation_days |>
    stats::quantile(names = FALSE) |>
    as.integer()

  ga_mean = total_gestation_days |>
    mean() |>
    as.integer()

  # A department's axis runs from the last multiple of 7 days at least 7 days
  # below its lowest record to the first multiple of 7 days more than 7 days
  # above its highest, so its outermost bars stand clear of both ends. A
  # reference axis runs from the outermost week edges, the first day of the
  # lowest week to the day past the highest, as the birth-weight axis takes its
  # edges from bw50(); ga7 gives the week's middle, so the edges lie 3.5 days
  # either side.
  if (reference) {
    if (length(total_gestation_days) == 0L) {
      ga_scale_min <- NA_real_
      ga_scale_max <- NA_real_
    } else {
      ga_scale_min <- ga7(min(total_gestation_days, na.rm = TRUE)) - 3.5
      ga_scale_max <- ga7(max(total_gestation_days, na.rm = TRUE)) + 3.5
    }
  } else {
    ga_scale_min = as.integer(ga_quartiles[1] / 7L) * 7L - 7L
    ga_scale_max = as.integer(ga_quartiles[5] / 7L) * 7L + 14L
  }

  # density.default needs at least two points. A department's curve is computed
  # from the exact values; a reference curve is computed from the gestational
  # ages at their completed week's middle, with a bandwidth of at least one week,
  # since a curve from exact values peaks at a lone record's exact day. A reference
  # curve is stored only between its trim points, beyond
  # each end of which its records pass the §13.10.4 department test; where they do
  # not pass near either end, no curve is stored.
  ga_edges <- if (reference && length(total_gestation_days) > 0L) {
    week_middle <- ga7(total_gestation_days)
    sort(unique(c(week_middle - 3.5, week_middle + 3.5)))
  }
  density_ga <- double()
  density_val <- double()
  if (length(total_gestation_days) > 1) {
    if (reference) {
      ga_binned <- ga7(total_gestation_days)
      ga_bandwidth <- if (length(unique(ga_binned)) > 1L) {
        max(stats::bw.nrd0(ga_binned), 7)
      } else {
        7
      }
      ga_density <- stats::density(ga_binned, bw = ga_bandwidth,
                                   from = ga_scale_min, to = ga_scale_max)
      trim <- .density_trim_points(ref_records, ga_edges)
      trimmed <- .density_in_trim(ga_density$x, ga_density$y,
                                  trim$lower, trim$upper)
      if (length(trimmed$x)) {
        # The mass on its grid point, as in get_birthweight_figure_data: the
        # kept values sum to the mass their grid points cover, each tail
        # beyond them passes the department test, and the kept mass is a
        # smoothed function of all the records, so it discloses nothing the
        # test withholds.
        density_ga <- trimmed$x
        density_val <- trimmed$y * (ga_density$x[2] - ga_density$x[1])
      }
    } else {
      # The guards of the birth-weight twin: 7 days over a single distinct
      # gestational age, where the fallback would spread the curve over
      # months, and never less than a week else, where it would stand the
      # curve above the bars of a run of near-equal days.
      ga_density <- total_gestation_days |>
        stats::density(
          bw = if (length(unique(total_gestation_days)) == 1L) 7
               else max(stats::bw.nrd0(total_gestation_days), 7),
          from = ga_scale_min, to = ga_scale_max)
      density_ga <- ga_density$x
      # The mass on its grid point, as in the reference branch and the
      # birth-weight twin: the kept width is never below the axis's grid
      # step, so the values sum to the mass their grid points cover, and
      # the axis clears the records by 7 to 14 days and the kernel spreads
      # past that clearance, so that mass stays below one.
      density_val <- ga_density$y * (ga_density$x[2] - ga_density$x[1])
    }
  }

  # A department's own figure holds its counts per bin; a reference dataset stores
  # none, so its frequency piece is removed below while a department keeps all
  # four pieces in their original order.
  # A department's marks are the exact quartiles. A reference mark keeps its
  # exact value only where the bin it falls in holds records of at least 3
  # departments, else it takes its completed week's middle.
  if (reference && length(total_gestation_days) > 0L) {
    passes <- .department_records_per_bin(ref_records, \(v) ga7(v))
    passes <- stats::setNames(passes$passes, as.character(passes$bin))
    ga_q <- unname(c(ga_quartiles[2], ga_quartiles[3], ga_quartiles[4], ga_mean))
    ga_q <- unname(.reference_mark_or_bin(ga_q, \(v) ga7(v), passes))
  } else {
    ga_q <- unname(c(ga_quartiles[2], ga_quartiles[3], ga_quartiles[4], ga_mean))
  }

  figure <- list(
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
      q1 = ga_q[1],
      q2 = ga_q[2],
      q3 = ga_q[3],
      mean = ga_q[4],
      n = length(total_gestation_days),
      n_unrecorded = n_unrecorded),
    scale = tibble::tibble(
      min = ga_scale_min,
      max = ga_scale_max
    )
  )
  if (reference) figure[["frequency"]] <- NULL
  figure
}

# The reference marks (API-DESIGN §13.11.1): Q₁, the median, Q₃ and
# the mean keep their exact value where the bin they fall in holds records that span
# at least 3 departments, and otherwise take the bin's value. A department's own
# marks are the exact quartiles, unchanged. `bin_of` maps a value to the centre of
# its bin; `passes` says, keyed by the bin value, whether each bin's records span at
# least 3 departments, from `.department_records_per_bin`.
.reference_mark_or_bin <- function(marks, bin_of, passes) {
  bins <- bin_of(marks)
  ok <- passes[as.character(bins)]
  ok[is.na(ok)] <- FALSE
  ifelse(ok, marks, bins)
}

# A reference figure's patient records joined to their stay departments: one row
# per patient record and stay department, so a record whose stays lie in two
# departments appears once per department. The 3-department checks of the
# case-mix figures count by the stay's department, so the enrolments pass through
# `.enrollment_hierarchy_cols()` and their department, not the record's own, is
# used. `values` is the figure's own value per patient record (aligned to
# `x$patients`, NAs for the records that lack it), so a gestational age read
# through its text fallback joins the same way the curve is computed. Records
# without the value are left out, and so is a stay without a department, which
# the import leaves where the stay's organisation unit is not among the imported
# ones: like a record without any stay, its value draws the curve and counts in
# n, but no department test reads it (§13.10.4).
.figure_record_departments <- function(x, values) {
  present <- !is.na(values)
  records <- tibble::tibble(
    patient_key = x$patients$patient_key[present],
    value = values[present])
  if (nrow(records) == 0L) {
    return(tibble::tibble(patient_key = integer(), value = double(),
                          enrollment_department_key = integer()))
  }
  enrollments <- .enrollment_hierarchy_cols(x$enrollments) |>
    dplyr::filter(!is.na(.data$enrollment_department_key))
  records |>
    dplyr::inner_join(
      enrollments |> dplyr::select("patient_key", "enrollment_department_key"),
      dplyr::join_by("patient_key"))
}

# Whether the records in each bin of a reference figure span at least 3 departments,
# read as records in sets (the §13.11.1 marks rule, a department leaving out its own
# records there still has those of 2 others left): one row per bin with a `passes` flag.
# A record is tested by its distinct stay departments, so a single record lying in 3
# departments does not open its bin, as counting departments would wrongly let it.
.department_records_per_bin <- function(records, bin_fn) {
  if (nrow(records) == 0L) {
    return(tibble::tibble(bin = double(), passes = logical()))
  }
  records |>
    dplyr::mutate(bin = bin_fn(.data$value)) |>
    dplyr::distinct(.data$bin, .data$patient_key, .data$enrollment_department_key) |>
    dplyr::group_by(.data$bin) |>
    dplyr::summarise(
      passes = .records_span_3_departments(.data$patient_key,
                                           .data$enrollment_department_key),
      .groups = "drop")
}

# Whether a region's records spread over enough departments to publish openly,
# read as distinct records in sets (§13.10.4): the records span at least 3 departments,
# no department holds more than half of the distinct records, and the records beyond
# the two largest together reach at least 10% of the largest. The set form is canonical
# (calc-ssi-rate.R); a record whose stays lie in two departments counts toward each, so
# a record cannot pass on its own by lying in three departments.
.tail_department_test <- function(records_in_region) {
  if (nrow(records_in_region) == 0L) return(FALSE)
  .passes_record_department_test(
    records_in_region$patient_key, records_in_region$enrollment_department_key)
}

# The reference curve's stored span: the two points nearest its ends at which each
# tail's records pass the §13.10.4 department test, so each trimmed tail is the
# narrowest tail that passes. The points lie on bin edges, and each bin holds its
# first value, so a record on an edge counts in the upper tail, not the lower. The
# lower point is the lowest edge below which the records pass, the upper the highest
# edge at or above which they pass. Where no such edge exists on either side, or the
# lower does not lie below the upper, the caller stores no curve.
.density_trim_points <- function(records, edges) {
  if (nrow(records) == 0L || length(edges) == 0L) {
    return(list(lower = NA_real_, upper = NA_real_))
  }
  lower <- edges[vapply(edges, function(e)
    .tail_department_test(records[records$value < e, ]), logical(1))]
  upper <- edges[vapply(edges, function(e)
    .tail_department_test(records[records$value >= e, ]), logical(1))]
  list(
    lower = if (length(lower)) min(lower) else NA_real_,
    upper = if (length(upper)) max(upper) else NA_real_)
}

# A reference curve's stored grid: the density coordinates kept lie between the
# two trim points, so each trimmed tail passed the §13.10.4 department test.
# Where no point exists, or the lower does not lie below the upper, the caller
# stores no curve: an empty pair of coordinates with its columns still named.
.density_in_trim <- function(grid, value, lower, upper) {
  if (is.na(lower) || is.na(upper) || lower >= upper) {
    return(list(x = grid[FALSE], y = value[FALSE]))
  }
  keep <- grid >= lower & grid <= upper
  list(x = grid[keep], y = value[keep])
}

# The departments' quartiles of a rate or share as `.department_quartiles()`
# gives them: the quartiles, their bootstrap intervals, and the number of
# departments that enter them.
department_quartile_cols <- c(
  "q1", "q2", "q3",
  "q1_ci_lower", "q1_ci_upper", "q2_ci_lower", "q2_ci_upper",
  "q3_ci_lower", "q3_ci_upper", "quartile_departments")

# The departments' quartiles of the patients' shares in the antibiotic
# utilization table: the quartiles, their order-statistic intervals, and
# the number of departments that enter them.
share_quartile_cols <- c(
  "q1_share", "q2_share", "q3_share",
  "q1_share_ci_lower", "q1_share_ci_upper",
  "q2_share_ci_lower", "q2_share_ci_upper",
  "q3_share_ci_lower", "q3_share_ci_upper", "share_quartile_departments")

# The columns a table without quartiles leaves out: the departments'
# quartiles, the secondary-BSI table's quartiles of the departments'
# follow-up shares, the departments' quartiles of the shares tested in the
# table by infection type, and the utilization table's share quartiles.
quartile_cols <- c(
  department_quartile_cols,
  "followup_q1", "followup_q2", "followup_q3",
  paste0("tested_", department_quartile_cols),
  share_quartile_cols)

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
  # columns)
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
  # If we find a cached version we need to check if it includes quartiles.
  # If it does but they are not requested, we just return a copy with the
  # quartiles removed.
  # If it does not but they were requested, we need to recalculate the table
  # with quartiles
  # Otherwise we can just return it.
  if(use_cache && !is.null(r <- get_cached(x, table_name))) {
    if(!include_quartiles) {
      if(any(c("q1", "q2", "q3") %in% rlang::names2(r))) {
        return(
          r |>
            dplyr::select(!tidyselect::any_of(quartile_cols)))
      }

      return(r)
    } else if (all(c("q1", "q2", "q3") %in% rlang::names2(r))) {
      return(r)
    }
  }

  # The hierarchy-pair refusal guards recomputation, not a stored
  # result: every cache path above returns, so a table already
  # computed for the dataset — even one stored before the pair —
  # keeps being served.
  assert_hierarchy_pair(x, fn_name = table_name)

  return(NULL)
}

# The factor value of the Access share's row: the Access substance-days over
# all substance-days, Not classified included (API design §13.6.1). It names
# no days column of the risk time, since the row divides one category's days by
# all their days.
usage_density_access_share_level <- "access_share"

#' Get the table with usage density rates of the time dependent risk factors
#'
#' @param x The data set which can be either a neoipcr_ds or a neoipcr_rep_ds
#'  object. In case of a neoipcr_rep_ds it has to be a neoipcr_ref_ds if
#'  include_quartiles is TRUE.
#' @param use_cache Whether the builder may read the figures cached on `x`.
#'   Either way it caches the figures it computes on `x`, unlike
#'   [calculate_department_data()] and [calculate_reference_data()], which
#'   under `FALSE` compute on a cache private to the call. Ignored if `x` is a
#'   `neoipcr_rep_ds` object.
#' @param include_quartiles Include quartile columns (q1, q2, q3) in the output.
#'  Set to FALSE for department-level reports to simplify output.
#'
#' @returns A table containing usage density rates of the time dependent risk
#'  factors: one row per factor, at 0 where no stay had it, the Not
#'  classified (`nc`) row of the substance-days its AWaRe metadata gives
#'  no category and the Access share (`access_share`) of those days over all
#'  substance-days, Not classified included, always included. The Access
#'  share's row counts the Access substance-days in `n` and gives their per
#'  cent of all substance-days in `pooled`; its interval is Clopper-Pearson
#'  on the days divided by the design effect of their clustering in the
#'  departments, and, where a department's own figure leaves no design
#'  effect to estimate, on Kish's effective number of the dataset's
#'  patients; a reference's figure there stands without an interval. The
#'  row is empty where
#'  the dataset holds no substance-days, and a reference's pooled 0 and pooled
#'  share of 100 per cent stand without bounds, which leave no variance to
#'  estimate a design effect from; a department's own row keeps its interval
#'  there.
#'  No target stands beside it: the World Health Organization's and the United
#'  Nations General Assembly's targets for the Access share cover antibiotic use
#'  in human health as a whole, not the care of high-risk neonates. With
#'  `include_quartiles`, the departments' quartiles (`q1`, `q2`, `q3`) and their
#'  intervals (`q1_ci_lower` to `q3_ci_upper`), the order-statistic ones on the
#'  entering departments' shares for the Access share and the bootstrap ones for
#'  the factors over patient-days: a department enters a factor's quartiles with
#'  at least 50 of its patient-days and the Access share's with at least 50 of
#'  its substance-days, at 0 where it had none of the row's days; the quartiles
#'  are shown where at least five departments enter, the row's pooled figure is
#'  above 0, and the entering departments' median denominator exceeds the
#'  denominator in which the pooled rate gives one event;
#'  `quartile_departments` gives that number whether or not the quartiles are
#'  shown.
#' @export
get_usage_density_rate_table <- function(
    x, use_cache = TRUE, include_quartiles = TRUE){
  cache_key <- "usage_density_rate_table"
  if(!is.null(r <- x |> check_ds_and_try_get_table(
    cache_key, use_cache, include_quartiles)))
    return(r)

  risk_time <- get_risk_time(x, use_cache = use_cache)
  r <- risk_time |>
    dplyr::select(!"patient_days" & tidyselect::ends_with("_days")) |>
    tidyr::pivot_longer(
      cols = tidyselect::ends_with("_days"),
      names_to = "factor",
      values_to = "n") |>
    dplyr::mutate(
      factor = stringr::str_remove(.data$factor, "_days$"),
      .before = 1) |>
    dplyr::full_join(
      risk_time |>
        dplyr::select(tidyselect::ends_with("_rate")) |>
        tidyr::pivot_longer(
          cols = tidyselect::ends_with("_rate"),
          names_to = "factor",
          values_to = "pooled") |>
        dplyr::mutate(
          factor = stringr::str_remove(.data$factor, "_rate$")),
      dplyr::join_by("factor"))
  r <- r |>
    dplyr::bind_cols(poisson_ci_cols(r$n, risk_time$patient_days, multiplier = 100))

  # The Access share's row, beside the categories whose days it divides.
  r <- dplyr::bind_rows(
    r, .usage_access_share_row(x, risk_time, use_cache, reference = TRUE))

  # The departments' quartiles read the department-level risk time, which no
  # department-report edition (include_quartiles = FALSE) asks for: it is
  # built only when the quartiles are wanted.
  if (include_quartiles) {
    # A department enters a factor's quartiles with the minimum of its
    # patient-days, at 0 where it holds none of the factor's days.
    dept_risk <- get_risk_time(
      x, group_cols = "enrollment_department_key", use_cache = use_cache)
    counts <- dept_risk |>
      dplyr::select("enrollment_department_key", "patient_days",
                    tidyselect::ends_with("_days") & !"patient_days") |>
      tidyr::pivot_longer(
        cols = !c("enrollment_department_key", "patient_days"),
        names_to = "factor",
        values_to = "n") |>
      dplyr::mutate(
        factor = stringr::str_remove(.data$factor, "_days$"),
        department_key = .data$enrollment_department_key,
        n = .data$n,
        total = .data$patient_days,
        .keep = "none") |>
      # The Access share's own rows: each department's Access substance-days
      # over the substance-days on its forms, which are that row's denominator
      # and the minimum its quartiles ask for (API design §13.6.1).
      dplyr::bind_rows(.usage_access_share_department_counts(dept_risk))

    r <- r |>
      dplyr::left_join(
        .infectious_agent_rate_columns(
          counts,
          keys = r["factor"],
          by = "factor",
          scale = 100,
          interval = "poisson",
          denominator = "days",
          include_quartiles = TRUE) |>
          dplyr::select(-c("n", "total", "pooled", "ci_lower", "ci_upper")),
        by = "factor")

    # The share row's quartile intervals are the order-statistic ones on the
    # shares of the departments that enter it (API design §13.1.4 item 1);
    # the machinery above returns the bootstrap interval, which is not this
    # row's method, and the order-statistic interval stores `NA` for the side
    # its ranks leave open. `q1` stands wherever the shared rule shows the
    # row's quartiles, which decides whether these write over them.
    share_row <- which(
      as.character(r$factor) == usage_density_access_share_level)
    if (!is.na(r$q1[share_row])) {
      entering <- counts |>
        dplyr::filter(
          .data$factor == usage_density_access_share_level, .data$total > 0,
          .data$total >= quartile_minimum_denominator[["days"]])
      quartile_ci <- .order_statistic_quartile_ci(
        entering$n, entering$total, multiplier = 100)
      for (col in c("q1_ci_lower", "q1_ci_upper", "q2_ci_lower",
                    "q2_ci_upper", "q3_ci_lower", "q3_ci_upper"))
        r[[col]][share_row] <- quartile_ci[[col]]
    }
  }

  r <- add_class(r, "neoipcr_tbl_udr")
  if(include_quartiles)
    r <- add_class(r, "neoipcr_tbl_udr_ref")

  # The factors the table holds, in the order it shows them: the display
  # levels, then any factor the risk time carries beyond them: the levels
  # the department table gives its factor. One the risk time lacks stands
  # in the table at 0.
  display_levels <- append(
    usage_density_display_levels, usage_density_access_share_level,
    after = match("nc", usage_density_display_levels))
  expected_levels <- union(
    display_levels, setdiff(unique(r$factor), display_levels))
  missing <- setdiff(expected_levels, r$factor)
  if (length(missing) > 0L)
    r <- r |>
    dplyr::bind_rows(
      tibble::tibble(
        factor = missing,
        n = 0L,
        pooled = NA_real_,
        ci_lower = NA_real_,
        ci_upper = NA_real_))

  r |>
    dplyr::filter(.data$factor %in% expected_levels) |>
    dplyr::mutate(factor = factor(.data$factor, levels = expected_levels)) |>
    dplyr::arrange(.data$factor) |>
    cache(x, cache_key)
}

# The exposure factors of the table of exposed patients, in the order of the
# reports' table: the stored day columns without their "_days" suffix.
patients_exposed_factor_levels <- stringr::str_remove(
  exposure_factor_day_columns, "_days$")

#' Get the table of the patients exposed to each factor and their days
#'
#' One row per exposure factor — central venous catheter (CVC), peripheral
#' venous catheter (PVC), invasive (INV) and non-invasive ventilation (NIV),
#' any antibiotic, human milk, probiotics, and kangaroo care — and measure.
#' The `patients_exposed` measure gives the patients with at least one day of
#' the factor over all patients, in percent; the `mean_days` measure gives the
#' factor's days over those exposed patients. The days per 100 patient-days of
#' [get_usage_density_rate_table()] cannot tell breadth apart from duration;
#' these two measures can. Durations are skewed, so a few long exposures raise
#' the mean above the typical patient's days. This table gives the mean days
#' no interval — a Poisson interval on the exposed patients as exposures
#' treats every day of one patient's stay as an independent event — so the
#' mean days' `ci_lower` and `ci_upper` and their quartiles' intervals are
#' `NA`. A blank day count adds no days to its stay: the eight
#' day counts are compulsory on a completed surveillance-end form, so a
#' patient whose count of a factor is blank on every form counts as not
#' exposed and stays in the denominator.
#'
#' @inheritParams get_usage_density_rate_table
#' @returns A table with `factor`, `measure`, the row's count `n`, its
#'  pooled figure `pooled` with its interval `ci_lower` and `ci_upper` — a
#'  share's is the exact Clopper-Pearson interval, empty where the dataset has
#'  no patients — and, in a reference table, the departments' quartiles `q1`
#'  to `q3` with their intervals and the number of departments that enter them
#'  `quartile_departments`. A department enters a share's quartiles with at
#'  least 5 patients and the mean days' with at least 5 exposed patients.
#'  The mean days' rows carry no interval, theirs included.
#' @export
get_patients_exposed_table <- function(
    x, use_cache = TRUE, include_quartiles = TRUE) {
  cache_key <- "patients_exposed_table"
  if(!is.null(r <- x |> check_ds_and_try_get_table(
    cache_key, use_cache, include_quartiles)))
    return(r)

  patient_days <- get_patient_exposure_days(x, use_cache = use_cache)
  n_patients <- get_risk_population(x, use_cache = use_cache)$n_patients

  # The pooled figures sum each patient once: a patient whose stays sit in
  # two departments gives two rows of `patient_days` when the patients table
  # carries no department, and counting those rows apart would count the
  # patient and the days twice while `get_risk_population()` counts one
  # patient. The department figures below keep the rows as they are, since
  # each department holds the patient's own stay.
  pooled_days <- patient_days |>
    dplyr::summarise(
      dplyr::across(
        tidyselect::all_of(exposure_factor_day_columns), ~ sum(.x)),
      .by = "patient_key")

  counts <- pooled_days |>
    tidyr::pivot_longer(
      cols = tidyselect::all_of(exposure_factor_day_columns),
      names_to = "factor",
      names_transform = list(
        factor = \(v) stringr::str_remove(v, "_days$")),
      values_to = "days") |>
    dplyr::summarise(
      n_exposed = sum(.data$days > 0),
      days = sum(.data$days),
      .by = "factor")

  rows <- tibble::tibble(factor = patients_exposed_factor_levels) |>
    dplyr::left_join(counts, by = "factor") |>
    dplyr::mutate(
      n_exposed = dplyr::coalesce(.data$n_exposed, 0L),
      days = dplyr::coalesce(.data$days, 0L))

  # The share's interval is Clopper-Pearson's, as the API design's table for
  # this reference (§13.6.2) gives it; a dataset of no patients leaves the
  # bounds empty, as it leaves the pooled share.
  share_ci <- vapply(
    rows$n_exposed,
    \(n_exposed) {
      if (n_patients == 0)
        return(c(lower = NA_real_, upper = NA_real_))
      ci <- .clopper_pearson_ci(n_exposed, n_patients, scale = 100)
      c(lower = ci$lower, upper = ci$upper)
    },
    numeric(2))

  shares <- rows |>
    dplyr::mutate(
      .keep = "none",
      factor = .data$factor,
      measure = "patients_exposed",
      n = .data$n_exposed,
      pooled = if (n_patients > 0)
        .data$n_exposed / n_patients * 100
      else
        NA_real_,
      ci_lower = share_ci["lower", ],
      ci_upper = share_ci["upper", ])

  mean_days <- rows |>
    dplyr::mutate(
      .keep = "none",
      factor = .data$factor,
      measure = "mean_days",
      n = .data$days,
      pooled = dplyr::if_else(
        .data$n_exposed > 0, .data$days / .data$n_exposed, NA_real_),
      ci_lower = NA_real_,
      ci_upper = NA_real_)

  r <- dplyr::bind_rows(shares, mean_days) |>
    dplyr::mutate(
      factor = factor(.data$factor,
        levels = patients_exposed_factor_levels),
      measure = factor(.data$measure,
        levels = c("patients_exposed", "mean_days"))) |>
    dplyr::arrange(.data$factor, .data$measure) |>
    add_class("neoipcr_tbl_pe")

  if (include_quartiles) {
    pop_dept <- get_risk_population(
      x, group_cols = "enrollment_department_key", use_cache = use_cache)
    dept_counts <- patient_days |>
      tidyr::pivot_longer(
        cols = tidyselect::all_of(exposure_factor_day_columns),
        names_to = "factor",
        names_transform = list(
          factor = \(v) stringr::str_remove(v, "_days$")),
        values_to = "days") |>
      dplyr::summarise(
        n_exposed = sum(.data$days > 0),
        days = sum(.data$days),
        .by = c("enrollment_department_key", "factor"))
    # Every department enters every factor's grid, at no exposed patient
    # where none of its patients has the factor: a department with the row's
    # denominator and none of its events enters the quartiles at 0.
    dept_grid <- tidyr::expand_grid(
        enrollment_department_key = sort(unique(pop_dept$enrollment_department_key)),
        factor = patients_exposed_factor_levels) |>
      dplyr::left_join(
        dept_counts,
        by = c("enrollment_department_key", "factor")) |>
      dplyr::mutate(
        dplyr::across(c("n_exposed", "days"),
                      ~ dplyr::coalesce(.x, 0L))) |>
      dplyr::left_join(pop_dept, by = "enrollment_department_key")

    departments <- dplyr::bind_rows(
      dept_grid |>
        dplyr::mutate(
          .keep = "none",
          factor = .data$factor,
          measure = "patients_exposed",
          enrollment_department_key = .data$enrollment_department_key,
          events = .data$n_exposed,
          denominator = .data$n_patients),
      dept_grid |>
        dplyr::mutate(
          .keep = "none",
          factor = .data$factor,
          measure = "mean_days",
          enrollment_department_key = .data$enrollment_department_key,
          events = .data$days,
          denominator = .data$n_exposed))

    quartiles <- dplyr::bind_rows(
      .department_quartiles(
        departments |> dplyr::filter(.data$measure == "patients_exposed"),
        r |> dplyr::filter(.data$measure == "patients_exposed"),
        by = "factor", scale = 100, type = "binomial",
        denominator = "count") |>
        dplyr::mutate(measure = "patients_exposed"),
      # The mean days' quartiles are withheld their intervals as the pooled
      # rows are: the bootstrap would treat the departments' exposed patients
      # as independent, as their pooled interval would.
      .department_quartiles(
        departments |> dplyr::filter(.data$measure == "mean_days"),
        r |> dplyr::filter(.data$measure == "mean_days"),
        by = "factor", scale = 1, type = "none",
        denominator = "count") |>
        dplyr::mutate(measure = "mean_days")) |>
      dplyr::mutate(
        factor = factor(.data$factor,
                        levels = patients_exposed_factor_levels),
        measure = factor(.data$measure, levels = levels(r$measure)))

    r <- r |>
      dplyr::full_join(quartiles, by = c("factor", "measure")) |>
      add_class("neoipcr_tbl_pe_ref")
  }

  r |>
    cache(x, cache_key)
}

# The Access share's row: the Access substance-days over every substance-day,
# Not classified included, as a per cent (API design §13.6.1). No target
# stands beside it: the World Health Organization's and the United Nations
# General Assembly's targets for the Access share cover antibiotic use in human
# health as a whole, not the care of high-risk neonates. Its interval is
# Clopper-Pearson on the effective days: the design effect of the substance-days
# clustering in the departments (§13.1.4 item 2) divides both sides, and, where
# the departments leave no design effect to estimate, Kish's effective
# number of the dataset's patients over their substance-days takes it, in
# the department edition alone (item 3); a reference's figure there stands
# without an interval, which item 2 reaches only where a design effect is
# estimable. A dataset without substance-days has no rate. The pooled 0
# and the pooled share of 100 per cent of a reference (`reference`) leave
# no variance to estimate a design effect from and stand without an
# interval (item 2); a department's own row keeps its interval there
# (§13.1.3), taking Kish's fallback (item 3).
.usage_access_share_row <- function(x, risk_time, use_cache, reference = TRUE) {
  aware <- as.matrix(risk_time[, paste0(aware_levels, "_days"), drop = FALSE])
  access <- sum(aware[, "a_days"])
  total <- sum(aware)

  ci_lower <- NA_real_
  ci_upper <- NA_real_
  if (total > 0 && (!reference || (access > 0 && access < total))) {
    # The departments with substance-days carry the clustering the interval
    # divides by: the dataset's days are their sums, so its days being above 0
    # leaves at least one of them.
    dept_aware <- as.matrix(get_risk_time(
      x, group_cols = "enrollment_department_key", use_cache = use_cache)[,
      paste0(aware_levels, "_days"), drop = FALSE])
    dept_total <- rowSums(dept_aware)
    effect <- .design_effect(
      dept_aware[dept_total > 0, "a_days"], dept_total[dept_total > 0],
      family = "binomial")
    if (identical(effect$status, "ok")) {
      bounds <- .clopper_pearson_ci(access / effect$effect,
                                    total / effect$effect, scale = 100)
      ci_lower <- bounds$lower
      ci_upper <- bounds$upper
    } else if (!reference) {
      # The Kish fallback belongs to the department edition alone: item 2
      # gives a reference's figure, which no design effect is estimated
      # from, no interval. The effective count is the share times Kish's
      # number, not the days scaled by it and divided: a share of at most 1
      # cannot round its product above the effective number, where scaling
      # the days first can, and the interval then refuses its count.
      kish <- .kish_effective_number(rowSums(as.matrix(get_risk_time(
        x, group_cols = "patient_key", use_cache = use_cache)[,
        paste0(aware_levels, "_days"), drop = FALSE])))
      bounds <- .clopper_pearson_ci((access / total) * kish, kish,
                                    scale = 100)
      ci_lower <- bounds$lower
      ci_upper <- bounds$upper
    }
  }

  tibble::tibble(
    factor = usage_density_access_share_level,
    n = access,
    pooled = if (total > 0) access / total * 100 else NA_real_,
    ci_lower = ci_lower,
    ci_upper = ci_upper)
}

# The departments' rows behind the Access share's quartiles: each department's
# Access substance-days over the substance-days on its own forms, so that the
# row's quartiles and their entering minimum run over that denominator and not
# over patient-days (API design §13.6.1). A department whose own
# substance-days are 0 holds no denominator and stands out, as the zero rules
# of the rows beside it leave it (§13.1.1, §13.1.3).
.usage_access_share_department_counts <- function(dept_risk) {
  aware <- as.matrix(dept_risk[, paste0(aware_levels, "_days"), drop = FALSE])
  tibble::tibble(
    factor = usage_density_access_share_level,
    department_key = dept_risk$enrollment_department_key,
    n = aware[, "a_days"],
    total = rowSums(aware))
}

# The pooled interval of each utilization row, from the days the departments
# hold (`counts`, one row per row key and department, its days `n` over that
# department's patient-days `total`) and the pooled patient-days: a group's
# rate, a ratio of days of therapy over patient-days, takes the gamma
# interval on the counts divided by the CR2 design effect of the days
# clustering in the departments (API design §13.1.4 item 2); a substance's
# rate, a share of the patient-days (§13.7), takes Clopper-Pearson on the
# effective days (item 3). Where the departments leave no design effect to
# estimate, the editions part: the reference table (`reference`) gives the
# row no interval, since item 2 reaches only a figure a design effect is
# estimated from, its rows at a pooled 0, a share of 100 per cent, fewer
# than two departments contributing a positive denominator, and a
# not-estimable design effect included; a department's figure keeps its
# interval (§13.1.3), the group's rate and the substance's share both
# standing on Kish's effective number of the dataset's patients, which the
# group's gamma interval divides and the substance's share counts
# (item 3).
# Before either edition and both branches, a substance whose days exceed
# the patient-days has no interval (§13.1.2), and neither has any row
# without patient-days.
.utilization_pooled_ci <- function(x, counts, patient_days, rows, use_cache,
                                   reference = TRUE) {
  if (nrow(rows) == 0L)
    return(tibble::tibble(ci_lower = numeric(), ci_upper = numeric()))
  # No department with patient-days - a dataset without stays - leaves no
  # group to estimate a design effect in.
  effects <- counts |>
    dplyr::filter(.data$total > 0)
  effects <- if (nrow(effects) == 0L)
    tibble::tibble(
      row_id = character(0), ratio_ok = logical(0),
      ratio_effect = numeric(0), share_ok = logical(0),
      share_effect = numeric(0))
  else effects |>
    dplyr::summarise(
      ratio = list(.design_effect(.data$n, .data$total, family = "poisson")),
      share = list(.design_effect(.data$n, .data$total, family = "binomial")),
      .by = "row_id") |>
    dplyr::mutate(
      ratio_ok = purrr::map_lgl(.data$ratio, ~ identical(.x$status, "ok")),
      ratio_effect = purrr::map_dbl(.data$ratio, ~ .x$effect),
      share_ok = purrr::map_lgl(.data$share, ~ identical(.x$status, "ok")),
      share_effect = purrr::map_dbl(.data$share, ~ .x$effect)) |>
    dplyr::select("row_id", "ratio_ok", "ratio_effect",
                  "share_ok", "share_effect")
  # Kish's effective number of the dataset's patients: their patient-days,
  # every patient's counted across its stays, which the department edition's
  # rows without a design effect divide their days by; the reference edition
  # gives those rows no interval, so only the department edition asks for
  # this number.
  kish <- if (!reference && !is.na(patient_days) && patient_days > 0)
    .kish_effective_number(.known_day_totals(get_risk_time(
      x, group_cols = "patient_key", use_cache = use_cache)$patient_days))
  joined <- rows |>
    dplyr::left_join(effects, by = "row_id", na_matches = "na")
  purrr::pmap(
    joined[c("row_type", "n", "ratio_ok", "ratio_effect",
             "share_ok", "share_effect")],
    function(row_type, n, ratio_ok, ratio_effect, share_ok, share_effect) {
      if (is.na(patient_days) || patient_days == 0L)
        return(tibble::tibble(ci_lower = NA_real_, ci_upper = NA_real_))
      if (identical(as.character(row_type), "atc5")) {
        if (!isTRUE(ratio_ok) && reference)
          return(tibble::tibble(ci_lower = NA_real_, ci_upper = NA_real_))
        bounds <- if (isTRUE(ratio_ok))
          .gamma_rate_ci(n / ratio_effect, patient_days / ratio_effect,
                         multiplier = 1000)
        else
          # The department edition's group of a rate, without a design
          # effect to divide by, stands on the Kish effective number its
          # substances' shares take (§13.1.4 item 4).
          .gamma_rate_ci(n * kish / patient_days, kish,
                         multiplier = 1000)
      } else if (n > patient_days) {
        # A share whose days exceed their denominator has no interval
        # (§13.1.2) on either of its branches: the guard precedes the
        # design effect, which the filtered departments can leave
        # estimable although the pooled days exceed the pooled
        # patient-days; the validation error §13.1.5 names it on the
        # data.
        return(tibble::tibble(ci_lower = NA_real_, ci_upper = NA_real_))
      } else if (!isTRUE(share_ok) && reference) {
        return(tibble::tibble(ci_lower = NA_real_, ci_upper = NA_real_))
      } else if (isTRUE(share_ok)) {
        bounds <- .clopper_pearson_ci(
          n / share_effect, patient_days / share_effect, scale = 1000)
      } else {
        # The same fallback as the Access share's, on Kish's effective
        # number above: the share of the patient-days times that number, so
        # that rounding cannot lift the effective count above it.
        bounds <- .clopper_pearson_ci(
          (n / patient_days) * kish, kish, scale = 1000)
      }
      tibble::tibble(ci_lower = bounds$lower, ci_upper = bounds$upper)
    }) |>
    purrr::list_rbind()
}

# The share of the patients receiving each row's substance or group, over
# the patients given any antibiotic (API design §13.7): for every row of
# `keys` by `row_id` and `row_type`, `n_receiving`, the patients an entry
# of the row's substance or group records, `n_any_antibiotic`, the
# dataset's patients with any substance entry, the same in every row,
# `pooled_share`, the first over the second times 100, empty where no
# patient received any antibiotic, and its interval `ci_lower_share` and
# `ci_upper_share`: for a department's own table (`reference` false)
# Clopper-Pearson on the counts at a design effect of 1, since the
# patients are counted once each, which makes every patient their own
# cluster (§13.1.4 item 4); a reference's share divides the counts by the
# CR2 design effect of the patients clustering in the departments with a
# patient given any antibiotic (item 2), and stands without an interval
# where that effect is not estimable. The departments' quartiles of the
# share, `q1_share` to `q3_share`, take a department holding at least the
# 5 patients given any antibiotic `quartile_minimum_denominator` gives a
# count denominator, at a share of 0 where none of its patients received
# the row's substance or group; the row shows its quartiles where at
# least 5 departments enter, and `share_quartile_departments` counts the
# entering departments whether or not the row shows them. The quartiles'
# interval is the order-statistic one on the entering departments' shares
# (§13.1.4 item 1), `q1_share_ci_lower` to `q3_share_ci_upper`, with the
# open sides the rate quartiles beside them show. The patient of an entry
# and the department of its stay come from
# get_substance_receiving_patients(), which counts an entry as it is
# entered, whether or not it records days.
.utilization_share_columns <- function(x, keys, use_cache = TRUE,
                                       reference = TRUE) {
  receiving <- get_substance_receiving_patients(
    x, level = "substance", group_cols = "enrollment_department_key",
    use_cache = use_cache)
  atc5_receiving <- get_substance_receiving_patients(
    x, level = "atc5", group_cols = "enrollment_department_key",
    use_cache = use_cache)
  receiving <-
    receiving |> dplyr::rename(department_key = "enrollment_department_key")
  atc5_receiving <-
    atc5_receiving |>
    dplyr::rename(department_key = "enrollment_department_key")

  # The patients given any antibiotic: a patient with entries in several
  # departments counts once in the dataset and once in each department.
  denominators <- tibble::tibble(
    n_any_antibiotic = dplyr::n_distinct(receiving$patient_key))
  department_denominators <- receiving |>
    dplyr::summarise(
      n_any_antibiotic = dplyr::n_distinct(.data$patient_key),
      .by = "department_key")

  # The pooled counts take the distinct patients of each code: these
  # tables are grouped by department, where the patient of a transfer
  # stands once in each of its departments, and a pooled row counts every
  # patient once however many departments hold its entry. The
  # department-level counts below keep the grouped table as it is: a
  # patient receiving in two departments counts in both of them.
  num_den <- dplyr::bind_rows(
    receiving |>
      dplyr::distinct(.data$code, .data$patient_key) |>
      dplyr::count(.data$code, name = "n_receiving") |>
      dplyr::mutate(row_type = "substance", .keep = "all"),
    atc5_receiving |>
      dplyr::distinct(.data$code, .data$patient_key) |>
      dplyr::count(.data$code, name = "n_receiving") |>
      dplyr::mutate(row_type = "atc5", .keep = "all"))

  pooled <- keys |>
    dplyr::left_join(
      num_den,
      by = c("row_id" = "code", "row_type"), na_matches = "na") |>
    dplyr::mutate(n_receiving = dplyr::coalesce(.data$n_receiving, 0L)) |>
    dplyr::bind_cols(denominators) |>
    dplyr::mutate(
      pooled_share = .data$n_receiving /
        dplyr::na_if(.data$n_any_antibiotic, 0L) * 100)


  # The departments' shares: every department of the risk time enters
  # every row's grid, at a share of 0 where none of its patients received
  # the row's substance or group; a department whose patients received no
  # antibiotic holds no denominator and stands out.
  departments <- get_risk_time(
    x, group_cols = "enrollment_department_key", use_cache = use_cache) |>
    dplyr::distinct(.data$enrollment_department_key) |>
    dplyr::rename(department_key = "enrollment_department_key")
  counts <- keys |>
    tidyr::expand_grid(department_key = departments$department_key) |>
    dplyr::left_join(
      dplyr::bind_rows(
        receiving |>
          dplyr::count(
            .data$code, .data$department_key, name = "n_receiving") |>
          dplyr::mutate(row_type = "substance", .keep = "all"),
        atc5_receiving |>
          dplyr::count(
            .data$code, .data$department_key, name = "n_receiving") |>
          dplyr::mutate(row_type = "atc5", .keep = "all")),
      by = c("row_id" = "code", "row_type", "department_key"),
      na_matches = "na") |>
    dplyr::mutate(n_receiving = dplyr::coalesce(.data$n_receiving, 0L)) |>
    dplyr::left_join(department_denominators, by = "department_key",
                     na_matches = "na")

  # The reference's share divides the counts by the CR2 design effect of
  # the patients clustering in the departments with a patient given any
  # antibiotic (§13.1.4 item 2); a department's own share stands at the
  # raw counts, the patients their own clusters (item 4).
  entered <- counts |>
    dplyr::filter(!is.na(.data$n_any_antibiotic),
                  .data$n_any_antibiotic > 0)
  effects <- if (nrow(entered) == 0L)
    # No department gives a patient any antibiotic: no design effect
    # stands anywhere, so the rows carry no effects to divide by and the
    # bounds pmap reads them all as empty.
    tibble::tibble(row_id = character(), row_type = character(),
                   share_ok = logical(), share_effect = numeric())
  else
    entered |>
    dplyr::summarise(
      share = list(.design_effect(.data$n_receiving,
                                  .data$n_any_antibiotic,
                                  family = "binomial")),
      .by = c("row_id", "row_type")) |>
    dplyr::mutate(
      share_ok = purrr::map_lgl(.data$share, ~ identical(.x$status, "ok")),
      share_effect = purrr::map_dbl(.data$share, ~ .x$effect)) |>
    dplyr::select("row_id", "row_type", "share_ok", "share_effect")
  bounds <- purrr::pmap(
    pooled |>
      dplyr::left_join(effects, by = c("row_id", "row_type"),
                       na_matches = "na") |>
      dplyr::select("n_receiving", "n_any_antibiotic", "share_ok",
                    "share_effect"),
    function(n_receiving, n_any_antibiotic, share_ok, share_effect) {
      if (n_any_antibiotic == 0L)
        return(tibble::tibble(ci_lower_share = NA_real_,
                              ci_upper_share = NA_real_))
      if (!reference) {
        ci <- .clopper_pearson_ci(n_receiving, n_any_antibiotic,
                                  scale = 100)
      } else if (!isTRUE(share_ok)) {
        return(tibble::tibble(ci_lower_share = NA_real_,
                              ci_upper_share = NA_real_))
      } else {
        ci <- .clopper_pearson_ci(n_receiving / share_effect,
                                  n_any_antibiotic / share_effect,
                                  scale = 100)
      }
      tibble::tibble(ci_lower_share = ci$lower, ci_upper_share = ci$upper)
    }) |>
    purrr::list_rbind(
      ptype = tibble::tibble(ci_lower_share = numeric(),
                          ci_upper_share = numeric()))

  entering <- counts |>
    dplyr::filter(!is.na(.data$n_any_antibiotic),
                  .data$n_any_antibiotic >=
                    quartile_minimum_denominator[["count"]]) |>
    dplyr::summarise(
      share_quartile_departments = dplyr::n(),
      median_denominator = stats::median(.data$n_any_antibiotic),
      events = list(.data$n_receiving),
      exposure = list(.data$n_any_antibiotic),
      .by = c("row_id", "row_type"))
  grid <- pooled |>
    dplyr::select("row_id", "row_type", "pooled_share") |>
    dplyr::left_join(entering, by = c("row_id", "row_type"),
                     na_matches = "na") |>
    dplyr::mutate(
      share_quartile_departments = dplyr::coalesce(
        .data$share_quartile_departments, 0L),
      # §13.1.1's display test, the same `.department_quartiles()` gives
      # the rate family: shown where at least 5 departments enter, the
      # row's pooled share is above 0, and the entering departments'
      # median denominator exceeds the denominator in which the pooled
      # share gives 1 patient - the share's scale of 100 over it.
      shown = .data$share_quartile_departments >= 5L &
        !is.na(.data$pooled_share) & .data$pooled_share > 0 &
        .data$median_denominator > 100 / .data$pooled_share)

  hidden <- tibble::tibble(
    q1_share = NA_real_, q2_share = NA_real_, q3_share = NA_real_,
    q1_share_ci_lower = NA_real_, q1_share_ci_upper = NA_real_,
    q2_share_ci_lower = NA_real_, q2_share_ci_upper = NA_real_,
    q3_share_ci_lower = NA_real_, q3_share_ci_upper = NA_real_)
  quartiles <- purrr::pmap(
    grid[c("shown", "events", "exposure")],
    function(shown, events, exposure) {
      if (!isTRUE(shown))
        return(hidden)
      q <- stats::quantile(events / exposure * 100, probs = quartile_probs,
                           names = FALSE)
      ci <- .order_statistic_quartile_ci(events, exposure, multiplier = 100)
      tibble::tibble(
        q1_share = q[1], q2_share = q[2], q3_share = q[3],
        q1_share_ci_lower = ci$q1_ci_lower,
        q1_share_ci_upper = ci$q1_ci_upper,
        q2_share_ci_lower = ci$q2_ci_lower,
        q2_share_ci_upper = ci$q2_ci_upper,
        q3_share_ci_lower = ci$q3_ci_lower,
        q3_share_ci_upper = ci$q3_ci_upper)
    }) |>
    purrr::list_rbind()

  # the rows of every piece stand in keys' order: pooled keys the
  # joined rows by the keys' own order, the interval and quartile pieces
  # follow it, so the table builder can append them with bind_cols.
  dplyr::bind_cols(
    pooled[c("n_receiving", "n_any_antibiotic", "pooled_share")],
    bounds,
    if (nrow(grid) == 0L) hidden[0, ] else quartiles,
    grid["share_quartile_departments"])
}

#' Get the antibiotic utilization table with ATC5/substance-level rates
#'
#' @param x The data set which can be either a neoipcr_ds or a neoipcr_rep_ds
#'  object. In case of a neoipcr_rep_ds it has to be a neoipcr_ref_ds if
#'  include_quartiles is TRUE.
#' @param use_cache Whether the builder may read the figures cached on `x`.
#'   Either way it caches the figures it computes on `x`, unlike
#'   [calculate_department_data()] and [calculate_reference_data()], which
#'   under `FALSE` compute on a cache private to the call. Ignored if `x` is a
#'   `neoipcr_rep_ds` object.
#' @param include_quartiles Include quartile columns (q1, q2, q3) in the output.
#'  Set to FALSE for department-level reports to simplify output.
#'
#' @returns A table containing antibiotic use rates per 1000 patient-days,
#'  per substance and ATC5 group, with hierarchical row structure: every
#'  substance and group with an entry keeps its row, at 0 known days where
#'  its entries record none, and a substance the AWaRe metadata gives no
#'  category carries `"nc"` in `aware` where the others carry their option's
#'  code. `ci_lower` and `ci_upper` give the row's 95% interval on the
#'  effective counts of the clustering of the days in departments: the
#'  gamma interval for a group, a ratio of days of therapy over
#'  patient-days, and Clopper-Pearson on the effective days for a
#'  substance, a share of the patient-days. In a reference table, the
#'  bounds are `NA` wherever the departments leave no design effect to
#'  estimate, the rows at a pooled 0, a substance share of 100 per cent,
#'  a figure to which fewer than two departments contribute patient-days,
#'  and a not-estimable design effect included; a department's own figure
#'  keeps its interval there, the group's rate and the substance's share
#'  both standing on Kish's effective number of the dataset's patients.
#'  Both
#'  editions leave the bounds empty where a substance's days exceed the
#'  patient-days, and where the pooled patient-days are 0. With
#'  `include_quartiles`, the departments' quartiles of the rate
#'  per 1000 patient-days (`q1`, `q2`, `q3`) and their order-statistic
#'  intervals (`q1_ci_lower` to `q3_ci_upper`), `NA` wherever a rank leaves
#'  the side open: a department enters a row's quartiles with at least 50
#'  of its patient-days, at 0 where it used none of the substance or group;
#'  the quartiles are shown where at least five departments enter, the
#'  row's pooled days are above 0, and the entering departments' median
#'  patient-days exceed the patient-days in which the pooled rate gives one
#'  day of the row's substance or group; `quartile_departments` gives that
#'  number whether or not the quartiles are shown.
#'  Each row also carries the patients the entries of its substance or group
#'  record (`n_receiving`), the patients with any antibiotic entry
#'  (`n_any_antibiotic`, the same in every row), their share as a per cent
#'  (`pooled_share`, empty where no patient received any antibiotic) with its
#'  Clopper-Pearson interval (`ci_lower_share`, `ci_upper_share`): at a
#'  design effect of 1 in a department's own table, on the counts divided
#'  by the CR2 design effect of the patients clustering in the departments
#'  in a reference's, empty there wherever that effect is not estimable.
#'  With `include_quartiles`, the departments' quartiles of that share
#'  (`q1_share` to `q3_share`), their order-statistic interval
#'  (`q1_share_ci_lower` to `q3_share_ci_upper`) and their entering count
#'  (`share_quartile_departments`); a department enters a row's share
#'  quartiles with at least 5 of its patients given any antibiotic, and
#'  the row shows the quartiles where at least 5 departments enter, the
#'  row's pooled share is above 0, and the entering departments' median
#'  count of patients given any antibiotic exceeds the count in which
#'  the pooled share gives one patient.
#' @export
get_antibiotic_utilization_table <- function(
    x, use_cache = TRUE, include_quartiles = TRUE) {
  cache_key <- "antibiotic_utilization_table"
  if (!is.null(r <- x |> check_ds_and_try_get_table(
    cache_key, use_cache, include_quartiles)))
    return(r)

  patient_days <- get_risk_time(x, use_cache = use_cache)$patient_days

  # The AWaRe category a row carries: the metadata's option group code, and
  # "nc" for a substance whose value is none of the three AWaRe option codes,
  # the category that counts the risk factors' unclassified days too; a
  # group's row holds none of its own.
  aware_option_levels <- c("WHO_AWARE_ACCESS", "WHO_AWARE_WATCH",
                           "WHO_AWARE_RESERVE", "nc")

  # ATC5-level totals. The group of no code, which collects the substances
  # the metadata places in no group, is shown "No ATC group"; its `atc5_group`
  # stays missing, so the table still joins it across datasets by that
  # absence.
  atc5_totals <- summarise_substance_days(x, level = "atc5", use_cache = use_cache) |>
    dplyr::rename(n = "days") |>
    dplyr::mutate(
      row_id = .data$code,
      atc5_group = .data$code,
      display_name = dplyr::if_else(
        is.na(.data$code), gettext("No ATC group"), .data$display_name),
      row_type = factor("atc5", levels = c("atc5", "substance")),
      aware = factor(NA_character_, levels = aware_option_levels))

  # Substance-level totals. A substance of no ATC5 option group keeps its row
  # under the group of no code, which the table shows beside its substances.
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
      aware = factor(
        ifelse(as.character(.aware_level(.data$WHO_AWARE)) %in%
                 aware_levels[1:3],
               as.character(.data$WHO_AWARE), "nc"),
        levels = aware_option_levels)) |>
    dplyr::select(!c("WHO_AWARE", "ATC5"))

  # The departments' days of every row, over the departments of the risk
  # time: one that used none of the substance or group stands at 0. The
  # pooled interval estimates its design effect over these departments
  # (API design §13.1.4), and the quartiles take the same grid.
  dept_totals <- dplyr::bind_rows(
    summarise_substance_days(
      x, level = "substance", group_cols = "enrollment_department_key",
      use_cache = use_cache) |>
      dplyr::mutate(
        row_id = .data$code,
        department_key = .data$enrollment_department_key,
        n = .data$days,
        .keep = "none"),
    summarise_substance_days(
      x, level = "atc5", group_cols = "enrollment_department_key",
      use_cache = use_cache) |>
      dplyr::mutate(
        row_id = .data$code,
        department_key = .data$enrollment_department_key,
        n = .data$days,
        .keep = "none"))

  # The departments of the risk time, not only those that recorded days: one
  # that used none enters at 0. The group of no ATC5 code stands in the
  # table like any other, so its row enters the grid too.
  dept_risk <- get_risk_time(
    x, group_cols = "enrollment_department_key", use_cache = use_cache)
  counts <- tidyr::expand_grid(
    row_id = unique(dept_totals$row_id),
    department_key = dept_risk$enrollment_department_key) |>
    dplyr::left_join(dept_totals, by = c("row_id", "department_key"),
                     na_matches = "na") |>
    dplyr::mutate(n = dplyr::coalesce(.data$n, 0L)) |>
    dplyr::left_join(
      dept_risk |>
        dplyr::select("department_key" = "enrollment_department_key",
                      "patient_days"),
      by = "department_key") |>
    dplyr::mutate(
      row_id = .data$row_id,
      department_key = .data$department_key,
      n = .data$n,
      total = .data$patient_days,
      .keep = "none")

  # The share columns beside either edition: the quartiles and their
  # entering count stand only where the quartiles are asked for, as the
  # rate quartiles beside them do.
  share_columns <- c("n_receiving", "n_any_antibiotic", "pooled_share",
    "ci_lower_share", "ci_upper_share",
    if (include_quartiles) share_quartile_cols)

  # Every substance and group with an entry keeps its row, at 0 known days
  # where all its entries lack days. The rate stands per 1000 patient-days,
  # as the protocol's text gives it (API design §13.7).
  r <- dplyr::bind_rows(atc5_totals, substance_totals) |>
    dplyr::mutate(
      pooled = .data$n / dplyr::na_if(patient_days, 0L) * 1000) |>
    (\(d) dplyr::bind_cols(
      d, .utilization_pooled_ci(x, counts, patient_days, d, use_cache,
                               reference = include_quartiles),
      .utilization_share_columns(x, d, use_cache = use_cache,
                                   reference = include_quartiles)))()

  if (include_quartiles) {
    # Every department with the minimum of its patient-days enters every
    # row's quartiles, at 0 where it used none of the substance or group;
    # the shared rule below the builder gives the minimum and the gate.
    r <- r |>
      dplyr::left_join(
        .infectious_agent_rate_columns(
          counts,
          keys = r["row_id"],
          by = "row_id",
          scale = 1000,
          interval = "poisson",
          denominator = "days",
          include_quartiles = TRUE) |>
          dplyr::select(-c("n", "total", "pooled", "ci_lower", "ci_upper")),
        by = "row_id", na_matches = "na")

    # The quartiles' intervals are the order-statistic ones on the rates
    # of the departments that enter the row (API design §13.1.4 item 1);
    # the shared builder above returns the bootstrap interval it carries,
    # which is not this table's method, and the order-statistic interval
    # stores `NA` for the open side its ranks leave open. `q1` stands
    # wherever the shared rule shows the row's quartiles.
    entering <- counts |>
      dplyr::filter(.data$total >= quartile_minimum_denominator[["days"]])
    quartiles <- entering |>
      dplyr::summarise(
        quartile = list(.order_statistic_quartile_ci(
          .data$n, .data$total, multiplier = 1000)),
        .by = "row_id")
    hidden <- tibble::tibble(
      q1_ci_lower = NA_real_, q1_ci_upper = NA_real_,
      q2_ci_lower = NA_real_, q2_ci_upper = NA_real_,
      q3_ci_lower = NA_real_, q3_ci_upper = NA_real_)
    quartile_ci <- r |>
      dplyr::left_join(quartiles, by = "row_id", na_matches = "na") |>
      {\(d) purrr::pmap(
        d[c("q1", "quartile")],
        function(q1, quartile) {
          if (is.na(q1) || !is.list(quartile))
            return(hidden)
          quartile[c("q1_ci_lower", "q1_ci_upper", "q2_ci_lower",
                     "q2_ci_upper", "q3_ci_lower", "q3_ci_upper")]
        }) |>
        purrr::list_rbind()}()
    r <- dplyr::bind_cols(
      r |>
        dplyr::select(!dplyr::all_of(c(
          "q1_ci_lower", "q1_ci_upper", "q2_ci_lower", "q2_ci_upper",
          "q3_ci_lower", "q3_ci_upper"))),
      quartile_ci)
  }

  # Sort: by ATC5 group, then ATC5 header before substances, then by code
  r |>
    dplyr::arrange(.data$atc5_group, .data$row_type, .data$row_id) |>
    dplyr::select("row_id", "atc5_group", "row_type", "display_name", "aware",
                  "n", "pooled", "ci_lower", "ci_upper",
                  tidyselect::any_of(c(share_columns, "q1", "q2", "q3", "quartile_departments",
                    "q1_ci_lower", "q1_ci_upper",
                    "q2_ci_lower", "q2_ci_upper",
                    "q3_ci_lower", "q3_ci_upper"))) |>
    cache(x, cache_key)
}

# The surgery table's rows: the overall row first, then the eight groups in
# their fixed order, each row standing even where the dataset holds no
# surgical procedure of its group (§13.9.3).
.surgery_row_levels <- append("overall", as.character(.procedure_group_levels))

# The grid a surgical measure is read over for the design effect and the
# quartiles: `row_levels` under each of the `department_keys`, which the
# callers' filters restrict to the entering departments, with each pair's
# counts from `counts` and empty where it holds none; `by` names the row
# key column.
.surgery_department_grid <- function(row_levels, department_keys, counts,
                                     by = "pro_cat") {
  tidyr::expand_grid(!!by := row_levels, department_key = department_keys) |>
    dplyr::left_join(
      counts,
      by = c(by, department_key = "department_key"),
      na_matches = "na")
}

# The surgery table's measures (API design §13.9.3) for one dataset: the
# share of the patients operated on over every patient, and the operations
# per patient operated on. Every row stands: "Overall" first, then the
# eight groups, a group with no surgical procedure at no patient operated
# on and no operations figure over none.
#
# `reference` marks the reference edition. Its pooled interval stands on
# the effective counts of the operations clustering in the departments
# (§13.1.4 item 2) and leaves no interval where no design effect can be
# estimated: from fewer than two contributing departments, over a pooled 0
# and over a pooled share of 100 %, which leave no variance. The dataset
# edition's share counts every patient once, which makes the patients
# their own clusters at a design effect of 1 (item 4), so its interval of a
# 0 stands; its operations ratio, without a reference, falls back to one
# effective operation per patient operated on (item 4), takes the larger
# of that fallback and its own design effect over the operated patients
# while that rests on fewer than 8 degrees of freedom, and keeps its own
# at 8 degrees of freedom or more. No lower
# limit of the ratio prints below one operation, where the measure can
# never fall below it (§13.1.4).
.surgery_rate_measures <- function(x, reference = TRUE, use_cache = TRUE) {
  patients <- get_risk_population(x, use_cache = use_cache)
  patients_by_dept <- get_risk_population(
    x, group_cols = "enrollment_department_key", use_cache = use_cache)
  counts <- get_surgery_counts(x, use_cache = use_cache)
  counts_by_group <- get_surgery_counts(
    x, group_cols = "pro_cat", use_cache = use_cache) |>
    dplyr::mutate(pro_cat = as.character(.data$pro_cat))
  counts_by_dept <- get_surgery_counts(
    x, group_cols = "enrollment_department_key", use_cache = use_cache) |>
    dplyr::rename(department_key = "enrollment_department_key")
  counts_by_dept_group <- get_surgery_counts(
    x,
    group_cols = c("enrollment_department_key", "pro_cat"),
    use_cache = use_cache) |>
    dplyr::rename(department_key = "enrollment_department_key") |>
    dplyr::mutate(pro_cat = as.character(.data$pro_cat))
  # The department edition's operations ratio estimates its own design
  # effect over the patients operated on; the reference edition's stands
  # on the departments and asks for none of these.
  counts_by_patient <- if (!reference)
    get_surgery_counts(x, group_cols = "patient_key", use_cache = use_cache)
  counts_by_patient_group <- if (!reference)
    get_surgery_counts(
      x, group_cols = c("patient_key", "pro_cat"), use_cache = use_cache) |>
      dplyr::mutate(pro_cat = as.character(.data$pro_cat))

  r <- tibble::tibble(pro_cat = .surgery_row_levels) |>
    dplyr::left_join(counts_by_group, by = "pro_cat", na_matches = "na") |>
    dplyr::mutate(
      n_patients_operated = dplyr::coalesce(.data$n_patients_operated, 0L),
      n_operations = dplyr::coalesce(.data$n_operations, 0L))
  r[1L, c("n_patients_operated", "n_operations")] <-
    counts[c("n_patients_operated", "n_operations")]
  r <- r |>
    dplyr::mutate(
      n_patients = patients$n_patients,
      .before = "n_patients_operated") |>
    dplyr::mutate(
      pooled_share = .data$n_patients_operated /
        dplyr::na_if(.data$n_patients, 0L) * 100,
      pooled_operations = .data$n_operations /
        dplyr::na_if(.data$n_patients_operated, 0L))

  # The department grid of every row, zero-filled where a department holds
  # no procedure of the group; the overall row stands beside the groups.
  department_keys <- patients_by_dept$enrollment_department_key
  dept_counts <- dplyr::bind_rows(
    counts_by_dept |> dplyr::mutate(pro_cat = "overall"),
    counts_by_dept_group)
  grid <- .surgery_department_grid(
    .surgery_row_levels, department_keys, dept_counts) |>
    dplyr::mutate(
      n_patients_operated = dplyr::coalesce(.data$n_patients_operated, 0L),
      n_operations = dplyr::coalesce(.data$n_operations, 0L)) |>
    dplyr::left_join(
      patients_by_dept |>
        dplyr::rename(department_key = "enrollment_department_key"),
      by = "department_key", na_matches = "na")

  # The design effect of each row's measure over its clusters, one
  # estimate per row: the departments for a reference's pooled figure
  # (item 2), the operated patients for a department edition's operations
  # ratio of its own (item 4). Rows whose denominator the clusters leave
  # at 0 everywhere estimate nothing.
  empty_effects <- tibble::tibble(
    pro_cat = character(0), ok = logical(0),
    effect = numeric(0), df = numeric(0))
  measure_effects <- function(clusters, y, w, family) {
    # Clusters whose denominator is 0 estimate nothing, and a row none of
    # the clusters enters with a positive denominator takes no effect at
    # all: the filter runs before the grouping, so every row that reaches
    # the estimation has a cluster behind it.
    entered <- clusters |>
      dplyr::filter(.data[[w]] > 0)
    if (nrow(entered) == 0L)
      return(empty_effects)
    entered |>
      dplyr::summarise(
        de = list(.design_effect(.data[[y]], .data[[w]], family = family)),
        .by = "pro_cat") |>
      dplyr::mutate(
        ok = purrr::map_lgl(.data$de, ~ identical(.x$status, "ok")),
        effect = purrr::map_dbl(.data$de, ~ .x$effect),
        df = purrr::map_dbl(.data$de, ~ .x$df)) |>
      dplyr::select("pro_cat", "ok", "effect", "df")
  }
  # The reference edition estimates its design effects over the
  # departments; the department edition's operations ratio estimates its
  # own over the patients operated on, and its share needs no effect at
  # all (item 4). An edition that asks for an effect takes the empty table
  # for the one it does not, so both join the same way.
  share_effects <- if (reference)
    measure_effects(grid, "n_patients_operated", "n_patients", "binomial")
  else
    empty_effects
  operations_dept_effects <- if (reference)
    measure_effects(grid, "n_operations", "n_patients_operated", "poisson")
  else
    empty_effects
  # Every operation of a patient counts within that patient: the patients
  # are the department edition's clusters, each standing with its own
  # operations over a denominator of one.
  operations_patient_effects <- if (!reference)
    measure_effects(
      dplyr::bind_rows(
        counts_by_patient |> dplyr::mutate(pro_cat = "overall"),
        counts_by_patient_group) |>
        dplyr::mutate(cluster_denominator = 1),
      "n_operations", "cluster_denominator", "poisson")
  else
    empty_effects

  share_join <- r[c("pro_cat", "n_patients_operated", "n_patients")] |>
    dplyr::left_join(share_effects, by = "pro_cat", na_matches = "na") |>
    dplyr::rename(n_op = "n_patients_operated", n_pat = "n_patients") |>
    dplyr::select("n_op", "n_pat", "ok", "effect")
  share_bounds <- purrr::pmap(
    share_join,
    function(n_op, n_pat, ok, effect) {
      # A row the risk population does not know has no denominator at
      # all, and no share is taken over nothing: its share stands
      # empty. A row whose count of infants operated on exceeds its patients holds
      # counts that cannot both be true of one population, and a share
      # over it has no interval: the Clopper-Pearson bound is a bound
      # for a part over its whole.
      if (is.na(n_pat) || n_pat == 0L || n_op > n_pat ||
          (reference && !isTRUE(ok)))
        return(tibble::tibble(ci_lower_share = NA_real_,
                              ci_upper_share = NA_real_))
      d <- if (reference) effect else 1
      ci <- .clopper_pearson_ci(n_op / d, n_pat / d, scale = 100)
      tibble::tibble(ci_lower_share = ci$lower, ci_upper_share = ci$upper)
    })
  operations_join <- r[c("pro_cat", "n_patients_operated", "n_operations")] |>
    dplyr::left_join(
      if (reference) operations_dept_effects
      else operations_patient_effects,
      by = "pro_cat", na_matches = "na") |>
    dplyr::rename(
      n_op = "n_patients_operated", n_ops = "n_operations",
      effect_ok = "ok", effect_df = "df") |>
    dplyr::select(-"pro_cat")
  operations_bounds <- purrr::pmap(
    operations_join,
    function(n_op, n_ops, effect_ok, effect, effect_df) {
      if (n_op == 0L)
        return(tibble::tibble(ci_lower_operations = NA_real_,
                              ci_upper_operations = NA_real_))
      # The fallback of one effective operation per patient operated on
      # (item 4): the design effect that leaves the effective operations
      # at the patients' number.
      d <- n_ops / n_op
      if (reference) {
        if (!isTRUE(effect_ok))
          return(tibble::tibble(ci_lower_operations = NA_real_,
                                ci_upper_operations = NA_real_))
        d <- effect
      } else if (isTRUE(effect_ok)) {
        # Item 4: below 8 degrees of freedom the figure takes the larger
        # of the fallback and its own, so no interval falls below the
        # figure's own estimate; at 8 or more it keeps its own.
        d <- if (.df_below8(effect_df)) max(d, effect) else effect
      }
      ci <- .gamma_rate_ci(n_ops / d, n_op / d, multiplier = 1)
      tibble::tibble(ci_lower_operations = ci$lower,
                     ci_upper_operations = ci$upper)
    })

  r <- r |>
    dplyr::bind_cols(purrr::list_rbind(share_bounds)) |>
    dplyr::bind_cols(purrr::list_rbind(operations_bounds)) |>
    dplyr::mutate(
      ci_lower_operations = .cut_ci_lower(
        .data$ci_lower_operations,
        .measure_minimum("operations_per_patient")),
      pro_cat = factor(.data$pro_cat, levels = .surgery_row_levels))
  r
}

# The departments' quartiles of one surgery measure: the engine's entry at
# `quartile_minimum_denominator` of the row's denominator, its display test
# over the entering departments, and the order-statistic interval of the
# same departments (§13.1.4 item 1), the point quartiles the engine shows
# standing wherever it shows them. `entering` holds the departments that
# enter the row - the engine's filter applied to the same grid it is given
# - with `events` and `denominator`; the interval's lower limits are cut
# at the measure's minimum, an open side staying `NA` to print as the
# minimum by the report's rule.
.surgery_quartile_family <- function(entering, pooled, fam, multiplier,
                                      minimum) {
  quartiles <- .department_quartiles(
    entering, pooled, by = "pro_cat", scale = multiplier, type = "none",
    denominator = "count") |>
    dplyr::select(-tidyselect::matches("_ci_(lower|upper)$"))
  entering_by_row <- split(
    entering[, c("events", "denominator")], entering$pro_cat)
  hidden <- tibble::tibble(
    q1_ci_lower = NA_real_, q1_ci_upper = NA_real_,
    q2_ci_lower = NA_real_, q2_ci_upper = NA_real_,
    q3_ci_lower = NA_real_, q3_ci_upper = NA_real_)
  cis <- purrr::pmap(
    list(
      shown = quartiles$q1,
      pro_cat = as.character(quartiles$pro_cat)),
    function(shown, pro_cat) {
      if (is.na(shown))
        return(hidden)
      d <- entering_by_row[[pro_cat]]
      if (is.null(d) || nrow(d) == 0L)
        return(hidden)
      ci <- .order_statistic_quartile_ci(
        d$events, d$denominator, multiplier = multiplier)
      hidden[c("q1_ci_lower", "q1_ci_upper", "q2_ci_lower", "q2_ci_upper",
                "q3_ci_lower", "q3_ci_upper")] <-
        ci[c("q1_ci_lower", "q1_ci_upper", "q2_ci_lower", "q2_ci_upper",
             "q3_ci_lower", "q3_ci_upper")]
      hidden
    })
  # The family token stands last in the point, interval and entering-count
  # names, ahead of a benchmark's `_own` or `_ref` suffix, so `q1` becomes
  # `q1_share`, its interval `q1_ci_lower_share`, and the entering count
  # `quartile_departments_share`.
  fam_name <- function(nm) {
    dplyr::case_when(
      nm == "quartile_departments" | grepl("^q[123]", nm) ~
        paste0(nm, "_", fam),
      .default = nm)
  }
  dplyr::bind_cols(quartiles, purrr::list_rbind(cis)) |>
    dplyr::mutate(
      dplyr::across(
        tidyselect::ends_with("_ci_lower"),
        ~ .cut_ci_lower(.x, minimum))) |>
    dplyr::rename_with(fam_name, !"pro_cat")
}

#' Get the table of the surgery measures of operated infants
#'
#' The table of API design §13.9 for one dataset: per procedure group and
#' overall, the share of the patients operated on over every patient with
#' its Clopper-Pearson interval, and the operations per patient operated on
#' with its gamma interval, each on the effective counts of §13.1.4. All
#' nine rows stand, the overall row first; a group the dataset holds no
#' surgical procedure of stands at no patient operated on and no
#' operations figure over none. The dataset edition's share counts every
#' patient once, at a design effect of 1. Its operations ratio rests on
#' the design effect of its own operations clustering in the patients
#' operated on at eight degrees of freedom or more, takes the larger of
#' that effect and the fallback of one effective operation per patient
#' operated on below eight, and the fallback alone where no effect can be
#' estimated; no lower limit of the ratio prints below one operation.
#'
#' @param x A `neoipcr_ds` dataset.
#' @param use_cache Whether the builder may read the figures cached on `x`.
#'   Either way it caches the figures it computes on `x`, unlike
#'   [calculate_department_data()] and [calculate_reference_data()], which
#'   under `FALSE` compute on a cache private to the call.
#'
#' @returns A tibble with the columns `pro_cat`, `n_patients`,
#'  `n_patients_operated`, `n_operations`, `pooled_share`, `ci_lower_share`,
#'  `ci_upper_share`, `pooled_operations`, `ci_lower_operations` and
#'  `ci_upper_operations`.
#' @export
get_surgery_rate_table <- function(x, use_cache = TRUE) {
  check_neoipcr_ds(x)

  cache_key <- paste0("surgery_rate_table.v", .surgical_definitions_version())
  if(use_cache && !is.null(r <- get_cached(x, cache_key)))
    return(r)

  # Behind the cache lookup, as the refusal in
  # check_ds_and_try_get_table() is: the refusal guards
  # recomputation, not a stored result, so a table already computed
  # for the dataset is served even when its events lack the pair.
  assert_hierarchy_pair(x, fn_name = "get_surgery_rate_table")

  .surgery_rate_measures(x, reference = FALSE, use_cache = use_cache) |>
    add_class("neoipcr_tbl_sr") |>
    cache(x, cache_key)
}


#' Get the reference table of the surgery measures of operated infants
#'
#' The dataset table of [get_surgery_rate_table()] with the reference's
#' pooled intervals, which divide the counts by the CR2 design effect of
#' the clustering in the departments and leave no interval where none can
#' be estimated (§13.1.4 item 2), and with the quartiles the departments
#' that operate form of the two measures. Only departments with at least 1
#' surgical procedure in the period enter the share's quartiles, the
#' display test and its interval, since a department that transfers its
#' infants elsewhere for surgery is not at risk of operations performed in
#' it (§13.9.3); it enters a group's share quartiles at its 0 where it
#' operated on none in the group. A department enters the share's quartiles
#' with at least 5 patients and the operations' with at least 5 patients
#' operated on in the group, the quartiles standing where at least 5
#' departments enter and the entering departments' median denominator
#' exceeds the denominator in which the pooled figure gives 1 event; the
#' quartiles' intervals are the order-statistic ones (§13.1.4 item 1), and
#' no lower limit of the operations quartiles prints below one operation.
#'
#' @param ref The reference data set which can be either a neoipcr_ref_ds or a
#'  neoipcr_ds object
#' @param use_cache Whether the builder may read the figures cached on `ref`.
#'   Either way it caches the figures it computes on `ref`, unlike
#'   [calculate_department_data()] and [calculate_reference_data()], which
#'   under `FALSE` compute on a cache private to the call. Ignored if `ref` is
#'   a `neoipcr_ref_ds` object.
#'
#' @returns A table containing the reference's surgery measures and, per
#'  measure, the departments' quartiles `q1_share` to `q3_share` and
#'  `q1_operations` to `q3_operations` with their intervals
#'  `q1_ci_lower_share` to `q3_ci_upper_share` and
#'  `q1_ci_lower_operations` to `q3_ci_upper_operations`, which stand
#'  empty where a row shows no quartiles, and the number of entering
#'  departments `quartile_departments_share` and
#'  `quartile_departments_operations`, which a row states whether its
#'  quartiles show or not.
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

  r <- .surgery_rate_measures(ref, reference = TRUE, use_cache = use_cache)

  patients_by_dept <- get_risk_population(
    ref, group_cols = "enrollment_department_key", use_cache = use_cache)
  counts_by_dept <- get_surgery_counts(
    ref, group_cols = "enrollment_department_key", use_cache = use_cache) |>
    dplyr::rename(department_key = "enrollment_department_key")
  counts_by_dept_group <- get_surgery_counts(
    ref,
    group_cols = c("enrollment_department_key", "pro_cat"),
    use_cache = use_cache) |>
    dplyr::rename(department_key = "enrollment_department_key") |>
    dplyr::mutate(pro_cat = as.character(.data$pro_cat))
  dept_counts <- dplyr::bind_rows(
    counts_by_dept |> dplyr::mutate(pro_cat = "overall"),
    counts_by_dept_group)
  minimum <- quartile_minimum_denominator[["count"]]

  # The share's quartile departments: the departments that operate in the
  # period, the engine's minimum of 5 patients applying within them; the
  # pooled figure's every department stands outside their number.
  share_grid <- .surgery_department_grid(
    .surgery_row_levels, unique(dept_counts$department_key), dept_counts) |>
    dplyr::mutate(n_patients_operated = dplyr::coalesce(
      .data$n_patients_operated, 0L)) |>
    dplyr::left_join(
      patients_by_dept |>
        dplyr::rename(department_key = "enrollment_department_key"),
      by = "department_key", na_matches = "na") |>
    dplyr::mutate(
      pro_cat = .data$pro_cat, department_key = .data$department_key,
      events = .data$n_patients_operated, denominator = .data$n_patients,
      .keep = "none")
  share_entering <- share_grid |>
    dplyr::filter(.data$denominator > 0, .data$denominator >= minimum)
  r <- r |>
    dplyr::left_join(
      .surgery_quartile_family(
        share_entering,
        r[c("pro_cat", "pooled_share")] |>
          dplyr::rename(pooled = "pooled_share") |>
          dplyr::mutate(pro_cat = as.character(.data$pro_cat)),
        fam = "share", multiplier = 100, minimum = 0) |>
        dplyr::mutate(pro_cat = factor(.data$pro_cat,
                                       levels = .surgery_row_levels)),
      by = "pro_cat", na_matches = "na")

  # The operations' quartile departments: the departments with at least 5
  # patients operated on in the group; a department without a surgical
  # procedure enters none of them with its 0, which the minimum leaves out
  # by itself.
  operations_grid <- .surgery_department_grid(
    .surgery_row_levels,
    patients_by_dept$enrollment_department_key, dept_counts) |>
    dplyr::mutate(
      n_patients_operated = dplyr::coalesce(
        .data$n_patients_operated, 0L),
      n_operations = dplyr::coalesce(.data$n_operations, 0L)) |>
    dplyr::mutate(
      pro_cat = .data$pro_cat, department_key = .data$department_key,
      events = .data$n_operations,
      denominator = .data$n_patients_operated, .keep = "none")
  operations_entering <- operations_grid |>
    dplyr::filter(.data$denominator > 0, .data$denominator >= minimum)
  r <- r |>
    dplyr::left_join(
      .surgery_quartile_family(
        operations_entering,
        r[c("pro_cat", "pooled_operations")] |>
          dplyr::rename(pooled = "pooled_operations") |>
          dplyr::mutate(pro_cat = as.character(.data$pro_cat)),
        fam = "operations", multiplier = 1,
        minimum = .measure_minimum("operations_per_patient")) |>
        dplyr::mutate(pro_cat = factor(.data$pro_cat,
                                       levels = .surgery_row_levels)),
      by = "pro_cat", na_matches = "na")

  r |>
    add_class("neoipcr_tbl_sr_ref") |>
    cache(ref, cache_key)
}

# Assert the import tiers an SSI rate table reads, naming any it is below. The
# cells read columns gated across four tiers. The surgery form's wound class,
# closure and codes reach the strata from the per-event-type payload, kept even
# under a pseudonymized import. The full event tier supplies the events table's
# own `event_type_key` and `occurredAt` (the SSIs and their dates); the events
# `patient_key` the cells carry and the design effect clusters on additionally
# needs `include_patient` not `"no"`, and the events `enrollment_department_key`
# the cells key on needs `include_department` not `"no"`. The enrolment tier rides
# `include_incomplete`: the full tier supplies the `status` the cancelled-stay
# exclusion reads, and only that column lets an import that kept incomplete
# enrolments drop a cancelled stay, since `.with_status()` (R/validation.R) reads a
# stay whose `status` column is absent as completed. An import naming
# `"enrollments"` in `include_incomplete` keeps incomplete enrolments, so below
# the full tier a cancelled stay among them reads completed and its procedures
# count into the denominator; an import naming none drops every cancelled stay
# that reports its status, so the pseudonymized tier counts the denominator on
# the reported statuses. A cancelled stay whose payload omits the status reports
# none, and the import reads a missing status as completed and keeps it
# (R/import-dhis2.R), so its procedures enter the denominator at any tier.
# Refuse an import below any tier, naming it, rather than miscount a reported
# cancelled stay or fail in the cells on a missing column.
.ssi_rate_option_check <- function(x, fn_name) {
  keeps_incomplete_enrolments <-
    "enrollments" %in% x$metadata$dataset_options$include_incomplete
  assert_options_for(x, required = list(
    include_patient    = c("pseudo", "full"),
    include_enrollment = if (keeps_incomplete_enrolments) "full" else
      c("pseudo", "full"),
    include_event      = "full",
    include_department = c("pseudo", "full")
  ), reasons = if (keeps_incomplete_enrolments) list(
    include_enrollment = gettext(
      "The import is set to keep incomplete enrolments, so a cancelled stay could enter the denominator as completed below the full enrolment tier and miscount it.")
  ) else list(), fn_name = fn_name)
}

# The stored-shape part of the cache keys whose values rest on the SSI rate
# tables carrying `row_id`: the three table editions (the dataset edition, the
# department edition, and the reference pair), the two intermediate frames, and
# the `table_contributors` slot, which keys its SSI rate entries by that column.
# The table keys already carry the surgical tag and the table's rate-definition
# version; that version stays at its release-line value until the package is
# tagged, so it cannot by itself retire a value stored under a shape that
# changed after it was cached — the `row_id` column arrived after builds before
# this part. The stored shape is read from here: change it whenever one of
# these cached shapes changes, so a value stored under the old shape can never
# answer a build that reads the new.
.ssi_table_cache_layout <- "shape2"

#' Get the table of surgical site infections per 100 surgical procedures
#'
#' The table of API design §13.10 for one dataset, unsuppressed: per
#' procedure group and infection-risk stratum and overall, the SSIs attributed
#' to the row's procedures over the row's surgical procedures, per 100, with
#' its gamma interval and the flag for an effective count of SSIs below 16. The
#' procedures on the date of a surveillance end that records death and those to
#' which an SSI present at surgery is attributed leave the rate with their SSI;
#' the SSIs present at surgery that leave the rate with their procedure stand in
#' `n_present_at_surgery`, the pair a death-date procedure takes included
#' whatever its codes (§13.10.3). A surgical procedure on a cancelled stay leaves
#' too, and a surgery form not yet completed stands in no cell, as the
#' attribution reads only the completed forms of stays a cancellation did not
#' end and so judges no SSI for
#' either (§13.10.1). The table builds and stores the whole row
#' set for the dataset:
#' the overall row, its three depths, and every procedure group in fixed order,
#' an empty group at 0 procedures and no rate (§13.10.4), with the strata and
#' the procedures in no stratum (a group's remainder) beneath each group that held
#' a procedure before the exclusions. Which rows a report prints is the report's
#' choice (§13.10.2
#' item 2). A group's SSIs need not sum to the overall row's, and its strata and
#' remainder to the group's, where the candidates of one date share across them
#' (§13.10.1). The interval rests on the design effect of the row's SSIs
#' clustering in the patients with a positive denominator of the row, falling
#' back to a design effect of 1 (§13.1.4 item 4).
#'
#' @param x A `neoipcr_ds` imported with `include_event = "full"`, with
#'  `include_patient` and `include_department` not `"no"`, and with
#'  `include_enrollment = "full"` wherever `include_incomplete` names
#'  `"enrollments"`: the events table's own columns, the stay's department and the
#'  patient key the rows cluster on are what its cells read, and the full enrolment
#'  tier supplies the `status` the cancelled-stay exclusion needs once the import
#'  is set to keep incomplete enrolments. An import not so set drops every
#'  cancelled stay that reports its status, so its cells count the denominator
#'  on the reported statuses at the pseudonymized tier; a cancelled stay whose
#'  payload omits the status reads completed and stays in, since a missing
#'  status reads completed.
#' @param use_cache Whether the builder may read the figures cached on `x`.
#'   Either way it caches the figures it computes on `x`, unlike
#'   [calculate_department_data()] and [calculate_reference_data()], which
#'   under `FALSE` compute on a cache private to the call.
#'
#' @returns A tibble with the columns `row_kind`, `level`, `parent_group`,
#'  `row_id`, `n_procedures`, `n_ssi`, `n_present_at_surgery`, `pooled`,
#'  `ci_lower`, `ci_upper` and `sparse_data`. `row_kind`, `level`, and
#'  `parent_group` are the keys, the remainder keyed by its `parent_group`;
#'  `row_id` is the one-column identity built from them, the key the
#'  `table_contributors` slot carries for a row of this table (§13.1.6); the
#'  internal `key` joins the measures and is dropped on return.
#' @export
get_ssi_rate_table <- function(x, use_cache = TRUE) {
  check_neoipcr_ds(x)

  .ssi_rate_option_check(x, "get_ssi_rate_table")

  # The SSI rate definitions ride `.surgical_definitions_version()` (the SSI
  # table shares the surgical placement denominators) and their own version: a
  # change to the SSI rate definitions alone, which the surgical tag does not
  # carry, must retire the cached table so it never answers for a stamp that
  # `metadata$rate_definitions` reports under a newer version. The layout part
  # below retires it over the stored shape instead; see `.ssi_table_cache_layout`.
  cache_key <- paste0("ssi_rate_table.v", .surgical_definitions_version(),
                      ".", rate_definition_versions[["ssi_rate_table"]],
                      ".", .ssi_table_cache_layout)
  if (use_cache && !is.null(r <- get_cached(x, cache_key)))
    return(r)

  assert_hierarchy_pair(x, fn_name = "get_ssi_rate_table")

  .ssi_rate_measures(x, use_cache = use_cache) |>
    add_class("neoipcr_tbl_ssi") |>
    cache(x, cache_key)
}

# The department edition of the surgical site infection rate table (§13.1.4
# item 4). Without a reference it is the single-dataset edition, unchanged: the
# row's own design effect, falling back to 1. With a whole-range reference
# dataset it applies item 4's ladder — a row keeps its own effect where it rests
# on 8 or more degrees of freedom, takes the larger of its own and the network
# effect the reference stored below that, and the reference's effect outright
# where its own is not estimable, falling back to 1 where the reference stores
# none — except where the reference's §13.10.4 control withheld the row's
# effect: that row takes the effect of the pooled row its group went into or,
# outside any pool, of its nearest standing ancestor, and 1 only where none of
# these stands. `.ssi_ref_fallback()` resolves that per row against the
# reference's published table and its dataset's withheld index, on the public
# triple, since the published table drops the internal key. A reference dataset
# that predates the table is refused by `get_ref_ssi_rate_table()`, naming it
# and its recalculation.
.ssi_rate_department_table <- function(x, ref, use_cache = TRUE) {
  # The department tiers are checked before the reference is read and before the
  # delegation below, so a below-tier import refuses naming this entry point in
  # either edition and no reference table is built for a dataset it refuses.
  .ssi_rate_option_check(x, "calculate_department_data")

  if (is.null(ref))
    return(get_ssi_rate_table(x, use_cache = use_cache))

  access <- .ref_ssi_rate_access(ref)
  reference_de <- access$table
  ref_ssi_cells <- access$withheld
  ref_ssi_cells <- ref_ssi_cells[!is.na(ref_ssi_cells$table) &
                                   ref_ssi_cells$table == "ssi_rate_table", ]

  # The build caches on the department dataset, so its key carries the
  # reference's identity: one made against a reference must not answer for
  # another whose stored effect differs, nor for one whose §13.10.4 control
  # withheld different rows — a withheld row's fallback comes from the table's
  # pooled and ancestor rows and the index, not from the row's own blanked
  # effect. A table stored before pooled rows existed enters the key over its
  # absent `pooled_groups` as all `NA`: such a table holds no pool
  # (`.ref_pooled_groups()`).
  key_table <- reference_de[
    c("row_kind", "level", "parent_group", "design_effect")]
  key_table$pooled_groups <- .ref_pooled_groups(reference_de)
  cache_key <- paste0("ssi_rate_table.dept.v", .surgical_definitions_version(),
                      ".", rate_definition_versions[["ssi_rate_table"]],
                      ".", .ssi_table_cache_layout,
                      ".", rlang::hash(key_table),
                      ".", rlang::hash(ref_ssi_cells))
  if (use_cache && !is.null(r <- get_cached(x, cache_key)))
    return(r)

  assert_hierarchy_pair(x, fn_name = "calculate_department_data")

  .ssi_rate_measures(x, use_cache = use_cache, reference_de = reference_de,
                     reference_withheld = ref_ssi_cells) |>
    add_class("neoipcr_tbl_ssi") |>
    cache(x, cache_key)
}

#' Get the reference table of the surgical site infection rate
#'
#' The reference edition of [get_ssi_rate_table()]: the same rows and measures
#' of the whole network, every row intervalled as a pooled figure on the CR2
#' design effect of its counts' clustering in the departments, with no
#' interval where fewer than two departments contribute to the row or none can
#' be estimated (§13.1.4 item 2); such a row without an interval is flagged
#' (§13.1.2). It adds, after the dataset edition's columns, the CR2 design
#' effect of the row's SSIs clustering in the network's patients (§13.1.4
#' item 4), the effect a department's own figure takes as its fallback — a row
#' the disclosure control below blanks holds none, the substitute item 4 gives
#' in its place resolving in the department edition — and
#' after it the overall row's quartiles of the departments' own overall rates
#' (§13.10.3): the departments that reach the five-procedure minimum enter,
#' the overall row shows its quartiles where at least five of them enter and
#' §13.1.1's display test over its pooled figure stands, and every other row
#' carries none. The disclosure
#' control of §13.10.4 stands carried here: a cell below the minimum is
#' suppressed — its row stands blanked, every measure `NA`, its coordinates
#' recorded in the calculated dataset's withheld index — and the groups below
#' the minimum gain one row of their own, `row_kind` `"pooled"`, standing
#' ahead of the earliest of them, holding the union of their counts and
#' naming them in the order of §13.9.2 in `pooled_groups`; its interval is
#' the pooled figure's over the departments contributing to those counts.
#' A suppressed overall row withholds every row beneath it; a pool that would
#' hold every group with procedures forms no row, its members standing
#' withheld. A dataset counting procedures on stays that carry no department is
#' refused (`neoipcr_unmapped_departments`), since every cell is judged by
#' department. The dataset edition prints what it holds. `design_effect` stores
#' none wherever the patients' estimate does not stand — the row holds no
#' procedures, or no effect can be estimated — and wherever the blanking of the
#' disclosure control reaches the row, with its other measures, and the
#' estimated effect (at least 1) where the estimate stands.
#'
#' @param ref A `neoipcr_ds` or `neoipcr_ref_ds`. A `neoipcr_ds` must be
#'  imported with `include_event = "full"`, with `include_patient` and
#'  `include_department` not `"no"`, and with `include_enrollment = "full"`
#'  wherever `include_incomplete` names `"enrollments"`: the events table's own
#'  columns, the stay's department and the patient key the rows cluster on are
#'  what its cells read, and the full enrolment tier supplies the `status` the
#'  cancelled-stay exclusion needs once the import is set to keep incomplete
#'  enrolments. A classed `neoipcr_ref_ds` needs no tiers: it is answered from its
#'  stored slot.
#' @param use_cache Whether the builder may read the figures cached on `ref`.
#'   Either way it caches the figures it computes on `ref`, unlike
#'   [calculate_department_data()] and [calculate_reference_data()], which
#'   under `FALSE` compute on a cache private to the call. Ignored if `ref` is
#'   a `neoipcr_ref_ds` object.
#'
#' @returns A tibble with the columns of [get_ssi_rate_table()] and, after them,
#'  `design_effect`, then the overall row's quartiles: `q1`, `q2`, `q3`,
#'  their order-statistic intervals `q1_ci_lower` to `q3_ci_upper` (§13.1.4
#'  item 1; a limit whose quartile rank would rest on the lowest or highest
#'  entering department alone stands `NA`), and `quartile_departments`, the
#'  number of departments that enter the overall row's quartiles, and last
#'  `pooled_groups`. The quartile
#'  columns stand in the overall row alone, `NA` in every other row
#'  (§13.10.3), and a suppressed overall row holds none of them (§13.10.4).
#'  `design_effect` is the CR2 design
#'  effect of the row's SSIs clustering in the network's patients — the effect a
#'  department's own figure takes as its fallback, not the
#'  department-clustered effect the row's own pooled interval rests on
#'  (item 2). Where this table's §13.10.4 blanking reaches a row,
#'  `design_effect` stands `NA` with its other measures; the substitute item 4
#'  gives in its place — that of a pooled row naming the row's own name or the
#'  group above it, else of the nearest standing ancestor — the department
#'  edition resolves it from the standing rows of this table. `pooled_groups` names the
#'  pooled row's member groups, comma-separated in the order of §13.9.2, and is
#'  `NA` on every other row. The table carries the
#'  classes `neoipcr_tbl_ssi_ref` and `neoipcr_tbl_ssi`: a consumer that wants
#'  the reference edition selects `neoipcr_tbl_ssi_ref`, and every reader of
#'  the rate table's own class sees this edition too.
#' @export
get_ref_ssi_rate_table <- function(ref, use_cache = TRUE) {
  check_neoipcr_ds_or_ref_ds(ref)

  if (is_neoipcr_ref_ds(ref)) {
    # NEOIPC-PERMANENT(dataset-format): see check_ds_and_try_get_table(). A
    # reference dataset serialized before this table existed has no slot for it,
    # and a reference dataset holds nothing the accessor could compute the table
    # from, so the same refusal as every other missing table, by class.
    if (is.null(ref[["ssi_rate_table"]]))
      rlang::abort(
        c(gettextf("The calculated dataset has no table %s.",
                   paste0("`", "ssi_rate_table", "`")),
          "i" = gettext("It was calculated by a version of neoipcr that did not compute this table; calculate it again from its raw dataset.")),
        class = "neoipcr_table_not_in_dataset")
    return(ref[["ssi_rate_table"]])
  }

  # The reference edition computes through the same cells as the dataset
  # edition and reads the same four import tiers, so it carries the same guard,
  # naming this function: the tiers are its metadata's own, whether the caller
  # reaches the cells through this accessor or the dataset one. The stored-slot
  # path above needs no tiers and stays unaffected.
  .ssi_rate_option_check(ref, "get_ref_ssi_rate_table")

  assert_hierarchy_pair(ref, fn_name = "get_ref_ssi_rate_table")

  .ref_ssi_rate_pair(ref, use_cache)$table
}

# The reference edition's stored rate table together with the withheld index of
# the dataset that stores it (§13.10.4). The department edition needs both,
# since its fallback for a withheld row queries the index (§13.1.4 item 4);
# `calculate_department_data()` admits a classed reference alone, so only a
# classed dataset reaches here — the pair a raw import builds is read by
# `calculate_reference_data()` from `.ref_ssi_rate_pair()`, and the public
# accessor answers a raw import from the same builder.
.ref_ssi_rate_access <- function(ref) {
  # NEOIPC-PERMANENT(dataset-format): see check_ds_and_try_get_table(). A
  # reference dataset serialized before this table existed has no slot for it,
  # and a reference dataset holds nothing the accessor could compute the table
  # from, so the same refusal as every other missing table, by class.
  if (is.null(ref[["ssi_rate_table"]]))
    rlang::abort(
      c(gettextf("The calculated dataset has no table %s.",
                 paste0("`", "ssi_rate_table", "`")),
        "i" = gettext("It was calculated by a version of neoipcr that did not compute this table; calculate it again from its raw dataset.")),
      class = "neoipcr_table_not_in_dataset")
  withheld <- ref[["withheld"]]
  # NEOIPC-PERMANENT(dataset-format): a stored slot of no marks at all — an
  # empty index of any shape — is an index that withholds nothing; the frame
  # the readers of the index navigate only exists once a mark was added.
  if (is.null(withheld) || length(withheld) == 0L)
    withheld <- withheld_index()
  # The stored withheld index is run through the shared gate every other
  # reader passes, for its refusal alone: its returned triples are the
  # blanking pass's shape, while the fallback reads the frame itself. A
  # malformed one must be refused here, not read as no withholdings at all.
  invisible(.withheld_index_cells(withheld))
  list(table = ref[["ssi_rate_table"]], withheld = withheld)
}

# The reference SSI rate table together with the coordinates it withholds
# (§13.10.4): the table as the accessor builds it, and the suppressed cells'
# row coordinates read from the disclosure decision that blanked them. The
# pair is cached under the accessors' key; `calculate_reference_data()` takes
# the withheld coordinates from here to record them in the dataset's index,
# and the public accessor hands out the table alone. The accessor runs the
# import-tier and hierarchy guards above before it. The dataset pipeline's own
# guard admits a lower enrolment tier, but its risk-population read errors on
# the pseudonymized enrolments that tier imports, so no dataset below those
# four tiers reaches this builder from either caller.
.ref_ssi_rate_pair <- function(ref, use_cache) {
  # The ".pair" names the shape of the cached value: only this builder writes
  # under the key, so a table cached by any other shape can never answer here.
  cache_key <- paste0("ref_ssi_rate_table.pair.v",
                      .surgical_definitions_version(), ".",
                      rate_definition_versions[["ssi_rate_table"]],
                      ".", .ssi_table_cache_layout)
  if (use_cache && !is.null(r <- get_cached(ref, cache_key)))
    return(r)
  tbl <- .ssi_rate_measures(ref, use_cache = use_cache, reference = TRUE) |>
    add_class("neoipcr_tbl_ssi") |>
    # Each add_class prepends: base class first, then the edition's, so the
    # reference table stands as neoipcr_tbl_ssi_ref to consumers that select the
    # edition and as neoipcr_tbl_ssi to every reader of the rate table, as the
    # patients-exposed reference edition does.
    add_class("neoipcr_tbl_ssi_ref")
  pair <- list(table = tbl, withheld = attr(tbl, "ssi_withheld"))
  attr(pair$table, "ssi_withheld") <- NULL
  cache(pair, ref, cache_key)
}

#' Get the table with incidence density rates of the infections with time
#'  dependent risks
#'
#' @param x The data set which can be either a neoipcr_ds or a neoipcr_rep_ds
#'  object. In case of a neoipcr_rep_ds it has to be a neoipcr_ref_ds if
#'  include_quartiles is TRUE. A `neoipcr_ds` must be imported with
#'  `include_event = "full"`: the sepsis kinds read each finding's
#'  `pathogen_key`, which the pseudonymized tier leaves out.
#' @param use_cache Whether the builder may read the figures cached on `x`.
#'   Either way it caches the figures it computes on `x`, unlike
#'   [calculate_department_data()] and [calculate_reference_data()], which
#'   under `FALSE` compute on a cache private to the call. Ignored if `x` is a
#'   `neoipcr_rep_ds` object.
#' @param include_quartiles Include quartile columns (q1, q2, q3) in the output.
#'  Set to FALSE for department-level reports to simplify output.
#'
#' @returns A table containing incidence density rates of the infections with
#'  time dependent risks, one row per infection type and kind: the sepsis
#'  divided into recognized pathogen, common commensal, and clinical
#'  (`bsi_recognized`, `bsi_commensal`, `bsi_clinical`), which add up to the
#'  sepsis row, and the NEC divided into its surgical and medical forms
#'  (`nec_surgical`, `nec_medical`), which add up to the NEC row. `n`, the
#'  infections; `n_agent_unclassified`, on the sepsis row only, the positive
#'  cultures whose infectious agent the infectious-agent list cannot
#'  classify, `NA` on the other rows; `pooled`, the rate per 1000
#'  patient-days, and its Poisson interval (`ci_lower`, `ci_upper`). With
#'  `include_quartiles`, the departments' quartiles (`q1`, `q2`, `q3`) and
#'  their bootstrap intervals (`q1_ci_lower` to `q3_ci_upper`): a department
#'  enters every type's quartiles with at least 50 of its patient-days, at 0
#'  where it holds none of the type's infections; the quartiles are shown
#'  where at least five departments enter, the type's infections number above
#'  0, and the entering departments' median patient-days exceed the
#'  patient-days in which the pooled rate gives one infection;
#'  `quartile_departments` gives that number whether or not the quartiles are
#'  shown.
#' @export
get_incidence_density_rate_table <- function(
    x, use_cache = TRUE, include_quartiles = TRUE) {
  cache_key <- "incidence_density_rate_table"
  if(!is.null(r <- x |> check_ds_and_try_get_table(
    cache_key, use_cache, include_quartiles, include_event = "full")))
    return(r)

  # The pooled rates and the departments' quartiles over patient-days: every
  # department with the minimum of them enters every type's quartiles, at 0
  # where it holds none of the type's infections. The rows are every type and
  # kind, so the table is built from the departments' counts alone: their
  # sums give the pooled rate and its interval, the ungrouped rates add
  # nothing here.
  density <- get_incidence_density_rates(
    x, group_cols = "enrollment_department_key", use_cache = use_cache)
  counts <- density |>
    dplyr::mutate(
      inf = .data$inf,
      department_key = .data$enrollment_department_key,
      n = .data$n,
      total = .data$patient_days,
      .keep = "none")

  # The positive cultures the infectious-agent list cannot classify, summed
  # over the departments like the infections' `n`, ride on the bsi row alone
  # and leave the other rows NA.
  n_unc <- sum(density$unclassified[density$inf == "bsi"])

  r <- .infectious_agent_rate_columns(
    counts,
    keys = tibble::tibble(inf = incidence_density_types),
    by = "inf",
    scale = 1000,
    interval = "poisson",
    denominator = "days",
    include_quartiles = include_quartiles) |>
    dplyr::select(-"total") |>
    dplyr::mutate(
      n_agent_unclassified = dplyr::if_else(
        .data$inf == "bsi", as.integer(n_unc), NA_integer_),
      .after = "n") |>
    add_class("neoipcr_tbl_idr")
  if(include_quartiles)
    r <- add_class(r, "neoipcr_tbl_idr_ref")

  r |>
    dplyr::mutate(
      inf = factor(
        .data$inf,
        levels = c("si", setdiff(incidence_density_types, "si")))) |>
    dplyr::arrange(.data$inf) |>
    cache(x, cache_key)
}

#' Get the table with device associated incidence density rates of the
#'  infections with device associated risks
#'
#' @param x The data set which can be either a neoipcr_ds or a neoipcr_rep_ds
#'  object. In case of a neoipcr_rep_ds it has to be a neoipcr_ref_ds if
#'  include_quartiles is TRUE.
#' @param use_cache Whether the builder may read the figures cached on `x`.
#'   Either way it caches the figures it computes on `x`, unlike
#'   [calculate_department_data()] and [calculate_reference_data()], which
#'   under `FALSE` compute on a cache private to the call. Ignored if `x` is a
#'   `neoipcr_rep_ds` object.
#' @param include_quartiles Include quartile columns (q1, q2, q3) in the output.
#'  Set to FALSE for department-level reports to simplify output.
#'
#' @returns A table containing device associated incidence density rates of the
#'  infections with device associated risks, one row per device: `n`, the
#'  infections; `pooled`, the rate per 1000 device-days, and its Poisson
#'  interval (`ci_lower`, `ci_upper`). With `include_quartiles`, the
#'  departments' quartiles (`q1`, `q2`, `q3`) and their bootstrap intervals
#'  (`q1_ci_lower` to `q3_ci_upper`): a department enters a device's
#'  quartiles with at least 50 of its own days of that device, at 0 where it
#'  held none of the device's infections, and leaves without so many days of
#'  the device; the quartiles are shown where at least five departments
#'  enter, the device's infections number above 0, and the entering
#'  departments' median device-days exceed the device-days in which the
#'  pooled rate gives one infection; `quartile_departments` gives that
#'  number whether or not the quartiles are shown.
#' @export
get_dev_ass_incidence_density_rate_table <- function(
    x, use_cache = TRUE, include_quartiles = TRUE) {
  cache_key <- "dev_ass_incidence_density_rate_table"
  if(!is.null(r <- x |> check_ds_and_try_get_table(
    cache_key, use_cache, include_quartiles)))
    return(r)

  rates <- x |>
    get_dev_ass_incidence_density_rates(use_cache = use_cache)
  r <- rates |>
    dplyr::rename("pooled" = "rate") |>
    dplyr::bind_cols(poisson_ci_cols(rates$n, rates$days, multiplier = 1000)) |>
    dplyr::select(!"days")

  # The departments' quartiles read the department-level device-days rates,
  # which no department-report edition (include_quartiles = FALSE) asks for:
  # the body above is complete without them, so they are built only when the
  # quartiles are wanted.
  if (include_quartiles) {
    # A department enters a device's quartiles with the minimum of that
    # device's own days, and leaves without any, at 0 where it had none of the
    # device's infections.
    counts <- x |>
      get_dev_ass_incidence_density_rates(
        group_cols = "enrollment_department_key",
        use_cache = use_cache) |>
      dplyr::mutate(
        dev = .data$dev,
        department_key = .data$enrollment_department_key,
        n = .data$n,
        total = .data$days,
        .keep = "none")

    r <- r |>
      dplyr::left_join(
        .infectious_agent_rate_columns(
          counts,
          keys = r["dev"],
          by = "dev",
          scale = 1000,
          interval = "poisson",
          denominator = "days",
          include_quartiles = TRUE) |>
          dplyr::select(-c("n", "total", "pooled", "ci_lower", "ci_upper")),
        by = "dev")
  }

  r <- add_class(r, "neoipcr_tbl_daidr")
  if(include_quartiles)
    r <- add_class(r, "neoipcr_tbl_daidr_ref")

  r |>
    dplyr::mutate(dev = factor(.data$dev, c("cvc", "pvc", "vs", "inv", "niv"))) |>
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
#' Where `event_types` includes `"ssi"`, an SSI the import carried from a stay
#' outside the period is dated at the operation it is attributed to, not at its
#' own onset, so it counts in the window holding that operation even where the
#' infection's onset falls after the window's end — an SSI is placed by its
#' operation for the window as it is for the period and the department.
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
#' share gives 1 infection; the bootstrap of their intervals takes the same
#' departments.
#'
#' @param x The data set which can be either a neoipcr_ds or a neoipcr_rep_ds
#'  object. In case of a neoipcr_rep_ds it has to be a neoipcr_ref_ds if
#'  include_quartiles is TRUE.
#' @param use_cache Whether the builder may read the figures cached on `x`.
#'   Either way it caches the figures it computes on `x`, unlike
#'   [calculate_department_data()] and [calculate_reference_data()], which
#'   under `FALSE` compute on a cache private to the call. Ignored if `x` is a
#'   `neoipcr_rep_ds` object.
#' @param include_quartiles Include the quartile columns of both shares in the
#'  output. Set to FALSE for department-level reports to simplify output.
#'
#' @returns A table with a row for each of `"bsi"`, `"hap"`, and `"ssi"`
#'  (`inf`), in that order:
#'
#'  * the positive share: `n`, the positive infections; `tested`, its
#'    denominator, the tested infections, every episode for `"bsi"`;
#'    `pooled`, the share, `NA` without a denominator; `ci_lower` and
#'    `ci_upper`, its Wilson interval; and with `include_quartiles` the
#'    departments' quartiles (`q1`, `q2`, `q3`), their bootstrap intervals
#'    (`q1_ci_lower` to `q3_ci_upper`), and `quartile_departments`, the
#'    number of departments that enter them, given whether or not the
#'    quartiles are shown;
#'  * the tested share: `total`, every infection of the type, its
#'    denominator; `tested_pooled`, the share; `tested_ci_lower` and
#'    `tested_ci_upper`, its Wilson interval; and with `include_quartiles` the
#'    departments' quartiles (`tested_q1`, `tested_q2`, `tested_q3`), their
#'    bootstrap intervals (`tested_q1_ci_lower` to `tested_q3_ci_upper`), and
#'    `tested_quartile_departments`. The share and all its columns but
#'    `total` are `NA` for `"bsi"`, whose `total` counts every episode.
#' @export
get_infectious_agent_detection_rate_per_inf_type_table <- function(
    x, use_cache = TRUE, include_quartiles = TRUE) {
  cache_key <- "infectious_agent_detection_rate_per_inf_type_table"
  if(!is.null(r <- x |> check_ds_and_try_get_table(
    cache_key, use_cache, include_quartiles, include_event = "full")))
    return(r)

  types <- testing_infection_types
  counts <- get_infectious_agent_detection_rates_per_inf_type(
    x, use_cache = use_cache)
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
      department_quartile_cols, "total", "tested_pooled", "tested_ci_lower",
      "tested_ci_upper", paste0("tested_", department_quartile_cols)))) |>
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
#' infectious-agent list lacks included, with an exact Poisson interval;
#' `n_total_only` gives how many of them no row counts. Every other row
#' gives the share of the confirmed infections with an infectious agent in the
#' tree in which an infectious agent at or beneath the row's node was found,
#' with a Wilson interval. An infection counts once in each row, so a parent's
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
#' 1 event; the bootstrap of their intervals takes the same departments.
#'
#' @param x The data set which can be either a neoipcr_ds or a neoipcr_rep_ds
#'  object. In case of a neoipcr_rep_ds it has to be a neoipcr_ref_ds if
#'  include_quartiles is TRUE.
#' @param use_cache Whether the builder may read the figures cached on `x`.
#'   Either way it caches the figures it computes on `x`, unlike
#'   [calculate_department_data()] and [calculate_reference_data()], which
#'   under `FALSE` compute on a cache private to the call. Ignored if `x` is a
#'   `neoipcr_rep_ds` object.
#' @param include_quartiles Include quartile columns (q1, q2, q3) in the output.
#'  Set to FALSE for department-level reports to simplify output.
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
#'  denominator; `pooled`, the rate per 100, `NA` without a denominator;
#'  `ci_lower` and `ci_upper`, its interval; with `include_quartiles`, the
#'  departments' quartiles `q1`, `q2`, and `q3`, their bootstrap intervals
#'  `q1_ci_lower` to `q3_ci_upper`, and `quartile_departments`, the number of
#'  departments that enter them; `n_total_only`, on the Total only; and, for
#'  each infection type (`bsi`, `hap`, `nec`, and `ssi`), `n_<type>`,
#'  `total_<type>`, `pooled_<type>`, `ci_lower_<type>`, and `ci_upper_<type>`.
#' @export
get_infectious_agent_detection_rate_per_agent_table <- function(
    x, use_cache = TRUE, include_quartiles = TRUE,
    rows = c("groups", "ontology")) {
  rows <- rlang::arg_match(rows)
  cache_key <- infectious_agent_detection_table_names[[rows]]
  if(!is.null(r <- x |> check_ds_and_try_get_table(
    cache_key, use_cache, include_quartiles, include_event = "full")))
    return(r)

  d <- get_infectious_agent_detection_rates(x, rows = rows, use_cache = use_cache)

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
#' infectious agent per 1000 patient-days, with an exact Poisson interval,
#' every infant being at risk: first the category's Total, the infections
#' with at least one infectious agent recorded resistant in the category,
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
#' bootstrap of their intervals takes the same departments.
#'
#' @param x The data set which can be either a neoipcr_ds or a neoipcr_rep_ds
#'  object. In case of a neoipcr_rep_ds it has to be a neoipcr_ref_ds if
#'  include_quartiles is TRUE.
#' @param use_cache Whether the builder may read the figures cached on `x`.
#'   Either way it caches the figures it computes on `x`, unlike
#'   [calculate_department_data()] and [calculate_reference_data()], which
#'   under `FALSE` compute on a cache private to the call. Ignored if `x` is a
#'   `neoipcr_rep_ds` object.
#' @param include_quartiles Include quartile columns (q1, q2, q3) in the output.
#'  Set to FALSE for department-level reports to simplify output.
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
#'  `total`, the patient-days; `pooled`, the density per 1000 patient-days,
#'  `NA` without patient-days; `ci_lower` and `ci_upper`, its interval; with
#'  `include_quartiles`, the departments' quartiles `q1`, `q2`, and `q3`,
#'  their bootstrap intervals `q1_ci_lower` to `q3_ci_upper`, and
#'  `quartile_departments`, the number of departments that enter them; and
#'  `n_total_only`, on a Total only.
#' @export
get_abr_infection_rate_table <- function(
    x, use_cache = TRUE, include_quartiles = TRUE,
    rows = c("groups", "ontology")) {
  rows <- rlang::arg_match(rows)
  cache_key <- abr_infection_rate_table_names[[rows]]
  if(!is.null(r <- x |> check_ds_and_try_get_table(
    cache_key, use_cache, include_quartiles, include_event = "full")))
    return(r)

  d <- get_infectious_agent_resistance_rates(
    x, rows = rows, use_cache = use_cache)
  # The stay leg, renamed to the plain name the resistance counts carry.
  patient_days <- get_risk_time(
    x, group_cols = "enrollment_department_key", use_cache = use_cache) |>
    dplyr::select("department_key" = "enrollment_department_key",
                  "patient_days")
  # A Total tests all of a department's detections to which the list applies
  # its category, as the plain row of the testing's completeness counts them;
  # `.routine_untested()` is the frame the contributors' entries (§13.1.6)
  # subtract beside it.
  untested <- .routine_untested(
    get_resistance_test_counts(x, use_cache = use_cache))

  # Each department's patient-days for each row of `keys`, with the row's
  # infections `n` there, 0 where it has none.
  over_patient_days <- function(counts, keys)
    keys |>
    dplyr::cross_join(patient_days |> dplyr::mutate(.has_days = TRUE)) |>
    dplyr::full_join(counts, by = c(names(keys), "department_key")) |>
    dplyr::mutate(
      n = dplyr::coalesce(.data$n, 0L),
      # A department standing in the counts but not in the risk time has no
      # form and counts over 0 patient-days, as in the incidence grid; a
      # joined department whose stays recorded no days keeps its total
      # missing, which says unknown days, not none (§13.2).
      total = dplyr::if_else(
        is.na(.data$.has_days), 0L, .data$patient_days),
      .has_days = NULL) |>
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
#' the share, in percent with a Wilson interval, of the infections in which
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
#' gives 1 resistant one; the bootstrap of their intervals takes the same
#' departments. The Tested share has no quartiles.
#'
#' @param x The data set which can be either a neoipcr_ds or a neoipcr_rep_ds
#'  object. In case of a neoipcr_rep_ds it has to be a neoipcr_ref_ds if
#'  include_quartiles is TRUE.
#' @param use_cache Whether the builder may read the figures cached on `x`.
#'   Either way it caches the figures it computes on `x`, unlike
#'   [calculate_department_data()] and [calculate_reference_data()], which
#'   under `FALSE` compute on a cache private to the call. Ignored if `x` is a
#'   `neoipcr_rep_ds` object.
#' @param include_quartiles Include quartile columns (q1, q2, q3) in the output.
#'  Set to FALSE for department-level reports to simplify output.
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
#'  result; `pooled`, the rate in percent, `NA` without a result; `ci_lower`
#'  and `ci_upper`, its interval; with `include_quartiles`, the departments'
#'  quartiles `q1`, `q2`, and `q3`, their bootstrap intervals `q1_ci_lower` to
#'  `q3_ci_upper`, and `quartile_departments`, the number of departments that
#'  enter them; and the Tested share: `tested_n`, the infections with a result
#'  for an infectious agent the category applies to, `tested_total`, those
#'  with such an infectious agent, `tested_pooled`, the share in percent, and
#'  `tested_ci_lower` and `tested_ci_upper`, its interval.
#' @export
get_infectious_agent_resistance_rate_table <- function(
    x, use_cache = TRUE, include_quartiles = TRUE,
    rows = c("groups", "ontology")) {
  rows <- rlang::arg_match(rows)
  cache_key <- infectious_agent_resistance_rate_table_names[[rows]]
  if(!is.null(r <- x |> check_ds_and_try_get_table(
    cache_key, use_cache, include_quartiles, include_event = "full")))
    return(r)

  d <- get_infectious_agent_resistance_rates(
    x, rows = rows, use_cache = use_cache)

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
      denominator = "count") |>
      dplyr::rename_with(\(name) paste0("tested_", name), !"node_id")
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
#' percent with a Wilson interval, of the detections of an infectious agent to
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
#' gives 1 with a result; the bootstrap of their intervals takes the same
#' departments.
#'
#' @param x The data set which can be either a neoipcr_ds or a neoipcr_rep_ds
#'  object. In case of a neoipcr_rep_ds it has to be a neoipcr_ref_ds if
#'  include_quartiles is TRUE.
#' @param use_cache Whether the builder may read the figures cached on `x`.
#'   Either way it caches the figures it computes on `x`, unlike
#'   [calculate_department_data()] and [calculate_reference_data()], which
#'   under `FALSE` compute on a cache private to the call. Ignored if `x` is a
#'   `neoipcr_rep_ds` object.
#' @param include_quartiles Include quartile columns (q1, q2, q3) in the output.
#'  Set to FALSE for department-level reports to simplify output.
#'
#' @returns A table with seven rows: `abr`, the resistance category, a factor
#'  with the levels above; `cond`, the row, a factor with the levels
#'  `"routine"`, `"if_3gcr"`, and `"if_3gcr&car"`; `n`, the detections with a
#'  result; `total`, the detections the row holds; `pooled`, their share in
#'  percent, `NA` without a detection; `ci_lower` and `ci_upper`, its
#'  interval; and with `include_quartiles` the departments' quartiles `q1`,
#'  `q2`, and `q3`, their bootstrap intervals `q1_ci_lower` to `q3_ci_upper`,
#'  and `quartile_departments`, the number of departments that enter them.
#' @export
get_resistance_test_rate_table <- function(
    x, use_cache = TRUE, include_quartiles = TRUE) {
  cache_key <- "resistance_test_rate_table"
  if(!is.null(r <- x |> check_ds_and_try_get_table(
    cache_key, use_cache, include_quartiles, include_event = "full")))
    return(r)

  r <- .infectious_agent_rate_columns(
    get_resistance_test_counts(x, use_cache = use_cache),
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
#' @param use_cache Whether the builder may read the figures cached on `x`.
#'   Either way it caches the figures it computes on `x`, unlike
#'   [calculate_department_data()] and [calculate_reference_data()], which
#'   under `FALSE` compute on a cache private to the call. Ignored if `x` is a
#'   `neoipcr_rep_ds` object.
#' @param include_quartiles Include quartile columns (q1, q2, q3) in the output.
#'  Set to FALSE for department-level reports to simplify output.
#'
#' @returns A table containing secondary BSI rates, a row per infection type
#'  (`event_type_key`): `n`, the infections with a secondary BSI; `pooled`,
#'  their share of the infections followed up, in percent; `ci_lower` and
#'  `ci_upper`, its Wilson interval; with `include_quartiles` the
#'  departments' quartiles of the rate (`q1`, `q2`, `q3`), their bootstrap
#'  intervals, and `quartile_departments`, the number of departments that
#'  enter them, those with at least 5 of the type's infections followed up,
#'  `NA` for the quartiles where fewer than 5 enter or the gate fails;
#'  `followup_n`, the infections followed up; `total_n`, all
#'  infections of the type; `followup_pooled`, the share followed up, in
#'  percent; and with `include_quartiles` the quartiles of the departments'
#'  follow-up shares (`followup_q1`, `followup_q2`, `followup_q3`) over the
#'  departments with at least 5 infections of the type, `NA` with fewer than
#'  5 such departments.
#' @export
get_secondary_bsi_rate_table <- function(
    x, use_cache = TRUE, include_quartiles = TRUE) {
  cache_key <- "secondary_bsi_rate_table"
  if(!is.null(r <- x |> check_ds_and_try_get_table(
    cache_key, use_cache, include_quartiles, include_event = "full")))
    return(r)

  # Calculate pooled rates
  rates <- x |>
    get_secondary_bsi_rates(use_cache = use_cache)
  r <- rates |>
    dplyr::rename("pooled" = "rate")
  r <- r |>
    dplyr::bind_cols(wilson_ci_cols(r$n, r$followup_n, scale = 100)) |>
    dplyr::select("event_type_key", "n", "pooled", "ci_lower", "ci_upper") |>
    add_class("neoipcr_tbl_sec_bsi")

  # The departments' quartiles over each type's followed-up infections: a
  # department enters a type's quartiles, their count, and the gate with at
  # least 5 of the type's infections followed up, at 0 where none of them
  # held a secondary BSI; a department with none followed up leaves.
  if (include_quartiles) {
    dept_all <- x |>
      get_secondary_bsi_rates(
        group_cols = "enrollment_department_key",
        use_cache = use_cache)
    counts <- dept_all |>
      dplyr::mutate(
        event_type_key = as.character(.data$event_type_key),
        department_key = .data$enrollment_department_key,
        n = .data$n,
        total = .data$followup_n,
        .keep = "none")
    r <- r |>
      dplyr::left_join(
        .infectious_agent_rate_columns(
          counts,
          keys = r["event_type_key"],
          by = "event_type_key",
          scale = 100,
          interval = "wilson",
          denominator = "count",
          include_quartiles = TRUE) |>
          dplyr::select(-c("n", "total", "pooled", "ci_lower", "ci_upper")),
        by = "event_type_key")
    r <- add_class(r, "neoipcr_tbl_sec_bsi_ref")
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

  r |>
    dplyr::mutate(
      event_type_key = factor(
        .data$event_type_key, levels = c("nec", "hap", "ssi"))) |>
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
