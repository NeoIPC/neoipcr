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

  # A reference's bars and curve hold the records between its trim points, and a
  # class's also those of its outermost bins where these keep their bars; a
  # department's hold all of its records, the curve computed from the exact
  # values.
  density_bw <- double()
  density_val <- double()
  if (reference) {
    options <- x$metadata$dataset_options
    bw_centres <- bw50(birth_weight, as_factor = FALSE)
    span <- .reference_bars_and_curve(
      bw_centres, ref_records, width = 50,
      from = bw_scale_min, to = bw_scale_max,
      shown = .outermost_bins_shown(
        bw_centres, ref_records, width = 50,
        bounded = c(!is.null(options$birth_weight_from),
                    !is.null(options$birth_weight_to))))
    density_bw <- span$x
    density_val <- span$mass
    frequency <- rlang::set_names(span$bars, c("birth_weight_cat", "n"))
  } else {
    frequency <- tibble::tibble(
      birth_weight_cat = birth_weight |>
        bw50(as_factor = F)
    ) |>
      dplyr::group_by(.data$birth_weight_cat) |>
      dplyr::summarise(n = dplyr::n())
    # density.default needs at least two points.
    if (length(birth_weight) > 1) {
      # Two ways the fallback rule misplaces the curve beside the bars: over
      # a single distinct value it widens to 0.9 times that value times
      # n^-0.2, hundreds of grams here, and the curve flattens far below its
      # bar; over near-equal values it narrows to well under a gram, and a
      # Gaussian that fine stands tens of times above the bar it smooths. As
      # a reference's curve keeps its width at one bin's floor, the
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

  list(
    density = tibble::tibble(
      birth_weight = density_bw,
      density = density_val
    ),
    frequency = frequency,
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
}

# `overall_weeks`, for the reference of a gestational-age range that an edition
# takes from a whole-range import, holds the middles of the weeks that the overall
# reference's figure shows (`.outermost_bins_shown()`).
get_gestational_age_figure_data <- function(x, reference = FALSE,
                                            overall_weeks = NULL) {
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

  # A reference's bars and curve hold the records between its trim points, and a
  # range's also those of its outermost weeks where these keep their bars; a
  # department's hold all of its records, the curve computed from the exact
  # days.
  density_ga <- double()
  density_val <- double()
  if (reference) {
    options <- x$metadata$dataset_options
    ga_centres <- ga7(total_gestation_days)
    span <- .reference_bars_and_curve(
      ga_centres, ref_records, width = 7,
      from = ga_scale_min, to = ga_scale_max,
      shown = .outermost_bins_shown(
        ga_centres, ref_records, width = 7,
        bounded = c(!is.null(options$gestational_age_from),
                    !is.null(options$gestational_age_to)),
        overall = overall_weeks))
    density_ga <- span$x
    density_val <- span$mass
    frequency <- rlang::set_names(span$bars, c("gestational_age_cat", "n"))
  } else {
    frequency <- tibble::tibble(
      gestational_age_cat = total_gestation_days |>
        ga7()
    ) |>
      dplyr::group_by(.data$gestational_age_cat) |>
      dplyr::summarise(n = dplyr::n())
    # density.default needs at least two points.
    if (length(total_gestation_days) > 1) {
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
      # The mass on its grid point, as on the reference side and in the
      # birth-weight twin: the kept width is never below the axis's grid
      # step, so the values sum to the mass their grid points cover, and
      # the axis clears the records by 7 to 14 days and the kernel spreads
      # past that clearance, so that mass stays below one.
      density_val <- ga_density$y * (ga_density$x[2] - ga_density$x[1])
    }
  }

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

  list(
    density = tibble::tibble(
      gestational_age = density_ga,
      density = density_val
    ),
    frequency = frequency,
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
}

# The bars and the curve of a reference figure (API-DESIGN §13.11.1): the
# records per bin between the two trim points, and the density curve there.
# `centres` holds the centre of every record's bin, `records` the rows the
# department tests read, `width` the bins' width, and `from` and `to` the axis.
# `shown` says of the lower and the upper end whether its outermost bin keeps
# its bar (`.outermost_bins_shown()`): nothing is left out there, and the end of
# the axis stands in place of the trim point.
#
# The curve, its bandwidth included, is computed from the bars alone. Of the
# records beyond the trim points, only what the figure tells anyway may enter
# it: the two points, between which it stands, the axis, whose grid it stands
# on, and the number of all the records, which sets its height.
.reference_bars_and_curve <- function(centres, records, width, from, to,
                                      shown = c(FALSE, FALSE)) {
  trim <- .density_trim_points(
    records, sort(unique(c(centres - width / 2, centres + width / 2))))
  if (shown[1]) trim$lower <- from
  if (shown[2]) trim$upper <- to
  # The trim points are edges of bins, so they cut none.
  drawn <- if (is.na(trim$lower) || is.na(trim$upper)) centres[FALSE] else
    sort(centres[centres > trim$lower & centres < trim$upper])
  bars <- tibble::tibble(centre = unique(drawn),
                         n = tabulate(match(drawn, unique(drawn))))
  if (nrow(bars) == 0L)
    return(list(bars = bars, x = double(), mass = double()))
  # The fallback rule needs two distinct values, and a kernel narrower than a
  # bin would peak over each bar.
  bandwidth <- if (nrow(bars) > 1L) max(stats::bw.nrd0(drawn), width) else width
  curve <- stats::density(drawn, bw = bandwidth, from = from, to = to)
  kept <- .density_in_trim(curve$x, curve$y, trim$lower, trim$upper)
  # The mass on its grid point, the density times the grid step, as a share of
  # all the records: drawn beside a department's records, the curve stands at
  # the height of the reference's bars.
  list(bars = bars, x = kept$x,
       mass = kept$y * (curve$x[2] - curve$x[1]) * length(drawn) / length(centres))
}

# Whether the outermost bin at the lower and the upper end of a reference figure
# keeps its bar (API-DESIGN §13.11.1): at an end that the report's own class or
# range cuts (`bounded`), where the bin's records pass the §13.10.4 department
# test by themselves and, for the gestational ages, the overall report shows the
# bin as well. `overall` holds the centres of the bins that report shows; it is
# `NULL` for the birth weights, which the test alone decides, and for an import
# with bounds of its own, beside which no overall report stands. `centres`,
# `records`, and `width` are those of `.reference_bars_and_curve()`.
.outermost_bins_shown <- function(centres, records, width, bounded,
                                  overall = NULL) {
  if (length(centres) == 0L)
    return(c(FALSE, FALSE))
  vapply(1:2, function(end) {
    bin <- range(centres)[end]
    bounded[end] && (is.null(overall) || bin %in% overall) &&
      .tail_department_test(records[records$value >= bin - width / 2 &
                                      records$value < bin + width / 2, ])
  }, logical(1))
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

# The trim points of a reference's bars and curve: the two points nearest its ends at which each
# tail's records pass the §13.10.4 department test, so each trimmed tail is the
# narrowest tail that passes. The points lie on bin edges, and each bin holds its
# first value, so a record on an edge counts in the upper tail, not the lower. The
# lower point is the lowest edge below which the records pass, the upper the highest
# edge at or above which they pass. Where no such edge exists on either side, or the
# lower does not lie below the upper, the caller stores neither bars nor a curve.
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

# The departments' quartiles of the patients' shares in the antibiotic
# utilization table: the quartiles, their order-statistic intervals with their
# open sides and zero-note, the department counts, and the number of
# departments that enter them.
share_quartile_cols <- c(
  "q1_share", "q2_share", "q3_share",
  "q1_ci_lower_share", "q1_ci_upper_share",
  "q2_ci_lower_share", "q2_ci_upper_share",
  "q3_ci_lower_share", "q3_ci_upper_share",
  "q1_ci_lower_open_share", "q1_ci_upper_open_share",
  "q2_ci_lower_open_share", "q2_ci_upper_open_share",
  "q3_ci_lower_open_share", "q3_ci_upper_open_share",
  "q1_zero_note_share", "zero_departments_share", "entering_departments_share",
  "quartile_departments_share")

# The columns a table without quartiles leaves out: the departments'
# quartiles, the secondary-BSI table's quartiles of the departments'
# follow-up shares, the departments' quartiles of the shares tested in the
# table by infection type, and the utilization table's share quartiles.
quartile_cols <- c(
  department_quartile_cols,
  "followup_q1", "followup_q2", "followup_q3",
  paste0("tested_", department_quartile_cols),
  share_quartile_cols)

# The refusal of a calculated dataset that stores none of a table. Two reasons
# stand behind the missing slot, told apart on a reference dataset by whether its
# own import carried a range bound: a class or range edition stores only the
# tables its report prints, so a recalculation would answer `NULL` again; a
# whole-range one predates the table. A department dataset is never an edition, so
# a bound it happens to carry says nothing about its missing slot, and it keeps
# the recalculation message.
.abort_reference_table_not_stored <- function(x, table_name,
                                              call = rlang::caller_env()) {
  if (is_neoipcr_ref_ds(x) && .import_has_range_bound(x))
    rlang::abort(
      c(gettextf("The reference dataset stores no table %s: a class or range edition stores none of the tables its report leaves out.",
                 paste0("`", table_name, "`")),
        "i" = gettext("This dataset is a class or range edition, and a recalculation from its raw dataset would give no such table either.")),
      class = "neoipcr_table_not_in_dataset", call = call)
  # NEOIPC-PERMANENT(dataset-format): never drop this refusal. A calculated
  # dataset serialized before one of its tables existed has no slot for it,
  # and a file on disk outlives the code that wrote it; the dataset holds
  # nothing the table could be computed from, so without the refusal the
  # builder fails far from the cause.
  rlang::abort(
    c(gettextf("The calculated dataset has no table %s.",
               paste0("`", table_name, "`")),
      "i" = gettext("It was calculated by a version of neoipcr that did not compute this table; calculate it again from its raw dataset.")),
    class = "neoipcr_table_not_in_dataset", call = call)
}

check_ds_and_try_get_table <- function(
    x, table_name, use_cache, include_quartiles, fn_name = NULL) {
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
  if (is_neoipcr_ds(x) && !is_neoipcr_rep_ds(x)) {
    assert_options_for(x, required = list(
      include_department = c("pseudo", "full"),
      include_patient    = c("pseudo", "full"),
      include_enrollment = c("pseudo", "full"),
      include_event      = c("pseudo", "full")
    ), fn_name = table_name)
    # The cancelled-stay and deleted-record gate runs here too, before the cache
    # read below, so a dataset that cannot enter the calculation is refused
    # rather than served a table cached under a copy of it that could. It runs
    # only on the raw path, so a stored table on a `neoipcr_rep_ds` keeps being
    # served: the guard reaches recomputation, not a stored result. `fn_name`
    # names the builder the caller invoked, which differs from the cache key.
    .assert_fit_for_calculation(x, fn_name = fn_name %||% table_name)
  }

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
    if (is.null(x[[table_name]]))
      .abort_reference_table_not_stored(x, table_name)

    if(!include_quartiles && is_neoipcr_ref_ds(x)) {
      figures <- dplyr::select(x[[table_name]],
                               !tidyselect::any_of(quartile_cols))
      return(figures[!.is_network_effect_column(names(figures))])
    }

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

# The factor values of the rows of the Access, the Watch, and the Reserve share,
# by the category of `aware_levels` whose substance-days each divides by all
# substance-days, Not classified included (API design §13.6.1). They name no days
# column of the risk time, which counts a category's days over patient-days.
usage_density_aware_share_levels <- c(
  a = "access_share", w = "watch_share", r = "reserve_share")

# The reading §13.1.4 item 5 gives a stay whose patient-days are unknown - its
# surveillance-end form leaves them blank, or no form of it stands - to
# the figures that divide by patient-days: the stay leaves whole - its
# events, its surveillance-end forms, and the substance slots of those forms -
# before any sum is taken, so both clustering roles divide the same figures
# and neither the count nor the figure carries the stay's days. A figure
# that divides no patient-days - the AWaRe shares of §13.6.1, the rows and
# the receiving patients of §13.7 - keeps the stay's days and its patient
# and must not be built over a copy that ran through here. Rule 18 reports
# such a stay as an error and the import removes the flagged patient; an
# exempted stay or an import that ran no removal pass still brings one here.
# The copy keeps a cache of its own: figures summed without the stay are
# never served to the data set that holds it, and a data set with nothing to
# drop is returned unchanged, cache and all.
.without_unmeasurable_stays <- function(x) {
  if (!"patient_days" %in% names(x$surveillanceEndData))
    return(x)
  end <- x$surveillanceEndData
  form_stays <- x$events$enrollment_key[
    match(end$event_key, x$events$event_key)]
  blank <- is.na(end$patient_days)
  unmeasurable <- stats::na.omit(union(
    form_stays[blank], setdiff(x$events$enrollment_key, form_stays)))
  # One key set for all three drops: every event of the affected enrolments,
  # which takes their every surveillance-end form and those forms' substance
  # slots with it - and the blank forms themselves, which leave even when
  # no event of theirs stands in x$events.
  stay_events <- union(
    end$event_key[blank],
    x$events$event_key[x$events$enrollment_key %in% unmeasurable])
  if (length(stay_events) == 0L)
    return(x)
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

# The (patient, department) pairs of the stays the narrowing drops, beside the
# patients and the departments that keep a form. A cluster of the dropped
# pairs that keeps no form of its own recorded nothing and nothing remains to
# divide: its total stands missing, not at the known 0 of a cluster that never
# held a form (§13.2). The mapping to patients and departments reads the data
# set as it stands before the drop: the narrowing returns a copy and edits no
# table of its argument, so the pairs of the dropped stays stand there.
.unmeasurable_day_pairs <- function(x, x_narrowed) {
  if (!"patient_days" %in% names(x$surveillanceEndData))
    return(NULL)
  end <- x$surveillanceEndData
  if (!anyNA(end$patient_days))
    return(NULL)
  enrolled <- function(event_keys)
    x$events |>
    dplyr::filter(.data$event_key %in% event_keys) |>
    dplyr::distinct(.data$enrollment_key) |>
    dplyr::inner_join(
      .enrollment_hierarchy_cols(x$enrollments), dplyr::join_by("enrollment_key")) |>
    dplyr::transmute(
      .data$patient_key, department_key = .data$enrollment_department_key)
  blank <- enrolled(end$event_key[is.na(end$patient_days)])
  kept <- enrolled(x_narrowed$surveillanceEndData$event_key)
  list(
    blank = dplyr::distinct(blank),
    kept_patients = unique(kept$patient_key),
    kept_departments = unique(kept$department_key))
}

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
#' @param include_quartiles Whose table to build from a `neoipcr_ds`: TRUE
#'  builds the reference's, whose figures are pooled over the departments and
#'  correct for the clustering within them, with the departments' quartiles;
#'  FALSE builds a department's own, whose figures correct for the clustering
#'  within its patients, without quartiles, which is what a department-level
#'  report asks for. A `neoipcr_rep_ds` answers with the table it stores,
#'  whichever it is: FALSE only leaves the quartile and design-effect columns out
#'  of a reference's table, whose figures stay pooled over the departments.
#'
#' @details
#' A run that computes rather than reading the table already on `x` reads
#' `birth_weight` and `total_gestation_days` from the patient table, and a dataset
#' whose patient table lacks either is refused with an error of class
#' `neoipcr_unmet_import_options`, naming this function and the `patient_columns`
#' attribute to re-import; a table already on `x` returns before that read.
#'
#' @section The interval, its flags, and the quartiles:
#' Beside a figure `pooled` the table holds:
#'
#' * `ci_lower` and `ci_upper`, its 95% interval, which corrects for the
#'   clustering within the patients of a department's own table and within the
#'   departments of a reference (API design §13.1.4). A reference stores the
#'   limits at 1 decimal, the lower one rounded down and the upper one up, and
#'   those of a share flagged sparse in whole percents. A share is a figure in
#'   percent whose flag tests its denominator, no share of patient-days. The upper
#'   limit of a rate or ratio has 1 decimal below 10 and at most 2 digits from
#'   there on where fewer than 8 departments contribute and where the row is
#'   flagged sparse, and that of the infectious agents per 100 surgical site
#'   infections in every row. A sparse rate of these infections has a lower limit
#'   of at most 2 digits, too.
#' * `no_interval`, `TRUE` where the figure has none: a row without a
#'   denominator, a share whose days exceed their denominator, and in a
#'   reference also a pooled 0, a share of 100%, a figure to which fewer than 5
#'   departments contribute, one over surgical site infections alone below the
#'   minimum of its interval, and one whose clustering cannot be estimated.
#' * `few_departments`, `TRUE` where fewer than 5 contributing departments leave
#'   a reference's figure without an interval, which would give the departments'
#'   counts back; `FALSE` in a department's own table.
#' * Beside a figure over surgical site infections alone, `below_interval_minimum`,
#'   `TRUE` where at least 5 departments contribute to a reference's figure and it
#'   still lies below the minimum of its interval, so that it has none; `FALSE` in
#'   a department's own table. A rate of these infections needs 8 departments and
#'   100 procedures. Any other figure needs that the overall rate has both, and 20
#'   infections in its own denominator. The tables of the secondary BSIs and of the
#'   testing by infection type hold the column for every type, `FALSE` for the
#'   others, and those of the infectious agents detected hold it for the SSI
#'   columns. The `ssi_rate_interval_minimum` of a reference dataset's `metadata`
#'   states the 3 numbers.
#' * `sparse_data`, `TRUE` below the dataset's sparse-data threshold and for a
#'   figure without an interval; `df_low`, `TRUE` below 8 degrees of freedom of
#'   the design effect; and `few_patients`, `TRUE` where fewer than 9 patients
#'   contribute to a department's figure, and `FALSE` in a reference and for a
#'   share whose denominator counts each patient once, which `sparse_data` alone
#'   marks (API design §13.1.2).
#' * `n_contributing_patients`, the patients that contribute a denominator to a
#'   department's figure, `NA` in a reference.
#' * In a department's own table alone, `effective_value`, the effective count or
#'   denominator that `sparse_data` tests, and `ci_df`, the degrees of freedom of
#'   the figure's own design effect, `NA` where it has none.
#' * In a reference with its quartiles alone, `q1`, `q2`, and `q3` of the
#'   departments' figures; their order-statistic intervals, `q1_ci_lower` to
#'   `q3_ci_upper`, an open side `NA` and flagged among `q1_ci_lower_open` to
#'   `q3_ci_upper_open`; `entering_departments` and `zero_departments`, the
#'   departments behind these intervals and those of them at 0, with
#'   `q1_zero_note` where they leave the first quartile's interval at 0; and
#'   `quartile_departments`, the departments that enter the row's quartiles.
#'   The quartiles and their limits stand at 1 decimal, the limits rounded
#'   outwards. They are shown where at least 15 departments enter and their
#'   median denominator exceeds the one in which the pooled figure gives 1
#'   event, and are `NA` otherwise; `quartile_departments` is given either way.
#' * In a table of a whole-range reference dataset with its quartiles alone,
#'   `design_effect`, how strongly the row's events or days cluster within
#'   patients over the whole reference, at 1 decimal, rounded up, which
#'   [calculate_department_data()] gives a small department's figure (API design
#'   §13.1.4, item 4). It is `NA` where the row has fewer than 12 events or these
#'   lie in fewer than 5 departments, or, for a share, where the units without
#'   an event do, a patient with stays in several departments counting for none;
#'   where 1 department has more than half of these, unless the dataset tells in
#'   another way that they lie in at least 5; where the denominator is below 16
#'   infections, detections, or patients operated on or, over days, 16 patients;
#'   and where it cannot be estimated. A share that counts each patient once and
#'   the mean days per exposed patient have none, and neither has a table built
#'   from a `neoipcr_ds`.
#'
#' A figure named by a prefix or a suffix, as `tested_pooled` or `pooled_share`
#' is, gives it to each of these columns.
#' @returns A table with a row for each time dependent risk factor
#'  (`factor`), at 0 where no stay had it, the Not classified (`nc`) row of
#'  the substance-days its AWaRe metadata gives no category for, and the
#'  Access, the Watch, and the Reserve share (`access_share`, `watch_share`,
#'  `reserve_share`) of all substance-days, Not classified included, always
#'  carried; no target stands beside the Access share, since
#'  the World Health Organization's and the United Nations General Assembly's
#'  targets for it cover antibiotic use in human health as a
#'  whole, not the care of high-risk neonates. `n` gives the days the row
#'  counts and `pooled` their rate per 100 patient-days, of a share's
#'  row per 100 substance-days, both over the stays whose form states the row's
#'  days. A department's calculated dataset stores `n` as `days` and `pooled` as
#'  `rate`. The interval is Clopper-Pearson's on effective days for the shares of
#'  days and the gamma interval for the AWaRe rows, which count a day once for
#'  each substance. A department enters a factor's quartiles with at least 50 of
#'  its patient-days, at 0 where it had none of the factor's days, and those of
#'  the Access, the Watch, and the Reserve share with at least 50 of its
#'  substance-days.
#' @export
get_usage_density_rate_table <- function(
    x, use_cache = TRUE, include_quartiles = TRUE){
  cache_key <- "usage_density_rate_table"
  if(!is.null(r <- x |> check_ds_and_try_get_table(
    cache_key, use_cache, include_quartiles,
    fn_name = "get_usage_density_rate_table")))
    return(r)

  .assert_reference_import_columns(x, fn_name = "get_usage_density_rate_table")
  thr <- .dataset_threshold(x)
  # §13.1.4 item 5 lets a stay of blank patient-days leave the figures this
  # table divides by patient-days, with its days; its substance-days stay in
  # the Access, Watch, and Reserve shares of §13.6.1, which divide substance-days
  # by substance-days, and read those figures from `x_all`.
  x_all <- x
  x <- .without_unmeasurable_stays(x)
  risk_time <- get_risk_time(x, use_cache = use_cache)
  # The clusters of every row's figure: the departments for a reference
  # table, whose figures are pooled over departments and whose quartiles
  # rest on them, and the patients for a department's own table, whose
  # clustering the interval corrects for is the days within its patients.
  # A reference pooled from a single department is pooled still, so the
  # reference table decides, not how many departments the data holds.
  reference <- include_quartiles
  cluster_col <- if (reference) "enrollment_department_key" else "patient_key"
  wired_role <- if (reference) "reference" else "own"
  # The clusters of the Access, Watch, and Reserve shares alone, of every stay: a
  # share divides substance-days, which a blank patient-days form does not strike
  # (§13.6.1, §13.1.4 item 5).
  share_clusters <- get_risk_time(
    x_all, group_cols = cluster_col, use_cache = use_cache)
  network <- .table_network(x, cache_key)

  r <- risk_time |>
    dplyr::select(!"patient_days" & tidyselect::ends_with("_days")) |>
    tidyr::pivot_longer(
      cols = tidyselect::ends_with("_days"),
      names_to = "factor",
      values_to = "n") |>
    dplyr::mutate(
      factor = stringr::str_remove(.data$factor, "_days$"),
      .before = 1)
  # The figures pair each factor with the patient-days of the stays that
  # answered that factor's day count (§13.1.6), a pairing the grouped
  # risk-time totals cannot make because every day column there shares one
  # patient-days total. A factor no cluster holds a day total for, as in a
  # dataset without a stay, takes the engine's row without a figure.
  cluster_rows <- .usage_factor_day_aggregates(
    x, cluster_col, use_cache = use_cache)
  # A device or care row is present on a day or it is not - and the invasive
  # and non-invasive ventilation tallies are exclusive, a day counted in
  # both being the data error the surveillance-end rules flag - while the
  # total antibiotic day counts a day once however many substances ran on it,
  # so those rows answer to the 100 per 100 patient-days' whole and take the
  # share family: the binomial design effect and the Clopper-Pearson
  # interval, whose bounds stand inside that whole (§13.1.4 item 3). The
  # AWaRe rows do not: the reporting aggregates substance-days into the
  # categories, and a shared day stands in each substance's tally, so an
  # `a`, `w`, `r` or `nc` figure can pass the whole; they keep the day-count
  # family, the Poisson design effect and the gamma interval over effective
  # days, free to pass it. The not-classified category tallies the days of
  # every substance without an AWaRe group and shares a day like the others.
  day_count_facs <- c("a", "w", "r", "nc")
  day_figure <- function(f, days, patient_days, cluster)
    .wired_rate_figure(
      days, patient_days, multiplier = 100, role = wired_role,
      cluster = cluster, network = network(list(factor = f)),
      counts_days = TRUE,
      family = if (f %in% day_count_facs) "poisson" else "binomial",
      basis = "count", threshold = thr)
  r <- dplyr::bind_cols(
    r,
    purrr::list_rbind(lapply(r$factor, \(f) {
      rows_f <- cluster_rows[cluster_rows$factor == f, ]
      day_figure(f, rows_f$n_days, rows_f$day_den, rows_f[[cluster_col]])
    })))

  # The rows of the Access, the Watch, and the Reserve share beside the
  # categories whose days they divide, wired over the same clusters as every
  # other figure (API design §13.6.1): the departments' substance-days of the
  # category over all their substance-days in a reference table, the patients'
  # own days in a department's own one. The rows' denominator is the
  # substance-days themselves, not patient-days. A dataset without substance-days
  # gets no such row; the levels fill below carries them at 0 then.
  if ("a_days" %in% names(share_clusters)) {
    aware_mat <- as.matrix(share_clusters[, intersect(
      paste0(aware_levels, "_days"), names(share_clusters)), drop = FALSE])
    all_days <- rowSums(aware_mat)
    shares <- purrr::imap(
      usage_density_aware_share_levels, \(share, category) {
        category_days <- as.numeric(aware_mat[, paste0(category, "_days")])
        dplyr::bind_cols(
          tibble::tibble(factor = share, n = as.integer(sum(category_days))),
          .wired_rate_figure(
            category_days, all_days, multiplier = 100, role = wired_role,
            cluster = share_clusters[[cluster_col]],
            network = network(list(factor = share)),
            counts_days = TRUE, family = "binomial", basis = "denominator",
            threshold = thr))
      })
    r <- dplyr::bind_rows(r, purrr::list_rbind(shares))
  }

  if (include_quartiles) {
    # A department enters a factor's quartiles with the minimum of that row's
    # denominator — its patient-days of the stays that answered the factor —
    # at 0 where it holds none of the factor's days, and those of the Access, the
    # Watch, and the Reserve share with the substance-days of its forms (API
    # design §13.6.1). Every department's forms stand in these rows, a stay of
    # blank patient-days included (§13.1.4 item 5).
    departments <- dplyr::bind_rows(
      cluster_rows |>
        dplyr::mutate(
          factor = .data$factor,
          department_key = .data$enrollment_department_key,
          events = .data$n_days,
          denominator = .data$day_den,
          .keep = "none"),
      .usage_aware_share_department_counts(share_clusters))
    r <- r |>
      dplyr::left_join(
        .department_quartiles(departments, r, by = "factor", scale = 100,
                              denominator = "days"),
        by = "factor")
  }

  r <- add_class(r, "neoipcr_tbl_udr")
  if(include_quartiles)
    r <- add_class(r, "neoipcr_tbl_udr_ref")

  # The factors the table holds, in the order it shows them: the display
  # levels, then any factor the risk time carries beyond them: the levels
  # the department table gives its factor. One the risk time lacks stands
  # in the table at 0.
  display_levels <- append(
    usage_density_display_levels, unname(usage_density_aware_share_levels),
    after = match("nc", usage_density_display_levels))
  expected_levels <- union(
    display_levels, setdiff(unique(r$factor), display_levels))
  missing <- setdiff(expected_levels, r$factor)
  if(length(missing) > 0) {
    # Every level absent from the data still prints its row: a 0 over the
    # denominator that is the same for every level of this table, wired as
    # its sibling would be - the day-count rows on the day-count family,
    # the others on the share family. The row was not there to be given
    # the quartiles, so it carries the open bounds and the no-note of a
    # row without them.
    # No form asked for a level the dataset has no column for, so no stay left
    # it blank: the fill divides every stay's patient-days.
    fill <- get_risk_time(x, group_cols = cluster_col, use_cache = use_cache)
    r <- r |>
    dplyr::bind_rows(
      dplyr::bind_cols(
        tibble::tibble(factor = missing, n = 0L),
        purrr::list_rbind(lapply(missing, \(f)
          day_figure(f, rep(0, nrow(fill)), fill$patient_days,
                     fill[[cluster_col]])))))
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
#' the mean above the typical patient's days. A blank day count adds no days to
#' its stay: the eight day counts are compulsory on a completed surveillance-end
#' form, so a patient whose count of a factor is blank on every form counts as
#' not exposed and stays in the denominator.
#'
#' @inheritParams get_usage_density_rate_table
#' @inheritSection get_usage_density_rate_table The interval, its flags, and the quartiles
#' @returns A table with a row for each `factor` and `measure`: `n`, the exposed
#'  patients of a share's row and the factor's days of a mean's, and `pooled`,
#'  the share or the mean. A share's interval is Clopper-Pearson's; a
#'  department's counts each patient once, at a design effect of 1. The mean
#'  days' interval is the gamma interval, whose lower limit is never below 1,
#'  since an exposed patient has at least 1 day, and their `sparse_data` tests
#'  the effective number of exposed patients (API design §13.1.2, §13.6.2). A
#'  department enters a share's quartiles with at least 5 patients and the mean
#'  days' with at least 5 exposed patients.
#' @export
get_patients_exposed_table <- function(
    x, use_cache = TRUE, include_quartiles = TRUE) {
  cache_key <- "patients_exposed_table"
  if(!is.null(r <- x |> check_ds_and_try_get_table(
    cache_key, use_cache, include_quartiles,
    fn_name = "get_patients_exposed_table")))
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

  reference <- include_quartiles
  role <- if (reference) "reference" else "own"

  thr <- .dataset_threshold(x)

  # Each department's exposed patients and patients per factor, and the exposed
  # patients' days: the clustering the share's interval divides by, and the
  # quantity the mean's design effect rests on (§13.1.2, §13.6.2). The pooled
  # figures above count a transferred patient once; these department figures
  # keep it in each of its departments, as the clustering sees it.
  dept_patients <- get_risk_population(
    x, group_cols = "enrollment_department_key", use_cache = use_cache)
  dept_long <- patient_days |>
    tidyr::pivot_longer(
      cols = tidyselect::all_of(exposure_factor_day_columns),
      names_to = "factor",
      names_transform = list(
        factor = \(v) stringr::str_remove(v, "_days$")),
      values_to = "days")
  dept_exposure <- dept_long |>
    dplyr::summarise(
      n_exposed = sum(.data$days > 0),
      .by = c("enrollment_department_key", "factor"))
  # Every department the share counts in its denominator enters every factor's
  # clustering, at no exposed patient where none of its patients holds the
  # factor: a department whose patients hold the denominator but hold none a
  # completed surveillance-end form, or none the factor, enters the design
  # effect at no exposed patient over its patients, as the quartiles' grid does.
  # sort() drops an NA department key, so a patient enrolled without a department
  # counts in the pooled denominator the share divides yet not in its clustering,
  # as the quartiles' grid, which sorts these same keys, likewise leaves it out.
  dept_factor <- tidyr::expand_grid(
      enrollment_department_key =
        sort(unique(dept_patients$enrollment_department_key)),
      factor = patients_exposed_factor_levels) |>
    dplyr::left_join(dept_exposure,
                     by = c("enrollment_department_key", "factor")) |>
    dplyr::mutate(n_exposed = dplyr::coalesce(.data$n_exposed, 0L)) |>
    dplyr::left_join(dept_patients, by = "enrollment_department_key")

  figures <- purrr::map(rows$factor, function(f) {
    n_exposed <- rows$n_exposed[rows$factor == f]
    days <- rows$days[rows$factor == f]

    entered <- dept_factor[dept_factor$factor == f, ]
    share <- .wired_rate_figure(
      entered$n_exposed, entered$n_patients,
      totals = c(n_exposed, n_patients), multiplier = 100, role = role,
      counts_patients_once = TRUE, family = "binomial",
      basis = "denominator", threshold = thr)

    # The mean days: the ratio of a factor's days over its exposed patients,
    # those patients the clusters of a department's own figure and the
    # departments those of a reference's. The flag rests on the effective number
    # of exposed patients (§13.1.2): their count in a department's own figure,
    # and in a reference's that count over the design effect of the patients
    # clustered in the departments.
    if (reference) {
      ex <- dept_long |> dplyr::filter(.data$factor == f, .data$days > 0)
      clusters <- split(as.numeric(ex$days), ex$enrollment_department_key)
      cluster_days <- vapply(clusters, sum, numeric(1))
      cluster_patients <- lengths(clusters)
      mean_effect <- .design_effect_mean(clusters)
      effective <- if (identical(mean_effect$status, "ok"))
        n_exposed / mean_effect$effect else NA_real_
    } else {
      cluster_days <- pooled_days[[paste0(f, "_days")]]
      cluster_days <- cluster_days[cluster_days > 0]
      cluster_patients <- rep(1, length(cluster_days))
      effective <- n_exposed
    }
    mean_days <- .wired_rate_figure(
      cluster_days, cluster_patients, totals = c(days, n_exposed),
      role = role, effective_count_patients = TRUE, family = "poisson",
      basis = "count", threshold = thr, effective = effective,
      effect_per_limit = TRUE) |>
      dplyr::mutate(ci_lower = .cut_ci_lower(
        .data$ci_lower, .measure_minimum("mean_days_exposed")))

    dplyr::bind_cols(
      tibble::tibble(
        factor = f,
        measure = c("patients_exposed", "mean_days"),
        n = c(n_exposed, days)),
      dplyr::bind_rows(share, mean_days))
  }) |>
    purrr::list_rbind()

  r <- figures |>
    dplyr::mutate(
      factor = factor(.data$factor, levels = patients_exposed_factor_levels),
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
          department_key = .data$enrollment_department_key,
          events = .data$n_exposed,
          denominator = .data$n_patients),
      dept_grid |>
        dplyr::mutate(
          .keep = "none",
          factor = .data$factor,
          measure = "mean_days",
          department_key = .data$enrollment_department_key,
          events = .data$days,
          denominator = .data$n_exposed))

    quartiles <- dplyr::bind_rows(
      .department_quartiles(
        departments |> dplyr::filter(.data$measure == "patients_exposed"),
        r |> dplyr::filter(.data$measure == "patients_exposed"),
        by = "factor", scale = 100,
        denominator = "count") |>
        dplyr::mutate(measure = "patients_exposed"),
      .department_quartiles(
        departments |> dplyr::filter(.data$measure == "mean_days"),
        r |> dplyr::filter(.data$measure == "mean_days"),
        by = "factor", scale = 1,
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

# The departments' rows behind the quartiles of the Access, the Watch, and the
# Reserve share: each department's substance-days of the category over the
# substance-days on its own forms, so that a row's quartiles and their entering
# minimum run over that denominator and not over patient-days (API design
# §13.6.1). A department whose own substance-days are 0 holds no denominator and
# stands out, as the zero rules of the rows beside it leave it (§13.1.1,
# §13.1.3).
.usage_aware_share_department_counts <- function(dept_risk) {
  aware <- as.matrix(dept_risk[, paste0(aware_levels, "_days"), drop = FALSE])
  purrr::list_rbind(purrr::imap(
    usage_density_aware_share_levels,
    \(share, category) tibble::tibble(
      factor = share,
      department_key = dept_risk$enrollment_department_key,
      events = aware[, paste0(category, "_days")],
      denominator = rowSums(aware))))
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
# least `quartile_minimum_departments` enter, and
# `quartile_departments_share` counts the entering departments whether or
# not the row shows them. The quartiles'
# interval is the order-statistic one on the entering departments' shares
# (§13.1.4 item 1), `q1_ci_lower_share` to `q3_ci_upper_share`, with the
# open sides the rate quartiles beside them show. The patient of an entry
# and the department of its stay come from
# get_substance_receiving_patients(), which counts an entry as it is
# entered, whether or not it records days.
.utilization_share_columns <- function(x, keys, use_cache = TRUE,
                                       reference = TRUE) {
  thr <- .dataset_threshold(x)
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

  # The share figure carries the engine's measures under the `_share` suffix
  # like every other figure (§13.1.2): a department without a patient given
  # any antibiotic holds a missing denominator and enters no design effect.
  role <- if (reference) "reference" else "own"
  bounds <- purrr::map(seq_len(nrow(pooled)), function(i) {
    of_row <- counts$row_id %in% pooled$row_id[[i]] &
      counts$row_type %in% pooled$row_type[[i]]
    .wired_rate_figure(
      counts$n_receiving[of_row], counts$n_any_antibiotic[of_row],
      cluster = counts$department_key[of_row],
      totals = c(pooled$n_receiving[[i]], pooled$n_any_antibiotic[[i]]),
      multiplier = 100, role = role, counts_patients_once = TRUE,
      family = "binomial", basis = "denominator", threshold = thr)
  }) |>
    purrr::list_rbind(
      ptype = .wired_figure_row(role, n_contrib = 0L, no_interval = TRUE)[0L, ]) |>
    dplyr::select(!"pooled") |>
    dplyr::rename_with(\(name) paste0(name, "_share"))

  entering <- counts |>
    dplyr::filter(!is.na(.data$department_key),
                  !is.na(.data$n_any_antibiotic),
                  .data$n_any_antibiotic >=
                    quartile_minimum_denominator[["count"]]) |>
    dplyr::summarise(
      quartile_departments_share = dplyr::n(),
      median_denominator = stats::median(.data$n_any_antibiotic),
      events = list(.data$n_receiving),
      exposure = list(.data$n_any_antibiotic),
      .by = c("row_id", "row_type"))
  grid <- pooled |>
    dplyr::select("row_id", "row_type", "pooled_share") |>
    dplyr::left_join(entering, by = c("row_id", "row_type"),
                     na_matches = "na") |>
    dplyr::mutate(
      quartile_departments_share = dplyr::coalesce(
        .data$quartile_departments_share, 0L),
      # §13.1.1's display test, the same `.department_quartiles()` gives
      # the rate family: shown where at least `quartile_minimum_departments`
      # enter, the row's pooled share is above 0, and the entering departments'
      # median denominator exceeds the denominator in which the pooled
      # share gives 1 patient - the share's scale of 100 over it.
      shown = .data$quartile_departments_share >= quartile_minimum_departments &
        !is.na(.data$pooled_share) & .data$pooled_share > 0 &
        .data$median_denominator > 100 / .data$pooled_share)

  hidden <- tibble::tibble(
    q1_share = NA_real_, q2_share = NA_real_, q3_share = NA_real_,
    q1_ci_lower_share = NA_real_, q1_ci_upper_share = NA_real_,
    q2_ci_lower_share = NA_real_, q2_ci_upper_share = NA_real_,
    q3_ci_lower_share = NA_real_, q3_ci_upper_share = NA_real_,
    q1_ci_lower_open_share = TRUE, q1_ci_upper_open_share = TRUE,
    q2_ci_lower_open_share = TRUE, q2_ci_upper_open_share = TRUE,
    q3_ci_lower_open_share = TRUE, q3_ci_upper_open_share = TRUE,
    q1_zero_note_share = FALSE,
    zero_departments_share = NA_integer_, entering_departments_share = NA_integer_)
  quartiles <- purrr::pmap(
    grid[c("shown", "events", "exposure")],
    function(shown, events, exposure) {
      if (!isTRUE(shown))
        return(hidden)
      dplyr::rename_with(.stored_quartiles(events, exposure, 100),
                         \(name) paste0(name, "_share"))[names(hidden)]
    }) |>
    purrr::list_rbind()

  # the rows of every piece stand in keys' order: pooled keys the
  # joined rows by the keys' own order, the interval and quartile pieces
  # follow it, so the table builder can append them with bind_cols.
  dplyr::bind_cols(
    pooled[c("n_receiving", "n_any_antibiotic", "pooled_share")],
    bounds,
    if (nrow(grid) == 0L) hidden[0, ] else quartiles,
    grid["quartile_departments_share"])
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
#' @inheritParams get_usage_density_rate_table
#'
#' @details
#' A run that computes rather than reading the table already on `x` reads
#' `birth_weight` and `total_gestation_days` from the patient table, and a dataset
#' whose patient table lacks either is refused with an error of class
#' `neoipcr_unmet_import_options`, naming this function and the `patient_columns`
#' attribute to re-import; a table already on `x` returns before that read.
#' @inheritSection get_usage_density_rate_table The interval, its flags, and the quartiles
#' @returns A table with a row for each substance and, above its substances,
#'  one for each ATC5 group (`row_id`, `row_type`, `atc5_group`, AWaRe
#'  `aware`): every substance and group with an entry keeps its row, at 0
#'  known days where its entries record none, and a substance the AWaRe
#'  metadata gives no category carries `"nc"` in `aware` where the others
#'  carry their option's code. Each row holds two figures:
#'
#'  * `pooled`, the recorded days `n` per 1000 patient-days. A substance's days
#'    are a share of the patient-days, with Clopper-Pearson's interval on
#'    effective days; an ATC5 group's count a day once for each of its
#'    substances and answer to no whole, with the gamma interval. A department
#'    enters the quartiles with at least 50 patient-days, at 0 where it used none
#'    of the substance or group.
#'  * `pooled_share`, the patients an entry of the substance or group records
#'    (`n_receiving`) among the patients with any antibiotic entry
#'    (`n_any_antibiotic`, the same in every row), in percent, `NA` where no
#'    patient received any antibiotic, with Clopper-Pearson's interval; a
#'    department's counts each patient once, at a design effect of 1. A
#'    department enters the quartiles with at least 5 of its patients given any
#'    antibiotic.
#'
#'  The interval, its flags, and the quartiles of `pooled_share` are the columns
#'  with the suffix `_share`.
#' @export
get_antibiotic_utilization_table <- function(
    x, use_cache = TRUE, include_quartiles = TRUE) {
  cache_key <- "antibiotic_utilization_table"
  if (!is.null(r <- x |> check_ds_and_try_get_table(
    cache_key, use_cache, include_quartiles,
    fn_name = "get_antibiotic_utilization_table")))
    return(r)

  .assert_reference_import_columns(x,
                                   fn_name = "get_antibiotic_utilization_table")
  thr <- .dataset_threshold(x)
  # §13.1.4 item 5 gives a stay of blank patient-days to the figures that
  # divide no patient-days: its entries keep their rows and its patient is
  # counted as receiving (§13.7), while the day figures and their
  # patient-days denominators read the measurable stays alone. `x_all` is
  # the data set as it stands, `x` the measurable stays.
  x_all <- x
  x <- .without_unmeasurable_stays(x)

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
  # The rows stand on entries, not on known days (§13.7): both totals read
  # the data set as it stands, and the `n` column takes the days of the
  # measurable stays where the totals come together below.
  atc5_totals <- summarise_substance_days(
    x_all, level = "atc5", use_cache = use_cache) |>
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
    x_all, level = "substance", use_cache = use_cache) |>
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

  # The clusters of every row's figure: the departments for a reference
  # table, whose figures are pooled over departments and whose quartiles
  # rest on them, and the patients for a department's own table, whose
  # clustering the interval corrects for is the days within its patients.
  # A reference pooled from a single department is pooled still, so the
  # reference table decides, not how many departments the data holds.
  reference <- include_quartiles
  cluster_col <- if (reference) "enrollment_department_key" else "patient_key"
  clusters <- get_risk_time(x, group_cols = cluster_col, use_cache = use_cache)
  wired_role <- if (reference) "reference" else "own"

  # Combine and compute rates over the wired engine per row: every substance
  # and group with an entry keeps its row, at 0 known days where all its
  # entries lack days (§13.7). The rows come from every stay, so a substance
  # whose only entry stands on a blank stay keeps a row; its `n` then reads 0,
  # because the day counts stay on the measurable stays (§13.1.4 item 5).
  totals <- dplyr::bind_rows(atc5_totals, substance_totals)
  measurable_days <- dplyr::bind_rows(
    summarise_substance_days(x, level = "atc5", use_cache = use_cache) |>
      dplyr::mutate(
        row_type = factor("atc5", levels = c("atc5", "substance")),
        .keep = "all"),
    summarise_substance_days(x, level = "substance", use_cache = use_cache) |>
      dplyr::mutate(
        row_type = factor("substance", levels = c("atc5", "substance")),
        .keep = "all")) |>
    dplyr::rename(known_days = "days") |>
    dplyr::select("row_id" = "code", "row_type", "known_days")
  totals <- totals |>
    dplyr::left_join(measurable_days, by = c("row_id", "row_type"),
                     na_matches = "na") |>
    dplyr::mutate(n = dplyr::coalesce(.data$known_days, 0L)) |>
    dplyr::select(!"known_days")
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
  grid <- tidyr::expand_grid(
      row_id = rows,
      dplyr::select(clusters,
                    tidyselect::all_of(c(cluster_col, "patient_days")))) |>
    dplyr::left_join(cluster_num, by = c("row_id", cluster_col)) |>
    dplyr::mutate(y = tidyr::replace_na(.data$y, 0L))
  # A single substance runs at most on every patient-day, so its row answers
  # to the 1000 per 1000 patient-days' whole and takes the share family: the
  # binomial design effect and the Clopper-Pearson interval, whose bounds
  # stand inside that whole (§13.1.4 item 3). An ATC5 header sums its
  # substances' days, which count a shared day once per substance, so the
  # header's figure can pass the whole; it keeps the day-count family, the
  # Poisson design effect and the gamma interval, free to pass it.
  atc5_rows <- unique(atc5_totals$row_id)
  network <- .table_network(x, cache_key)
  wired <- if (length(rows) > 0L)
    dplyr::bind_cols(
      tibble::tibble(row_id = rows),
      purrr::list_rbind(lapply(rows, \(id)
        .wired_rate_figure(grid$y[grid$row_id %in% id], clusters$patient_days,
                           multiplier = 1000, role = wired_role,
                           cluster = clusters[[cluster_col]],
                           network = network(list(row_id = id)),
                           counts_days = TRUE,
                           family = if (id %in% atc5_rows) "poisson" else "binomial",
                           basis = "count",
                           threshold = thr))))
    else .wired_figure_columns("row_id", wired_role)

  r <- totals |>
    dplyr::full_join(wired, dplyr::join_by("row_id"))

  # The share counts entries and patients, which a blank patient-days form
  # does not strike (§13.7): the helper reads the data set as it stands. Its
  # quartiles and their entering count stand only where the quartiles are
  # asked for, as the rate's beside them do.
  share <- .utilization_share_columns(x_all, r, use_cache = use_cache,
                                      reference = reference)
  share_columns <- c(setdiff(names(share), share_quartile_cols),
                     if (include_quartiles) share_quartile_cols)
  r <- dplyr::bind_cols(r, share)

  if (include_quartiles) {
    # The quartiles take the grid the pooled figures take: every department of
    # the risk time with the minimum of its patient-days enters every row, a
    # substance only entered on a blank stay and the group of no ATC5 code
    # included, at 0 where it used none (§13.1.1).
    r <- r |>
      dplyr::left_join(
        .department_quartiles(
          grid |>
            dplyr::mutate(
              row_id = .data$row_id,
              department_key = .data$enrollment_department_key,
              events = .data$y,
              denominator = .data$patient_days,
              .keep = "none"),
          r, by = "row_id", scale = 1000, denominator = "days"),
        by = "row_id", na_matches = "na")
  }

  # Sort: by ATC5 group, then ATC5 header before substances, then by code
  r |>
    dplyr::arrange(.data$atc5_group, .data$row_type, .data$row_id) |>
    dplyr::select("row_id", "atc5_group", "row_type", "display_name", "aware",
                  "n", tidyselect::all_of(setdiff(names(wired), "row_id")),
                  tidyselect::any_of(c(share_columns, "q1", "q2", "q3",
                    "quartile_departments",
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

# The surgery table's rows: the overall row first, then the eight groups in
# their fixed order, each row standing even where the dataset holds no
# surgical procedure of its group (§13.9.3).
.surgery_row_levels <- append("overall", as.character(.procedure_group_levels))

# What a reference shows of its operations, by the departments that operate, each
# with at least 1 surgical procedure, so that single departments' numbers stay
# protected (§13.9.3):
#   1. `withheld`: whether only 1 or 2 departments operate at all. The table then
#      has no row by group, and its overall row and the dataset's 3 surgical
#      totals are withheld.
#   2. `joined`: the groups that go together into the row "joined", in the order of
#      §13.9.2: those in which only 1 or 2 departments operate, and, until the row
#      holds at least 2 groups and the operations of at least 3 departments, the
#      group with the fewest operations of the others, the earlier one of 2 alike.
# A stay recorded under no department stands as no department of its own.
.surgery_reference_rows <- function(x, use_cache = TRUE) {
  counts <- get_surgery_counts(
    x, group_cols = c("enrollment_department_key", "pro_cat"),
    use_cache = use_cache)
  departments_of <- \(groups) .known_department_count(
    counts$enrollment_department_key[counts$pro_cat %in% groups])
  groups <- intersect(.procedure_group_levels, as.character(counts$pro_cat))
  operating <- departments_of(groups)
  if (operating < surgery_minimum_departments)
    return(list(withheld = operating > 0L, joined = character()))
  joined <- groups[vapply(groups, departments_of, integer(1)) <
                     surgery_minimum_departments]
  while (length(joined) > 0L &&
         (length(joined) < 2L ||
          departments_of(joined) < surgery_minimum_departments)) {
    others <- setdiff(groups, joined)
    operations <- vapply(
      others, \(group) sum(counts$n_operations[counts$pro_cat %in% group]),
      numeric(1))
    joined <- c(joined, others[[which.min(operations)]])
  }
  list(withheld = FALSE, joined = intersect(.procedure_group_levels, joined))
}

# The least number of departments that a reference's numbers of operations rest on.
surgery_minimum_departments <- 3L

# The rows of a reference's table over `rows`, what .surgery_reference_rows()
# decides: the joined row last.
.surgery_reference_levels <- function(rows)
  if (rows$withheld) "overall" else
    c(setdiff(.surgery_row_levels, rows$joined),
      if (length(rows$joined) > 0L) "joined")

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
# (§13.1.4 item 2) and leaves no interval from fewer than 5 contributing
# departments nor where no design effect can be estimated, over a pooled 0
# and over a pooled share of 100%, which leave no variance. The dataset
# edition's share counts every patient once, which makes the patients
# their own clusters at a design effect of 1 (item 4), so its interval of a
# 0 stands; its operations ratio, without a reference, falls back to one
# effective operation per patient operated on (item 4), takes the larger
# of that fallback and its own design effect over the operated patients
# while that rests on fewer than 8 degrees of freedom, and keeps its own
# at 8 degrees of freedom or more. No lower
# limit of the ratio prints below one operation, where the measure can
# never fall below it (§13.1.4).
#
# `rows` is what .surgery_reference_rows() decides for the reference edition, `NULL`
# for the dataset edition, which has every row.
.surgery_rate_measures <- function(x, rows = NULL, use_cache = TRUE) {
  reference <- !is.null(rows)
  joined <- if (reference) rows$joined else character()
  row_levels <- if (reference) .surgery_reference_levels(rows) else
    .surgery_row_levels
  thr <- .dataset_threshold(x)
  patients <- get_risk_population(x, use_cache = use_cache)
  patients_by_dept <- get_risk_population(
    x, group_cols = "enrollment_department_key", use_cache = use_cache)
  counts <- get_surgery_counts(x, use_cache = use_cache)
  counts_by_group <- get_surgery_counts(
    x, group_cols = "pro_cat", use_cache = use_cache, joined = joined) |>
    dplyr::mutate(pro_cat = as.character(.data$pro_cat))
  counts_by_dept <- get_surgery_counts(
    x, group_cols = "enrollment_department_key", use_cache = use_cache) |>
    dplyr::rename(department_key = "enrollment_department_key")
  counts_by_dept_group <- get_surgery_counts(
    x,
    group_cols = c("enrollment_department_key", "pro_cat"),
    use_cache = use_cache, joined = joined) |>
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

  r <- tibble::tibble(pro_cat = row_levels) |>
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
    row_levels, department_keys, dept_counts) |>
    dplyr::mutate(
      n_patients_operated = dplyr::coalesce(.data$n_patients_operated, 0L),
      n_operations = dplyr::coalesce(.data$n_operations, 0L)) |>
    dplyr::left_join(
      patients_by_dept |>
        dplyr::rename(department_key = "enrollment_department_key"),
      by = "department_key", na_matches = "na")

  # The operations ratio's clusters: the departments of a reference, and the
  # patients operated on of a department, each with its own operations over a
  # denominator of one, since every operation of a patient counts within that
  # patient (item 4).
  operations_clusters <- if (reference)
    dplyr::rename(grid, y = "n_operations", w = "n_patients_operated")
  else
    dplyr::bind_rows(
      counts_by_patient |> dplyr::mutate(pro_cat = "overall"),
      counts_by_patient_group) |>
      dplyr::mutate(y = .data$n_operations, w = 1L)

  # The rows' own counts give their totals: a patient operated on in 2
  # departments counts once in the row and in each department's cluster.
  role <- if (reference) "reference" else "own"
  figures <- function(suffix, clusters, events, denominator,
                      network = \(key, suffix) NULL, ...)
    purrr::map(seq_len(nrow(r)), function(i) {
      of_row <- clusters[clusters$pro_cat %in% r$pro_cat[[i]], ]
      .wired_rate_figure(
        of_row$y, of_row$w,
        cluster = if ("patient_key" %in% names(of_row)) of_row$patient_key
                  else of_row$department_key,
        network = network(list(pro_cat = r$pro_cat[[i]]), suffix = suffix),
        totals = c(r[[events]][[i]], r[[denominator]][[i]]),
        role = role, threshold = thr, ...)
    }) |>
      purrr::list_rbind() |>
      dplyr::select(!"pooled") |>
      dplyr::rename_with(\(name) paste0(name, suffix))
  share_figures <- figures(
    "_share",
    dplyr::rename(grid, y = "n_patients_operated", w = "n_patients"),
    "n_patients_operated", "n_patients",
    multiplier = 100, counts_patients_once = TRUE, family = "binomial",
    basis = "denominator")
  operations_figures <- figures(
    "_operations", operations_clusters, "n_operations", "n_patients_operated",
    network = .table_network(x, "surgery_rate_table"),
    effective_count_patients = TRUE, family = "poisson", basis = "count")

  r <- r |>
    dplyr::bind_cols(share_figures, operations_figures) |>
    dplyr::mutate(
      ci_lower_operations = .cut_ci_lower(
        .data$ci_lower_operations,
        .measure_minimum("operations_per_patient")),
      pro_cat = factor(.data$pro_cat, levels = c(
        .surgery_row_levels, if (reference) "joined")))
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
    entering, pooled, by = "pro_cat", scale = multiplier,
    denominator = "count") |>
    dplyr::select(
      "pro_cat", "q1", "q2", "q3", "quartile_departments",
      "zero_departments", "entering_departments")
  entering_by_row <- split(
    entering[, c("events", "denominator")], entering$pro_cat)
  hidden <- tibble::tibble(
    q1_ci_lower = NA_real_, q1_ci_upper = NA_real_,
    q2_ci_lower = NA_real_, q2_ci_upper = NA_real_,
    q3_ci_lower = NA_real_, q3_ci_upper = NA_real_,
    q1_ci_lower_open = TRUE, q1_ci_upper_open = TRUE,
    q2_ci_lower_open = TRUE, q2_ci_upper_open = TRUE,
    q3_ci_lower_open = TRUE, q3_ci_upper_open = TRUE,
    q1_zero_note = FALSE)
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
      .stored_quartiles(d$events, d$denominator, multiplier)[names(hidden)]
    })
  # The family token stands last in the point, interval and entering-count
  # names, ahead of a benchmark's `_own` or `_ref` suffix, so `q1` becomes
  # `q1_share`, its interval `q1_ci_lower_share`, the entering count
  # `quartile_departments_share`, and the note's counts
  # `zero_departments_share` and `entering_departments_share`; the two
  # families bound side by side cannot share one name.
  fam_name <- function(nm) {
    dplyr::case_when(
      nm %in% c("quartile_departments", "zero_departments",
                "entering_departments") | grepl("^q[123]", nm) ~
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
#' @param x A `neoipcr_ds` imported with `include_patient`,
#'  `include_enrollment`, `include_event`, and `include_department` none `"no"`:
#'  the patients it counts, the events that carry its procedures, the stay's
#'  department and the departments the rows group on are what its measures read,
#'  and an import below the pseudonymized tier of any of these is refused at the
#'  entry with `neoipcr_unmet_import_options` naming the option.
#' @param use_cache Whether the builder may read the figures cached on `x`.
#'   Either way it caches the figures it computes on `x`, unlike
#'   [calculate_department_data()] and [calculate_reference_data()], which
#'   under `FALSE` compute on a cache private to the call.
#'
#' @inheritSection get_usage_density_rate_table The interval, its flags, and the quartiles
#' @returns A tibble with a row for each procedure group and the overall one
#'  (`pro_cat`): the counts `n_patients`, `n_patients_operated`, and
#'  `n_operations`, and the figures `pooled_share`, in percent, and
#'  `pooled_operations`, each with its interval and flags under its suffix. The
#'  share counts its patients once, so it is never `few_patients` and its
#'  effective value is its patients; the ratio tests its patients operated on
#'  for `few_patients` and reports them as its contributing patients.
#' @export
get_surgery_rate_table <- function(x, use_cache = TRUE) {
  check_neoipcr_ds(x)
  .assert_fit_for_calculation(x, fn_name = "get_surgery_rate_table")

  # The tiers the calculation reads (the patients it counts, the events that
  # carry its procedures, the enrolments' department linkage, and the
  # departments) are asked at the entry, ahead of the cache, as the options
  # check in check_ds_and_try_get_table() is: an import below one of them
  # cannot answer for the surgery data.
  assert_options_for(x, required = list(
    include_patient    = c("pseudo", "full"),
    include_enrollment = c("pseudo", "full"),
    include_event      = c("pseudo", "full"),
    include_department = c("pseudo", "full")
  ), fn_name = "get_surgery_rate_table")

  cache_key <- paste0("surgery_rate_table.v", .surgical_definitions_version())
  if(use_cache && !is.null(r <- get_cached(x, cache_key)))
    return(r)

  # Behind the cache lookup above: the hierarchy-pair check guards
  # recomputation, not a stored result, so a surgery rate table
  # already cached for the dataset is served even when its events
  # lack the pair.
  assert_hierarchy_pair(x, fn_name = "get_surgery_rate_table")

  r <- .surgery_rate_measures(x, use_cache = use_cache) |>
    add_class("neoipcr_tbl_sr") |>
    cache(x, cache_key)
  r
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
#' operated on in the group, the quartiles standing where at least 15
#' departments enter and the entering departments' median denominator
#' exceeds the denominator in which the pooled figure gives 1 event; the
#' quartiles' intervals are the order-statistic ones (§13.1.4 item 1), and
#' no lower limit of the operations quartiles prints below one operation.
#'
#' So that single departments' numbers stay protected, the procedure groups in
#' which only 1 or 2 departments operate go together into one row, `"joined"`,
#' last in the table, with the group of the fewest operations of the others until
#' the row holds at least 2 groups and the operations of at least 3 departments.
#' It counts a patient operated on in several of its groups once, and its
#' `quartile_departments_operations` is `NA`. Where only 1 or
#' 2 departments operate at all, the table has the overall row alone, every
#' column `NA`, which `calculate_reference_data()` records as withheld together
#' with the dataset's three surgical totals.
#'
#' @param ref The reference data set, either a `neoipcr_ref_ds` or a
#'  `neoipcr_ds` object. A `neoipcr_ds` is read as [get_surgery_rate_table()]
#'  reads it: imported with `include_patient`, `include_enrollment`,
#'  `include_event`, and `include_department` none `"no"`, and an import below
#'  the pseudonymized tier of any of these is refused at the entry with
#'  `neoipcr_unmet_import_options` naming the option.
#' @param use_cache Whether the builder may read the figures cached on `ref`.
#'   Either way it caches the figures it computes on `ref`, unlike
#'   [calculate_department_data()] and [calculate_reference_data()], which
#'   under `FALSE` compute on a cache private to the call. Ignored if `ref` is
#'   a `neoipcr_ref_ds` object.
#'
#' @inheritSection get_usage_density_rate_table The interval, its flags, and the quartiles
#' @returns A table with the rows, counts, and figures of
#'  [get_surgery_rate_table()], `pooled_share` and `pooled_operations`, each with
#'  its interval, its flags, and the departments' quartiles under its suffix, and
#'  last `joined_groups`, which names the groups of the row `"joined"` by their
#'  keys, comma-separated, and is `NA` in every other row. These groups have no row
#'  of their own.
#' @export
get_ref_surgery_rate_table <- function(ref, use_cache = TRUE) {
  check_neoipcr_ds_or_ref_ds(ref)

  if(is_neoipcr_ref_ds(ref))
    return(ref$surgery_rate_table)

  # The reference edition computed from a raw dataset reads the same cells as the
  # dataset edition, so it carries the same fit gate, naming this function; the
  # stored-slot path above returns a table already computed for the edition and
  # stays ungated.
  .assert_fit_for_calculation(ref, fn_name = "get_ref_surgery_rate_table")

  # Ahead of the cache, as the options check in check_ds_and_try_get_table()
  # is: an import below one of the tiers this calculation reads cannot answer
  # for the surgery data.
  assert_options_for(ref, required = list(
    include_patient    = c("pseudo", "full"),
    include_enrollment = c("pseudo", "full"),
    include_event      = c("pseudo", "full"),
    include_department = c("pseudo", "full")
  ), fn_name = "get_ref_surgery_rate_table")

  cache_key <- paste0("ref_surgery_rate_table.v",
                      .surgical_definitions_version())
  if(use_cache && !is.null(r <- get_cached(ref, cache_key)))
    return(r)

  # Behind the cache lookup, as the hierarchy refusal is in
  # get_surgery_rate_table(): it guards recomputation only.
  assert_hierarchy_pair(ref, fn_name = "get_ref_surgery_rate_table")

  rows <- .surgery_reference_rows(ref, use_cache = use_cache)
  row_levels <- .surgery_reference_levels(rows)
  r <- .surgery_rate_measures(ref, rows = rows, use_cache = use_cache)
  row_factor <- \(pro_cat) factor(pro_cat, levels = levels(r$pro_cat))

  patients_by_dept <- get_risk_population(
    ref, group_cols = "enrollment_department_key", use_cache = use_cache)
  counts_by_dept <- get_surgery_counts(
    ref, group_cols = "enrollment_department_key", use_cache = use_cache) |>
    dplyr::rename(department_key = "enrollment_department_key")
  counts_by_dept_group <- get_surgery_counts(
    ref,
    group_cols = c("enrollment_department_key", "pro_cat"),
    use_cache = use_cache, joined = rows$joined) |>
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
    row_levels, unique(dept_counts$department_key), dept_counts) |>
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
    dplyr::filter(!is.na(.data$department_key),
                  .data$denominator > 0, .data$denominator >= minimum)
  r <- r |>
    dplyr::left_join(
      .surgery_quartile_family(
        share_entering,
        r[c("pro_cat", "pooled_share")] |>
          dplyr::rename(pooled = "pooled_share") |>
          dplyr::mutate(pro_cat = as.character(.data$pro_cat)),
        fam = "share", multiplier = 100, minimum = 0) |>
        dplyr::mutate(pro_cat = row_factor(.data$pro_cat)),
      by = "pro_cat", na_matches = "na")

  # The operations' quartile departments: the departments with at least 5
  # patients operated on in the group; a department without a surgical
  # procedure enters none of them with its 0, which the minimum leaves out
  # by itself.
  operations_grid <- .surgery_department_grid(
    row_levels,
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
    dplyr::filter(!is.na(.data$department_key),
                  .data$denominator > 0, .data$denominator >= minimum)
  r <- r |>
    dplyr::left_join(
      .surgery_quartile_family(
        operations_entering,
        r[c("pro_cat", "pooled_operations")] |>
          dplyr::rename(pooled = "pooled_operations") |>
          dplyr::mutate(pro_cat = as.character(.data$pro_cat)),
        fam = "operations", multiplier = 1,
        minimum = .measure_minimum("operations_per_patient")) |>
        dplyr::mutate(pro_cat = row_factor(.data$pro_cat)),
       by = "pro_cat", na_matches = "na") |>
    dplyr::mutate(
      joined_groups = dplyr::if_else(
        .data$pro_cat == "joined", paste(rows$joined, collapse = ","),
        NA_character_),
      # Beside the joined row's operations, the number would describe the few
      # departments that the row stands to protect.
      quartile_departments_operations = dplyr::if_else(
        .data$pro_cat == "joined", NA_integer_,
        .data$quartile_departments_operations))
  # `calculate_reference_data()` records what is blank here as withheld. By row, so
  # that the columns keep their types.
  if (rows$withheld)
    r[seq_len(nrow(r)), setdiff(names(r), "pro_cat")] <- NA

  r |>
    add_class("neoipcr_tbl_sr_ref") |>
    cache(ref, cache_key)
}

# Assert the import tiers an SSI rate table reads, naming any it is below, then
# refuse a dataset whose cells cannot compute honestly. The cells read columns
# gated across four tiers. The surgery form's wound class, closure and codes
# reach the strata from the per-event-type payload, kept even under a
# pseudonymized import. The event tier, at either level, supplies the events
# table's own `event_type_key` and `occurredAt` (the SSIs and their dates); the
# events `patient_key` the cells carry and the design effect clusters on needs
# `include_patient` not `"no"`, and the events `enrollment_department_key` the
# cells key on needs `include_department` not `"no"`. The cancelled-stay
# exclusion reads the enrolment `status`, and the pseudonymized tier carries it
# as the full one does whenever the import keeps incomplete or cancelled
# enrolments, since `schema-enrollments.R` gates `status` on
# `include_enrollment != "no"` together with one of those kept; an import that
# kept incomplete enrolments thus
# reports each stay's status and drops a cancelled stay on return unless it
# asked to keep cancelled enrolments. `.assert_fit_for_calculation()` refuses a
# dataset that still keeps a cancelled stay, a deleted record, or a patient with
# no stay, naming `filter_for_calculation()` to drop them where its columns mark
# them; at the pseudonymized tier a kept deleted record carries no `deleted`
# column, so the check cannot tell it from a live one and names a re-import
# instead. A dataset an earlier build stored at this tier without the enrolment
# `status`, under options that kept incomplete enrolments, holds a cancelled stay
# whose status the check cannot read (a missing status reads completed,
# `import-dhis2.R`), so it is refused on that option shape alone; refuse an
# import below any tier here, naming it, rather than fail in the cells on a
# missing column.
.ssi_rate_option_check <- function(x, fn_name) {
  assert_options_for(x, required = list(
    include_patient    = c("pseudo", "full"),
    include_enrollment = c("pseudo", "full"),
    include_event      = c("pseudo", "full"),
    include_department = c("pseudo", "full")
  ), fn_name = fn_name)
  .assert_fit_for_calculation(x, fn_name = fn_name)
}


#' Get the table of surgical site infections per 100 surgical procedures
#'
#' The table of API design §13.10 for one dataset, unsuppressed: per
#' procedure group and infection-risk stratum and overall, the SSIs attributed
#' to the row's procedures over the row's surgical procedures, per 100, with
#' its gamma interval and the flags of API design §13.1.2. The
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
#' @param x A `neoipcr_ds` imported with `include_patient`,
#'  `include_enrollment`, `include_event`, and `include_department` each not
#'  `"no"`: the events table's own columns, the stay's department, the
#'  enrolment status the cancelled-stay exclusion reads, and the patient key
#'  the rows cluster on are what its cells read, and each arrives at the
#'  pseudonymized tier. An import set to keep incomplete enrolments reports
#'  each stay's status at the pseudonymized tier and drops a cancelled stay on
#'  return unless it asked to keep cancelled enrolments. A dataset that still
#'  keeps a cancelled stay, a deleted record, or a patient without a stay is
#'  refused, and the refusal names `filter_for_calculation()` to drop them where
#'  its columns mark them; an import that asked to keep deleted records below the
#'  full tier cannot tell a deleted record from a live one and is refused with a
#'  re-import named instead; so is one an earlier build stored at this tier
#'  without the enrolment status under options that kept incomplete enrolments,
#'  whose cancellation the check cannot read.
#' @param use_cache Whether the builder may read the figures cached on `x`.
#'   Either way it caches the figures it computes on `x`, unlike
#'   [calculate_department_data()] and [calculate_reference_data()], which
#'   under `FALSE` compute on a cache private to the call.
#'
#' @inheritSection get_usage_density_rate_table The interval, its flags, and the quartiles
#' @returns A tibble with the columns `row_kind`, `level`, `parent_group`,
#'  `row_id`, `n_procedures`, `n_ssi`, `n_present_at_surgery`, and `pooled`, the
#'  rate per 100 procedures, with its interval and flags.
#'  `row_kind`, `level`, and `parent_group` are the keys, the remainder keyed
#'  by its `parent_group`; `row_id` is the one-column identity built from
#'  them, the key the `table_contributors` slot carries for a row of this
#'  table (§13.1.6); the internal `key` joins the measures and is dropped on
#'  return.
#' @export
get_ssi_rate_table <- function(x, use_cache = TRUE) {
  check_neoipcr_ds(x)

  .ssi_rate_option_check(x, "get_ssi_rate_table")

  # The SSI rate definitions ride `.surgical_definitions_version()` (the SSI
  # table shares the surgical placement denominators) and their own version: a
  # change to the SSI rate definitions alone, which the surgical tag does not
  # carry, must retire the cached table so it never answers for a stamp that
  # `metadata$rate_definitions` reports under a newer version.
  cache_key <- paste0("ssi_rate_table.v", .surgical_definitions_version(),
                      ".", rate_definition_versions[["ssi_rate_table"]])
  if (use_cache && !is.null(r <- get_cached(x, cache_key)))
    return(r)

  assert_hierarchy_pair(x, fn_name = "get_ssi_rate_table")

  .ssi_rate_measures(x, use_cache = use_cache) |>
    add_class("neoipcr_tbl_ssi") |>
    cache(x, cache_key)
}

# The department edition of the surgical site infection rate table (§13.1.4
# item 4). Without a reference it is the single-dataset edition: the
# row's own design effect, falling back to 1. With a whole-range reference
# dataset, a row keeps its own effect where it rests on 8 or more degrees of
# freedom and otherwise takes the network's that the reference stored, and what
# it takes without a reference where the reference stores none — except where
# the reference holds the row's effect back, by its §13.10.4 control or for the
# row's departments (`.ref_effect_held_back()`): that row takes the effect of
# the pooled row its group went into or, outside any pool, of its nearest
# standing ancestor, and what it takes without a reference where none of these
# stands. `.ssi_ref_fallback()` resolves that per row against the reference's
# published table and its dataset's withheld index, on the public triple, since
# the published table drops the internal key. A reference dataset that predates
# the table is refused by `get_ref_ssi_rate_table()`, naming it and its
# recalculation.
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
  # another whose stored effect differs, nor for one that holds back the effect
  # of different rows — such a row's fallback comes from the table's
  # pooled and ancestor rows and the index, not from the row's own missing
  # effect. A table stored before pooled rows existed enters the key over its
  # absent `pooled_groups` as all `NA`: such a table holds no pool
  # (`.ref_pooled_groups()`).
  key_table <- reference_de[
    c("row_kind", "level", "parent_group", "design_effect")]
  key_table$pooled_groups <- .ref_pooled_groups(reference_de)
  key_table$held_back <- .ref_effect_held_back(reference_de)
  cache_key <- paste0("ssi_rate_table.dept.v", .surgical_definitions_version(),
                      ".", rate_definition_versions[["ssi_rate_table"]],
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
#' interval where fewer than 8 departments or 100 procedures contribute to the
#' row or none can be estimated (§13.1.4 item 2); such a row without an
#' interval is flagged (§13.1.2). It adds, after the dataset edition's
#' columns, the CR2 design effect of the row's SSIs clustering in the
#' network's patients (§13.1.4 item 4), which a department's own figure
#' takes — a row of few SSIs, of SSIs in few departments, or of SSIs mostly in
#' 1 and one the disclosure control below blanks hold none, the substitute
#' item 4 gives in its place resolving in the department edition — and
#' after them the overall row's quartiles of the departments' own overall rates
#' (§13.10.3): the departments that reach the five-procedure minimum enter,
#' the overall row shows its quartiles where at least 15 of them enter,
#' §13.1.1's display test over its pooled figure stands, and the row has the 100
#' procedures that its interval needs, and every other row carries none.
#' The disclosure control of §13.10.4 stands carried here: a cell below the
#' minimum is
#' suppressed — its row stands blanked, every measure `NA`, its coordinates
#' recorded in the calculated dataset's withheld index — and the groups below
#' the minimum gain one row of their own, `row_kind` `"pooled"`, standing
#' ahead of the earliest of them, holding the union of their counts and
#' naming them in the order of §13.9.2 in `pooled_groups`; its interval is
#' the pooled figure's over the departments contributing to those counts.
#' A suppressed overall row withholds every row beneath it, and where only 1 or 2
#' departments operate, it is the table's only row; a pool that would
#' hold every group with procedures forms no row, its members standing
#' withheld. A dataset counting procedures on stays that carry no department is
#' refused (`neoipcr_unmapped_departments`), since every cell is judged by
#' department. The dataset edition prints what it holds.
#'
#' @param ref A `neoipcr_ds` or `neoipcr_ref_ds`. A `neoipcr_ds` must be
#'  imported with `include_patient`, `include_enrollment`, `include_event`,
#'  and `include_department` each not `"no"`: the events table's own columns,
#'  the stay's department, the enrolment status the cancelled-stay exclusion
#'  reads, and the patient key the rows cluster on are what its cells read, and
#'  each arrives at the pseudonymized tier. An import set to keep incomplete
#'  enrolments reports each stay's status at the pseudonymized tier and drops a
#'  cancelled stay on return unless it asked to keep cancelled enrolments. As
#'  for the dataset edition, a `neoipcr_ds` that still keeps a cancelled stay, a
#'  deleted record, or a patient without a stay is refused, the refusal naming
#'  `filter_for_calculation()` to drop them where its columns mark them; an
#'  import that asked to keep deleted records below the full tier cannot tell one
#'  from a live record and is refused with a re-import named instead; so is one
#'  an earlier build stored at this tier without the enrolment status under
#'  options that kept incomplete enrolments.
#'  A classed `neoipcr_ref_ds` needs no tiers: it is answered from its stored
#'  slot, and one that stores no such table — a class or range edition, or a
#'  whole-range dataset built before this table — is refused
#'  (`neoipcr_table_not_in_dataset`) with the reason.
#' @param use_cache Whether the builder may read the figures cached on `ref`.
#'   Either way it caches the figures it computes on `ref`, unlike
#'   [calculate_department_data()] and [calculate_reference_data()], which
#'   under `FALSE` compute on a cache private to the call. Ignored if `ref` is
#'   a `neoipcr_ref_ds` object.
#'
#' @inheritSection get_usage_density_rate_table The interval, its flags, and the quartiles
#' @returns A tibble with the rows and counts of [get_ssi_rate_table()], the rate
#'  `pooled` with its interval and flags, then `design_effect`, the departments'
#'  quartiles of the overall rate, and last `pooled_groups`. The quartile
#'  columns stand in the overall row alone, `NA` in every other row
#'  (§13.10.3), and a suppressed overall row holds none of them (§13.10.4).
#'  `design_effect` is the CR2 design
#'  effect of the row's SSIs clustering in the network's patients — the effect a
#'  department's own figure takes, not the
#'  department-clustered effect the row's own pooled interval rests on
#'  (item 2) — at 1 decimal, rounded up, and `NA` where it cannot be estimated,
#'  where the row has fewer than 12 SSIs, where these lie in fewer than 5
#'  departments, and where 1 department has more than half of them, unless a
#'  reference dataset, or for an import this table alone, tells in another way
#'  that they lie in at least 5. Where this table's
#'  §13.10.4 blanking reaches a row, it stands `NA` with its other
#'  measures; the substitute item 4 gives in its place, as in that of any other
#'  row without one that has SSIs — the effect of a pooled row naming the row's own name or the
#'  group above it, else of the nearest standing ancestor — the department
#'  edition resolves from the standing rows of this table. `pooled_groups` names
#'  the pooled row's member groups, comma-separated in the order of §13.9.2, and
#'  is `NA` on every other row. A suppressed row (§13.10.4) is `NA` in every
#'  column but those that name it. The table carries the
#'  classes `neoipcr_tbl_ssi_ref` and `neoipcr_tbl_ssi`: a consumer that wants
#'  the reference edition selects `neoipcr_tbl_ssi_ref`, and every reader of
#'  the rate table's own class sees this edition too.
#' @export
get_ref_ssi_rate_table <- function(ref, use_cache = TRUE) {
  check_neoipcr_ds_or_ref_ds(ref)

  if (is_neoipcr_ref_ds(ref)) {
    # NEOIPC-PERMANENT(dataset-format): see .abort_reference_table_not_stored().
    # A reference dataset holds nothing the accessor could compute the table
    # from, so the same refusal as every other missing table, by class, the
    # reason told apart there.
    if (is.null(ref[["ssi_rate_table"]]))
      .abort_reference_table_not_stored(ref, "ssi_rate_table")
    return(ref[["ssi_rate_table"]])
  }

  # The reference edition computes through the same cells as the dataset
  # edition and reads the same four import tiers, so it carries the same guard,
  # naming this function: the tiers are its metadata's own, whether the caller
  # reaches the cells through this accessor or the dataset one. The stored-slot
  # path above needs no tiers and stays unaffected.
  .ssi_rate_option_check(ref, "get_ref_ssi_rate_table")

  assert_hierarchy_pair(ref, fn_name = "get_ref_ssi_rate_table")

  # Reuse across calls comes from the pair builder below: it caches the assembled
  # pair on `ref` and answers a later call from that entry, so this accessor
  # reads no cached table and stores no table of its own.
  .ref_ssi_rate_pair(ref, use_cache)$alone
}

# The reference edition's stored rate table together with the withheld index of
# the dataset that stores it (§13.10.4). The department edition needs both,
# since its fallback for a withheld row queries the index (§13.1.4 item 4);
# `calculate_department_data()` admits a classed reference alone, so only a
# classed dataset reaches here — the pair a raw import builds is read by
# `calculate_reference_data()` from `.ref_ssi_rate_pair()`, and the public
# accessor answers a raw import from the same builder.
.ref_ssi_rate_access <- function(ref) {
  # NEOIPC-PERMANENT(dataset-format): see .abort_reference_table_not_stored(). A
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
  # The effects stand as a reference stores them (§13.1.4 item 4), whichever
  # build wrote the table: at 1 decimal, rounded up, which leaves one stored so
  # unchanged, and none from fewer than 5 departments.
  table <- ref[["ssi_rate_table"]]
  few <- .ref_few_departments(table, ref[["table_contributors"]])
  table$few_departments <- few
  table$design_effect <- .stored_design_effect(table$design_effect)
  table$design_effect[few] <- NA_real_
  list(table = table, withheld = withheld)
}

# The reference SSI rate table together with the coordinates it withholds
# (§13.10.4): the table, and the suppressed cells'
# row coordinates read from the disclosure decision that blanked them. The
# pair is cached under its own key; `calculate_reference_data()` takes
# the withheld coordinates from here to record them in the dataset's index, and
# decides over the whole dataset which design effects the table keeps, while the
# public accessor hands out `alone`, the table with those that it keeps by what
# it tells itself (.settle_network_effects()). The accessor runs the
# import-tier and hierarchy guards above before it. The dataset pipeline's own
# guard admits a lower enrolment tier, but its risk-population read errors on
# the pseudonymized enrolments that tier imports, so no dataset below those
# four tiers reaches this builder from either caller.
.ref_ssi_rate_pair <- function(ref, use_cache) {
  # The ".pair" names the shape of the cached value: only this builder writes
  # under the key, so a table cached by any other shape can never answer here.
  cache_key <- paste0("ref_ssi_rate_table.pair.v",
                      .surgical_definitions_version(), ".",
                      rate_definition_versions[["ssi_rate_table"]])
  if (use_cache && !is.null(r <- get_cached(ref, cache_key)))
    return(r)
  tbl <- .ssi_rate_measures(ref, use_cache = use_cache, reference = TRUE) |>
    add_class("neoipcr_tbl_ssi") |>
    # Each add_class prepends: base class first, then the edition's, so the
    # reference table stands as neoipcr_tbl_ssi_ref to consumers that select the
    # edition and as neoipcr_tbl_ssi to every reader of the rate table, as the
    # patients-exposed reference edition does.
    add_class("neoipcr_tbl_ssi_ref")
  withheld <- attr(tbl, "ssi_withheld")
  attr(tbl, "ssi_withheld") <- NULL
  list(table = tbl, withheld = withheld,
       alone = .settle_network_effects(
         list(ssi_rate_table = tbl))$ssi_rate_table) |>
    cache(ref, cache_key)
}

#' Get the table with incidence density rates of the infections with time
#'  dependent risks
#'
#' @param x The data set which can be either a neoipcr_ds or a neoipcr_rep_ds
#'  object. In case of a neoipcr_rep_ds it has to be a neoipcr_ref_ds if
#'  include_quartiles is TRUE. A `neoipcr_ds` must be imported with
#'  `include_event` not `"no"`: the sepsis kinds read each finding's
#'  `pathogen_key`, which the pseudonymized tier carries.
#' @param use_cache Whether the builder may read the figures cached on `x`.
#'   Either way it caches the figures it computes on `x`, unlike
#'   [calculate_department_data()] and [calculate_reference_data()], which
#'   under `FALSE` compute on a cache private to the call. Ignored if `x` is a
#'   `neoipcr_rep_ds` object.
#' @inheritParams get_usage_density_rate_table
#'
#' @details
#' A run that computes rather than reading the table already on `x` reads
#' `birth_weight` and `total_gestation_days` from the patient table, and a dataset
#' whose patient table lacks either is refused with an error of class
#' `neoipcr_unmet_import_options`, naming this function and the `patient_columns`
#' attribute to re-import; a table already on `x` returns before that read.
#' @inheritSection get_usage_density_rate_table The interval, its flags, and the quartiles
#' @returns A table with a row for each infection type and kind (`inf`:
#'  `si`, `bsi`, the sepsis kinds `bsi_recognized`, `bsi_commensal`, and
#'  `bsi_clinical` that add up to it, `hap`, `nec`, and the NEC kinds
#'  `nec_surgical` and `nec_medical` that add up to it): `n`, the infections
#'  counted; `n_agent_unclassified`, on the `bsi` row alone, the positive
#'  cultures whose infectious agent the infectious-agent list cannot classify,
#'  `NA` on the other rows; and `pooled`, their density per 1000 patient-days,
#'  with the gamma interval, a kind's over the same patient-days as its type's.
#'  A department enters every type's quartiles with at least 50 of its
#'  patient-days, at 0 where it holds none of the type's infections.
#' @export
get_incidence_density_rate_table <- function(
    x, use_cache = TRUE, include_quartiles = TRUE) {
  cache_key <- "incidence_density_rate_table"
  if(!is.null(r <- x |> check_ds_and_try_get_table(
    cache_key, use_cache, include_quartiles,
    fn_name = "get_incidence_density_rate_table")))
    return(r)

  .assert_reference_import_columns(
    x, fn_name = "get_incidence_density_rate_table")
  thr <- .dataset_threshold(x)
  x <- .without_unmeasurable_stays(x)

  # The pooled rates and the departments' quartiles over patient-days: every
  # department with the minimum of them enters every type's quartiles, at 0
  # where it holds none of the type's infections. The rows are every type and
  # kind, so the table is built from the clusters' counts alone: their sums
  # give the pooled rate and its interval, the ungrouped rates add nothing
  # here. The clusters are the departments of a reference table and the
  # patients of a department's own one, as in the usage table; the shared
  # function names its cluster column `department_key` either way.
  reference <- include_quartiles
  cluster_col <- if (reference) "enrollment_department_key" else "patient_key"
  density <- get_incidence_density_rates(
    x, group_cols = cluster_col, use_cache = use_cache)
  counts <- density |>
    dplyr::filter(!is.na(.data$inf)) |>
    dplyr::mutate(
      inf = .data$inf,
      department_key = .data[[cluster_col]],
      n = .data$n,
      total = .data$patient_days,
      .keep = "none")

  # The positive cultures the infectious-agent list cannot classify, summed
  # over the clusters like the infections' `n`, ride on the bsi row alone
  # and leave the other rows NA.
  n_unc <- sum(density$unclassified[density$inf == "bsi"])

  r <- .infectious_agent_rate_columns(
    counts,
    keys = tibble::tibble(inf = incidence_density_types),
    by = "inf",
    basis = "count",
    scale = 1000,
    interval = "poisson",
    denominator = "days",
    include_quartiles = include_quartiles,
    threshold = thr,
    network = .table_network(x, cache_key)) |>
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
#' @inheritParams get_usage_density_rate_table
#'
#' @details
#' A run that computes rather than reading the table already on `x` reads
#' `birth_weight` and `total_gestation_days` from the patient table, and a dataset
#' whose patient table lacks either is refused with an error of class
#' `neoipcr_unmet_import_options`, naming this function and the `patient_columns`
#' attribute to re-import; a table already on `x` returns before that read.
#' @inheritSection get_usage_density_rate_table The interval, its flags, and the quartiles
#' @returns A table with a row for each device (`dev`): `n`, the
#'  device-associated infections counted, and `pooled`, their density per 1000
#'  device-days, with the gamma interval, both over the stays whose form states
#'  the device's days. A department enters a device's quartiles with at least 50
#'  of its own days of that device, at 0 where it held none of the device's
#'  infections.
#' @export
get_dev_ass_incidence_density_rate_table <- function(
    x, use_cache = TRUE, include_quartiles = TRUE) {
  cache_key <- "dev_ass_incidence_density_rate_table"
  if(!is.null(r <- x |> check_ds_and_try_get_table(
    cache_key, use_cache, include_quartiles,
    fn_name = "get_dev_ass_incidence_density_rate_table")))
    return(r)

  .assert_reference_import_columns(
    x, fn_name = "get_dev_ass_incidence_density_rate_table")
  thr <- .dataset_threshold(x)
  x <- .without_unmeasurable_stays(x)
  # The clusters of every row's figure, as in the usage table: departments
  # for a reference table, whose figures are pooled even from a single
  # department, and patients for a department's own one. A device row
  # counts events over device-days, so each cluster stands with its days of
  # that device, and a department enters a device's quartiles with the minimum
  # of that device's own days.
  cluster_col <- if (include_quartiles) "enrollment_department_key"
                 else "patient_key"
  counts <- x |>
    get_dev_ass_incidence_density_rates(
      group_cols = cluster_col, use_cache = use_cache) |>
    dplyr::mutate(
      dev = .data$dev,
      department_key = .data[[cluster_col]],
      n = .data$n,
      total = .data$days,
      .keep = "none")

  # Every device prints its row, one the dataset holds no day of included.
  devices <- c("cvc", "pvc", "vs", "inv", "niv")
  r <- .infectious_agent_rate_columns(
    counts,
    keys = tibble::tibble(dev = devices),
    by = "dev",
    basis = "count",
    scale = 1000,
    interval = "poisson",
    denominator = "days",
    include_quartiles = include_quartiles,
    threshold = thr,
    network = .table_network(x, cache_key)) |>
    dplyr::select(-"total") |>
    dplyr::mutate(dev = factor(.data$dev, levels = devices)) |>
    add_class("neoipcr_tbl_daidr")
  if (include_quartiles)
    r <- add_class(r, "neoipcr_tbl_daidr_ref")

  cache(r, x, cache_key)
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
#' @param x A `neoipcr_ds` object imported with `include_patient`,
#'  `include_enrollment`, `include_event`, and `include_department` each not
#'  `"no"`: the admission date, the event date and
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
    include_enrollment = c("pseudo", "full"),
    include_event      = c("pseudo", "full"),
    include_department = c("pseudo", "full")
  ), fn_name = "get_cumulative_incidence_table")
  assert_hierarchy_pair(x, fn_name = "get_cumulative_incidence_table")
  .assert_fit_for_calculation(x, fn_name = "get_cumulative_incidence_table")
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
#' A share shows its quartiles where at least 15 departments enter and their
#' median denominator exceeds the number of infections in which the pooled
#' share gives 1 infection; the order statistics of their intervals take the
#' same departments.
#'
#' @param x The data set which can be either a neoipcr_ds or a neoipcr_rep_ds
#'  object. In case of a neoipcr_rep_ds it has to be a neoipcr_ref_ds if
#'  include_quartiles is TRUE.
#' @param use_cache Whether the builder may read the figures cached on `x`.
#'   Either way it caches the figures it computes on `x`, unlike
#'   [calculate_department_data()] and [calculate_reference_data()], which
#'   under `FALSE` compute on a cache private to the call. Ignored if `x` is a
#'   `neoipcr_rep_ds` object.
#' @inheritParams get_usage_density_rate_table
#'
#' @inheritSection get_usage_density_rate_table The interval, its flags, and the quartiles
#' @returns A table with a row for each of `"bsi"`, `"hap"`, and `"ssi"`
#'  (`inf`), in that order, and two figures in percent with Clopper-Pearson's
#'  interval:
#'
#'  * the positive share, `pooled`: `n`, the positive infections, of `tested`,
#'    the tested ones, every episode for `"bsi"`; `NA` without a tested one;
#'  * the tested share, `tested_pooled`: the tested infections of `total`, every
#'    infection of the type, with its interval, flags, and quartiles under the
#'    prefix `tested_`. The share and all its columns but `total` are `NA` for
#'    `"bsi"`, whose `total` counts every episode.
#' @export
get_infectious_agent_detection_rate_per_inf_type_table <- function(
    x, use_cache = TRUE, include_quartiles = TRUE) {
  cache_key <- "infectious_agent_detection_rate_per_inf_type_table"
  if(!is.null(r <- x |> check_ds_and_try_get_table(
    cache_key, use_cache, include_quartiles,
    fn_name = "get_infectious_agent_detection_rate_per_inf_type_table")))
    return(r)

  thr <- .dataset_threshold(x)
  types <- testing_infection_types
  # The clusters of every figure: the departments of a reference table, the
  # patients of a department's own one, as in the usage table.
  counts <- get_infectious_agent_detection_rates_per_inf_type(
    x, use_cache = use_cache,
    cluster_col = if (include_quartiles) "enrollment_department_key"
                  else "patient_key")
  network <- .table_network(x, cache_key)
  # The SSI row alone needs a minimum for its interval.
  of_ssi <- .ssi_figure_minimum(x, include_quartiles, use_cache = use_cache)
  minimum <- \(key, suffix) if (identical(key$event_type_key, "ssi")) of_ssi else
    list(departments = 0, denominator = 0)
  # The measures of the share of the infections of `share_types` counted in
  # the column `events` among those counted in `denominator`, whose columns
  # take the prefix `prefix` in the table.
  share <- function(share_types, events, denominator, prefix = "")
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
      basis = "denominator",
      scale = 100,
      interval = "wilson",
      denominator = "count",
      include_quartiles = include_quartiles,
      threshold = thr,
      network = \(key, suffix) network(
        list(inf = key$event_type_key), prefix = prefix),
      minimum = minimum)

  # Primary sepsis/BSI has no tested share, its form not recording whether a
  # blood culture was taken.
  figure_columns <- names(.wired_figure_row(
    if (include_quartiles) "reference" else "own",
    n_contrib = 0L, no_interval = TRUE, below_minimum = FALSE))
  tested <- share(setdiff(types, "bsi"), "tested", "total", "tested_") |>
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
    dplyr::select(
      "inf", "n", "tested",
      tidyselect::all_of(figure_columns),
      tidyselect::any_of(department_quartile_cols),
      "total",
      tidyselect::all_of(paste0("tested_", figure_columns)),
      tidyselect::any_of(paste0("tested_", department_quartile_cols)),
      tidyselect::matches("^(tested_)?design_effect")) |>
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
#' descending. Where a withheld mark has blanked figures, the rows stand again by
#' the shares they print: a row whose share no longer prints takes the place a
#' label-ordered row without a share holds, and its children with it, so the
#' order states no more than the printed figures.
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
#' A reference's table (`include_quartiles = TRUE`) has a row only where at least
#' 3 departments found an infectious agent of it, since a rare one can point to a
#' single department (API design §13.8.2). The infections of a row left out count
#' in the rows above it, and beneath each node with rows left out, and at the top
#' level, a last row, "Further infectious agents, not shown", stands for them: its
#' `n` is the infections with one of these infectious agents, and it has no other
#' figure.
#'
#' Over the reporting groups, each row has beside the column of all infection
#' types the same measures
#' among the confirmed infections of each type, without quartiles. A
#' department enters a row's quartiles where at least 5 confirmed infections
#' are in its denominator of the row, at 0 where none of them is the row's; a
#' row shows its quartiles where at least 15 departments enter and their median
#' denominator exceeds the number of infections in which the pooled rate gives
#' 1 event; the order statistics of their intervals take the same departments.
#'
#' @param x The data set which can be either a neoipcr_ds or a neoipcr_rep_ds
#'  object. In case of a neoipcr_rep_ds it has to be a neoipcr_ref_ds if
#'  include_quartiles is TRUE.
#' @param use_cache Whether the builder may read the figures cached on `x`.
#'   Either way it caches the figures it computes on `x`, unlike
#'   [calculate_department_data()] and [calculate_reference_data()], which
#'   under `FALSE` compute on a cache private to the call. Ignored if `x` is a
#'   `neoipcr_rep_ds` object.
#' @inheritParams get_usage_density_rate_table
#' @param rows The rows of the table: `"groups"`, the default, over the
#'  reporting groups, or `"ontology"`, over the full ontology. A calculated
#'  dataset carries both.
#'
#' @inheritSection get_usage_density_rate_table The interval, its flags, and the quartiles
#' @returns A table with one row per row described above: `level`, 0 for the
#'  Total, 1 for a summary row and a top-level node, and one more for each
#'  level below; `rank`, the node's concept type, `NA` for the Total, a summary
#'  row, a reporting group, a residual row, and a row that stands for the
#'  infectious agents not shown; `node_id`, the row's key, `NA`
#'  for the Total, which stays the same for a node across releases of the list
#'  that keep it; `parent_id`, the `node_id` of the row's parent, `NA` for a
#'  top-level row; `group`, the row's label; `n`, the infectious agents (the
#'  Total) or the infections (every other row) counted; `total`, the
#'  denominator; `pooled`, the rate per 100, `NA` without a denominator, with
#'  its interval, the gamma interval for the Total and Clopper-Pearson's for the
#'  others, the Total's limits lying between 100 and the infectious agents that
#'  100 forms can name in their slots, as the import's metadata give these (API
#'  design §13.1.4); `n_total_only`, on the Total only; and, over the reporting
#'  groups, for each infection type
#'  (`bsi`, `hap`, `nec`, and `ssi`), the same measures under a `_<type>` suffix
#'  - `n_<type>`, `total_<type>`, `pooled_<type>`, `ci_lower_<type>`, and the
#'  rest - without quartiles.
#' @export
get_infectious_agent_detection_rate_per_agent_table <- function(
    x, use_cache = TRUE, include_quartiles = TRUE,
    rows = c("groups", "ontology")) {
  rows <- rlang::arg_match(rows)
  thr <- .dataset_threshold(x)
  cache_key <- infectious_agent_detection_table_names[[rows]]
  if(!is.null(r <- x |> check_ds_and_try_get_table(
    cache_key, use_cache, include_quartiles,
    fn_name = "get_infectious_agent_detection_rate_per_agent_table")))
    return(r)

  # The clusters of every figure: the departments of a reference table, the
  # patients of a department's own one, as in the usage table.
  d <- get_infectious_agent_detection_rates(
    x, rows = rows, use_cache = use_cache,
    cluster_col = if (include_quartiles) "enrollment_department_key"
                  else "patient_key",
    reference = include_quartiles)
  # The table over the full ontology has no columns by infection type.
  types <- if (rows == "groups") infectious_agent_infection_types
  network <- .table_network(x, cache_key)
  # The SSI columns alone need a minimum for their intervals.
  of_ssi <- .ssi_figure_minimum(x, include_quartiles, use_cache = use_cache)
  minimum <- \(key, suffix) if (suffix == "_ssi") of_ssi

  total <- .infectious_agent_rate_columns(
    dplyr::mutate(d$total, .row = "total"),
    keys = tibble::tibble(.row = "total"),
    by = ".row",
    basis = "count",
    scale = 100,
    interval = "poisson",
    denominator = "count",
    include_quartiles = include_quartiles,
    types = types,
    threshold = thr,
    network = \(key, suffix) network(list(node_id = NA), suffix = suffix),
    minimum = minimum)
  # No lower limit of the Total is printed below the measure's minimum of 100 per
  # 100 infections (§13.1.4): at least one infectious agent stands behind every
  # confirmed infection, so the agents-per-infection figure's interval cannot fall
  # below 100. Node rows are shares over the infections and keep their lower
  # limits, so only this Total row's own and per-type lower limits are floored.
  agent_minimum <- .measure_minimum("agents_per_infection")
  for (col in grep("^ci_lower(_|$)", names(total), value = TRUE))
    total[[col]] <- .cut_ci_lower(total[[col]], agent_minimum)
  # Nor is its upper limit printed above the infectious agents that a form of the
  # type can name, one per slot, and, over all types, the form with the most of
  # them; where the slots of one type are unknown, so is the most over all types.
  # No limit is cut below its figure, whatever slots the metadata name.
  slots <- .infectious_agent_slot_counts(x)
  suffixes <- c("", paste0("_", types, recycle0 = TRUE))
  most <- 100 * c(max(slots), slots[types])
  for (i in seq_along(suffixes)) {
    col <- paste0("ci_upper", suffixes[[i]])
    figure <- total[[paste0("pooled", suffixes[[i]])]]
    total[[col]] <- .cut_ci_upper(total[[col]],
                                  max(most[[i]], figure, na.rm = TRUE))
  }
  node_rows <- .infectious_agent_rate_columns(
    d$rows,
    keys = d$layout[!d$layout$node_id %in% d$not_shown$node_id, "node_id"],
    by = "node_id",
    basis = "denominator",
    scale = 100,
    interval = "wilson",
    denominator = "count",
    include_quartiles = include_quartiles,
    types = types,
    threshold = thr,
    network = network,
    minimum = minimum) |>
    # A row that stands for others has its number alone.
    dplyr::bind_rows(d$not_shown)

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
    dplyr::relocate("n_total_only", .after = tidyselect::last_col()) |>
    dplyr::relocate(tidyselect::ends_with(paste0("_", types, recycle0 = TRUE)),
                    .after = "n_total_only") |>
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
#' at or beneath it. A reference's block (`include_quartiles = TRUE`) has only
#' those of these rows of which at least 3 departments found an infectious agent
#' to which the list applies the category (API design §13.8.2), and says in
#' `resistant_in_few_departments` of a row, or a Total, whose resistance only 1 or
#' 2 departments found that it is so: the row then has no count, density, or
#' quartiles. An infection
#' counts once in each row, so a parent's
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
#' quartiles where at least 15 departments enter and their median patient-days
#' exceed the patient-days in which the pooled density gives 1 infection; the
#' order statistics of their intervals take the same departments.
#'
#' @param x The data set which can be either a neoipcr_ds or a neoipcr_rep_ds
#'  object. In case of a neoipcr_rep_ds it has to be a neoipcr_ref_ds if
#'  include_quartiles is TRUE.
#' @param use_cache Whether the builder may read the figures cached on `x`.
#'   Either way it caches the figures it computes on `x`, unlike
#'   [calculate_department_data()] and [calculate_reference_data()], which
#'   under `FALSE` compute on a cache private to the call. Ignored if `x` is a
#'   `neoipcr_rep_ds` object.
#' @inheritParams get_usage_density_rate_table
#' @param rows The rows of the table: `"groups"`, the default, over the
#'  reporting groups, or `"ontology"`, over the full ontology. A calculated
#'  dataset carries both.
#'
#' @inheritSection get_usage_density_rate_table The interval, its flags, and the quartiles
#' @returns A table with the blocks described above, in the order of `abr`,
#'  the resistance category, a factor with the levels `"3gcr"`, `"car"`,
#'  `"cor"`, `"mrsa"`, and `"vre"`; then `level`, 0 for a Total, 1 for a
#'  summary row and a top-level node, and one more for each level below;
#'  `rank`, the node's concept type, `NA` for a Total, a summary row, a
#'  reporting group, and a residual row; `node_id`, the row's key, `NA` for a
#'  Total; `parent_id`, the `node_id` of the row's parent, `NA` for a
#'  top-level row; `group`, the row's label; `n`, the infections counted;
#'  `total`, the patient-days; `pooled`, the density per 1000 patient-days, `NA`
#'  without patient-days, with the gamma interval; and `n_total_only`, on a
#'  Total only.
#'
#' @details
#' A run that computes rather than reading the table already on `x` reads
#' `birth_weight` and `total_gestation_days` from the patient table, and a dataset
#' whose patient table lacks either is refused with an error of class
#' `neoipcr_unmet_import_options`, naming this function and the `patient_columns`
#' attribute to re-import; a table already on `x` returns before that read.
#' @export
get_abr_infection_rate_table <- function(
    x, use_cache = TRUE, include_quartiles = TRUE,
    rows = c("groups", "ontology")) {
  rows <- rlang::arg_match(rows)
  cache_key <- abr_infection_rate_table_names[[rows]]
  if(!is.null(r <- x |> check_ds_and_try_get_table(
    cache_key, use_cache, include_quartiles,
    fn_name = "get_abr_infection_rate_table")))
    return(r)

  .assert_reference_import_columns(x, fn_name = "get_abr_infection_rate_table")
  thr <- .dataset_threshold(x)
  # The rows a reference shows, and those of a rare resistance, are those of all
  # its detections, whether or not their stays' patient-days are known.
  of_reference <- if (include_quartiles)
    .reference_agent_rows(x, rows, use_cache = use_cache)
  blocks <- of_reference$blocks
  # A stay whose form records no patient-days leaves this table's figure and
  # the count printed beside it, with its detections: the figure divides
  # patient-days and the stay's days are unknown (§13.1.4 item 5). Every leg
  # of the table - the counts, the days, the tested counts, and the leave-out's
  # counts - reads the narrowed copy, so a patient measured in another
  # department keeps those measured days in the figure through the kept stay
  # and no leg divides days the table has left. The department of such a stay
  # keeps the recorded days of its other stays, so a mixed department's leg of
  # the row stands known, while one whose stays recorded none keeps its total
  # missing (§13.2). The stay's detections stand in every table that divides
  # no days, the per-agent detection rate among them, which reads the dataset
  # as it stands. The narrowing's copy is held apart from the data set for a
  # moment, so the clusters the drop leaves without a recorded form can be
  # found in the data set as it stands and bound back into the day legs below.
  x_narrowed <- .without_unmeasurable_stays(x)
  day_pairs <- .unmeasurable_day_pairs(x, x_narrowed)
  x <- x_narrowed
  # The clusters every figure divides, patients for a department's own row and
  # departments for a reference's, as in the usage table. A reference's counts
  # and days both stand at the department, so one department-grain rate run
  # serves it. A department's own table divides patients, but the leave-out
  # stands at the department: a left-out department's days leave the figure, and
  # so must any resistant detection it holds - a detection a patient who spans
  # the left-out and a testing department would otherwise carry onto the figure
  # through their kept stay. Its counts therefore stand at the stay, an
  # enrollment, mapped to the patient and department of that stay.
  if (include_quartiles) {
    d <- get_infectious_agent_resistance_rates(
      x, rows = rows, use_cache = use_cache,
      cluster_col = "enrollment_department_key", blocks = blocks)
  } else {
    d_stay <- get_infectious_agent_resistance_rates(
      x, rows = rows, use_cache = use_cache,
      cluster_col = "enrollment_key")
    # Each enrollment is one patient's stay in one department, so two stays of
    # one patient in one department collapse to one (patient, department) pair
    # here - as `stay_days` groups them below.
    enr <- .enrollment_hierarchy_cols(x$enrollments) |>
      dplyr::mutate(
        enrollment_key = .data$enrollment_key,
        patient_key = .data$patient_key,
        department_key = .data$enrollment_department_key,
        .keep = "none")
    stay_total <- d_stay$total |>
      dplyr::rename(enrollment_key = "department_key") |>
      dplyr::inner_join(enr, by = "enrollment_key") |>
      dplyr::summarise(
        resistant = sum(.data$resistant),
        .by = c("abr", "patient_key", "department_key"))
    stay_rows <- d_stay$rows |>
      dplyr::rename(enrollment_key = "department_key") |>
      dplyr::inner_join(enr, by = "enrollment_key") |>
      dplyr::summarise(
        resistant = sum(.data$resistant),
        .by = c("abr", "node_id", "patient_key", "department_key"))
  }
  # The denominator's legs. A reference divides departments, so its days stand
  # at the department. A department's own table divides patients, whose days
  # lie in the department of the stay that earned them, so it divides
  # `stay_days`: the leave-out then removes a department's days from the
  # figure, never a patient's whole record, and a patient stays one cluster.
  patient_days <- if (include_quartiles) {
    days <- get_risk_time(
      x, group_cols = "enrollment_department_key", use_cache = use_cache) |>
      dplyr::select("department_key" = "enrollment_department_key",
                    "patient_days")
    if (is.null(day_pairs))
      days
    else
      days |>
      dplyr::bind_rows(
        day_pairs$blank |>
          dplyr::filter(
            !.data$department_key %in% day_pairs$kept_departments) |>
          dplyr::distinct(.data$department_key) |>
          dplyr::mutate(patient_days = NA_integer_))
  }
  stay_days <- if (!include_quartiles) {
    days <- get_risk_time(
      x, group_cols = c("patient_key", "enrollment_department_key"),
      use_cache = use_cache) |>
      dplyr::mutate(
        patient_key = .data$patient_key,
        department_key = .data$enrollment_department_key,
        patient_days = .data$patient_days,
        .keep = "none")
    if (is.null(day_pairs))
      days
    else
      days |>
      dplyr::bind_rows(
        day_pairs$blank |>
          dplyr::filter(
            !.data$patient_key %in% day_pairs$kept_patients) |>
          dplyr::mutate(patient_days = NA_integer_))
  }
  # The leave-out of a row stands at the department that tested none of its
  # detections, never the patient: a department that tested any detection the
  # list applies to the row keeps all its patients' days there, and one that
  # tested none leaves the row with all of them. A patient whose own detection
  # went untested but who stays in a department that tested the row elsewhere
  # therefore keeps that stay's days, and the row keeps its patient clusters as
  # the design effect's basis. So the tested count is taken at the department.
  untested <- .routine_untested(get_resistance_test_counts(
    x, use_cache = use_cache, cluster_col = "enrollment_department_key"))
  d_leave <- get_infectious_agent_resistance_rates(
    x, rows = rows, use_cache = use_cache,
    cluster_col = "enrollment_department_key", blocks = blocks)

  # Each row's denominator and its infections `n`, per cluster: the days of the
  # departments that tested the row, 0 where a cluster holds none. A joined
  # department whose stays recorded no days keeps its total missing, which says
  # unknown days, not none (§13.2).
  over_patient_days <- function(counts, keys, left_out_depts) {
    if (include_quartiles)
      # A reference divides departments and drops a department the row leaves
      # out whole, at this function's caller through its `outside` leg.
      keys |>
      dplyr::cross_join(patient_days |> dplyr::mutate(.has_days = TRUE)) |>
      dplyr::full_join(counts, by = c(names(keys), "department_key")) |>
      dplyr::mutate(
        n = dplyr::coalesce(.data$n, 0L),
        # A department standing in the counts but not in the risk time has no
        # form and counts over 0 patient-days, as in the incidence grid; one
        # whose stays recorded no days keeps its total missing (§13.2).
        total = dplyr::if_else(
          is.na(.data$.has_days), 0L, .data$patient_days),
        .has_days = NULL) |>
      dplyr::select(!"patient_days")
    else
      # A department's own table divides patients, but a left-out department
      # leaves the figure with its days *and* any resistant detection it holds: the
      # list need not apply the category to that detection for it to count, so it
      # cannot be assumed absent from a department the leave-out removes. Count
      # and days therefore both stand at the stay's department, and one anti-join
      # drops a left-out department's share of both before the (patient,
      # department) pair folds to the patient, who stays the cluster. A patient
      # with no kept day then drops out on the figure's own positive denominator
      # rule, standing neither as a cluster nor as a contribution.
      keys |>
      dplyr::cross_join(stay_days) |>
      dplyr::left_join(
        counts,
        by = c(names(keys), "patient_key", "department_key"),
        relationship = "one-to-one") |>
      dplyr::mutate(n = dplyr::coalesce(.data$n, 0L)) |>
      dplyr::anti_join(left_out_depts,
                       by = c(names(keys), "department_key")) |>
      dplyr::summarise(
        n = sum(.data$n),
        total = sum(.data$patient_days),
        .by = tidyselect::all_of(c(names(keys), "patient_key"))) |>
      dplyr::rename(department_key = "patient_key") |>
      dplyr::select(tidyselect::all_of(names(keys)),
                    "department_key", "n", "total")
  }

  network <- .table_network(x, cache_key)
  block <- function(category) {
    left_out_departments <- untested$department_key[untested$abr == category]
    total_key <- tibble::tibble(.row = "total")
    # A reference drops a left-out department whole through this leg; a
    # department's own table folds the leave-out into `over_patient_days`'s
    # anti-join, where it removes the department's days and detections alike, and
    # so needs none of it here.
    outside <- if (include_quartiles)
      tibble::tibble(.row = "total", department_key = left_out_departments)
    # A reference's counts stand at the department, its `n_total_only` among
    # them. A department's own counts stand at the stay's department, folded to
    # the patient in `over_patient_days`, while its `n_total_only` stays at the
    # department - the figure the reference reads, over the departments the
    # category keeps.
    if (include_quartiles) {
      totals <- d$total[d$total$abr == category, ]
      total_counts <- tibble::tibble(
        .row = "total",
        department_key = totals$department_key,
        n = totals$resistant)
      n_total_only <- sum(
        totals$n_total_only[
          !totals$department_key %in% left_out_departments])
      counts <- d$rows[d$rows$abr == category, ]
      node_counts <- tibble::tibble(
        node_id = counts$node_id,
        department_key = counts$department_key,
        n = counts$resistant)
    } else {
      stay_t <- stay_total[stay_total$abr == category, ]
      total_counts <- tibble::tibble(
        .row = "total",
        patient_key = stay_t$patient_key,
        department_key = stay_t$department_key,
        n = stay_t$resistant)
      d_leave_total <- d_leave$total[d_leave$total$abr == category, ]
      n_total_only <- sum(
        d_leave_total$n_total_only[
          !d_leave_total$department_key %in% left_out_departments])
      stay_r <- stay_rows[stay_rows$abr == category, ]
      node_counts <- tibble::tibble(
        node_id = stay_r$node_id,
        patient_key = stay_r$patient_key,
        department_key = stay_r$department_key,
        n = stay_r$resistant)
    }
    total <- .infectious_agent_rate_columns(
      over_patient_days(
        total_counts,
        total_key,
        tibble::tibble(.row = "total", department_key = left_out_departments)),
      keys = total_key,
      by = ".row",
      basis = "count",
      scale = 1000,
      interval = "poisson",
      denominator = "days",
      include_quartiles = include_quartiles,
      outside = outside,
      threshold = thr,
      network = \(key, suffix) network(list(abr = category, node_id = NA)))

    # A row tests a department's detections of its own infectious agents to
    # which the list applies the category, its Tested share's. Its leave-out is
    # the departments that tested none of them, taken at the department.
    keys <- tibble::tibble(node_id = unique(node_counts$node_id))
    node_outside <- d_leave$rows |>
      dplyr::filter(.data$abr == category, .data$untested) |>
      dplyr::select("node_id", "department_key")
    node_rows <- .infectious_agent_rate_columns(
      over_patient_days(node_counts, keys, node_outside),
      keys = keys,
      by = "node_id",
      basis = "count",
      scale = 1000,
      interval = "poisson",
      denominator = "days",
      include_quartiles = include_quartiles,
      outside = if (include_quartiles) node_outside else NULL,
      threshold = thr,
      network = \(key, suffix) network(
        list(abr = category, node_id = key$node_id)))
    if (include_quartiles) {
      few <- of_reference$few_resistant[[category]]
      total <- .blank_few_resistant(total, "Total" %in% few, keep = "total")
      node_rows <- .blank_few_resistant(
        node_rows, node_rows$node_id %in% few, keep = "total")
      if ("Total" %in% few)
        n_total_only <- NA_integer_
    }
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
        dplyr::mutate(n_total_only = n_total_only),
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
#' depends only on the infectious agents at or beneath it. A reference's block
#' (`include_quartiles = TRUE`) has only those of these rows of which at least 3
#' departments found an infectious agent to which the list applies the category
#' (API design §13.8.2), and says in `resistant_in_few_departments` of a row whose
#' resistance only 1 or 2 departments found that it is so: the row then has no
#' count of it, rate, or quartiles. A row's rate is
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
#' shows its quartiles where at least 15 departments enter and their median
#' denominator exceeds the number of infections in which the pooled rate
#' gives 1 resistant one; the order statistics of their intervals take the same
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
#' @inheritParams get_usage_density_rate_table
#' @param rows The rows of the table: `"groups"`, the default, over the
#'  reporting groups, or `"ontology"`, over the full ontology. A calculated
#'  dataset carries both.
#'
#' @inheritSection get_usage_density_rate_table The interval, its flags, and the quartiles
#' @returns A table with the blocks described above, in the order of `abr`,
#'  the resistance category, a factor with the levels `"3gcr"`, `"car"`,
#'  `"cor"`, `"mrsa"`, and `"vre"`; then `level`, 1 for a summary row and a
#'  top-level node, and one more for each level below; `rank`, the node's
#'  concept type, `NA` for a summary row, a reporting group, and a residual
#'  row; `node_id`, the row's key; `parent_id`, the `node_id` of the row's
#'  parent, `NA` for a top-level row; `group`, the row's label; `n`, the
#'  infections with a resistant infectious agent; `total`, those with a
#'  result; `pooled`, the rate in percent, `NA` without a result; and the Tested
#'  share: `tested_n`, the infections with a result for an infectious agent the
#'  category applies to, `tested_total`, those with such an infectious agent,
#'  and `tested_pooled`, the share in percent, with its interval and flags under
#'  the prefix `tested_` and without quartiles. Both figures take
#'  Clopper-Pearson's interval.
#' @export
get_infectious_agent_resistance_rate_table <- function(
    x, use_cache = TRUE, include_quartiles = TRUE,
    rows = c("groups", "ontology")) {
  rows <- rlang::arg_match(rows)
  thr <- .dataset_threshold(x)
  cache_key <- infectious_agent_resistance_rate_table_names[[rows]]
  if(!is.null(r <- x |> check_ds_and_try_get_table(
    cache_key, use_cache, include_quartiles,
    fn_name = "get_infectious_agent_resistance_rate_table")))
    return(r)

  # The clusters of every figure: the departments of a reference table, the
  # patients of a department's own one, as in the usage table.
  of_reference <- if (include_quartiles)
    .reference_agent_rows(x, rows, use_cache = use_cache)
  d <- get_infectious_agent_resistance_rates(
    x, rows = rows, use_cache = use_cache,
    cluster_col = if (include_quartiles) "enrollment_department_key"
                  else "patient_key",
    blocks = of_reference$blocks)

  network <- .table_network(x, cache_key)
  block <- function(category) {
    row_network <- function(prefix) \(key, suffix) network(
      list(abr = category, node_id = key$node_id), prefix = prefix)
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
      basis = "denominator",
      scale = 100,
      interval = "wilson",
      denominator = "count",
      include_quartiles = include_quartiles,
      threshold = thr,
      network = row_network(""))
    tested <- .infectious_agent_rate_columns(
      tibble::tibble(
        node_id = counts$node_id,
        department_key = counts$department_key,
        n = counts$applicable_tested,
        total = counts$applicable),
      keys = keys,
      by = "node_id",
      basis = "denominator",
      scale = 100,
      interval = "wilson",
      denominator = "count",
      include_quartiles = include_quartiles,
      threshold = thr,
      network = row_network("tested_")) |>
      dplyr::rename_with(\(name) paste0("tested_", name), !"node_id") |>
      dplyr::select(!dplyr::starts_with(
        paste0("tested_", department_quartile_cols)))
    if (include_quartiles)
      rate <- .blank_few_resistant(
        rate, rate$node_id %in% of_reference$few_resistant[[category]],
        keep = "total")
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
#' shows its quartiles where at least 15 departments enter and their median
#' denominator exceeds the number of detections in which the pooled share
#' gives 1 with a result; the order statistics of their intervals take the same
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
#' @inheritParams get_usage_density_rate_table
#'
#' @inheritSection get_usage_density_rate_table The interval, its flags, and the quartiles
#' @returns A table with seven rows: `abr`, the resistance category, a factor
#'  with the levels above; `cond`, the row, a factor with the levels
#'  `"routine"`, `"if_3gcr"`, and `"if_3gcr&car"`; `n`, the detections with a
#'  result; `total`, the detections the row holds; and `pooled`, the share in
#'  percent, `NA` without a detection, with Clopper-Pearson's interval. In a
#'  reference's table (`include_quartiles = TRUE`), a conditional row whose
#'  detections come from only 1 or 2 departments is empty, which
#'  `resistant_in_few_departments` says (API design §13.8.2).
#' @export
get_resistance_test_rate_table <- function(
    x, use_cache = TRUE, include_quartiles = TRUE) {
  cache_key <- "resistance_test_rate_table"
  if(!is.null(r <- x |> check_ds_and_try_get_table(
    cache_key, use_cache, include_quartiles,
    fn_name = "get_resistance_test_rate_table")))
    return(r)

  thr <- .dataset_threshold(x)
  # The clusters of every figure: the departments of a reference table,
  # the patients of a department's own one, as in the usage table.
  counts <- get_resistance_test_counts(
    x, use_cache = use_cache,
    cluster_col = if (include_quartiles) "enrollment_department_key"
                  else "patient_key")
  r <- .infectious_agent_rate_columns(
    counts,
    keys = resistance_test_rows,
    by = c("abr", "cond"),
    basis = "denominator",
    scale = 100,
    interval = "wilson",
    denominator = "count",
    include_quartiles = include_quartiles,
    threshold = thr,
    network = .table_network(x, cache_key)) |>
    dplyr::mutate(
      abr = factor(.data$abr, levels = infectious_agent_resistance_categories),
      cond = factor(.data$cond,
                    levels = c("routine", "if_3gcr", "if_3gcr&car"))) |>
    add_class("neoipcr_tbl_rtr")
  # A conditional row's denominator is itself the number of resistant ones.
  if (include_quartiles)
    r <- r |>
      .blank_few_resistant(.few_resistant_test_rows(counts), keep = NULL) |>
      add_class("neoipcr_tbl_rtr_ref")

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
#' @inheritParams get_usage_density_rate_table
#'
#' @inheritSection get_usage_density_rate_table The interval, its flags, and the quartiles
#' @returns A table with a row per infection type (`event_type_key`): `n`, the
#'  infections with a secondary BSI; `pooled`, their share of the infections
#'  followed up, in percent, with Clopper-Pearson's interval, a department
#'  entering the quartiles with at least 5 of the type's infections followed up,
#'  at 0 where none had a secondary BSI; `followup_n`, the infections
#'  followed up; `total_n`, all infections of the type; `followup_pooled`,
#'  the share followed up, in percent, which has neither an interval nor flags;
#'  and with `include_quartiles` the
#'  quartiles of the departments' follow-up shares (`followup_q1`,
#'  `followup_q2`, `followup_q3`) over the departments with at least 5
#'  infections of the type - one that followed none up enters at share 0 -,
#'  `NA` with fewer than 15 such departments.
#' @export
get_secondary_bsi_rate_table <- function(
    x, use_cache = TRUE, include_quartiles = TRUE) {
  cache_key <- "secondary_bsi_rate_table"
  if(!is.null(r <- x |> check_ds_and_try_get_table(
    cache_key, use_cache, include_quartiles,
    fn_name = "get_secondary_bsi_rate_table")))
    return(r)

  thr <- .dataset_threshold(x)
  rates <- x |>
    get_secondary_bsi_rates(use_cache = use_cache)

  # The clusters of every row's figure, as in the usage table: departments
  # for a reference table, whose figures are pooled even from a single
  # department, and patients for a department's own one. A department enters a
  # type's quartiles with at least 5 of its infections followed up, at 0 where
  # none of them held a secondary BSI. The ungrouped rates hold every type,
  # followed up or not, so every row stands.
  cluster_col <- if (include_quartiles) "enrollment_department_key"
                 else "patient_key"
  rates_by_cluster <- x |>
    get_secondary_bsi_rates(
      group_cols = cluster_col, use_cache = use_cache)
  # The SSI row alone needs a minimum for its interval.
  of_ssi <- .ssi_figure_minimum(x, include_quartiles, use_cache = use_cache)
  r <- .infectious_agent_rate_columns(
    rates_by_cluster |>
      dplyr::mutate(
        event_type_key = .data$event_type_key,
        department_key = .data[[cluster_col]],
        n = .data$n,
        total = .data$followup_n,
        .keep = "none"),
    keys = rates["event_type_key"],
    by = "event_type_key",
    basis = "denominator",
    scale = 100,
    interval = "wilson",
    denominator = "count",
    include_quartiles = include_quartiles,
    threshold = thr,
    network = .table_network(x, cache_key),
    minimum = \(key, suffix) if (identical(as.character(key$event_type_key), "ssi"))
      of_ssi else list(departments = 0, denominator = 0)) |>
    # The follow-up counts and share join in below, once.
    dplyr::select(-"total") |>
    add_class("neoipcr_tbl_sec_bsi")
  if (include_quartiles)
    r <- add_class(r, "neoipcr_tbl_sec_bsi_ref")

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
      # The stays recorded under no department stand as none (§13.10.4).
      followup_share_quartiles(
        dplyr::filter(rates_by_cluster, !is.na(.data[[cluster_col]])),
        r$event_type_key),
      dplyr::join_by("event_type_key"))

  # Convert to factor and sort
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
# infections of the type, and the quartiles need at least
# `quartile_minimum_departments` of these; otherwise they are `NA`.
followup_share_quartiles <- function(dept_rates, event_type_keys)
  purrr::map(as.character(event_type_keys), \(type) {
    shares <- dept_rates$followup_rate[
      dept_rates$event_type_key == type &
        dept_rates$total_n >= quartile_minimum_denominator[["count"]]]
    q <- if (length(shares) < quartile_minimum_departments) rep(NA_real_, 3L) else
      .stored_reference_value(
        stats::quantile(shares, probs = quartile_probs, names = FALSE))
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
