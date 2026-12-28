#' Get the secondary-BSI and follow-up counts of the recorded infections
#'
#' Each row holds one group's NECs, pneumonias (HAP), or SSIs, which is what
#' `group_cols` splits them by: with none, one row per infection type over the
#' whole dataset, even a type without infections, whose counts and rates are
#' then `0` and `NA`; with a column such as `enrollment_department_key`, one
#' row for each infection type a value has, absent combinations left out rather
#' than padded to zero. An infection counts as followed up when its
#' secondary-BSI item is answered Yes or No, and as having a secondary BSI when
#' it is answered Yes and a secondary-BSI slot names an infectious agent, so
#' every infection the secondary-BSI count holds is also in the follow-up count,
#' and the rate is a share of that follow-up count.
#' `get_secondary_bsi_rate_table()` builds its table from these counts.
#' Where the dataset stores its SSI attribution, an SSI attributed to a
#' procedure outside the dataset is left out, and one whose form left with its
#' stay counts with the procedure it is attributed to, on the follow-up answer
#' and named infectious agent of its stored slot row (§13.10.1).
#'
#' @param x A dataset imported by `import_dhis2()` with `include_event`,
#'  `include_department`, `include_patient`, and `include_enrollment` each not
#'  `"no"`: the counts read the infectious-agent findings, which carry a
#'  finding's `pathogen_key` and its secondary-BSI marking at the pseudonymized
#'  tier. The counts run the calculation gate: a dataset that holds a cancelled
#'  stay, a deleted record, or a patient without a stay, or whose tables cannot
#'  tell them apart, is refused with class `neoipcr_unmet_import_options`, and
#'  `filter_for_calculation()` drops those records first.
#' @param group_cols Columns to group the counts by, beside the infection type.
#'  They are columns of `x$events`, which carries the stay's department
#'  (`enrollment_department_key`, which the table groups by) beside the recording
#'  unit's (`event_department_key`). Pass `enrollment_department_key` for a row
#'  for each type a department has; `NULL` pools over the dataset, one row per
#'  type. An empty value (`character(0)`) is refused: `NULL` is the pooled call.
#' @param use_cache Whether to read the counts already cached on `x`. Either way
#'  the call stores the counts it computes on `x`, in the dataset's internal
#'  `.cache` environment — unlike [calculate_department_data()] and
#'  [calculate_reference_data()], which under `FALSE` compute on a cache private
#'  to the call. That `.cache` is shared by every copy of the dataset made by
#'  assignment or subsetting, so a copy narrowed by hand can read counts
#'  computed before the narrowing, and a call on it can leave counts narrowed
#'  below what a wider copy computes. Pass `use_cache = FALSE` to skip the read;
#'  the counts the call computes are still cached.
#'
#' @returns A tibble, one row for each combination of `group_cols` and infection
#'  type (`event_type_key`) the infections fill, with `group_cols` and these
#'  columns: `total_n`, the infections of the type; `followup_n`, those whose
#'  follow-up was answered Yes or No; `n`, those answered Yes with a
#'  secondary-BSI slot naming an infectious agent; `rate`, `n` as a percent of
#'  `followup_n`, `NA` with none followed up; and `followup_rate`, `followup_n`
#'  as a percent of `total_n`, `NA` with none of the type. Grouped, it lists only
#'  the combinations the infections fill; pooled (`group_cols = NULL`) it returns
#'  all three secondary-BSI types (NEC, pneumonia, and SSI) even one without
#'  infections, without a `group_cols` column.
#' @export
get_secondary_bsi_rates <- function(x, group_cols = NULL, use_cache = TRUE) {
  check_neoipcr_ds(x)
  .assert_fit_for_calculation(x, fn_name = "get_secondary_bsi_rates")
  assert_options_for(x, required = list(
    include_department = c("pseudo", "full"),
    include_patient    = c("pseudo", "full"),
    include_enrollment = c("pseudo", "full"),
    include_event      = c("pseudo", "full")
  ), fn_name = "get_secondary_bsi_rates")
  assert_hierarchy_pair(x, fn_name = "get_secondary_bsi_rates")
  if (!is.null(group_cols) && !length(group_cols))
    rlang::abort(
      c(
        gettext("`group_cols` must name one or more columns of `x$events`."),
        "i" = gettext("Pass `NULL` to pool the counts over the dataset.")),
      class = "neoipcr_invalid_group_cols")

  if(is.null(group_cols))
    cache_key <- "secondary_bsi_rates"
  else
    cache_key <- paste0("secondary_bsi_rates_by.", paste0(group_cols, collapse = "."))

  if(use_cache && !is.null(r <- get_cached(x, cache_key)))
    return(r)

  sec_bsi_events <- c("nec","hap","ssi")

  # A secondary BSI counts where the follow-up is answered Yes and a
  # secondary-BSI slot names an infectious agent, so that every infection
  # the numerator counts is in the denominator, whatever a validation
  # exception keeps in the slots under another answer.
  named <- .findings_naming_infectious_agent(x$infectiousAgentFindings)
  named <- named$event_key[named$secondary_bsi %in% TRUE]

  r <- x$events |>
    dplyr::filter(.data$event_type_key %in% sec_bsi_events) |>
    dplyr::filter(!(.data$event_key %in% .ssi_attributed_outside_keys(x))) |>
    dplyr::select(
      "event_key", "event_type_key", tidyselect::all_of(group_cols)) |>
    dplyr::left_join(.secondary_bsi_answers(x), dplyr::join_by("event_key")) |>
    dplyr::mutate(named_sec = .data$event_key %in% named)
  # A carried SSI's follow-up answer and named secondary-BSI agent stand on
  # its slot row, the form and findings having left with the stay: the carry
  # rows bring both, on the attributed procedure's stay.
  carry <- .ssi_carry_events(x)
  if (!is.null(carry) && nrow(carry))
    r <- dplyr::bind_rows(
      r,
      carry |>
        dplyr::select(
          "event_key", "event_type_key", "sec_bsi",
          named_sec = "named_sec_agent",
          tidyselect::all_of(group_cols)))
  r <- r |>
    dplyr::mutate(
      event_type_key = factor(
        as.character(.data$event_type_key),
        levels = sec_bsi_events),
      followed_up = .data$sec_bsi %in% c("1", "0"),
      with_sec_bsi = .data$sec_bsi %in% "1" & .data$named_sec) |>
    dplyr::summarise(
      total_n = dplyr::n(),
      followup_n = sum(.data$followed_up),
      n = sum(.data$with_sec_bsi),
      .by = tidyselect::all_of(c(group_cols, "event_type_key")))

  if(is.null(group_cols))
    r <- tibble::tibble(
      event_type_key = factor(sec_bsi_events, levels = sec_bsi_events)) |>
    dplyr::left_join(r, dplyr::join_by("event_type_key")) |>
    dplyr::mutate(
      dplyr::across(
        c("total_n", "followup_n", "n"),
        \(v) dplyr::coalesce(v, 0L)))

  r |>
    dplyr::mutate(
      event_type_key = as.character(.data$event_type_key),
      rate = dplyr::if_else(
        .data$followup_n == 0L, NA_real_, .data$n / .data$followup_n * 100),
      followup_rate = dplyr::if_else(
        .data$total_n == 0L, NA_real_, .data$followup_n / .data$total_n * 100)) |>
    cache(x, cache_key)
}

get_dev_ass_incidence_density_rates <- function(
    x, group_cols = NULL, use_cache = TRUE) {
  if(is.null(group_cols))
    cache_key <- "dev_ass_incidence_density_rates"
  else
    cache_key <- paste0("dev_ass_incidence_density_rates_by.", paste0(group_cols, collapse = "."))

  if(use_cache && !is.null(r <- get_cached(x, cache_key)))
    return(r)

  # Extract device-associated events, yielding event_key + dev columns.
  # dev_ass may be absent when there are no events of that type in the dataset.
  extract_dev_ass <- function(data, dev_map) {
    if (!("dev_ass" %in% names(data)))
      return(tibble::tibble(event_key = integer(), dev = character()))
    data |>
      dplyr::select("event_key", "dev_ass") |>
      dplyr::filter(.data$dev_ass != 0) |>
      dplyr::mutate(
        dev = dplyr::recode_values(
          as.integer(as.character(.data$dev_ass)),
          !!!dev_map),
        .keep = "unused")
  }

  day_cols <- c("cvc_days", "pvc_days", "inv_days", "niv_days", "vs_days")
  days_by_device <- function(d, keep)
    d |>
    dplyr::select(tidyselect::all_of(c(keep, day_cols))) |>
    tidyr::pivot_longer(
      tidyselect::all_of(day_cols),
      names_pattern = "^([^_]+)",
      names_to = "dev",
      values_to = "days")

  # The device rows each stay leaves: a stay whose form left a device's day
  # count blank leaves that device's row with its infections as with its
  # unknown days (§13.1.6). It leaves the ventilatory-support row where either
  # ventilation's count is blank, the total of the two then being unknown.
  left_rows <- x$surveillanceEndData |>
    dplyr::inner_join(
      dplyr::select(x$events, "event_key", "enrollment_key"),
      dplyr::join_by("event_key")) |>
    days_by_device("enrollment_key") |>
    dplyr::filter(is.na(.data$days)) |>
    dplyr::distinct(.data$enrollment_key, .data$dev)

  # A pneumonia associated with either ventilation counts in the row of that
  # ventilation and in the row of any ventilatory support.
  pneumonias <- extract_dev_ass(x$pneumoniaData, list(1 ~ "niv", 2 ~ "inv"))
  dplyr::bind_rows(
    extract_dev_ass(x$sepsisData, list(1 ~ "cvc", 2 ~ "pvc")),
    pneumonias,
    pneumonias |>
      dplyr::filter(!is.na(.data$dev)) |>
      dplyr::mutate(dev = "vs")) |>
    dplyr::inner_join(x$events, dplyr::join_by("event_key")) |>
    dplyr::anti_join(left_rows, dplyr::join_by("enrollment_key", "dev")) |>
    dplyr::summarise(
      n = dplyr::n(),
      .by = tidyselect::all_of(c(group_cols, "dev"))) |>
    # A group the risk time lacks drops out here: the counts right-join onto
    # it, so a department whose stays hold no surveillance-end form leaves the
    # device-associated grid. The incidence-density grid keys on the
    # departments of the risk time and the counts together and keeps such a
    # department over 0 patient-days instead. Under the report pipeline's
    # period filter, with the surveillance period set, no enrolment without a
    # surveillance-end event remains, and every form that remains carries a
    # risk-time row, so report data reaches both grids with its risk time.
    dplyr::right_join(
      get_risk_time(x, group_cols, use_cache) |>
        days_by_device(group_cols),
      by = c(group_cols,"dev")) |>
    dplyr::mutate(
      n = tidyr::replace_na(.data$n, 0),
      rate = dplyr::if_else(
        .data$days == 0, NA_real_, .data$n / .data$days * 1000)) |>
    cache(x, cache_key)
}

# The infection types and kinds the incidence-density tables count, in the
# order the grouped rates return them: the three time-dependent-risk types,
# each of the sepsis and the NEC divided into its kinds, and the
# severe-infection composite over sepsis and pneumonia. A kind row counts the
# infections of its type that answer to its kind, so the kinds of a type add
# up to that type's row. The rate tables show the composite first, by their
# own display order.
incidence_density_types <-
  c("bsi", "bsi_recognized", "bsi_commensal", "bsi_clinical",
    "hap", "nec", "nec_surgical", "nec_medical", "si")

get_incidence_density_rates <- function(
    x, group_cols = NULL, use_cache = TRUE) {
  if(is.null(group_cols))
    cache_key <- "incidence_density_rates"
  else
    cache_key <- paste0("incidence_density_rates_by.", paste0(group_cols, collapse = "."))

  if(use_cache && !is.null(r <- get_cached(x, cache_key)))
    return(r)

  # The grid of every group and every infection type: the groups are those
  # the risk time and the counts each carry, so that a group without
  # infections of a type holds that type's row with a count of 0, a group
  # whose stays hold no surveillance-end form holds its counts over 0
  # patient-days, a group whose forms record no days over a missing
  # denominator, and no row lacks an infection type or a denominator.
  risk_time <- get_risk_time(x, group_cols, use_cache)
  counts <- x$events |>
    dplyr::filter(.data$event_type_key %in% c("bsi","nec","hap")) |>
    dplyr::group_by(dplyr::across(tidyselect::all_of(
      c("event_type_key",group_cols)))) |>
    dplyr::summarise(n = dplyr::n(), .groups = "drop") |>
    tidyr::pivot_wider(
      names_from = "event_type_key",
      values_from = "n",
      values_fill = 0)  |>
    dplyr::rowwise() |>
    dplyr::mutate(si = sum(dplyr::c_across(tidyselect::any_of(c("bsi","hap"))))) |>
    dplyr::ungroup() |>
    tidyr::pivot_longer(!tidyselect::all_of(group_cols), names_to = "inf", values_to = "n")
  # The kinds beneath the two divided types, counted from the same events:
  # the sepsis by its blood culture and the infectious agent its form names,
  # the NEC by its surgical finding.
  events_of <- function(type)
    x$events |>
      dplyr::filter(.data$event_type_key == type) |>
      dplyr::select(dplyr::all_of(c(group_cols, "event_key")))
  bsi_kinds <- dplyr::inner_join(
    events_of("bsi"), .bsi_infection_kinds(x), dplyr::join_by("event_key"))
  kinds <- dplyr::bind_rows(
    dplyr::select(bsi_kinds, tidyselect::all_of(c(group_cols, "kind"))),
    events_of("nec") |>
      dplyr::inner_join(.nec_infection_kinds(x), dplyr::join_by("event_key")) |>
      dplyr::select(tidyselect::all_of(c(group_cols, "kind")))) |>
    dplyr::group_by(dplyr::across(tidyselect::all_of(c(group_cols, "kind")))) |>
    dplyr::summarise(n = dplyr::n(), .groups = "drop") |>
    dplyr::rename(inf = "kind")
  counts <- dplyr::bind_rows(counts, kinds)

  r <- if (is.null(group_cols)) {
    tibble::tibble(inf = incidence_density_types) |>
      dplyr::left_join(counts, by = "inf")
  } else {
    dplyr::cross_join(
      dplyr::bind_rows(
        dplyr::select(risk_time, tidyselect::all_of(group_cols)),
        counts |>
          dplyr::select(tidyselect::all_of(group_cols)) |>
          dplyr::distinct()) |>
        dplyr::distinct(),
      tibble::tibble(inf = incidence_density_types)) |>
      dplyr::left_join(counts, by = c(group_cols, "inf"))
  }
  r <- r |>
    dplyr::mutate(n = dplyr::coalesce(.data$n, 0L))
  risk_days <- risk_time |>
    dplyr::select(
      tidyselect::all_of(c(group_cols, "patient_days"))) |>
    dplyr::mutate(.recorded = TRUE)
  r <- if (is.null(group_cols))
    dplyr::bind_cols(r, risk_days |> dplyr::select(!".recorded"))
  else
    dplyr::left_join(r, risk_days, by = group_cols) |>
    dplyr::mutate(
      # A group without any surveillance-end form joins to nothing and keeps
      # the grid's 0; a group whose forms recorded no days stands on its
      # missing total, and the rate below gives it no figure (§13.2).
      patient_days = dplyr::if_else(
        is.na(.data$.recorded), 0L, .data$patient_days),
      .recorded = NULL)

  # The positive cultures the infectious-agent list cannot classify ride on
  # the bsi row alone, where they qualify the recognized pathogen's count.
  unc_by_group <- bsi_kinds |>
    dplyr::group_by(dplyr::across(tidyselect::all_of(group_cols))) |>
    dplyr::summarise(
      n_unc = sum(.data$unclassified), .groups = "drop")
  r <- if (is.null(group_cols))
    dplyr::mutate(
      r,
      unclassified = dplyr::if_else(
        .data$inf == "bsi",
        unc_by_group$n_unc[1], 0L))
  else
    r |>
      dplyr::left_join(unc_by_group, by = group_cols) |>
      dplyr::mutate(unclassified = dplyr::if_else(
        .data$inf == "bsi",
        dplyr::coalesce(.data$n_unc, 0L), 0L)) |>
      dplyr::select(-"n_unc")

  r |>
    dplyr::mutate(
      # A missing patient-day total, one whose stays recorded none, leaves
      # no rate, as a recorded 0 does (§13.2).
      rate = dplyr::if_else(
        .data$patient_days == 0L, NA_real_,
        .data$n / .data$patient_days * 1000)) |>
    cache(x, cache_key)
}

# Cumulative incidence of infection among the admissions of calendar windows.
#
# `windows` is caller data — one row per (department_key, window) with an
# inclusive [start, end] date range — so the result is not cached: the cache
# keys are option-derived strings and cannot describe an arbitrary window set.
#
# Cohort: an enrollment (admission) belongs to a window when its department
# matches and `enrolledAt` falls inside the range. Infected: the enrollment has
# at least one event of an `event_types` type whose `occurredAt` falls inside
# the same window and not before the admission. Counting through the
# enrollment ties every infection to the admission — and so to the department
# — it belongs to, so an infection outside the window, before its admission
# (a validation error, reachable only under `include_invalid_patients = TRUE`),
# or on another department's admission of the same patient, never counts.
# Windows may overlap; an admission is counted in each window it falls into,
# which is why both joins are declared many-to-many.
#
# Returns the four window columns with `n_patients`, `n_enrollments`,
# `n_infected_patients` and `n_infected_enrollments` appended, as an
# ungrouped tibble; a window with no admissions keeps its row with zeros
# rather than dropping out.
get_cumulative_incidence <- function(x, windows, event_types)
{
  # Number the windows on the ungrouped rows: a grouped `windows` (the
  # `group_by() |> summarise()` idiom leaves one) would restart the numbering
  # per group and pool the cohorts of different departments. Dropping the
  # caller's other columns keeps them from colliding with the counts.
  windows <- windows |>
    dplyr::ungroup() |>
    tibble::as_tibble() |>
    dplyr::select("department_key", "window", "start", "end") |>
    dplyr::mutate(.window = seq_len(dplyr::n()))

  cohort <- x$enrollments |>
    dplyr::select(
      "enrollment_key", "patient_key", "department_key", "enrolledAt") |>
    dplyr::semi_join(x$patients, dplyr::join_by("patient_key")) |>
    dplyr::inner_join(
      windows |>
        dplyr::select(".window", "department_key", "start", "end"),
      dplyr::join_by("department_key"),
      relationship = "many-to-many") |>
    dplyr::filter(
      .data$enrolledAt >= .data$start,
      .data$enrolledAt <= .data$end)

  infected <- x$events |>
    dplyr::filter(.data$event_type_key %in% event_types)
  if ("ssi" %in% event_types) {
    # A carried SSI left with its readmission stay and lives only in the stored
    # attribution (§13.1.5): it rides the row of the procedure it was
    # attributed to, so it marks that stay's admission infected like an
    # infection recorded within it. `.ssi_carry_events()` keeps that procedure's
    # `occurredAt` as the carried row's date, so the window filter below counts a
    # carried SSI in the window holding its operation, which is how an SSI is
    # placed; dating it by its own onset would drop it from every window that
    # ends with the procedure's period, the onset lying outside that period by
    # definition. An SSI the import attributed to a procedure of another period
    # is left out here, so two consecutive imports do not count it twice.
    infected <- infected |>
      dplyr::filter(!(.data$event_key %in% .ssi_attributed_outside_keys(x)))
    carry <- .ssi_carry_events(x)
    if (!is.null(carry) && nrow(carry))
      infected <- dplyr::bind_rows(infected, carry)
  }
  infected <- infected |>
    dplyr::select("enrollment_key", "occurredAt") |>
    dplyr::inner_join(
      cohort |>
        dplyr::select(
          ".window", "enrollment_key", "patient_key", "enrolledAt",
          "start", "end"),
      dplyr::join_by("enrollment_key"),
      relationship = "many-to-many") |>
    dplyr::filter(
      .data$occurredAt >= .data$start,
      .data$occurredAt <= .data$end,
      .data$occurredAt >= .data$enrolledAt) |>
    dplyr::select(".window", "enrollment_key", "patient_key") |>
    dplyr::distinct()

  cohort_counts <- cohort |>
    dplyr::group_by(.data$.window) |>
    dplyr::summarise(
      n_patients = dplyr::n_distinct(.data$patient_key),
      n_enrollments = dplyr::n_distinct(.data$enrollment_key),
      .groups = "drop")

  infected_counts <- infected |>
    dplyr::group_by(.data$.window) |>
    dplyr::summarise(
      n_infected_patients = dplyr::n_distinct(.data$patient_key),
      n_infected_enrollments = dplyr::n_distinct(.data$enrollment_key),
      .groups = "drop")

  windows |>
    dplyr::left_join(cohort_counts, dplyr::join_by(".window")) |>
    dplyr::left_join(infected_counts, dplyr::join_by(".window")) |>
    dplyr::mutate(
      dplyr::across(
        c("n_patients", "n_enrollments",
          "n_infected_patients", "n_infected_enrollments"),
        \(v) tidyr::replace_na(v, 0L))) |>
    dplyr::select(!".window")
}

# The version of the layout of the infectious-agent tables' rows: their order,
# their levels, the residual and summary rows, and the keys and labels each
# row carries. It changes with any change to these, so that tables laid out
# otherwise are not compared.
infectious_agent_table_layout <- 1L

# The infection types of the infectious-agent tables, in the order of their
# rows and columns.
infectious_agent_infection_types <- c("bsi", "hap", "nec", "ssi")

# The most infectious agents that a form of each infection type can name, one for
# each of its slots, the primary and the secondary-BSI ones together, as the data
# elements in the metadata of `x` give them, which every tier of the import holds.
# A slot is told by the shape of its code, `NEOIPC_<type>_PATHOGEN_<n>` or
# `NEOIPC_<type>_SEC_BSI_PATHOGEN_<n>`; its resistance, source, and name are data
# elements whose codes go on after the number. The import is less strict and reads a
# finding from any code with `PATHOGEN_<n>` in it, so a slot whose code had another
# shape would be read and not counted here. `Inf` for a type whose slots the metadata
# do not hold, as in a dataset built without them: its most is unknown, and no limit
# is cut at a guess.
.infectious_agent_slot_counts <- function(x) {
  codes <- unique(x[["metadata"]][["dataElements"]][["code"]])
  vapply(
    stats::setNames(nm = infectious_agent_infection_types),
    \(type) {
      n <- sum(stringr::str_detect(
        as.character(codes),
        sprintf("^NEOIPC_%s_(SEC_BSI_)?PATHOGEN_\\d+$", toupper(type))),
        na.rm = TRUE)
      if (n > 0L) as.numeric(n) else Inf
    },
    numeric(1))
}

# The counts behind the detection rates per infectious agent, over the
# reporting groups (`rows = "groups"`) or over the full ontology
# (`rows = "ontology"`): every infectious agent counted once per infection,
# in the slots its form asks for (see `.counted_infectious_agent_findings()`).
# Returns a list:
#   * `total`: by `department_key` and `event_type_key`, the infectious agents
#     (`n`) of the microbiologically confirmed infections (`total`), those
#     outside the tree included;
#   * `rows`: by `node_id`, `department_key`, and `event_type_key`, the
#     confirmed infections with an infectious agent at or beneath the row's
#     node (`n`), over those with an infectious agent in the tree (`total`);
#     every row has an entry for each department and type with such an
#     infection, at 0 where none of them is the row's;
#   * `layout`: the rows, in their order, as `.infectious_agent_layout()`
#     gives them;
#   * `n_total_only`: the infectious agents counted in the Total only, no row
#     counting them: "Not listed", "Unidentifiable", and the codes the list
#     lacks, each once per infection.
# With `reference`, `rows` and `layout` hold the rows a reference shows
# (`.reference_agent_rows()`), the layout also those that stand for the others,
# whose `node_id` and infections `n` a further element, `not_shown`, gives.
# The cache-key suffix naming a non-default cluster column of the counts
# behind the infectious-agent tables: the departments of a reference table
# need not stand in one cache entry with the patients of a department's own.
.cluster_cache_suffix <- function(cluster_col) {
  if (identical(cluster_col, "enrollment_department_key"))
    ""
  else
    paste0(".", cluster_col)
}

get_infectious_agent_detection_rates <- function(
    x, rows = c("groups", "ontology"), use_cache = TRUE,
    cluster_col = "enrollment_department_key", reference = FALSE) {
  rows <- rlang::arg_match(rows)
  cache_key <- paste0("infectious_agent_detection_rates_", rows,
                      .cluster_cache_suffix(cluster_col),
                      if (reference) ".reference")

  if(use_cache && !is.null(r <- get_cached(x, cache_key)))
    return(r)

  # The stored carried SSIs ride on the row of the procedure they are
  # attributed to (`.ssi_carry_events()`), so an agent of theirs counts in
  # the stay's department like one found within it. An SSI the import
  # attributed to a procedure of another period is left out here (§13.1.5).
  inf <- x$events |>
    dplyr::filter(.data$event_type_key %in% infectious_agent_infection_types) |>
    dplyr::filter(!(.data$event_key %in% .ssi_attributed_outside_keys(x)))
  carry <- .ssi_carry_events(x)
  if (!is.null(carry) && nrow(carry))
    inf <- dplyr::bind_rows(inf, carry)

  agents <- inf |>
    # An infection counts for its cluster - the stay's department, or the
    # patient of a department's own figures; the internal column keeps the
    # plain name these tables and their joins carry.
    dplyr::select(
      "event_key", "event_type_key",
      department_key = !!cluster_col) |>
    dplyr::mutate(event_type_key = as.character(.data$event_type_key)) |>
    dplyr::inner_join(
      .counted_infectious_agent_findings(x) |>
        dplyr::distinct(
          dplyr::across(c("event_key", "concept_key")), .keep_all = TRUE),
      dplyr::join_by("event_key"))

  infections <- agents |>
    dplyr::summarise(
      n = dplyr::n(),
      n_total_only = sum(!.data$in_tree),
      in_tree = any(.data$in_tree),
      .by = c("event_key", "event_type_key", "department_key"))

  denominators <- infections |>
    dplyr::summarise(
      total = sum(.data$in_tree),
      .by = c("department_key", "event_type_key")) |>
    dplyr::filter(.data$total > 0L)

  counts <- agents |>
    dplyr::filter(.data$in_tree) |>
    .infectious_agent_memberships(rows) |>
    dplyr::distinct(
      dplyr::across(c("event_key", "node_id")), .keep_all = TRUE) |>
    dplyr::summarise(
      n = dplyr::n(),
      .by = c("node_id", "department_key", "event_type_key"))
  not_shown <- NULL
  if (reference) {
    of_reference <- .reference_agent_rows(x, rows, use_cache = use_cache)
    counts <- counts[counts$node_id %in% of_reference$shown, ]
    not_shown <- of_reference$not_shown
  }
  counts <- denominators |>
    dplyr::cross_join(tibble::tibble(node_id = unique(counts$node_id))) |>
    dplyr::left_join(
      counts,
      dplyr::join_by("node_id", "department_key", "event_type_key")) |>
    dplyr::mutate(n = dplyr::coalesce(.data$n, 0L)) |>
    dplyr::select("node_id", "department_key", "event_type_key", "n", "total")

  pooled_total <- sum(denominators$total)
  layout <- counts |>
    dplyr::summarise(n = sum(.data$n), .by = "node_id") |>
    dplyr::mutate(rate = .data$n / pooled_total) |>
    dplyr::bind_rows(not_shown["node_id"]) |>
    .infectious_agent_layout(rows)

  list(
    not_shown = not_shown,
    total = infections |>
      dplyr::summarise(
        n = sum(.data$n),
        total = dplyr::n(),
        .by = c("department_key", "event_type_key")),
    rows = counts,
    layout = layout,
    n_total_only = sum(infections$n_total_only)) |>
    cache(x, cache_key)
}

# The infection counts, by `group_cols`, where each group column's name
# says which record answers for it. An `event_` hierarchy leg counts and
# frames on the recording side: its counts come from the events, and its
# units are the ones the events show, so a department that records other
# events but no infection counts at 0. A plain hierarchy key or an
# `enrollment_` leg counts on the side of the stay — the value rides on
# the event as its stay leg — and frames on the units the enrolments
# show, so a department with stays but no infection counts at 0. A
# column naming neither leg holds a value of the infection's own
# records: event columns ride on the events, patient and enrolment
# columns join through the event's foreign keys, and only the values the
# infections show get a row. The infection-type filter narrows the
# counts, never a frame; an `event_` leg is therefore a diagnostic
# grouping, since the denominators take only the stay side.
get_infection_counts <- function(x, group_cols = NULL, use_cache = TRUE) {
  if(is.null(group_cols))
    cache_key <- "infection_counts"
  else
    cache_key <- paste0("infection_counts_by.", paste0(group_cols, collapse = "."))

  if(use_cache && !is.null(r <- get_cached(x, cache_key)))
    return(r)

  inf_events <- c("bsi","nec","hap","ssi")
  hierarchy_legs <- paste0(
    rep(c("event_", "enrollment_"), each = length(.hierarchy_key_names)),
    rep(.hierarchy_key_names, 2))

  # The stored carried SSIs ride on the row of the procedure they are
  # attributed to (`.ssi_carry_events()`), so their counts stand in that
  # procedure's stay and department like those of an infection recorded
  # within it. Their findings left with the form's stay, so the flag the slot
  # stored answers for the infectious-agent join below. An SSI the import
  # attributed to a procedure of another period is left out here (§13.1.5).
  inf <- x$events |>
    dplyr::filter(.data$event_type_key %in% inf_events) |>
    dplyr::filter(!(.data$event_key %in% .ssi_attributed_outside_keys(x)))
  carry <- .ssi_carry_events(x)
  if (!is.null(carry) && nrow(carry))
    inf <- dplyr::bind_rows(inf, carry)
  inf <- inf |>
    dplyr::mutate(
      event_type_key = factor(
        as.character(.data$event_type_key),
        levels = inf_events
      ),
      with_pathogen = .data$event_key %in%
        .findings_naming_infectious_agent(x$infectiousAgentFindings)$event_key)
  if ("named_agent" %in% names(inf))
    inf$with_pathogen <- inf$with_pathogen |
      tidyr::replace_na(inf$named_agent, FALSE)

  # A plain key counts for the unit of the stay, whose value the event
  # carries under the stay-leg name.
  for(col in intersect(group_cols, .hierarchy_key_names))
    inf <- dplyr::mutate(inf, !!col := .data[[paste0("enrollment_", col)]])

  # A column naming neither leg names a value of one of the infection's
  # records; the left joins keep the infection in its count whatever the
  # joined record shows or whether it is there at all.
  if(!is.null(group_cols)) {
    no_leg <- setdiff(group_cols, c(.hierarchy_key_names, hierarchy_legs))
    bins <- c("bw50", "bw125", "bw250", "bw500", "comp_gw")
    pat_want <- intersect(no_leg, names(x$patients))
    bin_want <- intersect(no_leg, bins)
    if(length(pat_want) || length(bin_want)) {
      patients_group <- x$patients
      if(length(bin_want))
        patients_group <- patients_group |>
          dplyr::mutate(
            bw50 = bw50(.data$birth_weight),
            bw125 = bw125(.data$birth_weight),
            bw250 = bw250(.data$birth_weight),
            bw500 = bw500(.data$birth_weight),
            comp_gw = as.integer(.data$total_gestation_days / 7))
      inf <- dplyr::left_join(
        inf,
        dplyr::select(
          patients_group, "patient_key",
          tidyselect::all_of(setdiff(c(pat_want, bin_want), names(inf)))),
        dplyr::join_by("patient_key"))
    }
    enr_want <- setdiff(
      intersect(no_leg, names(x$enrollments)), names(inf))
    if(length(enr_want))
      inf <- dplyr::left_join(
        inf,
        dplyr::select(
          x$enrollments, "enrollment_key",
          tidyselect::all_of(enr_want)),
        dplyr::join_by("enrollment_key"))
  }

  counts <- inf |>
    dplyr::group_by(dplyr::across(tidyselect::all_of(group_cols))) |>
    dplyr::summarise(n = dplyr::n(), .groups = "drop")

  if(is.null(group_cols))
    return(counts |>
             cache(x, cache_key))

  # The frame holds every unit each side's records show, whether or not
  # it has infections: the recording units from the events, the stay
  # units from the enrolments under whichever name the group column
  # uses, and — for columns naming no side — the values the infections
  # show, a factor's declared levels among them even where no infection
  # shows one, both `with_pathogen` levels among them by the frame's own
  # right. A frame naming no column of its own is one row: a dataset
  # without infections must still count each department at zero, and a
  # frame of no values would multiply the other frames away.
  stay_keys <- intersect(.hierarchy_key_names,
                         sub("^enrollment_", "", group_cols))
  stay_plain <- intersect(group_cols, stay_keys)
  stay_legs <- intersect(group_cols, paste0("enrollment_", stay_keys))
  event_legs <- intersect(group_cols, paste0("event_", .hierarchy_key_names))
  frames <- list(
    if(length(event_legs))
      dplyr::distinct(
        x$events |> dplyr::select(tidyselect::all_of(event_legs)))
    else
      tibble::tibble(.rows = 1L)
  )
  if(length(stay_plain) || length(stay_legs)) {
    stay_side <- x$enrollments |>
      dplyr::select(tidyselect::all_of(stay_keys))
    frames <- c(frames, list(dplyr::distinct(dplyr::bind_cols(
      dplyr::select(stay_side, tidyselect::all_of(stay_plain)),
      dplyr::select(.enrollment_hierarchy_cols(stay_side),
                    tidyselect::all_of(stay_legs))))))
  }
  inf_values <- dplyr::distinct(
    inf |> dplyr::select(tidyselect::all_of(setdiff(
      group_cols,
      c(paste0("event_", .hierarchy_key_names), stay_keys,
        paste0("enrollment_", .hierarchy_key_names))))))
  if(!nrow(inf_values))
    inf_values <- if(ncol(inf_values))
      tidyr::expand_grid(!!!lapply(inf_values, function(col)
        if(is.factor(col)) factor(levels(col), levels = levels(col))
        else unique(col)))
    else
      tibble::tibble(.rows = 1L)
  if("with_pathogen" %in% group_cols)
    inf_values <- dplyr::bind_rows(
      inf_values, tibble::tibble(with_pathogen = c(TRUE, FALSE)))
  frames <- c(frames, list(inf_values))

  Reduce(dplyr::cross_join, frames) |>
    tidyr::expand(!!! dplyr::syms(group_cols)) |>
    tidyr::drop_na() |>
    dplyr::left_join(counts, by = group_cols) |>
    dplyr::mutate(
      n = tidyr::replace_na(.data$n, 0)) |>
    cache(x, cache_key)
}

# The infection types of the table by infection type, in the order of its
# rows. NEC has none: it has no test of its own, its infectious agents being
# recorded only for a secondary BSI.
testing_infection_types <- c("bsi", "hap", "ssi")

# The counts behind the table by infection type, by `department_key` and
# `event_type_key` (see `testing_infection_types`): every infection of the
# type (`total`), the infections whose site was tested (`tested`), and those
# tested positive with an infectious agent in an own slot (`positive`); see
# `.infectious_agent_recording()` for what counts as tested and positive. A
# sepsis/BSI form does not record whether a blood culture was taken, so every
# episode counts as tested, the denominator of its positive share. A
# department has an entry for each type it has infections of.
get_infectious_agent_detection_rates_per_inf_type <- function(
    x, use_cache = TRUE, cluster_col = "enrollment_department_key") {
  cache_key <- paste0("infectious_agent_testing_counts",
                      .cluster_cache_suffix(cluster_col))
  if(use_cache && !is.null(r <- get_cached(x, cache_key)))
    return(r)

  ev <- x$events |>
    dplyr::filter(.data$event_type_key %in% testing_infection_types) |>
    dplyr::filter(!(.data$event_key %in% .ssi_attributed_outside_keys(x))) |>
    dplyr::select(
      "event_key", "event_type_key",
      department_key = !!cluster_col)
  # The carried SSIs count in their attributed procedure's department.
  carry <- .ssi_carry_events(x)
  if (!is.null(carry) && nrow(carry))
    ev <- dplyr::bind_rows(
      ev,
      dplyr::select(
        carry, "event_key", "event_type_key",
        department_key = !!cluster_col))

  ev |>
    dplyr::inner_join(.infectious_agent_recording(x), dplyr::join_by("event_key")) |>
    dplyr::mutate(event_type_key = as.character(.data$event_type_key)) |>
    dplyr::summarise(
      total = dplyr::n(),
      tested = sum(dplyr::coalesce(.data$tested, TRUE)),
      positive = sum(.data$positive),
      .by = c("department_key", "event_type_key")) |>
    cache(x, cache_key)
}

# The resistance categories of the infectious-agent slots, in the order of the
# resistance tables' blocks: third-generation cephalosporin resistance (3GCR),
# carbapenem resistance, colistin resistance, methicillin-resistant
# Staphylococcus aureus (MRSA), and vancomycin-resistant Enterococcus (VRE).
infectious_agent_resistance_categories <- c("3gcr", "car", "cor", "mrsa", "vre")

# The rows of the completeness of antimicrobial susceptibility testing, in
# their order: each resistance category (`abr`) with its plain row
# (`cond = "routine"`), and the conditional rows of carbapenem resistance in
# case of 3GCR (`"if_3gcr"`) and of colistin resistance in case of 3GCR and
# carbapenem resistance (`"if_3gcr&car"`).
resistance_test_rows <- tibble::tibble(
  abr = c("3gcr", "car", "car", "cor", "cor", "mrsa", "vre"),
  cond = c("routine", "routine", "if_3gcr", "routine", "if_3gcr&car",
           "routine", "routine"))

# The detections of `x`: each infectious agent the infectious-agent tables
# count (see `.counted_infectious_agent_findings()`), once per infection, by
# `event_key` and `concept_key`, with the infection's `department_key`;
# `in_tree`, `gram_reaction`, and `oxygen_requirement` as
# `classify_infectious_agent_findings()` gives them; and for each resistance
# category `<c>`: `applies_<c>`, whether the list applies the category to the
# infectious agent; `tested_<c>`, whether a slot naming it in the infection
# holds a result, recorded resistant ("yes") or not ("no"), where "Not tested"
# and a blank hold none; and `resistant_<c>`, whether a slot records it
# resistant. Two slots of one infection that name one concept, a primary and a
# secondary-BSI slot or a synonym and its concept, are one detection, tested
# where either has a result and resistant where either records resistance.
get_infectious_agent_detections <- function(
    x, use_cache = TRUE, cluster_col = "enrollment_department_key") {
  cache_key <- paste0("infectious_agent_detections",
                      .cluster_cache_suffix(cluster_col))
  if(use_cache && !is.null(r <- get_cached(x, cache_key)))
    return(r)

  categories <- infectious_agent_resistance_categories
  slots <- .counted_infectious_agent_findings(x) |>
    dplyr::mutate(
      dplyr::across(
        tidyselect::all_of(categories),
        \(value) as.character(value) %in% c("yes", "no"),
        .names = "tested_{.col}"),
      dplyr::across(
        tidyselect::all_of(categories),
        \(value) as.character(value) %in% "yes",
        .names = "resistant_{.col}"))

  # The stored carried SSIs enter as in `.ssi_carry_events()`'s callers:
  # each on the row of the procedure it is attributed to, its detections
  # counted in that stay's department. An SSI the import attributed to a
  # procedure of another period is left out here (§13.1.5).
  inf <- x$events |>
    dplyr::filter(.data$event_type_key %in% infectious_agent_infection_types) |>
    dplyr::filter(!(.data$event_key %in% .ssi_attributed_outside_keys(x)))
  carry <- .ssi_carry_events(x)
  if (!is.null(carry) && nrow(carry))
    inf <- dplyr::bind_rows(inf, carry)

  inf |>
    dplyr::select("event_key", department_key = !!cluster_col) |>
    dplyr::inner_join(slots, dplyr::join_by("event_key")) |>
    dplyr::summarise(
      in_tree = dplyr::first(.data$in_tree),
      gram_reaction = dplyr::first(.data$gram_reaction),
      oxygen_requirement = dplyr::first(.data$oxygen_requirement),
      dplyr::across(
        tidyselect::all_of(paste0("applies_", categories)), dplyr::first),
      dplyr::across(
        tidyselect::all_of(c(paste0("tested_", categories),
                             paste0("resistant_", categories))),
        any),
      .by = c("event_key", "department_key", "concept_key")) |>
    cache(x, cache_key)
}

# The counts behind the two resistance tables whose rows are infectious
# agents, over the reporting groups (`rows = "groups"`) or over the full
# ontology (`rows = "ontology"`), for each resistance category (`abr`).
# Returns a list:
#   * `rows`: by `abr`, `node_id`, and `department_key`, the infections with
#     a detection (see `get_infectious_agent_detections()`) at or beneath the
#     row's node that is recorded resistant in the category (`resistant`), that
#     has a result for it (`tested`), to which the list applies it
#     (`applicable`), and to which the list applies it and that has a result
#     (`applicable_tested`), each infection once per row. A category's rows
#     are those the block can have (`.infectious_agent_block_nodes()`) that
#     lie at or above a detection in the tree to which the list applies the
#     category or that has a result for it, residual and summary rows
#     included (see `.infectious_agent_memberships()`), so that whether a
#     dataset has a row depends only on its detections at or beneath it; a
#     detection that is neither adds to no count. `resistant` and `tested`
#     count a detection to which the category does not apply as any other,
#     since no filter of applicability drops a value recorded for it. A
#     department has an entry for each row with such a detection, and
#     `untested` where it has detections in the row to which the list applies
#     the category and none of them has a result, the row's Tested share then
#     being 0, which takes the department out of the row's figures in the
#     density of infections with resistant infectious agents;
#   * `total`: by `abr` and `department_key`, the infections with any
#     detection recorded resistant in the category (`resistant`), those
#     outside the tree included, and those of them that no row of the block
#     counts in that density (`n_total_only`): an infection whose resistant
#     detections in the category all lie outside the tree ("Not listed",
#     "Unidentifiable", and the codes the list lacks), beneath no row of the
#     block, such as a fungus recorded resistant in a category the list
#     applies to bacteria alone, or only in rows its department is untested
#     in.
# `blocks` names the rows by category where a reference leaves others out
# (`.reference_agent_rows()`), which then count as no row in `n_total_only`.
get_infectious_agent_resistance_rates <- function(
    x, rows = c("groups", "ontology"), use_cache = TRUE,
    cluster_col = "enrollment_department_key", blocks = NULL) {
  rows <- rlang::arg_match(rows)
  cache_key <- paste0("infectious_agent_resistance_rates_", rows,
                      .cluster_cache_suffix(cluster_col),
                      if (!is.null(blocks)) ".reference")

  if(use_cache && !is.null(r <- get_cached(x, cache_key)))
    return(r)

  detections <- get_infectious_agent_detections(
    x, use_cache = use_cache, cluster_col = cluster_col)
  in_tree <- detections[detections$in_tree, ]

  block <- function(category) {
    applies <- paste0("applies_", category)
    tested <- paste0("tested_", category)
    resistant <- paste0("resistant_", category)
    members <- .resistance_block_members(in_tree, category, rows) |>
      dplyr::summarise(
        resistant = any(.data[[resistant]]),
        tested = any(.data[[tested]]),
        applicable = any(.data[[applies]]),
        applicable_tested = any(.data[[applies]] & .data[[tested]]),
        .by = c("node_id", "event_key", "department_key"))
    if (!is.null(blocks))
      members <- members[members$node_id %in% blocks[[category]], ]
    counts <- members |>
      dplyr::summarise(
        resistant = sum(.data$resistant),
        tested = sum(.data$tested),
        applicable = sum(.data$applicable),
        applicable_tested = sum(.data$applicable_tested),
        .by = c("node_id", "department_key")) |>
      dplyr::mutate(
        untested = .data$applicable > 0L & .data$applicable_tested == 0L)
    in_a_row <- members |>
      dplyr::filter(.data$resistant) |>
      dplyr::semi_join(
        counts[!counts$untested, ],
        dplyr::join_by("node_id", "department_key")) |>
      dplyr::pull("event_key") |>
      unique()

    list(
      rows = dplyr::mutate(counts, abr = category, .before = 1),
      total = detections |>
        dplyr::summarise(
          resistant = any(.data[[resistant]]),
          .by = c("event_key", "department_key")) |>
        dplyr::mutate(
          total_only = .data$resistant & !.data$event_key %in% in_a_row) |>
        dplyr::summarise(
          resistant = sum(.data$resistant),
          n_total_only = sum(.data$total_only),
          .by = "department_key") |>
        dplyr::mutate(abr = category, .before = 1))
  }

  blocks <- purrr::map(infectious_agent_resistance_categories, block)
  list(
    rows = purrr::list_rbind(purrr::map(blocks, "rows")),
    total = purrr::list_rbind(purrr::map(blocks, "total"))) |>
    cache(x, cache_key)
}

# The event-level detections the block of the resistance category `category`
# counts in the version `rows`: the detections in the tree to which the list
# applies the category or which were tested for it, assigned to the block's
# rows. An in-tree detection tested for a category whose block holds no node
# for it reaches no row's denominator and stands in no count. Both
# `get_infectious_agent_resistance_rates()` and the contributors' counts of
# §13.1.6 read this one frame, so the tables and the counts cannot drift.
.resistance_block_members <- function(in_tree, category, rows) {
  applies <- paste0("applies_", category)
  tested <- paste0("tested_", category)
  in_tree[in_tree[[applies]] | in_tree[[tested]], ] |>
    .infectious_agent_memberships(
      rows, .infectious_agent_block_nodes(category, rows))
}

# The counts behind the completeness of antimicrobial susceptibility testing,
# by row (`abr` and `cond`, see `resistance_test_rows`) and `department_key`:
# the detections (see `get_infectious_agent_detections()`) a row holds
# (`total`), and those among them with a result for its category (`n`). A
# category's plain row holds every detection to which the list applies it,
# "Not listed" included and "Unidentifiable" and a code the list lacks
# excluded, whatever its slots hold; a conditional row only those of them
# recorded resistant to 3GCR, and for colistin also to carbapenems, to which
# the list applies these categories too, so that a value recorded for a
# category that cannot apply counts in no row. A department has an entry for
# each row that holds one of its detections.
get_resistance_test_counts <- function(
    x, use_cache = TRUE, cluster_col = "enrollment_department_key") {
  cache_key <- paste0("resistance_test_counts",
                      .cluster_cache_suffix(cluster_col))
  if(use_cache && !is.null(r <- get_cached(x, cache_key)))
    return(r)

  d <- get_infectious_agent_detections(
    x, use_cache = use_cache, cluster_col = cluster_col)
  holds <- function(abr, cond) {
    applicable <- d[[paste0("applies_", abr)]]
    resistant_3gcr <- d$applies_3gcr & d$resistant_3gcr
    switch(
      cond,
      routine = applicable,
      if_3gcr = applicable & resistant_3gcr,
      `if_3gcr&car` = applicable & resistant_3gcr &
        d$applies_car & d$resistant_car)
  }

  purrr::pmap(resistance_test_rows, \(abr, cond) {
    held <- holds(abr, cond)
    tested <- d[[paste0("tested_", abr)]]
    tibble::tibble(
      abr = abr,
      cond = cond,
      department_key = d$department_key[held],
      tested = tested[held]) |>
      dplyr::summarise(
        n = sum(.data$tested),
        total = dplyr::n(),
        .by = c("abr", "cond", "department_key"))
  }) |>
    purrr::list_rbind() |>
    cache(x, cache_key)
}

# The departments a Total of §13.8.5 leaves out for its category: those the
# plain row of the completeness counts finds with a detection to which the
# list applies the category and no result for any of them. The density table
# (`get_abr_infection_rate_table()`) and the contributors' counts of §13.1.6
# read this one frame, so the table's denominators and the per-row entries
# cannot drift. In the frame, `cond` is a literal, `total` a row count, and
# `n` a sum of logicals, none of them ever `NA`, so the plain row index here
# cannot select the all-`NA` row a `dplyr::filter()` would drop.
.routine_untested <- function(test_counts) {
  test_counts[
    test_counts$cond == "routine" & test_counts$total > 0L &
      test_counts$n == 0L, ]
}

# ---- Contributors of the pooled tables --------------------------------------

# The contributors of every pooled table of a reference dataset (API design
# §13.1.6): the departments and patients its pooled figures sum over. A
# department contributes with a positive denominator in at least one row of
# the table, and a patient likewise, each patient record once across the
# rows. Every count reads the frames the table builders pool over —
# `get_risk_time()` (patient-days, or the five device-days for the
# device-associated table, or the substance-days beside them for the usage
# table, whose AWaRe share rows divide substance-days),
# `get_risk_population()`,
# `get_substance_receiving_patients()`,
# `get_infectious_agent_detection_rates()`,
# `get_infectious_agent_detection_rates_per_inf_type()`,
# `get_secondary_bsi_rates()`, `get_resistance_test_counts()`, and
# `get_infectious_agent_resistance_rates()` — never a second denominator: the
# resistance-rate tables' contributors are the block members the builder pools
# (`.resistance_block_members()`), and the leave-out below is the frame the
# density table subtracts (`.routine_untested()`), not a second computation of
# either rule. The departments that enter the quartiles are not here: the
# tables carry them in their own `quartile_departments` columns. Every table
# also gets an entry per data row (§13.1.6), keyed `row`; the density tables of
# §13.8.5, the resistance-rate tables of §13.8.6, and the completeness table of
# §13.8.7 key it with `abr` as well, the resistance category, the completeness
# table's `row` holding the test condition. A row counts the departments and
# patients with a positive denominator of that row's printed figures, its
# widest denominator where the row prints several of them. Only the density
# tables' rows subtract the leave-out their figures take, the frame the builder
# pools it from; each table's own entry keeps the plain rule. The slot names no
# department.
.table_contributors <- function(x, use_cache = TRUE) {
  cache_key <- "table_contributors"
  if (use_cache && !is.null(r <- get_cached(x, cache_key)))
    return(r)

  entry <- function(table, n_departments, n_patients,
                    abr = NA_character_, row = NA_character_)
    tibble::tibble(
      table = table,
      abr = abr,
      row = row,
      n_departments = as.integer(n_departments),
      n_patients = as.integer(n_patients))
  # The stays recorded under no department stand as none (§13.10.4), while
  # their patients contribute like any others.
  count_departments <- function(keys)
    length(unique(keys[!is.na(keys)]))

  # The departments the tables that divide days pool over, from the stays
  # those tables read: one of unknown patient-days leaves them whole, with its
  # known device-days and its detections (§13.1.4 item 5), so a department
  # whose stays all record none enters no count of theirs.
  x_days <- .without_unmeasurable_stays(x)
  time_dept <- get_risk_time(
    x_days, group_cols = "enrollment_department_key", use_cache = use_cache)
  days_departments <-
    time_dept$enrollment_department_key[which(time_dept$patient_days > 0L)]
  # The patient-and-department frame of the same risk time gives the
  # patients: those with days of their own within the counted departments.
  time <- get_risk_time(
    x_days, group_cols = c("patient_key", "enrollment_department_key"),
    use_cache = use_cache)
  days <- time[which(time$patient_days > 0L), , drop = FALSE]
  days_patients <-
    days$patient_key[days$enrollment_department_key %in% days_departments]
  patients_in <- function(departments)
    length(unique(days$patient_key[
      days$enrollment_department_key %in% departments]))

  # The usage-density table pools 3 rows more than the day rule reaches: the
  # Access, the Watch, and the Reserve share divide substance-days by all
  # substance-days (§13.6.1), so a department with substance-days stands in their
  # denominator beside the counted departments, and a stay with antibiotic
  # days and no patient-day, a known 0 or a blank, joins it too. The level
  # columns of the risk time hold no blanks: `get_substance_days()` sums away
  # the blank entry counts and `.join_aware_days()` sets every absent level of a
  # stay to zero, so only known days stand here and a plain sum suffices —
  # unlike the device columns, whose total stands missing where every stay left
  # the count blank.
  time_all <- get_risk_time(
    x, group_cols = c("patient_key", "enrollment_department_key"),
    use_cache = use_cache)
  substance <- time_all[
    rowSums(time_all[, paste0(aware_levels, "_days"), drop = FALSE]) > 0L,
    , drop = FALSE]
  usage_departments <- union(
    days_departments, substance$enrollment_department_key)
  n_usage_patients <- length(unique(c(days_patients, substance$patient_key)))

  # The device-associated table pools over device-days, not patient-days:
  # its rows divide the days of the five devices, so only a department or
  # patient with positive known days of some device stands in one. A stay
  # whose form left a device's count blank leaves that device's days with it
  # (§13.1.6), so the roll-up carries a department's missing device total
  # exactly where its stays all left and the pooled figure then stands on
  # the departments that answered; only a device no stay answered with a
  # positive day is nowhere a positive denominator and stands in no count.
  device_cols <- c("cvc_days", "pvc_days", "vs_days", "inv_days", "niv_days")
  device_cols <- device_cols[
    colSums(time[device_cols], na.rm = TRUE) > 0L]
  device <- time[which(rowSums(time[device_cols], na.rm = TRUE) > 0L),
                  , drop = FALSE]
  device_departments <- unique(device$enrollment_department_key)
  n_device_patients <- length(unique(device$patient_key))

  # The antibiotic-utilization table's share rows divide the patients with
  # a substance entry, however long their stays, so a receiving patient
  # contributes even without a single counted day. §13.1.6 counts over the
  # table's rows. Those rows come from the entries joined with the substance
  # metadata and read no patient-days — the builder's own ATC5 level, which
  # has a row exactly where the table has one — so an entry outliving its
  # stay chain still leaves rate rows over the dataset's patient-days. The
  # entry reads 0 and 0 only where the table has no row at all, the plain
  # case being a dataset with no entry; where entries stand yet reach no
  # patient, the union below gives the rate rows their contributors, the
  # counted patient-day departments and patients, the empty receiving frame
  # adding nothing.
  receiving <- get_substance_receiving_patients(
    x, level = "substance", group_cols = "enrollment_department_key",
    use_cache = use_cache)
  table_rows <- summarise_substance_days(
    x, level = "atc5", use_cache = use_cache)
  if (nrow(table_rows) == 0L) {
    n_util_departments <- 0L
    n_util_patients <- 0L
  } else {
    n_util_departments <- count_departments(
      c(days_departments, receiving$enrollment_department_key))
    n_util_patients <- length(unique(c(days_patients, receiving$patient_key)))
  }

  # The tables whose pooled denominators are patients.
  pop_by_dept <- get_risk_population(
    x, group_cols = "enrollment_department_key", use_cache = use_cache)
  n_pop_departments <- count_departments(
    pop_by_dept$enrollment_department_key[pop_by_dept$n_patients > 0L])
  n_pop_patients <- get_risk_population(x, use_cache = use_cache)$n_patients

  # The infectious-agent detections once, with the patient of each reached
  # through its event.
  detections <- get_infectious_agent_detections(x, use_cache = use_cache)
  det_patient <- x$events$patient_key[
    match(detections$event_key, x$events$event_key)]
  category_columns <- function(prefix)
    paste0(prefix, infectious_agent_resistance_categories)
  mask_any <- function(columns)
    if (nrow(detections)) Reduce(`|`, detections[columns]) else logical(0)
  n_confirmed_patients <- length(unique(det_patient))
  n_applicable_patients <- length(unique(
    det_patient[mask_any(category_columns("applies_"))]))
  # The in-tree detections the resistance tables divide are the block members
  # per category, which a category's block nodes decide; a mask of the
  # applies and tested slots would keep an in-tree detection tested for a
  # category whose block holds no node for it, which stands in no row's
  # denominator. Each twin's count reads its own layout's membership frame:
  # a detection can reach a row of the one layout and not of the other. On
  # the bundled infectious-agent list the two layouts place every category's
  # members under the same nodes, so the twins' counts coincide there and no
  # bundled-dataset test can tell them apart; the per-twin call is what keeps
  # each count right to its own layout.
  in_tree <- detections[detections$in_tree, , drop = FALSE]
  # The contributors of the per-agent tables' node rows: those tables divide
  # the in-tree infections, so a department or patient contributes with an
  # in-tree infectious agent, one the broad Total count also holds. The node
  # rows share the pooled in-tree denominator, so each carries these counts;
  # the Total row divides every confirmed infection and carries the broad
  # counts, and an out-of-tree infection belongs to the Total alone.
  n_intree_departments <- count_departments(in_tree$department_key)
  n_intree_patients <- length(unique(det_patient[detections$in_tree]))
  block_contributors <- function(rows) {
    members <- purrr::list_rbind(purrr::map(
      infectious_agent_resistance_categories,
      \(category) .resistance_block_members(in_tree, category, rows)))
    c(
      departments = count_departments(members$department_key),
      patients = length(unique(
        det_patient[match(unique(members$event_key), detections$event_key)])))
  }

  # The count denominators.
  confirmed <- get_infectious_agent_detection_rates(
    x, rows = "groups", use_cache = use_cache)$total
  n_confirmed_departments <- count_departments(confirmed$department_key)
  inf_type_counts <- get_infectious_agent_detection_rates_per_inf_type(
    x, use_cache = use_cache)
  n_inf_type_departments <- count_departments(inf_type_counts$department_key)
  n_inf_type_patients <- length(unique(
    x$events$patient_key[
      x$events$event_type_key %in% testing_infection_types]))
  test_counts <- get_resistance_test_counts(x, use_cache = use_cache)
  n_test_departments <- count_departments(
    test_counts$department_key[test_counts$total > 0L])
  resistance_groups <- block_contributors("groups")
  resistance_ontology <- block_contributors("ontology")
  sec_by_dept <- get_secondary_bsi_rates(
    x, group_cols = "enrollment_department_key", use_cache = use_cache)
  n_sec_departments <- count_departments(
    sec_by_dept$enrollment_department_key[sec_by_dept$total_n > 0L])
  sec_by_patient <- get_secondary_bsi_rates(
    x, group_cols = "patient_key", use_cache = use_cache)
  n_sec_patients <- length(unique(
    sec_by_patient$patient_key[sec_by_patient$total_n > 0L]))

  # Every row of a table whose rows all divide one frame carries that frame's
  # contributors under its own row id (§13.1.6). A table's own entry takes the
  # widest denominator its rows divide, so some rows count fewer than it: the
  # usage table's patient-day rows each hold the contributors of their own
  # denominator, the stays that answered the row's day count, while its own
  # entry joins them with the patients holding substance-days, which its AWaRe
  # share rows divide; the per-agent tables' node rows divide the in-tree infections
  # while the Total and the table's own entry divide every confirmed infection;
  # the device table's per-device rows divide their device's days; the
  # secondary-BSI and per-infection-type rows count by type, and the completeness
  # and resistance-rate rows by category. The row ids are read from the builders
  # themselves, so the slot names exactly the row the table prints.
  shared_rows <- function(table, row_ids, n_departments, n_patients)
    lapply(row_ids, \(r)
      entry(table, n_departments, n_patients, row = r))

  incidence_rows <- as.character(get_incidence_density_rate_table(
    x, use_cache = use_cache, include_quartiles = FALSE)$inf)
  exposed_rows <- as.character(unique(get_patients_exposed_table(
    x, use_cache = use_cache, include_quartiles = FALSE)$factor))
  operations <- .surgery_reference_rows(x, use_cache = use_cache)
  surgery_rows <- .surgery_reference_levels(operations)
  # The SSI rate table's per-row denominators, each a procedure scope: its
  # contributors are the departments and patients standing in that scope, read
  # through `.ssi_rate_contributors()`, the same scope the row's printed
  # `n_procedures` divides (§13.1.6). The overall row is the table's widest
  # denominator and so carries its whole-table counts, and it stands alone where
  # only 1 or 2 departments operate.
  ssi_contrib <- .ssi_rate_contributors(x, use_cache = use_cache)
  ssi_whole <- ssi_contrib[ssi_contrib$row_id == "overall", ]
  if (operations$withheld)
    ssi_contrib <- ssi_whole

  # The two per-agent tables' node rows all divide the same pooled in-tree
  # denominator, so each carries its contributors keyed by node id; the Total
  # row divides every confirmed infection and carries the broad counts.
  # The rows of infectious agents a reference shows, whose contributors alone it
  # states.
  agent_rows <- lapply(
    stats::setNames(nm = names(infectious_agent_detection_table_names)),
    \(rows) .reference_agent_rows(x, rows, use_cache = use_cache))
  agent_entries <- function(rows, table) {
    tbl <- get_infectious_agent_detection_rate_per_agent_table(
      x, use_cache = use_cache, include_quartiles = FALSE, rows = rows)
    tbl <- tbl[is.na(tbl$node_id) | tbl$node_id %in% agent_rows[[rows]]$shown, ]
    keys <- as.character(tbl$node_id)
    total <- is.na(tbl$node_id)
    keys[total] <- "Total"
    lapply(seq_along(keys), \(i) entry(
      table,
      if (total[i]) n_confirmed_departments else n_intree_departments,
      if (total[i]) n_confirmed_patients else n_intree_patients,
      row = keys[i]))
  }

  # The usage table's rows: a device, milk, or antibiotic row divides patient-
  # days, and its contributors are the departments and patients holding the
  # patient-days of the stays that answered that row's day count — a stay
  # whose form left the count blank leaves the row with its patient-days and
  # counts nowhere in it, and only a row whose every stay so left counts
  # none. The rows of the Access, the Watch, and the Reserve share divide
  # substance-days and carry the departments and patients that hold any
  # substance-days. These rows are
  # §13.1.6's mixed-denominator per-row case (the table has no single whole
  # denominator). A table whose rows pool over one whole denominator keeps
  # carrying the table's counts under each row id.
  usage_dept_den <- .usage_factor_day_aggregates(
    x, "enrollment_department_key", use_cache = use_cache)
  usage_patient_den <- .usage_factor_day_aggregates(
    x, "patient_key", use_cache = use_cache)
  usage_row_entries <- function() {
    tbl <- get_usage_density_rate_table(
      x, use_cache = use_cache, include_quartiles = FALSE)
    lapply(as.character(tbl$factor), \(f) {
      if (f %in% usage_density_aware_share_levels)
        entry("usage_density_rate_table",
              count_departments(substance$enrollment_department_key),
              length(unique(substance$patient_key)), row = f)
      else
        entry("usage_density_rate_table",
              count_departments(usage_dept_den$enrollment_department_key[
                usage_dept_den$factor == f & usage_dept_den$day_den > 0L]),
              sum(usage_patient_den$day_den[
                usage_patient_den$factor == f] > 0L),
              row = f)
    })
  }

  # The device table's rows, one per device: a department and a patient
  # contribute with positive known days of that device, and a device holding
  # no positive known day anywhere carries none, its stays' blank days
  # having left the row (§13.1.6).
  device_row_entries <- function() {
    tbl <- get_dev_ass_incidence_density_rate_table(
      x, use_cache = use_cache, include_quartiles = FALSE)
    lapply(as.character(tbl$dev), \(d) {
      col <- paste0(d, "_days")
      if (!col %in% device_cols)
        return(entry("dev_ass_incidence_density_rate_table", 0L, 0L, row = d))
      hit <- which(!is.na(time[[col]]) & time[[col]] > 0L)
      entry("dev_ass_incidence_density_rate_table",
            count_departments(time$enrollment_department_key[hit]),
            length(unique(time$patient_key[hit])), row = d)
    })
  }

  # The antibiotic-utilization table's every row carries a rate over the
  # dataset's patient-days and a share over the patients receiving any
  # antibiotic, so the widest denominator of a row is both: the table's
  # whole-table counts, the day contributors joined with the receiving
  # patients. With no substance entry the table has no row, and no row means
  # no entry.
  utilization_row_entries <- function() {
    tbl <- get_antibiotic_utilization_table(
      x, use_cache = use_cache, include_quartiles = FALSE)
    keys <- as.character(tbl$row_id)
    # The group of no ATC5 code is the table's one row without a code; its
    # key in the slot names it as the table's display does, so the entry is
    # never confused with the whole-table one, whose `row` is `NA`.
    keys[is.na(keys)] <- "no_atc_group"
    lapply(keys, \(r)
      entry("antibiotic_utilization_table", n_util_departments,
            n_util_patients, row = r))
  }

  # The secondary-BSI table's rows, one per type: the row prints its rate over
  # the followed-up infections of the type and its follow-up share over every
  # infection of the type, so its widest denominator is the infections of the
  # type — a department and a patient contribute with any infection of that
  # type, followed up or not.
  secondary_bsi_row_entries <- function() {
    types <- as.character(get_secondary_bsi_rate_table(
      x, use_cache = use_cache, include_quartiles = FALSE)$event_type_key)
    lapply(types, \(t) entry(
      "secondary_bsi_rate_table",
      count_departments(sec_by_dept$enrollment_department_key[
        sec_by_dept$event_type_key == t & sec_by_dept$total_n > 0L]),
      length(unique(sec_by_patient$patient_key[
        sec_by_patient$event_type_key == t & sec_by_patient$total_n > 0L])),
      row = t))
  }

  # The per-infection-type table's rows, one per infection type: the row
  # prints its detection rate over the tested infections of its type and its
  # tested share over every infection of the type, so its widest denominator
  # is the infections of the type, tested or not — BSI has no tested share,
  # but its rate row stands on the tested infections. The patient of a
  # testing infection is reached through its event.
  inf_type_patients <- x$events |>
    dplyr::filter(.data$event_type_key %in% testing_infection_types) |>
    dplyr::mutate(
      .keep = "none",
      .data$patient_key,
      event_type_key = as.character(.data$event_type_key))
  inf_type_row_entries <- function() {
    types <- as.character(get_infectious_agent_detection_rate_per_inf_type_table(
      x, use_cache = use_cache, include_quartiles = FALSE)$inf)
    lapply(types, \(t) entry(
      "infectious_agent_detection_rate_per_inf_type_table",
      count_departments(inf_type_counts$department_key[
        inf_type_counts$event_type_key == t & inf_type_counts$total > 0L]),
      length(unique(inf_type_patients$patient_key[
        inf_type_patients$event_type_key == t])),
      row = t))
  }

  # The completeness table's rows, one per row of `resistance_test_rows`: its
  # share divides the detections the row holds, so a department and a patient
  # contribute with a detection the row holds. The mask mirrors the rule
  # `get_resistance_test_counts()`'s `holds()` applies; it is written again
  # here only because the counts aggregate to the department and carry no
  # patient, so the patient-level count cannot read them. A test in
  # `test-calc-api-table-contributors.R` pins the two on the number of
  # departments each names per row, which a predicate change that alters that
  # count makes disagree.
  resistance_test_row_entries <- function() {
    resistant_3gcr <- detections$applies_3gcr & detections$resistant_3gcr
    resistant_car <- resistant_3gcr &
      detections$applies_car & detections$resistant_car
    held <- function(abr, cond) {
      applicable <- detections[[paste0("applies_", abr)]]
      switch(
        cond,
        routine = applicable,
        if_3gcr = applicable & resistant_3gcr,
        `if_3gcr&car` = applicable & resistant_car)
    }
    # The contributors of a row whose detections are all resistant and come from
    # few departments say how many found the resistance.
    few <- .few_resistant_test_rows(
      get_resistance_test_counts(x, use_cache = use_cache))
    purrr::pmap(dplyr::mutate(resistance_test_rows, few = few), \(abr, cond, few) {
      keep <- held(abr, cond)
      entry("resistance_test_rate_table",
            if (few) NA else count_departments(detections$department_key[keep]),
            if (few) NA else length(unique(det_patient[keep])),
            abr = abr, row = cond)
    })
  }

  # The resistance-rate tables' rows, one node per category: the count reads
  # the block members of its own layout (`.resistance_block_members()`), the
  # one frame the tables divide, so each node's contributors are its members'
  # departments and the patients of its members' events.
  resistance_rate_entries <- function(rows, table) {
    in_tree <- detections[detections$in_tree, , drop = FALSE]
    entries <- list()
    for (category in infectious_agent_resistance_categories) {
      members <- .resistance_block_members(in_tree, category, rows)
      for (node in intersect(members$node_id,
                             agent_rows[[rows]]$blocks[[category]])) {
        node_events <- members$event_key[members$node_id == node]
        entries[[length(entries) + 1L]] <- entry(
          table,
          count_departments(members$department_key[members$node_id == node]),
          length(unique(
            det_patient[match(unique(node_events), detections$event_key)])),
          abr = category, row = as.character(node))
      }
    }
    entries
  }

  # The per-row entries of one density table of §13.8.5: a Total per
  # resistance category, whose leave-out the completeness counts record, and
  # one per node, whose leave-out the resistance rates' `untested` marks.
  density_entries <- function(rows, table) {
    tbl <- get_abr_infection_rate_table(
      x, use_cache = use_cache, include_quartiles = FALSE, rows = rows)
    # The leave-out reads the detections the table reads, those of the stays
    # whose patient-days are known.
    untested <- get_infectious_agent_resistance_rates(
      x_days, rows = rows, use_cache = use_cache)$rows
    untested <- untested[untested$untested, , drop = FALSE]
    leave_out <- .routine_untested(
      get_resistance_test_counts(x_days, use_cache = use_cache))
    # The table's own entry keeps the plain rule: every department with
    # patient-days stands in some row's denominator.
    entries <- list(entry(table, count_departments(days_departments),
                          patients_in(days_departments)))
    totals <- tbl[is.na(tbl$node_id), ]
    for (i in seq_len(nrow(totals))) {
      category <- as.character(totals$abr[i])
      keep <- setdiff(
        days_departments,
        unique(leave_out$department_key[leave_out$abr == category]))
      entries[[length(entries) + 1L]] <-
        entry(table, count_departments(keep), patients_in(keep),
              abr = category, row = "Total")
    }
    nodes <- tbl[!is.na(tbl$node_id), ]
    for (i in seq_len(nrow(nodes))) {
      category <- as.character(nodes$abr[i])
      node <- as.character(nodes$node_id[i])
      if (!node %in% agent_rows[[rows]]$blocks[[category]])
        next
      keep <- setdiff(
        days_departments,
        unique(untested$department_key[
          untested$abr == category & untested$node_id == node]))
      entries[[length(entries) + 1L]] <-
        entry(table, count_departments(keep), patients_in(keep),
              abr = category, row = node)
    }
    entries
  }

  # The SSI rate table's per-row entries, one per row: each row divides its own
  # procedure scope, so it carries that scope's departments and patients, keyed by
  # the row's `row_id`. The whole table is the overall row's scope, carried in the
  # table's own entry above (§13.1.6).
  ssi_row_entries <- function() {
    lapply(seq_len(nrow(ssi_contrib)), function(i) entry(
      "ssi_rate_table", ssi_contrib$n_departments[[i]],
      ssi_contrib$n_patients[[i]], row = ssi_contrib$row_id[[i]]))
  }

  dplyr::bind_rows(c(
    list(
      entry("usage_density_rate_table", count_departments(usage_departments),
            n_usage_patients),
      entry("patients_exposed_table", n_pop_departments, n_pop_patients),
      entry("antibiotic_utilization_table", n_util_departments,
            n_util_patients),
      entry("surgery_rate_table", n_pop_departments, n_pop_patients),
      entry("ssi_rate_table", ssi_whole$n_departments[[1]],
            ssi_whole$n_patients[[1]]),
      entry("incidence_density_rate_table",
            count_departments(days_departments),
            patients_in(days_departments)),
      entry("dev_ass_incidence_density_rate_table",
            count_departments(device_departments), n_device_patients),
      entry("infectious_agent_detection_rate_per_agent_table",
            n_confirmed_departments, n_confirmed_patients),
      entry("infectious_agent_detection_rate_per_agent_ontology_table",
            n_confirmed_departments, n_confirmed_patients)),
    density_entries("groups", "abr_infection_rate_table"),
    density_entries("ontology", "abr_infection_rate_ontology_table"),
    list(
      entry("infectious_agent_resistance_rate_table",
            resistance_groups[["departments"]],
            resistance_groups[["patients"]]),
      entry("infectious_agent_resistance_rate_ontology_table",
            resistance_ontology[["departments"]],
            resistance_ontology[["patients"]]),
      entry("secondary_bsi_rate_table", n_sec_departments, n_sec_patients),
      entry("infectious_agent_detection_rate_per_inf_type_table",
            n_inf_type_departments, n_inf_type_patients),
      entry("resistance_test_rate_table", n_test_departments,
            n_applicable_patients)),
    shared_rows("patients_exposed_table", exposed_rows,
                n_pop_departments, n_pop_patients),
    shared_rows("surgery_rate_table", surgery_rows,
                n_pop_departments, n_pop_patients),
    shared_rows("incidence_density_rate_table", incidence_rows,
                count_departments(days_departments),
                patients_in(days_departments)),
    agent_entries("groups", "infectious_agent_detection_rate_per_agent_table"),
    agent_entries("ontology",
                  "infectious_agent_detection_rate_per_agent_ontology_table"),
    usage_row_entries(),
    utilization_row_entries(),
    device_row_entries(),
    ssi_row_entries(),
    secondary_bsi_row_entries(),
    inf_type_row_entries(),
    resistance_test_row_entries(),
    resistance_rate_entries(
      "groups", "infectious_agent_resistance_rate_table"),
    resistance_rate_entries(
      "ontology", "infectious_agent_resistance_rate_ontology_table"))) |>
    cache(x, cache_key)
}

# ---- Internal helpers -----------------------------------------------------

# The findings that name an infectious agent. "Not listed" (`Id` 0),
# "Unidentifiable" (`Id` 3561), and a code the infectious-agent list lacks
# name one; a slot that holds only a companion value (the source, the
# "recovered multiple times" item, a resistance category, or a free-text name,
# which the import moves to `unknownPathogenNames`) yields a finding without a
# `pathogen_key`, which names none and enters no figure.
.findings_naming_infectious_agent <- function(findings)
  dplyr::filter(findings, !is.na(.data$pathogen_key))

# Each sepsis of `x` by `event_key` with its `kind` for the incidence-density
# table:
# The form's single culture item "No positive blood culture" is a `TRUE_ONLY`
# data element the import stores as `TRUE` or `NA`: `kind` is `bsi_clinical`
# where it is checked — the recorded culture-negative, which is also how a
# blood culture without result reads, the form not telling the two apart. Of
# the culture-positive sepses, `kind` is `bsi_recognized` where an own slot
# (`secondary_bsi` FALSE) names an agent the infectious-agent list carries
# unflagged, again `bsi_recognized` where one holds a code the list lacks —
# an agent it cannot classify is a recognized pathogen —,
# `bsi_commensal` where an own slot names one the list flags as a common
# commensal and none it carries unflagged or lacks, and otherwise again
# `bsi_recognized`, the culture positive without an agent named at all.
# `unclassified` is TRUE whenever the culture is positive and the sepsis
# names no agent the list carries unflagged, yet either holds a code the list
# lacks or names none: the recognized-pathogen count then holds sepses the
# list's flags say nothing about. "Not listed" and "Unidentifiable" the list
# carries unflagged, so they name a recognized pathogen and classify. An
# event without a sepsis form row reads as a form with the item blank, and a
# dataset whose forms carry no such item classifies every sepsis as having a
# positive culture.
.bsi_infection_kinds <- function(x) {
  named_own <- classify_infectious_agent_findings(x$infectiousAgentFindings) |>
    dplyr::filter(.data$secondary_bsi %in% FALSE) |>
    dplyr::mutate(
      known = .data$pathogen_key %in%
        internal_infectious_agent_classification$input_id) |>
    dplyr::group_by(.data$event_key) |>
    dplyr::summarise(
      names_known_unflagged = any(.data$known & !.data$common_commensal),
      names_known_flagged = any(.data$known & .data$common_commensal),
      names_unlisted = any(!.data$known),
      .groups = "drop")
  no_pos <- if ("no_pos_culture" %in% names(x$sepsisData))
    dplyr::select(x$sepsisData, "event_key", "no_pos_culture") else
    tibble::tibble(event_key = integer(), no_pos_culture = logical())
  x$events |>
    dplyr::filter(.data$event_type_key == "bsi") |>
    dplyr::select("event_key") |>
    dplyr::left_join(no_pos, dplyr::join_by("event_key")) |>
    dplyr::left_join(named_own, dplyr::join_by("event_key")) |>
    dplyr::mutate(
      names_known_unflagged = dplyr::coalesce(.data$names_known_unflagged, FALSE),
      names_known_flagged = dplyr::coalesce(.data$names_known_flagged, FALSE),
      names_unlisted = dplyr::coalesce(.data$names_unlisted, FALSE),
      culture_positive = !dplyr::coalesce(.data$no_pos_culture, FALSE),
      kind = dplyr::case_when(
        !.data$culture_positive ~ "bsi_clinical",
        .data$names_known_unflagged ~ "bsi_recognized",
        .data$names_unlisted ~ "bsi_recognized",
        .data$names_known_flagged ~ "bsi_commensal",
        .default = "bsi_recognized"),
      unclassified = .data$culture_positive & !.data$names_known_unflagged &
        (.data$names_unlisted | !.data$names_known_flagged)) |>
    dplyr::select("event_key", "kind", "unclassified")
}

# Each NEC of `x` by `event_key` with its `kind` for the incidence-density
# table:
# `kind` is `nec_surgical` where the form notes bowel necrosis, intestinal
# pneumatosis with a surgical finding, or pneumoperitoneum, and `nec_medical`
# otherwise, pneumatosis on imaging alone among the rest; a blank reads as
# absent, and a dataset whose forms carry none of the three items classifies
# every NEC medical.
.nec_infection_kinds <- function(x) {
  surgical_items <- c("bowel_necrosis", "pneumatosis_intestinalis_surg",
                      "pneumoperitoneum")
  held <- intersect(surgical_items, names(x$necData))
  surgical <- if (length(held) > 0L)
    x$necData |>
      dplyr::mutate(
        event_key = .data$event_key,
        surgical = dplyr::if_any(
          tidyselect::all_of(held), \(v) v %in% TRUE),
        .keep = "none") else
    tibble::tibble(event_key = integer(), surgical = logical())
  x$events |>
    dplyr::filter(.data$event_type_key == "nec") |>
    dplyr::select("event_key") |>
    dplyr::left_join(surgical, dplyr::join_by("event_key")) |>
    dplyr::mutate(
      kind = dplyr::if_else(
        dplyr::coalesce(.data$surgical, FALSE),
        "nec_surgical", "nec_medical")) |>
    dplyr::select("event_key", "kind")
}

# The patients of `x` who hold an infection with a time-dependent risk that
# counts as severe for the report — a sepsis or a pneumonia — once each,
# however many they hold; NEC alone counts none.
.get_severe_infection_patient_count <- function(x, use_cache = TRUE) {
  cache_key <- "severe_infection_patient_count"
  if (use_cache && !is.null(r <- get_cached(x, cache_key)))
    return(r)
  x$events |>
    dplyr::filter(.data$event_type_key %in% c("bsi", "hap")) |>
    dplyr::summarise(
      n = dplyr::n_distinct(.data$patient_key), .groups = "drop") |>
    dplyr::pull(.data$n) |>
    cache(x, cache_key)
}

# The slot `n_patients_without_birth_weight` of a calculated dataset, in a list
# to splice: how many of the records that `n_patients` counts have no recorded
# birth weight (§13.2). A dataset over a birth-weight class or gestational-age
# range has no such slot: a class holds no such record by its bounds, so that a
# 0 would say nothing, and beside a range's `n_patients` the count would give
# the number of records in a figure of birth weights that the range withholds
# (§13.11.2).
.patients_without_birth_weight_slot <- function(x) {
  if (.import_has_range_bound(x))
    return(list())
  list(n_patients_without_birth_weight = sum(is.na(x$patients$birth_weight)))
}

# The secondary-BSI item of the NEC, pneumonia, and SSI forms by event
# (`event_key`, `sec_bsi`), as the stored option code: "1" Yes, "0" No, "-1"
# No follow-up. Where the dataset stores the SSI attribution, the carried
# SSI's own answer stands here too, as its form left the dataset with its
# stay; a key of a real event is never among them.
.secondary_bsi_answers <- function(x) {
  carry <- .ssi_carry_events(x)
  dplyr::bind_rows(
    tibble::tibble(event_key = integer(), sec_bsi = character()),
    purrr::map(
      list(x$necData, x$pneumoniaData, x$ssiData),
      \(d) if ("sec_bsi" %in% names(d))
        tibble::tibble(
          event_key = d$event_key,
          sec_bsi = as.character(d$sec_bsi))),
    if (!is.null(carry) && nrow(carry))
      tibble::tibble(event_key = carry$event_key, sec_bsi = carry$sec_bsi))
}

# How each infection of `x` records its infectious agents, by `event_key`,
# from one reading of its form: whether the form asks for its own slots
# (`primary_counts`) and for its secondary-BSI slots (`secondary_counts`),
# which every infectious-agent table counts by; and, for the table by
# infection type, whether the site of a primary sepsis/BSI, pneumonia, or SSI
# was tested microbiologically (`tested`) and whether its test was positive
# with an infectious agent named in an own slot, one with `secondary_bsi`
# FALSE (`positive`). Each form item is read as its stored option code ("1"
# Yes, positive; "0" No, negative; "-1" Not tested or No follow-up); a blank
# item counts as not tested, and an event without a form row has every item
# blank. The pneumonia stage makes its test compulsory, and the program rules
# make the culture at the SSI's depth mandatory, so a blank occurs only on a
# form not completed or one stored without the client.
#
# The slots the form asks for, cases 1 to 4, those the program rules of the
# NEOIPC_CORE program show, whatever else the form records:
#   1. a sepsis form's slots unless it is recorded culture-negative
#      (NEOIPC_BSI_IF_NO_POS_CULTURE), a blank item counting as not;
#   2. a pneumonia's own slots where its test is positive
#      (NEOIPC_HAP_MIBI_TEST_RESULT_VAL_NO_VAL_OR_0);
#   3. an SSI's own slots where the culture of any depth is positive
#      (NEOIPC_SSI_NO_MIBI_RESULT_AVAILABLE, on the value
#      NEOIPC_SSI_SET_AGENTS_IDENTIFIED_FROM_ANY_SITE assigns), whichever
#      depth the infection type records, and whether or not the SSI was
#      followed up for a secondary BSI;
#   4. the secondary-BSI slots of a NEC, pneumonia, or SSI where the
#      follow-up is answered Yes, the answer that records a secondary BSI
#      (NEOIPC_NEC_SEC_BSI_VAL_NO_VAL_OR_0, NEOIPC_HAP_SEC_BSI_VAL_NO_VAL_OR_0,
#      NEOIPC_SSI_NO_SEC_BSI).
# Tracker Capture hides a section the rules hide whatever its fields hold,
# keeping their values. A field the rules hide it blanks, with a notice, on a
# form the user can edit, whatever section holds the field, and saves the
# blank without running the rules again; on a form it does not let the user
# edit, such as a completed one, it keeps the value and shows the field,
# unless a hidden section holds it. The Capture app assigns a field the rules
# hide the empty value. The rules hide a sepsis form's slots (case 1) as a
# section alone, so a sepsis form recorded culture-negative keeps its
# infectious agents. They hide a pneumonia's own slots (case 2) as a section,
# and by the same rule the field of its slot 1's infectious agent,
# NEOIPC_HAP_PATHOGEN_1; they hide slots 2 and 3 field by field once slot 1
# is blank (NEOIPC_HAP_AGENT_1_IF_EMPTY), which Tracker Capture therefore
# blanks only when it next runs the rules on the form. They hide an SSI's own
# slots (case 3) and its secondary-BSI slots both as sections and field by
# field, and a pneumonia's or NEC's secondary-BSI slots field by field. An
# infectious agent in a pneumonia's or NEC's secondary-BSI slot under an
# answer other than Yes was therefore stored where no client blanked it, as
# by an import; it contradicts the answer, and validation rule 55 reports it
# as an error, so only an exception or `include_invalid_patients = TRUE`
# brings it here. An infectious agent in a slot the form does not ask for,
# which reconciliations 5 and 6 and validation rule 55 remove only in part,
# counts for nothing, so that every infection a numerator counts is in its
# denominator.
#
# Tested and positive:
#   1. A sepsis/BSI's `tested` is `NA`: the form's single item "No positive
#      blood culture" (`no_pos_culture`) cannot tell a culture never taken
#      from a negative one. It is positive where an own slot the form asks for
#      (case 1) names an infectious agent.
#   2. A pneumonia is tested where its `microbiological_test_result` is
#      positive or negative, and positive where an own slot the form asks for
#      (case 2, the test positive) names an infectious agent.
#   3. An SSI is tested where the culture at the depth its `infection_type`
#      records is positive or negative, and positive where that culture is
#      positive and an own slot names an infectious agent; an SSI without an
#      infection type is not tested. The form asks for the own slots where
#      the culture of any depth is positive (case 3), so an infectious agent
#      there makes the SSI positive only with its own depth's culture
#      positive.
# The test item, not the slots alone, decides `positive`, since an
# infectious agent can stay in an own slot the form no longer asks for: in a
# sepsis form's slots, in a pneumonia's slots 2 and 3 until Tracker Capture
# next runs the rules on the form, or in a field no client blanked; only
# reconciliation 6 removes such infectious agents, from a sepsis form recorded
# culture-negative that it repairs. A secondary-BSI slot makes no infection
# positive; the secondary-BSI rate counts it, and the follow-up for a
# secondary BSI decides neither `tested` nor `positive`.
.infectious_agent_recording <- function(x) {
  named <- .findings_naming_infectious_agent(x$infectiousAgentFindings)
  own <- named$event_key[named$secondary_bsi %in% FALSE]

  # A carried SSI's own-slot answer stands on its stored attribution row,
  # its findings having left with the form's stay; its form fields enter the
  # table below with it, so its culture and answer read as the form recorded
  # them.
  rows <- .ssi_attrib_rows(x)
  carry <- if (is.null(rows)) NULL else rows[rows$from_other_period, ]
  if (!is.null(carry) && nrow(carry))
    own <- c(own, carry$event_key[carry$named_own_agent])

  form_items <- function(d, items)
    tibble::as_tibble(d)[c("event_key", intersect(items, names(d)))] |>
    dplyr::mutate(dplyr::across(tidyselect::where(is.factor), as.character))

  forms <- dplyr::bind_rows(
    tibble::tibble(
      event_key = integer(),
      no_pos_culture = logical(),
      sec_bsi = character(),
      microbiological_test_result = character(),
      infection_type = character(),
      organisms_superf = character(),
      organisms_deep = character(),
      organisms_organ = character()),
    form_items(x$sepsisData, "no_pos_culture"),
    form_items(x$necData, "sec_bsi"),
    form_items(x$pneumoniaData, c("sec_bsi", "microbiological_test_result")),
    form_items(
      x$ssiData,
      c("sec_bsi", "infection_type", "organisms_superf", "organisms_deep",
        "organisms_organ")),
    if (!is.null(carry) && nrow(carry))
      tibble::tibble(
        event_key = carry$event_key,
        sec_bsi = as.character(carry$sec_bsi),
        infection_type = as.character(carry$infection_type),
        organisms_superf = as.character(carry$organisms_superf),
        organisms_deep = as.character(carry$organisms_deep),
        organisms_organ = as.character(carry$organisms_organ)))

  ev <- x$events |>
    dplyr::filter(.data$event_type_key %in% c("bsi","nec","hap","ssi")) |>
    dplyr::select("event_key", "event_type_key")
  if (!is.null(carry) && nrow(carry))
    ev <- dplyr::bind_rows(
      ev,
      tibble::tibble(
        event_key = carry$event_key,
        event_type_key = factor(
          "ssi", levels = levels(x$events$event_type_key))))
  ev |>
    dplyr::left_join(forms, dplyr::join_by("event_key")) |>
    dplyr::mutate(
      type = as.character(.data$event_type_key),
      test_result = dplyr::case_when(
        .data$type == "hap" ~ .data$microbiological_test_result,
        .data$type == "ssi" & .data$infection_type %in% "1" ~
          .data$organisms_superf,
        .data$type == "ssi" & .data$infection_type %in% "2" ~
          .data$organisms_deep,
        .data$type == "ssi" & .data$infection_type %in% "3" ~
          .data$organisms_organ),
      primary_counts = dplyr::case_when(
        .data$type == "bsi" ~ !dplyr::coalesce(.data$no_pos_culture, FALSE),
        .data$type == "hap" ~ .data$microbiological_test_result %in% "1",
        .data$type == "ssi" ~
          .data$organisms_superf %in% "1" |
          .data$organisms_deep %in% "1" |
          .data$organisms_organ %in% "1",
        .default = FALSE),
      secondary_counts = .data$type != "bsi" & .data$sec_bsi %in% "1",
      tested = dplyr::if_else(
        .data$type == "bsi",
        NA,
        .data$test_result %in% c("1", "0")),
      positive = .data$primary_counts & .data$event_key %in% own &
        (.data$type != "ssi" | .data$test_result %in% "1")) |>
    dplyr::select(
      "event_key", "primary_counts", "secondary_counts", "tested", "positive")
}

# The findings of `x` that the infectious-agent tables count: those that name
# an infectious agent in a slot the form asks for (see
# `.infectious_agent_recording()`), classified by
# `classify_infectious_agent_findings()`, one row per slot, and the findings
# the stored attribution carries (`.ssi_carried_findings()`), which take the
# same path from here. Two slots of one infection may name one infectious
# agent; the tables count it once per infection, by its `concept_key`.
.counted_infectious_agent_findings <- function(x) {
  findings <- x$infectiousAgentFindings
  carry <- .ssi_carried_findings(x)
  if (!is.null(carry) && nrow(carry))
    findings <- dplyr::bind_rows(findings, carry)
  classify_infectious_agent_findings(findings) |>
    dplyr::inner_join(
      .infectious_agent_recording(x) |>
        dplyr::select("event_key", "primary_counts", "secondary_counts"),
      dplyr::join_by("event_key")) |>
    dplyr::filter(
      (.data$secondary_bsi %in% FALSE & .data$primary_counts) |
        (.data$secondary_bsi %in% TRUE & .data$secondary_counts)) |>
    dplyr::select(!c("primary_counts", "secondary_counts"))
}

# The findings that name an infectious agent (see
# `.findings_naming_infectious_agent()`), each with what the bundled
# infectious-agent list says of its code: `concept_key`, the code of the
# concept the code names, a synonym standing for its concept and a code the
# list lacks for itself; `in_tree`, whether the code has a place among the
# tables' rows, which "Not listed", "Unidentifiable", and a code the list lacks
# have not, so that they count in a table's Total only; `common_commensal` and
# the five `applies_*` flags, `FALSE` for a code the list lacks, which counts
# as a recognized pathogen and as an infectious agent to which no resistance
# category applies; and `gram_reaction` and `oxygen_requirement`, `NA` outside
# the bacteria. The findings' own columns stay as they are.
classify_infectious_agent_findings <- function(findings) {
  classification <- internal_infectious_agent_classification
  flags <- c("common_commensal", "applies_3gcr", "applies_car", "applies_cor",
             "applies_mrsa", "applies_vre")
  .findings_naming_infectious_agent(findings) |>
    dplyr::left_join(
      classification[c("input_id", "output_id", flags, "gram_reaction",
                       "oxygen_requirement")],
      dplyr::join_by("pathogen_key" == "input_id")) |>
    dplyr::mutate(
      concept_key = dplyr::coalesce(.data$output_id, .data$pathogen_key),
      in_tree = .data$pathogen_key %in% internal_infectious_agent_closure$input_id,
      dplyr::across(tidyselect::all_of(flags), \(v) dplyr::coalesce(v, FALSE))) |>
    dplyr::select(!"output_id")
}

# The suffix of the `node_id` of a residual row, which counts the infectious
# agents recorded at its parent's node where that node has nodes beneath it.
infectious_agent_residual_suffix <- "~n.o.s."

# The sibling order of the infectious-agent tables' rows: `rate` descending,
# ties by `group` and `node_id`, a residual row last among its siblings, and the
# row that stands for those a reference leaves out after it (`kind`,
# `.infectious_agent_row_kind()`). A
# row without a rate — one whose rate a withheld mark blanked — stands after
# every row that has one, ordered among such rows by label and `node_id`. The
# build's layout and the re-ordering after a withheld mark share this one
# comparator, so the order a table carries after the marks is always the order
# the figures now printed give.
.infectious_agent_sibling_order <- function(rate, kind, group, node_id)
  order(kind, is.na(rate), -rate, group, node_id,
        method = "radix", na.last = FALSE)

# The rows of the tree `nodes` (the layout columns `node_id` and `parent_id`,
# `group`, and the order inputs the comparator reads: the rate `value`, and
# `kind`) in pre-order, siblings in the comparator's order: every child
# follows its parent. A parent whose sibling set was re-ordered carries its
# children with it, in the same order they stand in now.
.infectious_agent_tree_preorder <- function(nodes) {
  if (nrow(nodes) == 0L)
    return(integer())
  sibs <- .infectious_agent_sibling_order(nodes$value, nodes$kind,
                                          nodes$group, nodes$node_id)
  nodes <- nodes[sibs, , drop = FALSE]
  parent <- match(nodes$parent_id, nodes$node_id)
  top <- is.na(parent)
  children <- split(
    which(!top),
    factor(nodes$parent_id[!top], levels = unique(nodes$parent_id[!top])))
  visited <- integer()
  visit <- function(i) {
    visited <<- c(visited, i)
    for (child in children[[nodes$node_id[i]]])
      visit(child)
  }
  for (i in which(top))
    visit(i)
  # `visited` counts the rows of the comparator-sorted table; the caller
  # indexes the table as it stands, so the positions carry back through the
  # sort.
  sibs[visited]
}

# The rows of the version `rows` in which each row of `agents` (classified
# findings in the tree, with `concept_key`, `gram_reaction`, and
# `oxygen_requirement`) counts, one row per agent and row, with the row's
# `node_id` beside the agents' columns, among the rows `nodes` (`node_id`s,
# every row of the version where `NULL`): every node on its concept's path in
# the bundled closure; over the full ontology also the residual row of the
# node it is recorded at, its deepest, where that node has a node beneath it
# among `nodes` in the bundled tree; and over the reporting groups also a
# summary row for the value of each attribute the agent has, keyed
# `<attribute>|<value>`. An agent's rows, its residual row included, thus
# depend on the bundle and on where the agent is recorded, not on the other
# agents, so that a department's dataset and a reference that holds it give
# an agent the same rows.
.infectious_agent_memberships <- function(agents, rows, nodes = NULL) {
  closure <- internal_infectious_agent_closure
  closure <- closure[closure$version == rows, c("input_id", "node_id", "depth")]
  # A grouped `mutate()` is not used: over the closure's thousands of codes,
  # each its own group, its per-group data mask costs more than ten times
  # what `ave()` does, for every resistance category.
  closure$recorded <-
    closure$depth == stats::ave(closure$depth, closure$input_id, FUN = max)
  tree_nodes <- internal_infectious_agent_nodes
  tree_nodes <- tree_nodes[tree_nodes$version == rows, ]
  if (!is.null(nodes)) {
    closure <- closure[closure$node_id %in% nodes, ]
    tree_nodes <- tree_nodes[tree_nodes$node_id %in% nodes, ]
  }
  tree <- agents |>
    dplyr::inner_join(
      closure,
      dplyr::join_by("concept_key" == "input_id"),
      relationship = "many-to-many")

  if (rows == "ontology") {
    with_nodes_beneath <- unique(tree_nodes$parent_id)
    tree <- dplyr::bind_rows(
      tree,
      tree |>
        dplyr::filter(.data$recorded, .data$node_id %in% with_nodes_beneath) |>
        dplyr::mutate(
          node_id = paste0(.data$node_id, infectious_agent_residual_suffix)))
    return(dplyr::select(tree, !c("depth", "recorded")))
  }

  attributes <- unique(internal_infectious_agent_attribute_values$attribute)
  summary <- purrr::map(attributes, \(attribute)
    agents |>
      dplyr::filter(!is.na(.data[[attribute]])) |>
      dplyr::mutate(node_id = paste0(attribute, "|", .data[[attribute]]))) |>
    purrr::list_rbind()
  if (!is.null(nodes))
    summary <- summary[summary$node_id %in% nodes, ]
  dplyr::bind_rows(dplyr::select(tree, !c("depth", "recorded")), summary)
}

# The rows a block of the resistance category `category` can have in the
# version `rows`, as `node_id`s: the nodes on the bundled paths of the `Id`s
# to which the list applies the category, and over the reporting groups the
# summary rows of the attribute values those `Id`s have. They come from the
# bundle, not from a dataset, so that a node is a row of a department's block
# and of a reference's alike.
.infectious_agent_block_nodes <- function(category, rows) {
  classification <- internal_infectious_agent_classification
  applicable <- classification$input_id[
    classification[[paste0("applies_", category)]]]
  closure <- internal_infectious_agent_closure
  closure <- closure[closure$version == rows &
                       closure$input_id %in% applicable, ]
  nodes <- unique(closure$node_id)
  if (rows == "ontology")
    return(nodes)

  applicable <- classification[
    classification$input_id %in% closure$input_id, ]
  attributes <- unique(internal_infectious_agent_attribute_values$attribute)
  c(nodes,
    unlist(lapply(attributes, \(attribute) {
      values <- unique(applicable[[attribute]])
      paste0(attribute, "|", values[!is.na(values)], recycle0 = TRUE)
    })))
}

# The least number of departments that found an infectious agent of a row for a
# reference to show the row (§13.8.2).
infectious_agent_minimum_departments <- 3L

# The suffix of the `node_id` of the row that stands for the rows a reference
# leaves out beneath the node of its parent (`.reference_agent_rows()`).
infectious_agent_not_shown_suffix <- "~not_shown"

# The place of the rows `node_id` among their siblings, which stand by their
# rates: 0 for a node, 1 for a residual row, last among them, and 2 for the row
# that stands for those a reference leaves out, after it.
.infectious_agent_row_kind <- function(node_id) {
  node_id <- dplyr::coalesce(as.character(node_id), "")
  endsWith(node_id, infectious_agent_residual_suffix) +
    2L * endsWith(node_id, infectious_agent_not_shown_suffix)
}

# The node a row's `node_id` names, that of its parent for a residual row and for
# the row that stands for the rows left out, empty for the latter at the top.
.infectious_agent_row_node <- function(node_id)
  sub("~(n\\.o\\.s\\.|not_shown)$", "", node_id)

# The rows whose infectious agents a reference of `x` shows in the version `rows`
# of its tables, so that single departments stay protected (§13.8.2): those of at
# least `infectious_agent_minimum_departments` departments in which an infectious
# agent of the row was found, over all infection types. A list:
#   * `shown`: the `node_id`s of these rows, the residual and the summary rows
#     among them. The parent of a row that is shown is shown.
#   * `not_shown`: for each node beneath which rows are left out, and for the top
#     level (`node_id` "~not_shown"), the row that stands for them: its `node_id`
#     and the infections `n` with an infectious agent in one of them.
#   * `blocks`: for each resistance category, the `node_id`s among `shown` of which
#     as many departments found an infectious agent that the list applies the
#     category to.
#   * `categories`: the resistance categories that apply to an infectious agent
#     found in as many departments, which a category's own figures name. "Not
#     listed" and the like count for none, since the Total states their number.
#   * `few_resistant`: for each resistance category, the rows of its block, "Total"
#     for its Total, in which fewer departments, but some, found the resistance.
.reference_agent_rows <- function(x, rows, use_cache = TRUE) {
  cache_key <- paste0("reference_agent_rows_", rows)
  if (use_cache && !is.null(r <- get_cached(x, cache_key)))
    return(r)

  detections <- get_infectious_agent_detections(x, use_cache = use_cache)
  in_tree <- detections[detections$in_tree, ]
  enough <- \(department_keys) .known_department_count(department_keys) >=
    infectious_agent_minimum_departments
  in_enough <- function(members, found = TRUE) {
    rows <- tapply(members$department_key, members$node_id, enough)
    names(rows)[rows == found]
  }
  members <- .infectious_agent_memberships(in_tree, rows)
  tree <- .infectious_agent_shown_tree(
    members[!.is_summary_row(members$node_id), ], rows,
    in_enough(members))
  categories <- stats::setNames(nm = infectious_agent_resistance_categories)
  applicable <- lapply(
    categories, \(category) in_tree[in_tree[[paste0("applies_", category)]], ])
  list(
    shown = tree$shown,
    not_shown = tree$not_shown,
    blocks = lapply(categories, \(category) intersect(
      in_enough(.resistance_block_members(applicable[[category]], category,
                                          rows)),
      tree$shown)),
    categories = names(Filter(\(detected) enough(detected$department_key),
                              applicable)),
    few_resistant = lapply(categories, \(category) {
      resistant <- paste0("resistant_", category)
      found <- detections$department_key[detections[[resistant]]]
      members <- .resistance_block_members(in_tree, category, rows)
      c(if (length(found) > 0L && !enough(found)) "Total",
        in_enough(members[members[[resistant]], ], found = FALSE))
    })) |>
    cache(x, cache_key)
}

# `tbl`, a reference's table of resistances, whose rows `few` are those in which
# fewer than `infectious_agent_minimum_departments` departments, but some, found
# the resistance: `resistant_in_few_departments` says so, and the rows' measures
# but `keep` are empty (§13.8.2).
.blank_few_resistant <- function(tbl, few, keep) {
  layout <- c("abr", "cond", "level", "rank", "node_id", "parent_id", "group")
  for (column in setdiff(names(tbl), c(layout, keep)))
    tbl[[column]][few] <- NA
  dplyr::mutate(tbl, resistant_in_few_departments = few)
}

# Which rows of `resistance_test_rows` hold detections, all resistant, of fewer
# than `infectious_agent_minimum_departments` departments, by `counts`, the counts
# of `get_resistance_test_counts()` by department.
.few_resistant_test_rows <- function(counts) {
  departments <- purrr::pmap_int(resistance_test_rows, \(abr, cond)
    .known_department_count(
      counts$department_key[counts$abr == abr & counts$cond == cond]))
  held <- purrr::pmap_lgl(resistance_test_rows, \(abr, cond)
    any(counts$abr == abr & counts$cond == cond))
  resistance_test_rows$cond != "routine" & held &
    departments < infectious_agent_minimum_departments
}

# The rows of the tree among `shown`, and those that stand for the rest
# (`.reference_agent_rows()`). `members` holds an infectious agent of an infection
# (`event_key`) per row (`node_id`) that counts it. Over the full ontology, a row
# that stands for others could name the one infectious agent that the bundled tree
# leaves for it, if the rows beside it show all others: the row with the fewest
# infections beside it then joins those it stands for.
.infectious_agent_shown_tree <- function(members, rows, shown) {
  nodes <- internal_infectious_agent_nodes
  nodes <- nodes[nodes$version == rows, ]
  tree <- dplyr::summarise(
    members, n = dplyr::n_distinct(.data$event_key), .by = "node_id") |>
    dplyr::mutate(
      node = .infectious_agent_row_node(.data$node_id),
      parent_id = dplyr::if_else(
        .infectious_agent_row_kind(.data$node_id) == 1L, .data$node,
        nodes$parent_id[match(.data$node, nodes$node_id)]))
  # The rows of a code of the bundle, the deepest of which names the infectious
  # agent.
  paths <- internal_infectious_agent_closure
  paths <- paths[paths$version == rows, ]
  named <- paths[order(paths$depth, decreasing = TRUE), ]
  named <- named[!duplicated(named$input_id), ]
  # How many infectious agents of the bundle lie beneath the node `parent` and in
  # none of the rows shown there.
  could_stand_for <- function(parent) {
    beneath <- if (is.na(parent)) named$input_id else
      paths$input_id[paths$node_id == parent]
    beside <- tree$node_id[tree$parent_id %in% parent & tree$node_id %in% shown]
    residual <- paste0(parent, infectious_agent_residual_suffix) %in% beside
    left <- named[named$input_id %in% setdiff(
      beneath, paths$input_id[paths$node_id %in% beside]), ]
    dplyr::n_distinct(left$node_id[!(residual & left$node_id %in% parent)])
  }

  repeat {
    out <- tree[!tree$node_id %in% shown &
                  (is.na(tree$parent_id) | tree$parent_id %in% shown), ]
    beside <- tree[tree$node_id %in% shown &
                     tree$parent_id %in% out$parent_id, ]
    alone <- if (rows == "ontology")
      Filter(\(parent) could_stand_for(parent) < 2L, unique(beside$parent_id))
    if (length(alone) == 0L)
      break
    beside <- beside[beside$parent_id %in% alone[[1L]], ]
    joins <- beside$node_id[order(beside$n, beside$node_id)][[1L]]
    # The row leaves with those beneath it.
    repeat {
      shown <- setdiff(shown, joins)
      joins <- tree$node_id[tree$node_id %in% shown & !is.na(tree$parent_id) &
                              !tree$parent_id %in% shown]
      if (length(joins) == 0L)
        break
    }
  }
  list(
    shown = shown,
    not_shown = members |>
      dplyr::inner_join(out[c("node_id", "parent_id")],
                        dplyr::join_by("node_id")) |>
      dplyr::summarise(n = dplyr::n_distinct(.data$event_key),
                       .by = "parent_id") |>
      dplyr::mutate(
        node_id = paste0(dplyr::coalesce(.data$parent_id, ""),
                         infectious_agent_not_shown_suffix),
        n = .data$n,
        .keep = "none"))
}

# The order and labels of the rows `rates` holds (`node_id`, and `rate`, by
# which siblings are ordered) in the version `rows`: over the reporting
# groups, first the summary block, a row per attribute value in the
# classification's order of the attributes and their values; then the tree
# in pre-order, siblings by `rate`, descending, ties by label and `node_id`,
# a residual row last among its siblings, and the row that stands for those a
# reference leaves out after it. Returns `level` (1 for a summary
# row or a top-level node, one more for each node below), `rank` (the node's
# concept type, `NA` for a reporting group, a residual row, a row that stands
# for others, and a summary row), `node_id`, `parent_id` (`NA` for a top-level
# node and a summary row), and `group`, the row's label: the node's name, the
# parent's name followed by "n.o.s." for a residual row, "Further infectious
# agents, not shown" for one that stands for others, and the value's name for a
# summary row.
.infectious_agent_layout <- function(rates, rows) {
  values <- internal_infectious_agent_attribute_values
  summary <- tibble::tibble(
    level = 1L,
    rank = NA_character_,
    node_id = paste0(values$attribute, "|", values$key),
    parent_id = NA_character_,
    group = values$name)
  summary <- summary[summary$node_id %in% rates$node_id, ]

  nodes <- internal_infectious_agent_nodes
  nodes <- nodes[nodes$version == rows, ]
  tree <- rates[!rates$node_id %in% summary$node_id, ]
  kind <- .infectious_agent_row_kind(tree$node_id)
  node <- match(.infectious_agent_row_node(tree$node_id), nodes$node_id)
  tree <- tibble::tibble(
    level = dplyr::coalesce(nodes$depth[node] + 1L, 0L) + (kind > 0L),
    rank = dplyr::if_else(kind > 0L, NA_character_, nodes$rank[node]),
    node_id = tree$node_id,
    parent_id = dplyr::if_else(kind > 0L, nodes$node_id[node],
                               nodes$parent_id[node]),
    group = dplyr::case_when(
      kind == 1L ~ paste(nodes$name[node], "n.o.s."),
      kind == 2L ~ "Further infectious agents, not shown",
      .default = nodes$name[node]),
    kind = kind,
    rate = tree$rate)
  if (nrow(tree) == 0L)
    return(dplyr::bind_rows(summary, tree[names(summary)]))

  dplyr::bind_rows(
    summary,
    tree[.infectious_agent_tree_preorder(
      tibble::tibble(
        node_id = tree$node_id,
        parent_id = tree$parent_id,
        group = tree$group,
        kind = tree$kind,
        value = tree$rate)),
      c("level", "rank", "node_id", "parent_id", "group")])
}

# The measures of a table's rows from cluster-level counts: `counts` holds
# one row per row key (the columns `by`), `department_key` - the cluster
# column, the departments of a reference table or the patients of a
# department's own one -, and, where `types` names infection types,
# `event_type_key`, with the row's events `n` and its denominator `total`
# there; a cluster or type without the row's denominator may be left out.
# `keys` holds the rows to return, in their order, a row without counts at 0
# over 0. Returns `keys` with `n`, `total`, and the wired figure of
# [.wired_rate_figure()] for the row's role - the reference's, pooled over
# the departments, with `include_quartiles`, or a department's own, clustered
# by its patients -, of the `interval`'s family: `pooled` (`NA` without a
# denominator), its limits `ci_lower` and `ci_upper`, and the other columns of
# [.wired_figure_row()]; with `include_quartiles`, the quartiles of
# `.department_quartiles()`, whose `denominator` is the kind of `total`; and
# for each infection type, the same columns suffixed `_<type>` over the
# type's counts. `outside` names,
# by the row key and `department_key`, the departments that leave a row's
# quartiles and its pooled figures alike, so that both describe one
# population. `basis` is the quantity the row's sparse flag tests, its effective count or
# its effective denominator (§13.1.2), passed to [.wired_rate_figure()].
# `network` gives a department's row what [.table_network()] does, called with
# the row's key and the suffix of its figure's columns, and `minimum`, called
# alike, the minimum of a figure whose interval has one of its own, as
# [.wired_rate_figure()] takes it: the figure then has the column
# `below_interval_minimum`, and shows no quartiles below that minimum.
.infectious_agent_rate_columns <- function(
    counts, keys, by, scale, interval = c("wilson", "poisson"),
    denominator = c("count", "days"), include_quartiles = FALSE,
    types = NULL, outside = NULL, basis, threshold = 16,
    network = \(key, suffix = "") NULL, minimum = \(key, suffix = "") NULL) {
  interval <- rlang::arg_match(interval)
  denominator <- rlang::arg_match(denominator)
  check_number_decimal(threshold, min = .Machine$double.eps)
  role <- if (include_quartiles) "reference" else "own"
  family <- if (interval == "wilson") "binomial" else "poisson"
  if (!is.null(outside))
    counts <- dplyr::anti_join(counts, outside,
                               by = c(by, "department_key"))

  measures <- function(d, suffix = "") {
    # A block whose keys are empty: no group to visit, but the caller needs
    # the columns to bind, so the measures come back as no rows of them.
    if (nrow(keys) == 0L)
      return(dplyr::bind_cols(
        keys,
        tibble::tibble(n = integer(0), total = integer(0)),
        .wired_rate_figure(0, 0, multiplier = scale, role = role,
                           cluster = 0L,
                           network = network(list(), suffix = suffix),
                           minimum = minimum(list(), suffix = suffix),
                           family = family, basis = basis,
                           threshold = threshold)[0, ]))
    per_cluster <- d |>
      dplyr::summarise(
        n = sum(.data$n),
        total = sum(.data$total),
        .by = tidyselect::all_of(c(by, "department_key")))
    keys |>
      dplyr::left_join(
        per_cluster,
        by = by,
        # A table's rows may legitimately carry an NA key (the antibiotic
        # utilization table's group of no ATC5 code): it is one row, so it
        # joins to its own counts like any other key.
        na_matches = "na") |>
      dplyr::mutate(
        # A row without any cluster's counts is empty, not unknown: it stands
        # at 0 over 0, as the key row says. A cluster that holds counts but
        # no known days keeps its total missing, and the row with it: that
        # says unknown days, not none (§13.2). The count distinguishes the
        # two NAs - a join miss brings no count, the sum of blank days
        # brings the cluster's own.
        .entered = !is.na(.data$n),
        n = dplyr::coalesce(.data$n, 0L)) |>
      dplyr::group_by(dplyr::across(tidyselect::all_of(by))) |>
      dplyr::group_map(\(rows, key) {
        # The printed count and denominator cover exactly the clusters the
        # figure stands on - those of a known denominator, as
        # [.wired_rate_figure()] takes them - so the row's own numbers read
        # back into its figure. Where none of them holds a denominator and a
        # cluster that holds counts left its days unknown, the denominator
        # stays missing with them; only a row with neither is empty at 0
        # (§13.2).
        known <- !is.na(rows$total)
        shown_total <- sum(rows$total[known])
        if (shown_total == 0 && any(rows$.entered & !known))
          shown_total <- NA_integer_
        dplyr::bind_cols(
          key,
          tibble::tibble(
            n = as.integer(sum(rows$n[known])),
            total = as.integer(shown_total)),
          # Every numerator here counts detections or infections, not days, so
          # the engine takes the row's design effect without one of its own as
          # 1 (§13.1.4 item 4).
          .wired_rate_figure(
            as.numeric(rows$n), as.numeric(rows$total),
            multiplier = scale, role = role, cluster = rows$department_key,
            network = network(key, suffix = suffix),
            minimum = minimum(key, suffix = suffix),
            over_days = denominator == "days",
            family = family, basis = basis, threshold = threshold))
      }) |>
      dplyr::bind_rows() |>
      # group_map gives back its groups in its own order; the table's rows
      # keep the order of the keys the caller gave.
      (\(rows) dplyr::left_join(keys, rows, by = by))()
  }

  r <- measures(counts)

  if (include_quartiles)
    r <- r |>
      dplyr::left_join(
        .department_quartiles(
          counts |>
            dplyr::summarise(
              events = sum(.data$n),
              denominator = sum(.data$total),
              .by = tidyselect::all_of(c(by, "department_key"))) |>
            dplyr::arrange(.data$department_key),
          # Without a figure to show them beside, the quartiles stay hidden.
          if (is.null(r[["below_interval_minimum"]])) r else
            dplyr::mutate(r, pooled = dplyr::if_else(
              .data$below_interval_minimum, NA_real_, .data$pooled)),
          by = by,
          scale = scale,
          denominator = denominator),
        by = by, na_matches = "na")

  for (type in types)
    r <- dplyr::bind_cols(
      r,
      measures(counts[counts$event_type_key %in% type, ],
               suffix = paste0("_", type)) |>
        dplyr::select(!tidyselect::all_of(by)) |>
        dplyr::rename_with(\(name) paste0(name, "_", type)))
  r
}

# The least denominator with which a department enters a row's quartiles, by
# the kind of denominator: 5 of a count, 50 of a day denominator.
quartile_minimum_denominator <- c(count = 5L, days = 50L)

# The least number of departments that enter a row with which it shows its
# quartiles. They are single departments' rates or lie between two, so that the
# departments' sizes and counts stay protected only among enough of them
# (§13.1.1).
quartile_minimum_departments <- 15L

# The quartiles of the departments' rates `events / exposure * scale` and their
# order-statistic intervals, as a reference stores them (§13.1.4 item 1).
.stored_quartiles <- function(events, exposure, scale) {
  q <- stats::quantile(events / exposure * scale, probs = quartile_probs,
                       names = FALSE)
  dplyr::bind_cols(
    tibble::tibble(q1 = q[1], q2 = q[2], q3 = q[3]),
    .order_statistic_quartile_ci(events, exposure, multiplier = scale)) |>
    dplyr::mutate(
      dplyr::across(tidyselect::all_of(c("q1", "q2", "q3")),
                    .stored_reference_value),
      dplyr::across(tidyselect::matches("^q[123]_ci_lower$"),
                    .stored_lower_limit),
      dplyr::across(tidyselect::matches("^q[123]_ci_upper$"),
                    .stored_upper_limit))
}

# The departments' quartiles of each row of a table, with their
# order-statistic intervals: `departments` holds one row per row key (the
# columns `by`) and department (`department_key`), with the department's
# `events` and `denominator` of the row, one without a key holding the stays
# recorded under no department, which enter none; `pooled` the rows, with
# their pooled rate
# `pooled` on the scale `scale`. A department enters a row's quartiles where
# its denominator of the row is positive and reaches the minimum
# `quartile_minimum_denominator` gives its kind (`denominator`), at a rate of
# 0 where it has none of the row's events. A row shows its quartiles where at
# least `quartile_minimum_departments` enter and their median denominator
# exceeds the denominator in which the pooled rate gives 1 event,
# `scale / pooled`, so
# that a row whose pooled rate is 0 shows none; the order statistics of
# [.order_statistic_quartile_ci()] take the same departments. Returns
# `pooled`'s keys, in its order, with `q1`, `q2`, and `q3`, their intervals
# `q1_ci_lower` to `q3_ci_upper` - a row that does not show them stores the
# open sides of an unknown quartile, all six open flags TRUE, no zero-note,
# and no department counts, rather than bare `NA` -, and
# `quartile_departments`, the number of departments that enter the row,
# whether or not it shows them.
.department_quartiles <- function(departments, pooled, by, scale,
                                  denominator = c("count", "days")) {
  denominator <- rlang::arg_match(denominator)
  minimum <- quartile_minimum_denominator[[denominator]]

  entering <- departments |>
    dplyr::filter(!is.na(.data$department_key),
                  .data$denominator > 0, .data$denominator >= minimum) |>
    dplyr::summarise(
      quartile_departments = dplyr::n(),
      median_denominator = stats::median(.data$denominator),
      events = list(.data$events),
      exposure = list(.data$denominator),
      .by = tidyselect::all_of(by))
  r <- pooled |>
    dplyr::select(tidyselect::all_of(c(by, "pooled"))) |>
    dplyr::left_join(entering, by = by, na_matches = "na") |>
    dplyr::mutate(
      quartile_departments = dplyr::coalesce(.data$quartile_departments, 0L),
      shown = .data$quartile_departments >= quartile_minimum_departments &
        !is.na(.data$pooled) & .data$pooled > 0 &
        .data$median_denominator > scale / .data$pooled)

  hidden <- tibble::tibble(
    q1 = NA_real_, q2 = NA_real_, q3 = NA_real_,
    q1_ci_lower = NA_real_, q1_ci_upper = NA_real_,
    q2_ci_lower = NA_real_, q2_ci_upper = NA_real_,
    q3_ci_lower = NA_real_, q3_ci_upper = NA_real_,
    q1_ci_lower_open = TRUE, q1_ci_upper_open = TRUE,
    q2_ci_lower_open = TRUE, q2_ci_upper_open = TRUE,
    q3_ci_lower_open = TRUE, q3_ci_upper_open = TRUE,
    q1_zero_note = FALSE,
    zero_departments = NA_integer_,
    entering_departments = NA_integer_)
  quartiles <- purrr::pmap(
    list(r$shown, r$events, r$exposure),
    function(shown, events, exposure)
      if (shown) .stored_quartiles(events, exposure, scale) else hidden) |>
    purrr::list_rbind()

  dplyr::bind_cols(r[by], if (nrow(r) == 0L) hidden[0, ] else quartiles) |>
    dplyr::mutate(quartile_departments = r$quartile_departments)
}

# The interval and the sparse-data flag of one SSI rate row. The rate is a
# ratio of SSIs to procedures on the effective counts of §13.1.4. The dataset
# edition's row rests on its own design effect, computed over the patients with
# a positive denominator of the row as the clusters, each patient standing with
# its SSIs of the row over the one denominator, falling back to a design effect
# of 1 where none can be estimated (item 4); the SSI rate counts procedures, so
# the fallback is 1, not the Kish's effective number a figure that counts days
# takes ("any other" in item 4). The `reference` edition instead
# intervals every row as a pooled figure: `dept` holds the same grid by
# (row key, department), and the row's counts are divided by the CR2 design
# effect of their clustering in the departments, with no interval from fewer
# than 5 contributing departments, below the minimum of
# [ssi_rate_interval_minimum], over a pooled 0, or on a degenerate estimate
# (item 2). Beside the figure it returns `design_effect`, the
# patient-clustering estimate as [.stored_design_effect()] stores it, `NA`
# where there is none or the row's SSIs are too few or lie in too few
# departments ([.effect_has_events()]): the network's
# effect that a department's own figure takes (item 4), not the effect the
# reference's own interval rests on; with it the 2 columns by which
# [.settle_network_effects()] decides whether it stays. The flag tests the
# effective count of the SSIs (the measure §13.10.3: not the procedures),
# divided by the design effect the row's own interval rests on — so a
# reference row §13.1.4 item 2 leaves without an interval is flagged
# (§13.1.2) and a row with no SSI carries it either way. `clusters` is one
# row per (row key, patient): the
# row's SSIs attributed to that patient and the patient's procedures in the
# row, zero-filled where a patient holds none; `dept` the same per
# (row key, department), given for the reference edition alone; and `ref_de`
# what `.ssi_ref_fallback()` read off the reference for the department edition
# (§13.1.4 item 4), `NULL` without a reference. Returns the columns of
# [.wired_figure_row()] but the figure itself, a row per row of `rows`.
# `threshold` is the dataset's sparse-data cut, read from its metadata by
# [.dataset_threshold()].
.ssi_rate_ci <- function(rows, clusters, dept = NULL, threshold = 16,
                         ref_de = NULL) {
  # The design effect over the row's patients, those without a procedure of the
  # row left out.
  patient_effect <- function(patients)
    if (nrow(patients) == 0L)
      .degenerate_effect("few_clusters")
    else
      .design_effect(patients$n_ssi, patients$n_procedures, family = "poisson")
  of_key <- function(grid, i)
    grid[grid$key %in% rows$key[[i]] & grid$n_procedures > 0L, ]
  if (nrow(rows) == 0L)
    return(dplyr::select(
      .wired_figure_row(if (is.null(dept)) "own" else "reference",
                        n_contrib = 0L, no_interval = TRUE,
                        below_minimum = FALSE)[0L, ],
      !"pooled"))

  if (!is.null(dept))
    return(purrr::map(seq_len(nrow(rows)), function(i) {
      departments <- of_key(dept, i)
      own <- patient_effect(of_key(clusters, i))
      # The network's effect of item 4 is the patients' estimate or none: a
      # stored 1 would tell a department that the network estimated no
      # clustering, which is not what a row without an estimate says. A row
      # whose SSIs are few or lie in few departments has none either, and
      # whether the reference stores one whose SSIs lie mostly in 1 department
      # is decided over the whole dataset (.settle_network_effects()).
      stored <- identical(own$status, "ok") &&
        .effect_has_events(departments$n_ssi)
      .wired_rate_figure(
        departments$n_ssi, departments$n_procedures,
        totals = c(rows$n_ssi[[i]], rows$n_procedures[[i]]),
        minimum = ssi_rate_interval_minimum,
        multiplier = 100, role = "reference", family = "poisson",
        basis = "count", threshold = threshold) |>
        dplyr::mutate(
          design_effect = if (stored) .stored_design_effect(own$effect)
                          else NA_real_,
          design_effect_uneven =
            if (stored) .effect_is_uneven(departments$n_ssi) else NA,
          design_effect_rest_uneven = if (stored) FALSE else NA)
    }) |>
      purrr::list_rbind() |>
      dplyr::select(!"pooled"))

  purrr::map(seq_len(nrow(rows)), function(i) {
    n_ssi <- rows$n_ssi[[i]]
    n_procedures <- rows$n_procedures[[i]]
    if (n_procedures == 0L)
      return(.wired_figure_row("own", n_contrib = 0L, no_interval = TRUE,
                               threshold = threshold, below_minimum = FALSE))
    patients <- of_key(clusters, i)
    own <- patient_effect(patients)
    # The network's effect for the row (§13.1.4 item 4): the reference's own,
    # or, where the reference holds it back, by its §13.10.4 control or for the
    # row's few departments, what `.ssi_ref_fallback()` resolved in its place.
    network <- NA_real_
    if (!is.null(ref_de)) {
      ref <- ref_de[match(rows$key[[i]], ref_de$key), ]
      network <- if (is.na(ref$ref_effect) && isTRUE(ref$ref_withheld))
        ref$donor_effect
      else
        ref$ref_effect
    }
    d <- .department_design_effect(
      own = if (identical(own$status, "ok"))
        list(effect = own$effect, df = own$df),
      network = network, n_patients = nrow(patients))$effect
    ci <- .gamma_rate_ci(n_ssi / d, n_procedures / d, multiplier = 100)
    .wired_figure_row(
      "own", pooled = n_ssi / n_procedures * 100, lower = ci$lower,
      upper = ci$upper, effective = n_ssi / d, df = own$df,
      n_contrib = nrow(patients), no_interval = FALSE, threshold = threshold,
      below_minimum = FALSE)
  }) |>
    purrr::list_rbind() |>
    dplyr::select(!"pooled")
}

# The `pooled_groups` column of a stored reference edition's rate table, all
# `NA` where the table predates pooled rows.
# NEOIPC-PERMANENT(dataset-format): never retire this fallback. A reference
# dataset serialized after the stored `design_effect` but before the
# pooled rows introduced `pooled_groups` outlives every deployment, and its
# table holds no pool — the column missing is the column of no members.
.ref_pooled_groups <- function(reference_table) {
  if ("pooled_groups" %in% names(reference_table))
    reference_table$pooled_groups
  else
    rep(NA_character_, nrow(reference_table))
}

# Whether fewer than 5 departments contribute to each row of the reference SSI
# rate table, so that it holds no effect for the row (§13.1.4 item 4): the
# row's flag, and a row without a procedure, which has no figure to flag.
# NEOIPC-PERMANENT(dataset-format): see .ref_pooled_groups(). A table serialized
# before the flag tells its rows' departments by `contributors`, its dataset's
# `table_contributors`; one without either tells nothing, and no row counts as
# one of few departments.
.ref_few_departments <- function(reference_table, contributors = NULL) {
  few <- rep(FALSE, nrow(reference_table))
  if ("few_departments" %in% names(reference_table)) {
    few <- reference_table$few_departments %in% TRUE
  } else if (!is.null(contributors) && "row_id" %in% names(reference_table)) {
    entries <- contributors[contributors$table %in% "ssi_rate_table" &
                              !is.na(contributors$row), ]
    n_departments <- entries$n_departments[
      match(reference_table$row_id, entries$row)]
    few <- !is.na(n_departments) &
      n_departments < reference_interval_minimum_departments
  }
  if ("n_procedures" %in% names(reference_table))
    few <- few | reference_table$n_procedures %in% 0L
  few
}

# Whether the reference SSI rate table holds back each row's effect for the
# row's departments (§13.1.4 item 4): because few contribute to it, or because
# its SSIs are few, lie in few, or lie mostly in 1, which a row with SSIs and no
# effect shows. A row of 0 SSIs has nothing to estimate an effect from and holds
# none back.
.ref_effect_held_back <- function(reference_table) {
  held_back <- .ref_few_departments(reference_table)
  if ("n_ssi" %in% names(reference_table))
    held_back <- held_back |
      (is.na(reference_table$design_effect) &
         !is.na(reference_table$n_ssi) & reference_table$n_ssi > 0)
  held_back
}

# The fallback effect §13.1.4 item 4 gives a department row whose effect the
# reference holds back, by its §13.10.4 control or for the row's departments
# (`.ref_effect_held_back()`). `rows` are the department edition's
# rows by their public triple, `reference_table` the reference edition's
# published rate table and `withheld` the withheld index of the reference
# dataset. The resolver returns, per row: `ref_effect`, the effect the reference
# published on the row's own triple; `ref_withheld`, whether the index covers
# that triple or the row's departments hold the effect back, as in a row
# the reference table does not hold; and, for such a row,
# `donor_effect`: where a pooled row's
# `pooled_groups` names the row's own level or its `parent_group` — the row's
# counts went into that pool, as a member group's did and as the rows beneath
# one did with the group's — the effect that pooled row publishes; else the
# first ancestor with a
# finite published effect along the parent chain the disclosure decision itself
# uses (a stratum or remainder row first its group, then the overall row; a
# group or depth row the overall row; the overall row nothing), a blanked or
# not-estimable ancestor being passed over. Only effects the reference actually
# publishes stand behind a fallback: a withheld row's figures are blanked in the
# published table, so no path here reaches a withheld count. A pooled 0 of 5 or
# more departments, from which the reference could not estimate an effect, is
# not held back: it takes no donor. A row held back with nothing standing
# resolves to no donor either. Both then take what they take without a
# reference. The index is queried on the row's `design_effect` part: the whole-row
# marks the §13.10.4 control records answer it, and so does a part-level
# `withhold_cells()` mark on the effect itself — a row whose effect someone
# withheld has no published effect to take, whoever blanked it.
.ssi_ref_fallback <- function(rows, reference_table, withheld) {
  reference_row <- rows[c("row_kind", "level", "parent_group")] |>
    dplyr::left_join(
      reference_table[
        c("row_kind", "level", "parent_group", "design_effect")] |>
        dplyr::mutate(held_back = .ref_effect_held_back(reference_table)),
      by = c("row_kind", "level", "parent_group"),
      na_matches = "na")
  ref_effect <- reference_row$design_effect
  ref_withheld <- vapply(seq_len(nrow(rows)), function(i) {
    withheld_is_withheld(withheld, "ssi_rate_table", "design_effect", keys = c(
      row_kind = rows$row_kind[[i]], level = rows$level[[i]],
      parent_group = rows$parent_group[[i]]))
  }, logical(1)) | !reference_row$held_back %in% FALSE
  # The pooled rows' members by group level, on the effect the pooled row
  # publishes; `pooled_groups` names the members comma-separated (§13.10.4).
  # Coerced to character because a stored table can carry a factor column,
  # which `strsplit()` refuses outright.
  member_effect <- stats::setNames(numeric(), character())
  pooled_groups <- .ref_pooled_groups(reference_table)
  for (p in which(reference_table$row_kind == "pooled" & !is.na(pooled_groups)))
    for (m in strsplit(as.character(pooled_groups[[p]]), ",",
                       fixed = TRUE)[[1L]])
      member_effect[[m]] <- reference_table$design_effect[[p]]
  # The published effects by public triple, for the walk: the empty string
  # marks an absent `level` or `parent_group`, which no name ever equals.
  # Coerced to character because a stored table can carry a factor column,
  # which `ifelse` would silently turn into its integer codes.
  triple_of <- function(kind, level, parent) {
    kind <- as.character(kind)
    level <- as.character(level)
    parent <- as.character(parent)
    paste0(kind, "\r", ifelse(is.na(level), "", level), "\r",
           ifelse(is.na(parent), "", parent))
  }
  published <- stats::setNames(
    reference_table$design_effect,
    triple_of(reference_table$row_kind, reference_table$level,
              reference_table$parent_group))
  donor_effect <- vapply(seq_len(nrow(rows)), function(i) {
    if (!ref_withheld[[i]])
      return(NA_real_)
    # A member of a pool: a pooled row names the row's own level (the group
    # row that went in) or its parent_group (a stratum or remainder whose
    # group's counts, and with them the row's, went in).
    member <- if (!is.na(rows$level[[i]]) &&
                  rows$level[[i]] %in% names(member_effect))
      rows$level[[i]]
    else if (!is.na(rows$parent_group[[i]]) &&
             rows$parent_group[[i]] %in% names(member_effect))
      rows$parent_group[[i]]
    if (!is.null(member) && is.finite(member_effect[[member]]))
      return(member_effect[[member]])
    chain <- switch(rows$row_kind[[i]],
      stratum = , remainder =
        list(c("group", rows$parent_group[[i]], NA_character_),
             c("overall", NA_character_, NA_character_)),
      group = , depth =
        list(c("overall", NA_character_, NA_character_)),
      list())
    for (anc in chain) {
      effect <- published[triple_of(anc[[1L]], anc[[2L]], anc[[3L]])]
      if (is.finite(effect))
        return(effect)
    }
    NA_real_
  }, numeric(1))
  tibble::tibble(key = rows$key, ref_effect = ref_effect,
                 ref_withheld = ref_withheld, donor_effect = donor_effect)
}

# The three depths of §13.10.2 row 2, in the SSI form's infection-type order:
# superficial incisional, deep incisional, and organ/space.
.ssi_depth_levels <- c("superficial_incisional", "deep_incisional",
                       "organ_space")
.ssi_infection_type_level <- c("1", "2", "3")
# The four infection-risk strata of §13.10.2 row 4, the order a group's
# strata print in; `.procedure_risk_stratum()` gives a procedure's own.
.ssi_stratum_levels <- c("clean", "clean_with_implant", "clean_contaminated",
                         "contaminated_or_dirty")

# The event keys of the surgical procedures that leave the SSI rate with their
# SSI (§13.10.1): a procedure on the date a surveillance-end form records the
# patient's death, and one to which an SSI recorded present at surgery is
# attributed. The candidates of one date that take a present-at-surgery SSI
# leave together, so a same-date group is removed whole; the closure repeats
# because a removed candidate can itself be a present-at-surgery or death
# procedure. A death-date procedure without such an SSI still leaves: it is
# found from the death form's date, not from the attribution, which names no
# SSI for it.
.ssi_leaving_procedures <- function(x, attribution) {
  # The candidates of every eligible SSI recorded present at surgery. The removal
  # seeds from each such SSI's whole same-date set, so the procedures of one date
  # that take the SSI leave together. Several SSIs can share one attributed
  # procedure; seeding from each SSI's own set, not one set looked up by that
  # procedure's key, counts every SSI's candidates whatever the keys' order.
  # Read `infection_present` through the same resolution the present-at-surgery
  # placement reads (see `.ssi_attribution_with_infection_present`), so the two cannot
  # disagree about which procedures a present-at-surgery SSI removes.
  present_keys <- .ssi_attribution_with_infection_present(attribution, x) |>
    dplyr::filter(.data$infection_present %in% TRUE, .data$eligible) |>
    dplyr::pull("same_date_keys") |>
    unlist()
  death_paired <- unlist(
    attribution$attributed_key[attribution$attributed_is_death_procedure])
  unpaired_death <- .ssi_unpaired_death_procedure_keys(x, death_paired)

  removed <- unique(stats::na.omit(as.integer(c(
    present_keys, death_paired, unpaired_death))))
  # A removed procedure's same-date candidates leave with it: every SSI the rate
  # counts that takes a removed procedure among its candidates lets its whole
  # same-date set into the removal, and the set is grown until it stops changing.
  # The closure runs over the same domain as the seed: an SSI the rate counts is an
  # eligible one or the one paired to a death-form procedure, and a voided SSI is in
  # neither, so the loop never grows over one. Matching on candidate membership (does
  # an SSI's same-date set hold a removed procedure), not on the attributed key,
  # keeps several SSIs sharing one attributed procedure from letting only one
  # SSI's set decide. A same-date set lies on one date, so a leaving candidate
  # pulls in only that date's candidates; the set grows once more when one it adds
  # is a candidate of another SSI on that date.
  can_grow <- attribution$eligible | attribution$attributed_is_death_procedure
  changed <- TRUE
  while (changed && length(removed) > 0L) {
    takes <- vapply(attribution$same_date_keys, function(keys)
      any(keys %in% removed), logical(1)) & can_grow
    grown <- unique(c(removed, stats::na.omit(
      as.integer(unlist(attribution$same_date_keys[takes])))))
    changed <- !setequal(grown, removed)
    removed <- grown
  }
  removed
}

# The attribution with an `infection_present` column resolved. A stored SSI slot
# carries the form's own value on its row, which is what a carried SSI has because
# its form left the dataset with its stay; a recomputed attribution joins it from the
# dataset's SSI forms; where neither source holds the column, no SSI stands present at
# surgery. `.ssi_leaving_procedures` and `.ssi_rate_measures` read this one resolution
# so the procedures a present-at-surgery SSI removes and the ones it places a count in
# cannot drift apart.
.ssi_attribution_with_infection_present <- function(attribution, x) {
  if ("infection_present" %in% names(attribution))
    attribution
  else if ("infection_present" %in% names(x$ssiData))
    dplyr::left_join(
      attribution,
      x$ssiData |> dplyr::select("event_key", "infection_present"),
      by = "event_key")
  else
    attribution |> dplyr::mutate(infection_present = FALSE)
}

# A dataset's patients with their earliest death date: completed surveillance-end
# forms of uncancelled stays whose reason is Death, reduced to one date per
# patient. No rows where the dataset holds no end-form reason column.
.patient_earliest_death_dates <- function(x) {
  if (!("reason" %in% names(x$surveillanceEndData)))
    return(tibble::tibble(patient_key = integer(),
                          death_date = as.Date(character())))
  non_cancelled <- .non_cancelled_enrolment_keys(x)
  death_forms <- .completed_events(x) |>
    dplyr::filter(.data$event_type_key == "end", !is.na(.data$occurredAt),
                  .data$enrollment_key %in% non_cancelled) |>
    dplyr::inner_join(
      x$surveillanceEndData |>
        dplyr::filter(.data$reason == "2") |>
        dplyr::select("event_key"),
      dplyr::join_by("event_key")) |>
    dplyr::mutate(.keep = "none", patient_key = .data$patient_key,
                  death_date = .data$occurredAt) |>
    dplyr::distinct()
  if (nrow(death_forms) == 0L)
    return(tibble::tibble(patient_key = integer(),
                          death_date = as.Date(character())))
  dplyr::summarise(
    dplyr::group_by(death_forms, .data$patient_key),
    death_date = min(.data$death_date), .groups = "drop")
}

# The surgical procedures placed on the patient's earliest death-form date that
# carry no SSI the attribution paired to them, which therefore leave the
# denominator without an attribution entry naming them. Each patient's earliest
# death date is the recomputation over what the dataset holds, with the slot's
# stored patient_death_date laid over every patient it holds a row for — the wide
# read's verdict, frozen, since the form that fixed the date may have stood on a
# stay the period dropped. A patient the slot holds no row for keeps the
# recomputed date, the boundary named in the slot's schema comment, so their
# procedure on a death date the dataset itself still holds leaves the denominator
# as it always did. The slot is read whole, flagged rows included, since a death
# date is a patient fact the attribution's flags do not touch.
.ssi_unpaired_death_procedure_keys <- function(x, death_paired) {
  death_date <- .patient_earliest_death_dates(x)
  slot <- x$ssiAttribution
  if (!is.null(slot) && ncol(slot) > 0L) {
    stored <- slot |>
      dplyr::filter(!is.na(.data$patient_death_date)) |>
      dplyr::mutate(.keep = "none", patient_key = .data$patient_key,
                    death_date = .data$patient_death_date) |>
      dplyr::distinct()
    death_date <- dplyr::bind_rows(
      stored, dplyr::anti_join(death_date, stored, by = "patient_key"))
  }
  if (nrow(death_date) == 0L)
    return(integer(0))
  den <- .surgery_procedure_cells(x) |>
    dplyr::left_join(
      .completed_events(x) |>
        dplyr::mutate(.keep = "none", event_key = .data$event_key,
                      procedure_date = .data$occurredAt),
      by = "event_key") |>
    dplyr::inner_join(death_date, by = "patient_key") |>
    dplyr::filter(.data$procedure_date == .data$death_date) |>
    dplyr::pull(.data$event_key)
  setdiff(as.integer(den), as.integer(death_paired))
}

# The SSI rate row's public key from its identity triple (§13.1.6). The overall
# row stands alone; a depth or a group row names its own level; a stratum row
# names its parent group and the stratum; a remainder row names its parent group.
# The tokens are the identity of the row, so both SSI editions and the
# `table_contributors` slot key on the same value, and a withheld SSI row carries
# its mark to its contributors entry through it. The `|` separator keeps a token
# from colliding with a level or group that holds a space.
.ssi_rate_row_id <- function(row_kind, level, parent_group) {
  vapply(seq_along(row_kind), function(i) {
    switch(row_kind[[i]],
           overall = "overall",
           depth = paste0("depth|", level[[i]]),
           group = paste0("group|", level[[i]]),
           stratum = paste0("stratum|", parent_group[[i]], "|", level[[i]]),
           remainder = paste0("remainder|", parent_group[[i]]))
  }, character(1))
}

# The procedures a single SSI rate row divides: its denominator, as the cells of
# `.surgery_procedure_cells()` after the leaving procedures are taken out. The
# depth rows ride the overall procedures; a group row holds its group's, a stratum
# row its group's that share the stratum, and a remainder row its group's in no
# stratum. This one function is the single definition of a row's procedure scope:
# the rate table reads its `n_procedures` and its interval grid from it, and
# `.ssi_rate_contributors()` counts its departments and patients from it, so the
# contributors' denominator and the printed procedure count can never diverge.
# `den_g` is never `NA` here: `.surgery_procedure_cells()` keeps only rows whose
# `pro_cat` is one of `.procedure_group_levels`, and a procedure in no group has an
# `NA` stratum too. The group and remainder arms' `!is.na(den_g)` is therefore
# defensive, and the stratum arm needs none; its `!is.na(den_s)` picks the
# procedures that record a stratum.
.ssi_rate_den_scope <- function(den, den_g, den_s, row_kind, level, parent_group) {
  switch(row_kind,
         overall = den,
         depth = den,
         group = den[den_g == level & !is.na(den_g), , drop = FALSE],
         stratum = den[den_g == parent_group &
                         !is.na(den_s) & den_s == level, , drop = FALSE],
         remainder = den[den_g == parent_group & !is.na(den_g) &
                           is.na(den_s), , drop = FALSE],
         den[0L, , drop = FALSE])
}

# The SSI rate table's row set and denominators for one dataset: the rows in
# §13.10.2's order (the overall row, its three depths, then every group in
# `.procedure_group_levels` order with its strata and remainder), each with its
# identity triple, its `row_id` key, and the `n_procedures` its scope holds. The
# rows a dataset prints are decided from the cells BEFORE the leaving procedures
# are taken out (§13.10.4), so a stratum or remainder whose procedures all left
# keeps its row at 0 procedures; the `n_procedures` then reads the scope after the
# exclusions, through `.ssi_rate_den_scope()`, which both SSI editions and
# `.ssi_rate_contributors()` share. The internal `key` joins the measures and is
# dropped by the callers.
.ssi_rate_row_frame <- function(x, use_cache = TRUE) {
  cache_key <- paste0("ssi_rate_row_frame.v", .surgical_definitions_version(),
                      ".", rate_definition_versions[["ssi_rate_table"]])
  if (use_cache && !is.null(r <- get_cached(x, cache_key)))
    return(r)

  den <- .surgery_procedure_cells(x, use_cache = use_cache)
  removed <- .ssi_leaving_procedures(x, .ssi_attribution(x))
  den_pre <- den
  den <- den[!den$event_key %in% removed, ]
  den_g <- as.character(den$pro_cat)
  den_s <- as.character(den$pro_stratum)
  pre_g <- as.character(den_pre$pro_cat)
  pre_s <- as.character(den_pre$pro_stratum)

  rows <- tibble::tibble(
    row_kind = c("overall", rep("depth", 3L)),
    level = c(NA_character_, .ssi_depth_levels),
    parent_group = rep(NA_character_, 4L),
    key = c("overall", paste0("depth:", .ssi_infection_type_level)))
  for (g in .procedure_group_levels) {
    pre_in_g <- which(pre_g == g)
    rows <- dplyr::bind_rows(rows, tibble::tibble(
      row_kind = "group", level = g, parent_group = NA_character_,
      key = paste0("group:", g)))
    if (length(pre_in_g) == 0L) next
    for (st in .ssi_stratum_levels) {
      if (!any(!is.na(pre_s[pre_in_g]) & pre_s[pre_in_g] == st)) next
      rows <- dplyr::bind_rows(rows, tibble::tibble(
        row_kind = "stratum", level = st, parent_group = g,
        key = paste0("stratum:", g, ":", st)))
    }
    if (any(is.na(pre_s[pre_in_g])))
      rows <- dplyr::bind_rows(rows, tibble::tibble(
        row_kind = "remainder", level = NA_character_, parent_group = g,
        key = paste0("remainder:", g)))
  }
  rows <- rows |>
    dplyr::mutate(
      row_id = .ssi_rate_row_id(.data$row_kind, .data$level, .data$parent_group),
      n_procedures = vapply(
        seq_len(dplyr::n()),
        function(i) nrow(.ssi_rate_den_scope(
          den, den_g, den_s, rows$row_kind[[i]], rows$level[[i]],
          rows$parent_group[[i]])),
        integer(1))) |>
    dplyr::relocate("row_id", .after = "parent_group") |>
    cache(x, cache_key)
}

# The departments and patients that contribute to each SSI rate row: the units
# standing in the row's own procedure denominator, read through the same
# `.ssi_rate_den_scope()` the rate table divides. The whole table's widest
# denominator is the overall row's, so the row with `row_id` `"overall"` carries
# the table's own contributors; every other row carries its scope's. A row whose
# procedures all left holds neither, as it holds no procedure.
.ssi_rate_contributors <- function(x, use_cache = TRUE) {
  cache_key <- paste0("ssi_rate_contributors.v", .surgical_definitions_version(),
                      ".", rate_definition_versions[["ssi_rate_table"]])
  if (use_cache && !is.null(r <- get_cached(x, cache_key)))
    return(r)

  frame <- .ssi_rate_row_frame(x, use_cache = use_cache)
  den <- .surgery_procedure_cells(x, use_cache = use_cache)
  den <- den[!den$event_key %in% .ssi_leaving_procedures(x, .ssi_attribution(x)), ]
  den_g <- as.character(den$pro_cat)
  den_s <- as.character(den$pro_stratum)
  frame |>
    dplyr::rowwise() |>
    dplyr::mutate(
      n_departments = dplyr::n_distinct(
        .ssi_rate_den_scope(den, den_g, den_s, .data$row_kind, .data$level,
                            .data$parent_group)$department_key, na.rm = TRUE),
      n_patients = dplyr::n_distinct(
        .ssi_rate_den_scope(den, den_g, den_s, .data$row_kind, .data$level,
                            .data$parent_group)$patient_key)) |>
    dplyr::ungroup() |>
    dplyr::select("row_id", "n_procedures", "n_departments", "n_patients") |>
    cache(x, cache_key)
}

# The least contributing departments and denominator of a figure of `x` that
# counts surgical site infections alone, outside the table of their rate, as
# [.wired_rate_figure()] takes them for a reference (§13.1.4 item 2): the
# infections of [ssi_rate_interval_minimum], and no number of departments suffices
# where the overall rate has too few departments or procedures for an interval,
# so that the figures stand and fall with it. The upper limit of a ratio, the
# infectious agents per 100 infections, has at most 2 digits. A department's own
# figure (`reference` `FALSE`) needs none of this.
.ssi_figure_minimum <- function(x, reference, use_cache = TRUE) {
  if (!reference)
    return(list(departments = 0, denominator = 0))
  rate <- .ssi_rate_contributors(x, use_cache = use_cache)
  rate <- rate[rate$row_id == "overall", ]
  enough <- rate$n_departments >= ssi_rate_interval_minimum$departments &&
    rate$n_procedures >= ssi_rate_interval_minimum$procedures
  list(departments = if (enough) 0 else Inf,
       denominator = ssi_rate_interval_minimum$infections, coarse_ratio = TRUE)
}

# The SSI rate table's rows and counts for one dataset's unsuppressed edition
# (§13.10.1 to §13.10.3). Rows in §13.10.2's order: the overall row, the three
# depths riding the overall procedures, then every group in .procedure_group_levels
# order, the empty ones at 0 procedures and no rate, each with its strata and the
# procedures in no stratum (its remainder) beneath it. The SSI counts follow the
# attribution levels of .ssi_numerator_cells(): the overall row counts every
# eligible SSI once, a depth row its type's, a group row those its candidates
# share the group of, a stratum row those sharing the stratum, and a remainder
# row those whose candidates share the group and all stand in no stratum (one
# split across a stratum and no stratum, or across two strata, shares no stratum
# and rides the group total alone).
# The procedures of .surgery_procedure_cells
# give the denominators, less the death-date and present-at-surgery ones that
# leave with their SSI; the SSIs present at surgery that leave stand in their own
# count (§13.10.3). The interval rests on the patients as clusters in the
# dataset edition (§13.1.4 item 4); the `reference` edition intervals its
# pooled figures over the departments as clusters (item 2), adds the
# stored patient-clustering effect as `design_effect` (item 4) and, after it,
# the overall row's quartiles over the departments (§13.10.3). Both
# editions carry the wired figure columns of §13.1.2, and the sparse flag
# tests the effective count against the dataset's own threshold.
.ssi_rate_measures <- function(x, use_cache = TRUE, reference = FALSE,
                              reference_de = NULL,
                              reference_withheld = NULL) {
  # The attribution is a pure function of `x` and four uses below read it: it is
  # computed here once and passed to each. The slot-aware source returns the
  # stored slot when the dataset carries one, so both the dataset and the
  # reference edition read the placement the import made (§13.1.5).
  attribution <- .ssi_attribution_source(x)
  den <- .surgery_procedure_cells(x, use_cache = use_cache)
  num <- .ssi_numerator_cells(x, use_cache = use_cache,
                              attribution = attribution)

  # The procedures that leave the rate with their SSI (§13.10.1): one on the
  # date of a death form, and one to which an SSI present at surgery is
  # attributed; where 2 or more candidates of one date take a present-at-
  # surgery SSI, all of them leave, with their same-date candidates and every
  # SSI attributed to any of them. The procedures leave `den`; the SSIs are
  # dropped from `num` by the attributed procedure they name.
  removed <- .ssi_leaving_procedures(x, attribution)
  # The cells as the dataset holds them, before the leaving procedures are
  # taken out. `.ssi_rate_row_frame()` decides the row set from these (§13.10.4),
  # so a stratum or remainder whose procedures all left keeps its row, at 0
  # procedures; here they give the shared levels of the present-at-surgery SSIs'
  # candidates, which must be read from the procedures as the dataset holds them.
  den_pre <- den
  num_by_key <- attribution |>
    dplyr::select("event_key", "attributed_key")
  num <- num |>
    dplyr::left_join(num_by_key, by = "event_key") |>
    dplyr::filter(!.data$attributed_key %in% removed) |>
    dplyr::select(-"attributed_key")
  den <- den[!den$event_key %in% removed, ]

  den_g <- as.character(den$pro_cat)
  den_s <- as.character(den$pro_stratum)
  pre_g <- as.character(den_pre$pro_cat)
  pre_s <- as.character(den_pre$pro_stratum)
  num_g <- as.character(num$shared_group)
  num_s <- as.character(num$shared_stratum)
  num_t <- as.character(num$infection_type)
  num_rem <- num$all_in_remainder

  # The SSIs present at surgery stand in their column, not the rate (§13.10.3),
  # and only an SSI the rate counts places there: an eligible one or the one
  # paired to a death-form procedure. A present-at-surgery SSI the attribution
  # voids was never in the rate, so the rows never lost it and it places no count.
  # Of the counted ones, each stands attributed to a procedure that left, in the
  # rows its same-date candidates reach by the same shared levels the eligible SSIs
  # follow. Reading the placement from those levels, not the attributed procedure
  # alone, keeps a cross-group or death-date-attributed present-at-surgery SSI from
  # vanishing from every group row; it then rides the overall and depth rows alone,
  # as its candidates share no group. Keep only those whose attributed procedure
  # left, and read the levels from every candidate so the count names no row that a
  # mere candidate's key would decide.
  # Read `infection_present` through the same resolution the leaving set reads (see
  # `.ssi_attribution_with_infection_present`), so an SSI neither the slot nor the
  # forms mark present places no count.
  pres_att <- .ssi_attribution_with_infection_present(attribution, x) |>
    dplyr::filter(.data$eligible | .data$attributed_is_death_procedure,
                  .data$attributed_key %in% removed,
                  .data$infection_present %in% TRUE)
  # The placement comes from the shared verdict the slot stored where it stands;
  # a recomputed attribution carries no such column and reads the levels from
  # every candidate of the dataset's cells. The join also names the three columns
  # on an empty selection, so the reads below never touch a missing one.
  if (!("shared_group" %in% names(pres_att)))
    pres_att <- pres_att |> dplyr::left_join(
      .ssi_shared_levels(
        pres_att,
        stats::setNames(as.character(den_pre$pro_cat), den_pre$event_key),
        stats::setNames(as.character(den_pre$pro_stratum), den_pre$event_key)),
      by = "event_key")
  pres_t <- as.character(pres_att$infection_type)
  pres_g <- as.character(pres_att$shared_group)
  pres_s <- as.character(pres_att$shared_stratum)
  pres_rem <- pres_att$all_in_remainder

  # The overall row and its three depths stand in every dataset (§13.10.2),
  # the depths over the overall row's procedures. The depths split the overall
  # row by infection type. A completed SSI form carries its infection type, which
  # its stage requires on completion, so among fully recorded forms every eligible
  # SSI stands in exactly one depth and the three depths add up to the overall
  # row's SSI count and to its present-at-surgery count. Only an import that
  # bypassed that completion validation could leave an SSI without a type; such an
  # SSI stands in the overall row and in no depth, so the depths then fall short of
  # the overall count by it. Every group stands
  # in .procedure_group_levels order, the empty ones at 0 procedures and no rate
  # (§13.10.4), and only the groups the dataset held a procedure of, before the
  # exclusions, carry strata and a remainder beneath them.
  # The rows and their denominators come from `.ssi_rate_row_frame()`, the one
  # enumeration both SSI editions and `.ssi_rate_contributors()` read. The
  # numerators are placed over that frame by its identity: the overall row every
  # eligible SSI, a depth row its infection type's (the type stands in the frame's
  # `key`, not its display `level`), a group row those its candidates share the
  # group of, a stratum row those sharing the stratum, and a remainder row those
  # whose candidates share the group and all stand in no stratum (§13.10.2).
  frame <- .ssi_rate_row_frame(x, use_cache = use_cache)
  rows <- frame |>
    dplyr::mutate(
      n_ssi = vapply(seq_len(dplyr::n()), function(i) switch(
        frame$row_kind[[i]],
        overall = nrow(num),
        depth = sum(num_t == substring(frame$key[[i]], 7L), na.rm = TRUE),
        group = sum(num_g == frame$level[[i]], na.rm = TRUE),
        stratum = sum(num_g == frame$parent_group[[i]] & !is.na(num_s) &
                        num_s == frame$level[[i]], na.rm = TRUE),
        remainder = sum(num_g == frame$parent_group[[i]] & num_rem,
                        na.rm = TRUE)),
        integer(1)),
      n_present_at_surgery = vapply(seq_len(dplyr::n()), function(i) switch(
        frame$row_kind[[i]],
        overall = length(pres_t),
        depth = sum(pres_t == substring(frame$key[[i]], 7L), na.rm = TRUE),
        group = sum(pres_g == frame$level[[i]], na.rm = TRUE),
        stratum = sum(pres_g == frame$parent_group[[i]] & !is.na(pres_s) &
                        pres_s == frame$level[[i]], na.rm = TRUE),
        remainder = sum(pres_g == frame$parent_group[[i]] & pres_rem,
                        na.rm = TRUE)),
        integer(1)),
      pooled = dplyr::if_else(.data$n_procedures > 0L,
                              .data$n_ssi / .data$n_procedures * 100,
                              NA_real_))

  # The per-patient counts the design effect rests on (§13.1.4 item 4): a row's
  # denominator is its own procedures, and its numerator counts its SSIs the
  # same way the rows do (the group row those sharing the group, the stratum row
  # those sharing the stratum, the remainder row those the `all_in_remainder`
  # flag reaches). The depths ride the overall row's procedures, so their
  # denominator is the overall row's, but each takes its own design effect from
  # its own SSIs over those procedures; the remainder rests on its own procedures
  # and patients, not the group's, so its interval reflects its own clustering.
  num_reach <- function(k) {
    if (identical(k, "overall"))
      rep(TRUE, nrow(num))
    else if (startsWith(k, "depth:"))
      num_t == substring(k, 7L)
    else if (startsWith(k, "group:"))
      !is.na(num_g) & num_g == substring(k, 7L)
    else if (startsWith(k, "stratum:")) {
      gs <- strsplit(substring(k, 9L), ":", fixed = TRUE)[[1]]
      !is.na(num_g) & num_g == gs[[1]] & !is.na(num_s) & num_s == gs[[2]]
    } else if (startsWith(k, "remainder:")) {
      g <- substring(k, 11L)
      num_rem & num_g == g
    } else {
      logical(0)
    }
  }
  den_scope <- function(k) {
    i <- match(k, rows$key)
    .ssi_rate_den_scope(den, den_g, den_s, rows$row_kind[[i]], rows$level[[i]],
                        rows$parent_group[[i]])
  }
  # The same scopes over the cells as the dataset holds them, before the
  # leaving procedures were taken out: the disclosure control decides a cell
  # empty only where it held nothing before the exclusions (§13.10.4).
  den_pre_scope <- function(k) {
    i <- match(k, rows$key)
    .ssi_rate_den_scope(den_pre, pre_g, pre_s, rows$row_kind[[i]],
                        rows$level[[i]], rows$parent_group[[i]])
  }
  row_keys <- rows$key
  # One row per (row key, patient) that has a procedure in the row's scope: the
  # patient's procedures there, and its SSIs that reach the row. Each row takes
  # its own scope from `den_scope`, so a stratum or a remainder rests on its own
  # patients. The empty tibble names the columns, so a dataset whose procedures
  # all left still joins the design-effect grid.
  patient_grid <- dplyr::bind_rows(lapply(row_keys, function(k) {
    den_k <- den_scope(k)
    if (nrow(den_k) == 0L) return(NULL)
    dpl <- tapply(rep(1L, nrow(den_k)), den_k$patient_key, sum)
    tibble::tibble(key = k, patient_key = as.character(names(dpl)),
                   n_procedures = as.integer(dpl))
  }), .id = NULL)
  if (nrow(patient_grid) == 0L)
    patient_grid <- tibble::tibble(key = character(), patient_key = character(),
                                   n_procedures = integer())
  # Each SSI reaches the rows its shared level names; count them per patient
  # and, for the reference edition, per the department of its attributed
  # procedure.
  num_long <- dplyr::bind_rows(lapply(seq_len(nrow(num)), function(i) {
    ks <- row_keys[vapply(row_keys, function(k) num_reach(k)[[i]], logical(1))]
    if (length(ks) == 0L) return(NULL)
    tibble::tibble(key = ks, patient_key = as.character(num$patient_key[[i]]),
                   department_key = as.character(num$department_key[[i]]))
  }))
  num_kp <- if (nrow(num_long) == 0L)
    tibble::tibble(key = character(), patient_key = character(0),
                   n_ssi = integer(0))
  else
    num_long |> dplyr::count(.data$key, .data$patient_key, name = "n_ssi")
  patient_grid <- dplyr::left_join(patient_grid, num_kp,
                                   by = c("key", "patient_key"),
                                   na_matches = "na") |>
    dplyr::mutate(n_ssi = dplyr::coalesce(.data$n_ssi, 0L))
  # The reference edition's second grid, one row per (row key, department)
  # whose procedures reach the row (§13.1.4 item 2): the department's
  # procedures in the row's scope and the SSIs reaching the row at the
  # department of their attributed procedure.
  dept_grid <- NULL
  if (reference) {
    dept_grid <- dplyr::bind_rows(lapply(row_keys, function(k) {
      den_k <- den_scope(k)
      if (nrow(den_k) == 0L) return(NULL)
      den_k |>
        dplyr::count(.data$department_key, name = "n_procedures") |>
        dplyr::mutate(key = k,
                      department_key = as.character(.data$department_key))
    }))
    if (nrow(dept_grid) == 0L)
      dept_grid <- tibble::tibble(key = character(),
                                  department_key = character(),
                                  n_procedures = integer())
    num_kd <- if (nrow(num_long) == 0L)
      tibble::tibble(key = character(), department_key = character(0),
                     n_ssi = integer(0))
    else
      num_long |> dplyr::count(.data$key, .data$department_key,
                               name = "n_ssi")
    dept_grid <- dplyr::left_join(dept_grid, num_kd,
                                  by = c("key", "department_key"),
                                  na_matches = "na") |>
      dplyr::mutate(n_ssi = dplyr::coalesce(.data$n_ssi, 0L))
  }

  # §13.1.4 item 4 needs, per row, the design effect the reference published
  # and, for the rows whose effect it holds back, the one in its place from the
  # reference's published table: the effect of the pooled row the row's
  # group went into or of its nearest standing ancestor. `reference_de` is that
  # published table and `reference_withheld` the withheld index of the reference
  # dataset. The internal `key` of the rows is dropped from the
  # published table, so the resolver aligns the two on the public triple, where
  # a row's `key` and its triple still coexist. Only the department edition
  # carries a reference (`reference` false); the reference edition estimates its
  # own effect.
  ref_de <- NULL
  if (!reference && !is.null(reference_de)) {
    ref_de <- .ssi_ref_fallback(
      rows[c("key", "row_kind", "level", "parent_group")],
      reference_de, reference_withheld)
  }

  # The disclosure control of §13.10.4, the reference edition alone: every
  # cell is decided over its procedures per department, after and before the
  # exclusions, and the decision's suppressed cells stand blanked in the
  # table — their figures withheld, their coordinates kept — while the pooled
  # groups gain one row of their own, the pooled figure, ahead of the earliest
  # member. The pool's row and its grids read as one pooled figure: its counts
  # are the members' sums, and the interval is the CR2 over the departments
  # contributing to those sums (§13.1.4 item 2). The dataset edition prints
  # what it holds and decides nothing.
  decision <- NULL
  pool_group_labels <- NA_character_
  if (reference) {
    operations <- .surgery_reference_rows(x, use_cache = use_cache)
    cell_grid_of <- function(scope) {
      grid <- dplyr::bind_rows(lapply(row_keys, function(k) {
        den_k <- scope(k)
        if (nrow(den_k) == 0L) return(NULL)
        den_k |>
          dplyr::count(.data$department_key, name = "n_procedures") |>
          dplyr::mutate(key = k,
                        department = as.character(.data$department_key)) |>
          dplyr::select("key", "department", "n_procedures")
      }))
      if (nrow(grid) == 0L)
        grid <- tibble::tibble(key = character(), department = character(),
                               n_procedures = integer())
      grid
    }
    before_cells <- cell_grid_of(den_pre_scope)
    # §13.10.4 judges every cell by department, so counted procedures on
    # stays without one leave their cells undecided: the reference build
    # refuses such a dataset here, before the decision reads the grids, for
    # every entry point that builds the reference edition.
    assert_ssi_departments(sum(is.na(before_cells$department)))
    # An empty dataset decides nothing: no cell held a procedure, so every
    # cell is empty and there is no overall row for the decision to read.
    if (nrow(before_cells) > 0L) {
      kind_i <- rows$row_kind
      parent_i <- dplyr::case_when(
        kind_i == "overall" ~ NA_character_,
        kind_i %in% c("depth", "group") ~ "overall",
        TRUE ~ paste0("group:", rows$parent_group))
      order_i <- integer(nrow(rows))
      order_i[kind_i == "overall"] <- 1L
      depth_i <- which(kind_i == "depth")
      order_i[depth_i] <- seq_along(depth_i)
      order_i[kind_i == "group"] <- match(rows$level[kind_i == "group"],
                                          .procedure_group_levels)
      order_i[kind_i == "stratum"] <- match(rows$level[kind_i == "stratum"],
                                            .ssi_stratum_levels)
      order_i[kind_i == "remainder"] <- length(.ssi_stratum_levels) + 1L
      decision <- decide_ssi_disclosure(
        .ssi_disclosure_frame(
          tibble::tibble(key = rows$key, kind = kind_i, parent = parent_i,
                         order = order_i),
          cell_grid_of(den_scope), before_cells),
        joined_groups = paste0("group:", operations$joined, recycle0 = TRUE))
      members <- decision$row[decision$is_pool]
      if (length(members) > 0L) {
        member_rows <- rows[rows$key %in% members, ]
        pool_procedures <- sum(member_rows$n_procedures)
        pool_ssi <- sum(member_rows$n_ssi)
        # The member groups in their order of §13.9.2, named by the pooled
        # row's `pooled_groups`.
        pool_group_labels <- paste(
          substring(members[order(match(substring(members, 7L),
                                         .procedure_group_levels))], 7L),
          collapse = ",")
        pool_row <- tibble::tibble(
          row_kind = "pooled", level = NA_character_,
          parent_group = NA_character_, key = "pooled",
          n_procedures = pool_procedures,
          n_ssi = pool_ssi,
          n_present_at_surgery = sum(member_rows$n_present_at_surgery),
          pooled = if (pool_procedures > 0L)
            pool_ssi / pool_procedures * 100 else NA_real_)
        pos <- min(which(rows$key %in% members))
        rows <- dplyr::bind_rows(rows[seq_len(pos - 1L), ], pool_row,
                                 rows[-seq_len(pos - 1L), ])
        # The pooled figure's own grid entries, the members' sums: the
        # interval then rests on the departments and patients contributing
        # to the pool alone.
        pool_patient <- patient_grid[patient_grid$key %in% members, ]
        if (nrow(pool_patient) > 0L)
          patient_grid <- dplyr::bind_rows(
            patient_grid,
            pool_patient |>
              dplyr::group_by(.data$patient_key) |>
              dplyr::summarise(key = "pooled",
                               n_procedures = sum(.data$n_procedures),
                               n_ssi = sum(.data$n_ssi), .groups = "drop") |>
              dplyr::relocate("key"))
        pool_dept <- dept_grid[dept_grid$key %in% members, ]
        if (nrow(pool_dept) > 0L)
          dept_grid <- dplyr::bind_rows(
            dept_grid,
            pool_dept |>
              dplyr::group_by(.data$department_key) |>
              dplyr::summarise(key = "pooled",
                               n_procedures = sum(.data$n_procedures),
                               n_ssi = sum(.data$n_ssi), .groups = "drop") |>
              dplyr::relocate("key"))
      }
    }
  }

  out <- rows |>
    dplyr::bind_cols(.ssi_rate_ci(
      rows, patient_grid, dept = dept_grid,
      threshold = .dataset_threshold(x), ref_de = ref_de))
  if (reference) {
    # The overall row's quartiles over the departments (§13.10.3): the depths,
    # groups, strata and remainders show none, so only the overall row's grid
    # enters, over each department's own procedures with the engine's `count`
    # minimum of five; §13.1.1's display test over the row's pooled figure is
    # the engine's own. The intervals are the order-statistic ones on the
    # entering departments' rates (§13.1.4 item 1), which
    # [.department_quartiles()] gives with the per-side open flags, the
    # zero note, and the department counts of every wired table. An overall row
    # below the minimum of [ssi_rate_interval_minimum] shows none, as it has no
    # interval: without a figure to show them beside, the engine hides them.
    # Every other row matches no quartile row on `key` and carries `NA` in
    # the block.
    quartiles <- .department_quartiles(
      dept_grid |>
        dplyr::filter(.data$key == "overall") |>
        dplyr::mutate(
          .keep = "none",
          key = .data$key,
          department_key = .data$department_key,
          events = .data$n_ssi,
          denominator = .data$n_procedures) |>
        dplyr::arrange(.data$department_key),
      dplyr::filter(out, .data$key == "overall") |>
        dplyr::mutate(pooled = dplyr::if_else(
          .data$below_interval_minimum, NA_real_, .data$pooled)),
      by = "key", scale = 100, denominator = "count")
    out <- out |> dplyr::left_join(quartiles, by = "key", na_matches = "na")
  }
  withheld_rows <- NULL
  if (reference) {
    out$pooled_groups <- dplyr::if_else(out$key == "pooled",
                                        pool_group_labels, NA_character_)
    # Where only 1 or 2 departments operate, the overall row stands alone, as in
    # the table of the operations (§13.9.3), and withheld, since its procedures
    # come from fewer departments than any cell needs, or 0 where no completed
    # procedure stands behind it.
    if (operations$withheld)
      out <- out[out$key == "overall", ]
    status_of <- if (is.null(decision))
      character(nrow(out))
    else
      decision$status[match(out$key, decision$row)]
    held <- which(status_of %in% c("withheld", "pooled"))
    # A suppressed cell keeps its row and its coordinates and holds nothing
    # else: its counts with its rate, its interval with its flags, and the
    # overall row's quartiles of §13.10.3 with their flags and counts
    # (§13.10.4). The columns are read from the table, so that one it gains is
    # suppressed with the others.
    out[held, setdiff(names(out), c("row_kind", "level", "parent_group",
                                    "row_id", "key"))] <- NA
    withheld_rows <- out[held, c("row_kind", "level", "parent_group")]
  }
  out <- out |>
    dplyr::select(-"key")
  # `design_effect` is in `out` only for the reference edition, where `ci`
  # carried it; the dataset edition never brought it in, so it is not dropped.
  strip <- c("n_ssi", "n_procedures", "n_present_at_surgery", "pooled",
             "ci_lower", "ci_upper")
  if (reference)
    strip <- c(strip, "design_effect")
  result <- out |>
    dplyr::mutate(dplyr::across(
      dplyr::all_of(strip), ~ stats::setNames(.x, NULL)))
  # The suppressed coordinates travel to `calculate_reference_data()`, which
  # records them in the dataset's withheld index; the public accessor hands
  # out the table without them.
  if (reference)
    attr(result, "ssi_withheld") <- withheld_rows
  result
}

# For each SSI of `attribution` (a subset of `.ssi_attribution()`'s output), the
# rows its same-date candidates let it reach (§13.10.1, §13.10.2): the shared
# group NA where a candidate lies outside it, the shared stratum NA where any
# candidate falls in no stratum or the candidates split across strata, and the
# `all_in_remainder` flag set where the candidates share a group and all stand
# in no stratum (the group's remainder). `cat_of` and `stratum_of` name each
# procedure's group and stratum by its event key. A cross-group SSI thus shares
# no group and rides the overall row alone; one split across a stratum and no
# stratum shares no stratum and rides its group's total alone, not the
# remainder. The rate table reads these for its eligible SSIs (below) and for
# the SSIs present at surgery, so both place their counts by one rule.
.ssi_shared_levels <- function(attribution, cat_of, stratum_of) {
  shared_group_chr <- vapply(attribution$same_date_keys, function(keys) {
    # A candidate no group takes (its death-date pair includes it) shares no
    # group, as two different groups do; either leaves the shared group NA.
    cats <- cat_of[as.character(keys)]
    if (length(cats) > 0L && !anyNA(cats) && all(cats == cats[[1]])) {
      cats[[1]]
    } else {
      NA_character_
    }
  }, character(1))
  shared_stratum_chr <- vapply(seq_len(nrow(attribution)), function(i) {
    if (is.na(shared_group_chr[[i]])) return(NA_character_)
    strat <- stratum_of[as.character(attribution$same_date_keys[[i]])]
    if (all(!is.na(strat)) && all(strat == strat[[1]])) strat[[1]] else NA_character_
  }, character(1))
  all_in_remainder <- vapply(seq_len(nrow(attribution)), function(i) {
    if (is.na(shared_group_chr[[i]])) return(FALSE)
    all(is.na(stratum_of[as.character(attribution$same_date_keys[[i]])]))
  }, logical(1))
  tibble::tibble(
    event_key = attribution$event_key,
    shared_group = factor(shared_group_chr, levels = .procedure_group_levels),
    shared_stratum = factor(shared_stratum_chr, levels = .ssi_stratum_levels),
    all_in_remainder = all_in_remainder)
}

# The eligible SSIs of a dataset, each on the row it can reach: one row per
# SSI `.ssi_attribution_source()` finds eligible, on the department of its
# attributed procedure (§13.10.1), with the group and stratum its same-date
# candidates share (`.ssi_shared_levels()`). The SSIs that leave this numerator
# fall in two groups. The voided, punctured, and ungrouped ones are not in the
# rate at all and count wherever else SSIs count. The death-date pair — the SSI
# a procedure on the date of death takes as present at its own surgery — leaves
# with that procedure too, so it stands
# in no `n_ssi`; the
# rate still counts it in `n_present_at_surgery`, which `.ssi_rate_measures()`
# fills (§13.10.1, §13.10.3).
.ssi_numerator_cells <- function(x, use_cache = TRUE, attribution = NULL) {
  # The cells read the SSI rate definitions on top of the surgical placement,
  # so the version rides their key beside the surgical tag: an SSI-only version
  # change retires the cells with the table, which would otherwise rebuild
  # both editions from cells counted under the old definitions.
  cache_key <- paste0("ssi_numerator_cells.v", .surgical_definitions_version(),
                      ".", rate_definition_versions[["ssi_rate_table"]])
  if (use_cache && !is.null(r <- get_cached(x, cache_key)))
    return(r)

  if (is.null(attribution)) attribution <- .ssi_attribution_source(x)
  attribution <- attribution |>
    dplyr::filter(.data$eligible)
  cells <- .surgery_procedure_cells(x, use_cache = use_cache)
  cat_of <- stats::setNames(as.character(cells$pro_cat), cells$event_key)
  stratum_of <- stats::setNames(as.character(cells$pro_stratum), cells$event_key)

  # The row an SSI can reach: the shared verdict the slot stored — the wide read's,
  # which places a carried SSI where the import put it even where a same-date
  # candidate stood on a stay the period dropped — or, for an attribution
  # recomputed over the dataset, the levels derived from these cells. A stored slot
  # carries `shared_group`; a recomputed attribution does not.
  shared <- if ("shared_group" %in% names(attribution)) {
    attribution |>
      dplyr::select("event_key", "shared_group", "shared_stratum",
                    "all_in_remainder")
  } else {
    .ssi_shared_levels(attribution, cat_of, stratum_of)
  }

  attributed <- cells |>
    dplyr::select("event_key", "department_key")
  dplyr::left_join(
    tibble::tibble(
      event_key = attribution$event_key,
      patient_key = attribution$patient_key,
      attributed_key = attribution$attributed_key,
      infection_type = attribution$infection_type),
    shared,
    by = "event_key") |>
    dplyr::left_join(attributed, by = c("attributed_key" = "event_key")) |>
    dplyr::select(
      "event_key", "patient_key", "department_key", "infection_type",
      "shared_group", "shared_stratum", "all_in_remainder") |>
    cache(x, cache_key)
}
