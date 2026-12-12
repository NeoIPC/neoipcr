# The enrolments under the stay-leg names: a denominator joins enrolments
# onto patients excluding the shared names, where the patient record's own
# hierarchy would otherwise win. Renaming first lets the stay's chain
# survive that exclusion and gives the grouping column the same name,
# `enrollment_department_key`, that the events table carries.
.enrollment_hierarchy_cols <- function(enrollments) {
  # `recycle0` keeps the renaming empty when the selection is: `paste0`
  # without it returns one name for zero columns, which `rename_with`
  # rejects.
  dplyr::rename_with(
    enrollments, ~ paste0("enrollment_", .x, recycle0 = TRUE),
    tidyselect::any_of(.hierarchy_key_names))
}

get_risk_population <- function(x, group_cols = NULL, use_cache = TRUE) {
  if(is.null(group_cols))
    cache_key <- "risk_population"
  else
    cache_key <- paste0("risk_population_by.", paste0(group_cols, collapse = "."))

  if(use_cache && !is.null(r <- get_cached(x, cache_key)))
    return(r)

  enrollments <- .enrollment_hierarchy_cols(x$enrollments)
  x$patients |>
    dplyr::inner_join(
      enrollments |>
        dplyr::select(tidyselect::all_of(c("patient_key",setdiff(names(enrollments),names(x$patients))))),
      dplyr::join_by("patient_key")) |>
    dplyr::group_by(dplyr::across(tidyselect::all_of(group_cols))) |>
    dplyr::summarise(
      n_enrollments = dplyr::n(),
      n_patients = dplyr::n_distinct(.data$patient_key),
      .groups = "drop") |>
    cache(x, cache_key)
}

# The surgery form's three code columns, an absent one standing in as a
# missing value in every row: a dataset taken from a form version without
# the side codes counts like one whose procedures hold no side code.
.surgery_code_columns <- function(surgeryData) {
  for (col in c("main_procedure_code", "side_procedure_code_1",
                "side_procedure_code_2"))
    if (!(col %in% names(surgeryData)))
      surgeryData <- dplyr::mutate(surgeryData, !!col := NA_character_)
  surgeryData
}

# The surgical counts of §13.9: `n_patients_operated`, the patients with at
# least one surgical procedure in the row, and `n_operations`, the row's
# surgical procedures. A procedure counts under the classifier's verdict
# over all three of its codes, so a pending code that holds the whole
# procedure keeps it out and a side code that places it brings it in; it
# belongs to the stay it was recorded on, which carries the department and
# the rest of the hierarchy. The surgery table and the dataset's surgical
# counts both stand on this denominator and no other, so neither joins the
# surveillance-end forms or any substance data: a patient operated on counts
# whether or not the stay records an antibiotic.
get_surgery_counts <- function(x, group_cols = NULL, use_cache = TRUE) {
  v <- paste0(".v", .surgical_definitions_version())
  if(is.null(group_cols))
    cache_key <- paste0("surgery_counts", v)
  else
    cache_key <- paste0("surgery_counts_by.", paste0(group_cols, collapse = "."), v)

  if(use_cache && !is.null(r <- get_cached(x, cache_key)))
      return(r)

  surgeryData <- .surgery_code_columns(x$surgeryData)
  surgeryData <- dplyr::mutate(
    surgeryData,
    pro_cat = get_procedure_group(
      .data$main_procedure_code, .data$side_procedure_code_1,
      .data$side_procedure_code_2))
  surgeryData <- dplyr::filter(
    surgeryData, as.character(.data$pro_cat) %in% .procedure_group_levels)

  # The events table already carries the stay-leg hierarchy columns under
  # the very names the denominators group by, so the enrolments join brings
  # only the columns the events table lacks — the patient key among them —
  # under the exclusion the other denominators use, rather than a second
  # copy of the chain.
  stays <- x$events |>
    dplyr::inner_join(surgeryData, dplyr::join_by("event_key"))
  enrollments <- .enrollment_hierarchy_cols(x$enrollments)
  stays |>
    dplyr::inner_join(
      enrollments |>
        dplyr::select(
          c("enrollment_key",
            !tidyselect::any_of(names(stays)))),
      dplyr::join_by("enrollment_key")) |>
    dplyr::group_by(dplyr::across(tidyselect::all_of(group_cols))) |>
    dplyr::summarise(
      n_patients_operated = dplyr::n_distinct(.data$patient_key),
      n_operations = dplyr::n(),
      .groups = "drop") |>
    cache(x, cache_key)
}

# Every surgical procedure of a dataset as the SSI rate table sees it: one
# row per surgical procedure — those whose codes no group takes left out as in
# get_surgery_counts() — each placed in its group and its infection-risk
# stratum, and on the stay leg whose department counts it. The SSI rate
# divides the SSIs attributed to a procedure by these procedures, so a
# procedure and the SSI attributed to it must fall in the same cell, in the
# department of the stay holding the procedure (§13.10.1); the stratum and the
# class I procedures that fall in none, the group's remainder, decide which
# rows the rate prints (§13.10.2). The department is the cell's own third
# dimension: the dataset edition sums this grid over departments, the
# per-department edition reads it, so it is carried here for both. A procedure
# on the date of a death form and one to which an SSI present at surgery is
# attributed still stand here: the rate builder removes them with the SSI, so
# they leave no empty cell behind.
.surgery_procedure_cells <- function(x, use_cache = TRUE) {
  v <- paste0(".v", .surgical_definitions_version())
  cache_key <- paste0("surgery_procedure_cells", v)
  if (use_cache && !is.null(r <- get_cached(x, cache_key)))
    return(r)

  surgeryData <- .surgery_code_columns(x$surgeryData) |>
    dplyr::mutate(
      pro_cat = get_procedure_group(
        .data$main_procedure_code, .data$side_procedure_code_1,
        .data$side_procedure_code_2)) |>
    dplyr::filter(as.character(.data$pro_cat) %in% .procedure_group_levels) |>
    dplyr::mutate(
      pro_stratum = .procedure_risk_stratum(
        .data$main_procedure_code, .data$side_procedure_code_1,
        .data$side_procedure_code_2, .data$wound_class, .data$implant,
        .data$primary_closure)) |>
    dplyr::select(
      "event_key", "pro_cat", "pro_stratum",
      "main_procedure_code", "side_procedure_code_1",
      "side_procedure_code_2", "wound_class", "implant", "primary_closure")

  # As get_surgery_counts(): the events table already carries the stay-leg
  # department, and the enrolments join brings the patient key it lacks. Unlike
  # get_surgery_counts(), this reads only the stays a cancellation did not
  # end: §13.10.1 holds a period's numerator and denominator to the same
  # procedures, and the attribution the numerator rests on already skips a
  # cancelled stay's procedure, so the denominator must not count it.
  stays <- x$events |>
    dplyr::filter(.data$enrollment_key %in% .non_cancelled_enrolment_keys(x)) |>
    dplyr::inner_join(surgeryData, dplyr::join_by("event_key"))
  enrollments <- .enrollment_hierarchy_cols(x$enrollments)
  stays |>
    dplyr::inner_join(
      enrollments |>
        dplyr::select(
          c("enrollment_key", !tidyselect::any_of(names(stays)))),
      dplyr::join_by("enrollment_key")) |>
    dplyr::select(
      "event_key", "patient_key", "pro_cat", "pro_stratum",
      department_key = "enrollment_department_key") |>
    dplyr::relocate("department_key", .after = "patient_key") |>
    cache(x, cache_key)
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
    shared_stratum = factor(
      shared_stratum_chr,
      levels = c("clean", "clean_with_implant", "clean_contaminated",
                 "contaminated_or_dirty")),
    all_in_remainder = all_in_remainder)
}

# The eligible SSIs of a dataset, each on the row it can reach: one row per
# SSI `.ssi_attribution_source()` finds eligible, in its attributed
# procedure's department (§13.10.1), the cell's department the per-department
# edition reads
# and this dataset edition sums over, with the group and stratum its same-date
# candidates share (`.ssi_shared_levels()`). The ineligible (voided, punctured,
# ungrouped, and the death-date pair, decision 5 of the attribution) leave here
# and count in the other SSI tables, not the rate (§13.10.1).
.ssi_numerator_cells <- function(x, use_cache = TRUE) {
  cache_key <- paste0(".v", .surgical_definitions_version())
  cache_key <- paste0("ssi_numerator_cells", cache_key)
  if (use_cache && !is.null(r <- get_cached(x, cache_key)))
    return(r)

  attribution <- .ssi_attribution_source(x) |>
    dplyr::filter(.data$eligible)
  cells <- .surgery_procedure_cells(x, use_cache = use_cache)
  cat_of <- stats::setNames(as.character(cells$pro_cat), cells$event_key)
  stratum_of <- stats::setNames(as.character(cells$pro_stratum), cells$event_key)

  attributed <- cells |>
    dplyr::select("event_key", "department_key")
  dplyr::left_join(
    tibble::tibble(
      event_key = attribution$event_key,
      patient_key = attribution$patient_key,
      attributed_key = attribution$attributed_key,
      infection_type = attribution$infection_type),
    .ssi_shared_levels(attribution, cat_of, stratum_of),
    by = "event_key") |>
    dplyr::left_join(attributed, by = c("attributed_key" = "event_key")) |>
    dplyr::select(
      "event_key", "patient_key", "department_key", "infection_type",
      "shared_group", "shared_stratum", "all_in_remainder") |>
    cache(x, cache_key)
}

# The surveillance-end forms with their substance-day categories' days: one
# row per form, since a stay without an antimicrobial-substance entry is at
# risk like the others. The aware days reach the form through a left join:
# get_aware_days() holds a column for every category, so what the join leaves
# NA is a stay whose form names no substance at all, and its days stand at 0
# rather than missing.
.join_aware_days <- function(end_data, aware_days) {
  aware_cols <- names(aware_days)[names(aware_days) != "event_key"]
  end_data |>
    dplyr::left_join(aware_days, dplyr::join_by("event_key")) |>
    dplyr::mutate(dplyr::across(
      dplyr::any_of(aware_cols),
      ~ dplyr::if_else(is.na(.x), 0L, as.integer(.x))))
}

get_risk_time <- function(x, group_cols = NULL, use_cache = TRUE) {
  if(is.null(group_cols))
    cache_key <- "risk_time"
  else
    cache_key <- paste0("risk_time_by.", paste0(group_cols, collapse = "."))

  if(use_cache && !is.null(r <- get_cached(x, cache_key)))
      return(r)

  enrollments <- .enrollment_hierarchy_cols(x$enrollments)
  x$patients |>
    dplyr::mutate(
      bw50 = bw50(.data$birth_weight),
      bw125 = bw125(.data$birth_weight),
      bw250 = bw250(.data$birth_weight),
      bw500 = bw500(.data$birth_weight),
      comp_gw = as.integer(.data$total_gestation_days / 7)) |>
    dplyr::inner_join(
      enrollments |>
        dplyr::select(
          c(
            "patient_key",
            !tidyselect::any_of(c(names(x$patients))))
        ) |>
        dplyr::inner_join(
          x$events |>
            dplyr::select("enrollment_key", "event_key") |>
            dplyr::inner_join(
              .join_aware_days(
                x$surveillanceEndData,
                get_aware_days(x, use_cache)),
              dplyr::join_by("event_key")),
          dplyr::join_by("enrollment_key")),
      dplyr::join_by("patient_key")) |>
    dplyr::group_by(dplyr::across(tidyselect::all_of(group_cols))) |>
    dplyr::summarise(dplyr::across(!"total_gestation_days" & tidyselect::ends_with("_days"), sum), .groups = "drop") |>
    dplyr::mutate(
      dplyr::across(
        !tidyselect::all_of(c(group_cols,"patient_days")),
        ~ dplyr::if_else(
          .data$patient_days == 0L, NA_real_, .x / .data$patient_days * 100),
        .names = "{.col}_rate")) |>
    dplyr::rename_with(~ stringr::str_remove_all(.x, "days_")) |>
    cache(x, cache_key)
}

# The stored day columns of the eight exposure factors the reports' table of
# exposed patients counts, in that table's order. The Access, Watch, and
# Reserve days are substance-days of their own, summed from the antibiotic
# entries by `get_aware_days()`, and enter the usage density table, not this
# one.
exposure_factor_day_columns <- c(
  "cvc_days", "pvc_days", "inv_days", "niv_days", "ab_days",
  "human_milk_days", "probiotic_days", "kangaroo_care_days")

# The exposure days of the eight factors, per patient: one row per patient
# and stay department, the day columns summed over the patient's completed
# stays. The enrolments pass through `.enrollment_hierarchy_cols()` so the
# stay's own key survives the join's name exclusion at every tier and the
# patient record's department never wins, as in `get_risk_time()`.
get_patient_exposure_days <- function(x, use_cache = TRUE) {
  cache_key <- "patient_exposure_days"
  if (use_cache && !is.null(r <- get_cached(x, cache_key)))
    return(r)

  enrollments <- .enrollment_hierarchy_cols(x$enrollments)
  x$patients |>
    dplyr::inner_join(
      enrollments |>
        dplyr::select(
          c(
            "patient_key",
            !tidyselect::any_of(c(names(x$patients))))
        ),
      dplyr::join_by("patient_key")) |>
    dplyr::inner_join(
      x$events |>
        dplyr::select("enrollment_key", "event_key"),
      dplyr::join_by("enrollment_key")) |>
    dplyr::inner_join(
      x$surveillanceEndData |>
        dplyr::select(
          "event_key", tidyselect::all_of(exposure_factor_day_columns)),
      dplyr::join_by("event_key")) |>
    dplyr::group_by(dplyr::across(
      tidyselect::all_of(c("patient_key", "enrollment_department_key")))) |>
    # The eight day counts are compulsory on a completed surveillance-end
    # form, so a stay that leaves one blank records no days of that factor:
    # a blank adds none of its stay's days, a patient whose forms are all
    # blank counts as not exposed and stays in the denominator, and the
    # patient's other stays still count the days that are known.
    dplyr::summarise(
      dplyr::across(tidyselect::all_of(exposure_factor_day_columns),
                    ~ sum(.x, na.rm = TRUE)),
      .groups = "drop") |>
    cache(x, cache_key)
}

get_procedures <- function(x, group_cols = NULL, use_cache = TRUE) {
  v <- paste0(".v", .surgical_definitions_version())
  if(is.null(group_cols))
    cache_key <- paste0("procedures", v)
  else
    cache_key <- paste0("procedures_by.", paste0(group_cols, collapse = "."), v)

  if(use_cache && !is.null(r <- get_cached(x, cache_key)))
    return(r)

  surgeryData <- .surgery_code_columns(x$surgeryData)
  # The classifier's verdict over the main and the side codes together, as
  # in get_surgery_counts(), decides both whether a procedure counts and in
  # whose row: a procedure a side code places is that group's procedure,
  # and one a held pending code keeps unknown stays out of both paths.
  surgeryData <- dplyr::mutate(
    surgeryData,
    pro_cat = get_procedure_group(
      .data$main_procedure_code, .data$side_procedure_code_1,
      .data$side_procedure_code_2))
  surgeryData <- dplyr::filter(
    surgeryData, as.character(.data$pro_cat) %in% .procedure_group_levels)

  x$events |>
    dplyr::inner_join(surgeryData, dplyr::join_by("event_key")) |>
    dplyr::group_by(dplyr::across(tidyselect::all_of(group_cols))) |>
    dplyr::summarise(n = dplyr::n(), .groups = "drop") |>
    cache(x, cache_key)
}

# The AWaRe categories a substance's days are counted under, in the order they
# become the risk time's `<level>_days` columns: Access, Watch, Reserve, and
# the not-classified category of `.aware_level()`.
aware_levels <- c("a", "w", "r", "nc")

# The factors the usage density tables show, in the order they show them:
# the catheters' and the ventilations' days, the antibiotics' days standing
# over their substance entries, the AWaRe categories, and the care factors.
usage_density_display_levels <- c(
  "cvc", "pvc", "vs", "inv", "niv", "ab",
  aware_levels,
  "human_milk", "probiotic", "kangaroo_care")

# The AWaRe category a substance's option carries, with "Not classified" for
# a substance the AWaRe classification names no category of — a substance
# with none, or with an option-set value that is neither Access, Watch, nor
# Reserve, counts in its own category beside those three, never in a row no
# report can label.
.aware_level <- function(who_aware) {
  dplyr::coalesce(
    tolower(
      stringr::str_extract(who_aware, "^WHO_AWARE_(A|W|R).+$", group = 1)),
    "nc") |>
    factor(levels = aware_levels)
}

get_substance_days <- function(
    x, level = c("substance", "atc5", "aware"), use_cache = TRUE) {
  level <- match.arg(level)
  cache_key <- paste0("substance_days.", level)
  if (use_cache && !is.null(r <- get_cached(x, cache_key)))
    return(r)

  # Per-event, per-substance base data. An entry that records a substance but
  # no days adds no days; every sum counts the days that are known.
  base <- x$substanceDays |>
    dplyr::group_by(.data$event_key, .data$substance_code) |>
    dplyr::summarise(days = sum(.data$days, na.rm = TRUE), .groups = "drop") |>
    dplyr::inner_join(
      x$metadata$antimicrobialSubstances |>
        dplyr::select(tidyselect::all_of(c("code", "displayName", "WHO_AWARE", "ATC5"))),
      dplyr::join_by("substance_code" == "code"))

  r <- switch(level,
    substance = base |>
      dplyr::mutate(
        event_key = .data$event_key,
        code = .data$substance_code,
        display_name = as.character(.data$displayName),
        days = .data$days,
        .keep = "none"),

    atc5 = {
      atc5_names <- x$metadata$atc5Categories |>
        dplyr::mutate(
          atc5_code = as.character(.data$code),
          atc5_name = as.character(.data$displayName),
          .keep = "none")

      base |>
        dplyr::mutate(atc5_code = as.character(.data$ATC5)) |>
        dplyr::left_join(atc5_names, dplyr::join_by("atc5_code")) |>
        dplyr::group_by(.data$event_key, .data$atc5_code, .data$atc5_name) |>
        dplyr::summarise(days = sum(.data$days, na.rm = TRUE), .groups = "drop") |>
        dplyr::mutate(
          event_key = .data$event_key,
          code = .data$atc5_code,
          display_name = .data$atc5_name,
          days = .data$days,
          .keep = "none")
    },

    aware = base |>
      dplyr::mutate(AWaRe = .aware_level(.data$WHO_AWARE)) |>
      dplyr::group_by(.data$event_key, .data$AWaRe) |>
      dplyr::summarise(days = sum(.data$days, na.rm = TRUE), .groups = "drop") |>
      dplyr::mutate(
        event_key = .data$event_key,
        code = .data$AWaRe,
        display_name = NA_character_,
        days = .data$days,
        .keep = "none")
  )

  cache(r, x, cache_key)
}

summarise_substance_days <- function(
    x, level = c("substance", "atc5", "aware"),
    group_cols = NULL, use_cache = TRUE) {
  level <- match.arg(level)
  cache_key <- if (is.null(group_cols))
    paste0("substance_days_sum.", level)
  else
    paste0("substance_days_sum.", level, ".", paste0(group_cols, collapse = "."))
  if (use_cache && !is.null(r <- get_cached(x, cache_key)))
    return(r)

  # Per-event, per-substance base data. An entry that records a substance but
  # no days adds no days; every sum counts the days that are known.
  base <- x$substanceDays |>
    dplyr::group_by(.data$event_key, .data$substance_code) |>
    dplyr::summarise(days = sum(.data$days, na.rm = TRUE), .groups = "drop") |>
    dplyr::inner_join(
      x$metadata$antimicrobialSubstances |>
        dplyr::select(tidyselect::all_of(c("code", "displayName", "WHO_AWARE", "ATC5"))),
      dplyr::join_by("substance_code" == "code"))

  # Join group_cols from events if needed
  if (!is.null(group_cols)) {
    base <- base |>
      dplyr::inner_join(
        x$events |>
          dplyr::select(tidyselect::all_of(c("event_key", group_cols))),
        dplyr::join_by("event_key"))
  }

  r <- switch(level,
    substance = base |>
      dplyr::group_by(
        dplyr::across(tidyselect::all_of(group_cols)),
        code = .data$substance_code,
        display_name = as.character(.data$displayName)) |>
      dplyr::summarise(days = sum(.data$days, na.rm = TRUE), .groups = "drop"),

    atc5 = {
      atc5_names <- x$metadata$atc5Categories |>
        dplyr::mutate(
          atc5_code = as.character(.data$code),
          atc5_name = as.character(.data$displayName),
          .keep = "none")

      base |>
        dplyr::mutate(atc5_code = as.character(.data$ATC5)) |>
        dplyr::left_join(atc5_names, dplyr::join_by("atc5_code")) |>
        dplyr::group_by(
          dplyr::across(tidyselect::all_of(group_cols)),
          code = .data$atc5_code,
          display_name = .data$atc5_name) |>
      dplyr::summarise(days = sum(.data$days, na.rm = TRUE), .groups = "drop")
    },

    aware = base |>
      dplyr::mutate(AWaRe = .aware_level(.data$WHO_AWARE)) |>
      # Ungrouped, every category holds a row, at 0 known days where no
      # entry names it; grouped, a department without entries holds none: a
      # missing row reads as no data, a 0 reads as none used.
      dplyr::group_by(
        dplyr::across(tidyselect::all_of(group_cols)),
        code = .data$AWaRe,
        .drop = FALSE) |>
      dplyr::summarise(days = sum(.data$days, na.rm = TRUE), .groups = "drop") |>
      dplyr::mutate(display_name = NA_character_)
  )

  cache(r, x, cache_key)
}

# The patients receiving a substance or an ATC5 group: the (patient, code)
# pairs of the entries that record a substance of the metadata in a stay
# counted in the period, a patient once per code however many entries
# record it. An entry receives as it is entered, whether or not it records
# days: the API design's §13.7 gives a patient as receiving a substance
# where an entry records it, and the share of the patients given any
# antibiotic, over these patients and their group's, must therefore rest
# on the entries, not on the day totals, whose known days an entry without
# days adds nothing to. A stay counts in the period as the risk time counts
# it: its surveillance-end event, the surveillance ended within the
# dataset's period, stands on an enrolment of a patient of the dataset.
# The patient of an entry is the entry's stay's, and the department of
# both is the stay's, read off the events: the patient record's own unit
# owns neither. The day totals' discipline stands: an entry naming a
# substance the metadata lacks records no substance and counts nowhere. At
# the "atc5" level, code is the group's, and the group of no ATC5 code
# stands at the code of none, as at the day totals.
get_substance_receiving_patients <- function(
    x, level = c("substance", "atc5"), group_cols = NULL,
    use_cache = TRUE) {
  level <- match.arg(level)
  cache_key <- paste0("substance_receiving.", level)
  if (!is.null(group_cols))
    cache_key <- paste0(cache_key, ".", paste0(group_cols, collapse = "."))
  if (use_cache && !is.null(r <- get_cached(x, cache_key)))
    return(r)

  # The stays counted in the period: the chain get_risk_time() counts a
  # stay over, kept to its identity, beside the events columns it groups
  # the entries by. The join carries event_key, which the stay keys on, to
  # the entry side.
  enrollments <- .enrollment_hierarchy_cols(x$enrollments)
  stays <- x$patients |>
    dplyr::select("patient_key") |>
    dplyr::inner_join(
      enrollments |>
        dplyr::select(tidyselect::all_of(
          c("patient_key", "enrollment_key"))),
      dplyr::join_by("patient_key")) |>
    dplyr::inner_join(
      x$events |>
        dplyr::filter(.data$event_type_key == "end") |>
        dplyr::select(tidyselect::all_of(
          c("event_key", "enrollment_key", "patient_key", group_cols))),
      dplyr::join_by("enrollment_key", "patient_key"))

  base <- x$substanceDays |>
    dplyr::inner_join(
      x$metadata$antimicrobialSubstances |>
        dplyr::select(tidyselect::all_of(c("code", "displayName", "ATC5"))),
      dplyr::join_by("substance_code" == "code")) |>
    dplyr::inner_join(stays, dplyr::join_by("event_key"))

  r <- switch(level,
    substance = base |>
      dplyr::mutate(
        code = .data$substance_code,
        display_name = as.character(.data$displayName),
        .keep = "all"),
    atc5 = base |>
      dplyr::mutate(
        code = as.character(.data$ATC5),
        display_name = NA_character_,
        .keep = "all")
  ) |>
    dplyr::distinct(
      dplyr::across(tidyselect::any_of(group_cols)),
      .data$code, .data$display_name, .data$patient_key)

  cache(r, x, cache_key)
}

get_aware_days <- function(x, use_cache = TRUE) {
  if (use_cache && !is.null(r <- get_cached(x, "aware_days")))
    return(r)

  r <- get_substance_days(x, level = "aware", use_cache = use_cache) |>
    dplyr::select("event_key", AWaRe = "code", "days") |>
    tidyr::pivot_wider(
      names_from = "AWaRe",
      values_from = "days",
      names_glue = "{AWaRe}_{.value}",
      values_fill = 0L)
  # pivot_wider builds a column only for a category present in the data; every
  # stay needs one for each AWaRe category, so add those the pivot left out.
  # `aware_days` reaches its forms through the left join of
  # `.join_aware_days()`, where an absent stay's days are set to 0.
  for (col in paste0(aware_levels, "_days"))
    if (!col %in% names(r))
      r[[col]] <- 0L
  r <- r |>
    dplyr::mutate(dplyr::across(
      tidyselect::ends_with("_days"), as.integer))

  cache(r, x, "aware_days")
}
