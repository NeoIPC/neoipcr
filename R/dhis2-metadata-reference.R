read_metadata_system <- function(metadata)
{
  system <- purrr::pluck(metadata, "system")
  if(rlang::is_null(system))
    rlang::abort(
      gettextf("Invalid DHIS2 metadata. The %s element is missing.", "system"),
      "neoipcr_metadata_system_missing")

  version <- as.numeric_version(system$version)
  warn_if_unsupported_dhis2(version)

  # The stamp is the server's wall clock with its zone offset
  # (`yyyy-MM-dd'T'HH:mm:ss.SSSZ`). `date` is the instant it denotes;
  # `server_date` is the calendar day the server's own clock showed, the first
  # ten characters — the calendar the enrolment and event dates are on, which
  # DHIS2 writes as wall-clock time without an offset. The instant's UTC day
  # is a day short of it for a server east of UTC exporting before its own
  # midnight has passed in UTC, so an age measured in days is taken on this
  # calendar, not the instant's.
  list(id = uuid::as.UUID(system$id),
       version = version,
       rev = system$rev,
       date = readr::parse_datetime(system$date),
       server_date = readr::parse_date(stringr::str_sub(system$date, end = 10)))
}

read_metadata_program_id <- function(metadata)
{
  program <- metadata |>
    purrr::pluck("programs", 1)

  if(rlang::is_null(program))
    rlang::abort(
      gettextf("Invalid DHIS2 metadata. The %s element is missing.", "program"),
      "neoipcr_metadata_program_missing")

  program_id <- purrr::pluck(program, "id")
  if(rlang::is_null(program_id))
    rlang::abort(
      gettextf("Invalid DHIS2 metadata. The %s element has no %s.", "program", "id"),
      "neoipcr_metadata_program_missing")

  program_id
}

# Read the program-stages metadata into an `eventTypes` tibble.
#
# Returns a named list with two components:
#   * `public`       — schema-conformant tibble matching
#                      `compile_schema(eventTypes_cols, dataset_options)`.
#                      Always returned (never NULL); rows = all program
#                      stages present in the DHIS2 payload, mapped to
#                      the protocol's `event_type_key` factor.
#   * `internal_map` — orchestrator-internal tibble with two columns,
#                      `event_type_key + programStage`. Consumed by
#                      `read_events()` for the raw `programStage` →
#                      `event_type_key` substitution, regardless of
#                      whether `"event_types" %in% include_dhis2_ids`
#                      (that option controls only public exposure of
#                      `programStage`, not internal FK resolution).
read_metadata_programStages <- function(metadata, dataset_options)
{
  opts <- dataset_options

  programStages <- metadata |>
    purrr::pluck("programs", 1, "programStages")

  if(rlang::is_null(programStages))
    rlang::abort(
      gettextf("Invalid DHIS2 metadata. The %s list is missing.", "programStages"),
      "neoipcr_metadata_programStages_missing")

  unnested <- programStages |>
    tibble::tibble() |>
    tidyr::unnest_wider(1) |>
    dplyr::select(!tidyselect::any_of("programStageDataElements"))

  # `code` is absent from the payload entirely when no stage carries one, so
  # materialize it before reading it.
  if(!("code" %in% names(unnested)))
    unnested <- unnested |> dplyr::mutate(code = NA_character_)

  raw <- unnested |>
    dplyr::mutate(
      name = factor(
        .data$name,
        levels = c("Admission","Surgical Procedure","Primary Sepsis/BSI",
                   "Necrotizing enterocolitis","Surgical Site Infection",
                   "Pneumonia","Surveillance-End")),
      event_type_key = factor(
        event_type_key_of(.data$code, .data$name),
        levels = c("adm","pro","bsi","nec","ssi","hap","end"))
    ) |>
    dplyr::arrange(.data$name) |>
    dplyr::mutate(
      displayName = factor(
        .data$displayName,
        levels = unique(.data$displayName)),
      displayFormName = factor(
        .data$displayFormName,
        levels = unique(.data$displayFormName))
    ) |>
    dplyr::rename("programStage" = "id")

  internal_map <- raw |>
    dplyr::select(tidyselect::all_of(c("event_type_key", "programStage")))

  # Besides the columns declared in `eventTypes_cols`, `raw` carries `code` —
  # read to resolve `event_type_key` and then dropped, because the key it
  # produces is the protocol-facing identifier and the DHIS2 code is not part
  # of this tibble's contract.
  public <- raw |>
    finalize_to_schema(eventTypes_cols, opts, scratch = "code")
  assert_schema(public, eventTypes_cols, opts)

  list(public = public, internal_map = internal_map)
}

# Resolve each program stage to its protocol `event_type_key`.
#
# `code` is the contract the canonical metadata is authored against, so it is
# what decides. A stage name is editorial display text — it is localized, and
# its English spelling is a house-style decision that can change — so a name
# can never safely carry a key on its own.
#
# NEOIPC-COMPAT(programstage-code): the NeoIPC deployment predates the
# `NEOIPC_STG_<token>` codes and reports **no** code on any of its seven
# stages, so a stage without a resolvable code still falls back to the English
# name it was created with. Remove `.event_type_key_by_name`, the `dplyr::coalesce`
# below and the uncoded case in `test-dhis2-metadata.R` once every instance
# this package reads reports a code on all seven stages; the name levels on
# `eventTypes$name` are display data and stay either way.
.event_type_key_by_code <- c(
  NEOIPC_STG_ADM       = "adm",
  NEOIPC_STG_SURGERY   = "pro",
  NEOIPC_STG_BSI       = "bsi",
  NEOIPC_STG_NEC       = "nec",
  NEOIPC_STG_SSI       = "ssi",
  NEOIPC_STG_HAP       = "hap",
  NEOIPC_STG_SURV_END  = "end")

# NEOIPC-COMPAT(programstage-code): see `.event_type_key_by_code`.
.event_type_key_by_name <- c(
  "Admission"                 = "adm",
  "Surgical Procedure"        = "pro",
  "Primary Sepsis/BSI"        = "bsi",
  "Necrotizing enterocolitis" = "nec",
  "Surgical Site Infection"   = "ssi",
  "Pneumonia"                 = "hap",
  "Surveillance-End"          = "end")

event_type_key_of <- function(code, name)
{
  by_code <- unname(.event_type_key_by_code[as.character(code)])
  # NEOIPC-COMPAT(programstage-code): see `.event_type_key_by_code`.
  by_name <- unname(.event_type_key_by_name[as.character(name)])
  dplyr::coalesce(by_code, by_name)
}

read_metadata_dataElements <- function(metadata)
{
  programStages <- metadata |>
    purrr::pluck("programs", 1, "programStages")

  if(rlang::is_null(programStages))
    rlang::abort(
      gettextf("Invalid DHIS2 metadata. The %s list is missing.", "programStages"),
      "neoipcr_metadata_programStages_missing")

  programStageTable <- programStages |>
    tibble::tibble() |>
    tidyr::unnest_wider(1)

  if(!("programStageDataElements" %in% names(programStageTable)))
    rlang::abort(
      gettextf("Invalid DHIS2 metadata. The %s list is missing.", "programStageDataElements"),
      "neoipcr_metadata_programStageDataElements_missing")

  programStageTable |>
    dplyr::select("programStageDataElements") |>
    tidyr::unnest_longer(1) |>
    tidyr::unnest_wider(1) |>
    tidyr::unnest_wider(1) |>
    tidyr::hoist("optionSet", optionSet = "code", .remove = FALSE) |>
    dplyr::relocate(dataElement = "id")
}

read_metadata_trackedEntityAttributes <- function(metadata)
{
  programTrackedEntityAttributes <- metadata |>
    purrr::pluck("programs", 1, "programTrackedEntityAttributes")

  if(rlang::is_null(programTrackedEntityAttributes))
    rlang::abort(
      gettextf("Invalid DHIS2 metadata. The %s list is missing.", "programTrackedEntityAttributes"),
      "neoipcr_metadata_programTrackedEntityAttributes_missing")

  programTrackedEntityAttributes |>
    tibble::tibble() |>
    tidyr::unnest_wider(1) |>
    tidyr::unnest_wider(1) |>
    dplyr::rename(attribute = "id") |>
    tidyr::hoist("optionSet", optionSet = "code", .remove = FALSE)
}

read_metadata_AntimicrobialSubstances <- function(metadata)
{
  optionGroupSets <- metadata |>
    purrr::pluck("optionGroupSets")

  if(rlang::is_null(optionGroupSets))
    rlang::abort(
      gettextf("Invalid DHIS2 metadata. The %s list is missing.", "optionGroupSets"),
      "neoipcr_metadata_optionGroupSets_missing")

  optionGroupSets <- optionGroupSets |>
    tibble::tibble() |>
    tidyr::unnest_wider(1) |>
    dplyr::rename(system = "code") |>
    tidyr::unnest_longer(2) |>
    tidyr::unnest_wider(2) |>
    dplyr::rename(group = "code") |>
    dplyr::select(c("system", "group", "options")) |>
    tidyr::unnest_longer("options") |>
    tidyr::hoist("options", code = "code")

  # A group's `options` array may list one option twice; that repeats the
  # same assignment rather than contradicting it, so the rows fall to one
  # before the refusal below and the pivot after it.
  memberships <- read_metadata_options(metadata) |>
    filter_metadata_options("NEOIPC_ANTIMICROBIAL_SUBSTANCES") |>
    dplyr::left_join(optionGroupSets, dplyr::join_by("code")) |>
    dplyr::distinct()
  .assert_one_group_per_set(memberships)
  memberships |>
    tidyr::pivot_wider(names_from = "system", values_from = "group") |>
    dplyr::mutate(
      WHO_AWARE = factor(.data$WHO_AWARE,
                         levels = c(
                           "WHO_AWARE_ACCESS","WHO_AWARE_WATCH",
                           "WHO_AWARE_RESERVE"))) |>
    dplyr::mutate(dplyr::across(tidyselect::where(rlang::is_character), factor))
}

# Refuse metadata that place one substance in 2 groups of an option group
# set: each classification gives a substance at most one group, and the
# toolkit's antibiotic list calls a double placement corrupt; DHIS2 does not
# prevent one, and the wide table below could carry both no better than a
# nameless average of them. The error names every such substance and its
# groups.
.assert_one_group_per_set <- function(memberships) {
  doubles <- memberships |>
    dplyr::filter(!is.na(.data$system)) |>
    dplyr::summarise(groups = list(unique(.data$group)),
                     .by = c("code", "system")) |>
    dplyr::filter(lengths(.data$groups) > 1L)
  if (nrow(doubles) == 0L)
    return(invisible())
  n <- nrow(doubles)
  bullets <- vapply(seq_len(n), function(i)
    gettextf("%s stands in %d groups of the option group set %s: %s.",
             doubles$code[i], length(doubles$groups[[i]]), doubles$system[i],
             paste(sort(unlist(doubles$groups[[i]])), collapse = ", ")),
    character(1))
  rlang::abort(
    c(if (n == 1L)
        gettext("Invalid DHIS2 metadata. One substance stands in more than one group of an option group set, where each classification gives a substance at most one group.")
      else
        gettext("Invalid DHIS2 metadata. Some substances stand in more than one group of an option group set, where each classification gives a substance at most one group."),
      rlang::set_names(bullets, rep("x", n))),
    class = "neoipcr_metadata_double_group_placement")
}

read_metadata_AWaReCategories <- function(metadata)
  aware <- read_metadata_optionGroupSets(
    metadata, "WHO_AWARE",
    c("WHO_AWARE_ACCESS","WHO_AWARE_WATCH","WHO_AWARE_RESERVE"))

read_metadata_atc5Categories <- function(metadata)
  atc5 <- read_metadata_optionGroupSets(metadata, "ATC5") |>
  dplyr::arrange(.data$code) |>
  dplyr::mutate(
    code = factor(.data$code),
    displayShortName = ordered(
      .data$displayShortName, levels = unique(.data$displayShortName)),
    displayName = ordered(
      .data$displayName, levels = unique(.data$displayName)))

# The ids of the units in the org-unit group TEST_UNITS, none where the instance
# lacks the group or the group has no member.
read_metadata_test_unit_ids <- function(metadata)
{
  groups <- purrr::keep(
    metadata[["organisationUnitGroups"]] %||% list(),
    \(group) identical(group[["code"]], "TEST_UNITS"))
  units <- purrr::list_c(purrr::map(groups, "organisationUnits"))
  vapply(units %||% list(), \(unit) as.character(unit[["id"]]), character(1))
}

# Read the NeoIPC trials: the organisation unit groups of the group set
# `NEOIPC_TRIALS`, which the metadata request asks for whenever
# `.trials_requested()` holds. An instance without the group set has no
# trials.
#
# Returns a named list with two components:
#   * `public`  — schema-conformant tibble matching
#                 `compile_schema(trials_cols, dataset_options)`, one row per
#                 trial. `assemble_metadata()` narrows it to the trials with
#                 a department in the dataset.
#   * `members` — orchestrator-internal membership map, one row per trial and
#                 member org unit: `trial_key`, `code` and the raw DHIS2
#                 `orgUnit` id. Consumed by the `trial_filter` department
#                 filter and the department–trial link; stripped at
#                 `import_dhis2()` exit.
#
# A code in `trial_filter` that names no trial aborts: dropping it would leave
# a selection the caller did not make.
read_metadata_trials <- function(metadata, dataset_options)
{
  groups <- purrr::pluck(metadata, "organisationUnitGroupSets") |>
    purrr::detect(\(gs) identical(purrr::pluck(gs, "code"), "NEOIPC_TRIALS")) |>
    purrr::pluck("organisationUnitGroups")

  field <- \(name) purrr::map_chr(groups, \(g) g[[name]] %||% NA_character_)
  trials <- tibble::tibble(
    code               = field("code"),
    displayName        = field("displayName"),
    displayShortName   = field("displayShortName"),
    displayDescription = field("displayDescription"),
    orgUnit            = purrr::map(groups, \(g)
      purrr::map_chr(g$organisationUnits %||% list(), "id")))

  unknown <- setdiff(dataset_options$trial_filter, trials$code)
  if (length(unknown) > 0L)
    rlang::abort(c(
      gettextf("%s names trials the DHIS2 instance does not have.", "`trial_filter`"),
      "x" = paste(unknown, collapse = ", "),
      "i" = gettextf(
        "A trial is an organisation unit group of the group set %s, named by its code.",
        "NEOIPC_TRIALS")),
      class = "neoipcr_unknown_trial")

  trials <- trials |>
    add_key_column("trial_key")

  public <- trials |>
    dplyr::select(!"orgUnit") |>
    finalize_to_schema(trials_cols, dataset_options)
  assert_schema(public, trials_cols, dataset_options)

  # One row per trial and member; `as.character()` keeps the column
  # character when there is no trial at all.
  n_members <- lengths(trials$orgUnit)
  list(
    public  = public,
    members = tibble::tibble(
      trial_key = rep(trials$trial_key, n_members),
      code      = rep(trials$code, n_members),
      orgUnit   = as.character(unlist(trials$orgUnit))))
}

#' @include schema-orgunits.R
NULL

# Read the World Bank income classes from the DHIS2 metadata.
#
# Returns a named list with two components:
#   * `public`      — schema-conformant tibble matching
#                     `compile_schema(worldBankClasses_cols, dataset_options)`.
#                     Always returned (never NULL); shape follows the
#                     three-mode contract on `include_world_bank_class`.
#   * `country_map` — internal lookup tibble with columns
#                     `world_bank_class_key`, `group` (the code of the
#                     class's organisation unit group), and
#                     `organisationUnits` (the nested list of country
#                     group members). Consumed by
#                     `read_metadata_countries()` to enrich each country
#                     with its WB-class membership. NULL when there is no
#                     WB-class metadata to map against (e.g.
#                     `include_world_bank_class == "no"`, or the WB-classes
#                     group set is absent from the response).
read_metadata_wb_classes <- function(metadata, dataset_options)
{
  opts <- dataset_options
  empty_result <- list(
    public      = compile_schema(worldBankClasses_cols, opts),
    country_map = NULL
  )

  if (opts$include_world_bank_class == "no")
    return(empty_result)

  group_sets <- purrr::pluck(metadata, "organisationUnitGroupSets")
  if (rlang::is_null(group_sets) || length(group_sets) < 1L)
    return(empty_result)

  wb_set <- purrr::detect(
    group_sets,
    \(gs) identical(purrr::pluck(gs, "code"), "WORLD_BANK_CLASSES"))
  if (rlang::is_null(wb_set))
    return(empty_result)

  organisationUnitGroups <- purrr::pluck(wb_set, "organisationUnitGroups")
  if (rlang::is_null(organisationUnitGroups) ||
      length(organisationUnitGroups) < 1L)
    return(empty_result)

  organisationUnitGroups <- organisationUnitGroups |>
    tibble::tibble() |>
    tidyr::unnest_wider(1) |>
    dplyr::mutate(
      group = .data$code,
      class = factor(
        stringr::str_extract(
          .data$code,
          "^WORLD_BANK_CLASS_(H|L|LM|UM)_FY_(\\d{4})$",
          group = 1),
        levels = c("L", "LM", "UM", "H")),
      fiscal_year = as.integer(
        stringr::str_extract(
          .data$code,
          "^WORLD_BANK_CLASS_(H|L|LM|UM)_FY_(\\d{4})$",
          group = 2)),
      .keep  = "unused",
      .before = 1) |>
    dplyr::arrange(dplyr::desc(.data$fiscal_year), .data$class)

  # Narrow to the most recent fiscal year that has WB-class rows. Current
  # year downward, stop at first non-empty year. If no row remains (e.g.
  # a metadata snapshot predating any fiscal year we know about), fall
  # back to the empty shape.
  current_year <- as.POSIXlt(Sys.Date())$year + 1900L
  filtered <- NULL
  for (year in current_year:2025L) {
    candidate <- organisationUnitGroups |>
      dplyr::filter(.data$fiscal_year == year)

    if (nrow(candidate) > 0L) {
      filtered <- candidate
      break
    }
  }
  if (is.null(filtered))
    return(empty_result)

  filtered <- filtered |>
    add_key_column("world_bank_class_key")

  country_map <- filtered |>
    dplyr::select(tidyselect::all_of(
      c("world_bank_class_key", "group", "organisationUnits")))

  # `id`, `name`, `displayName`, `organisationUnits` are raw DHIS2 fields
  # unnest_wider'd from the WB-class group response. The orchestrator
  # consumes `organisationUnits` (via `country_map`) for the WB-class
  # inheritance path on hospitals under `include_country = "no"`, and
  # `group`, the group's code, for the error about a country in two classes;
  # the rest are unused public-side. Listed as `scratch` so the new loud
  # finalize doesn't flag them as unintended mismatches.
  public <- filtered |>
    finalize_to_schema(
      worldBankClasses_cols, opts,
      scratch = c("id", "name", "displayName", "displayShortName",
                   "displayDescription", "organisationUnits", "group"))
  assert_schema(public, worldBankClasses_cols, opts)

  list(public = public, country_map = country_map)
}

# Read the country metadata from the DHIS2 metadata response.
#
# Returns a named list with two components:
#   * `public`       — schema-conformant tibble matching
#                      `compile_schema(countries_cols, dataset_options)`.
#                      Always returned (never NULL); shape follows the
#                      three-mode contract on `include_country` (0×0 / 1-col
#                      / full) plus the direct WB-class link-FK when
#                      `include_world_bank_class != "no"`.
#   * `internal_map` — orchestrator-internal lookup tibble with columns
#                      `country` (raw DHIS2 id), `country_key`, `code`
#                      where the request asks for it, and
#                      `world_bank_class_key` where the options do.
#                      Consumed by the orchestrator's post-read joins:
#                      the country_filter narrowing, and the country and
#                      the class of the hospitals and the departments,
#                      also where the public tibble is empty. NULL when the
#                      user opted out of everything country-related.
#
# Metadata without a country end the read where an option needs one, since
# neither the filter nor the keys of the departments can be made without it.
read_metadata_countries <- function(metadata, dataset_options, wb_country_map)
{
  opts <- dataset_options
  empty_result <- list(
    public       = compile_schema(countries_cols, opts),
    internal_map = NULL
  )

  has_country_filter <- length(opts$country_filter) > 0L

  # Early-exit when the user wants nothing country-related and no WB
  # join is needed. Retains legacy behaviour of returning the empty
  # shape without attempting to read the COUNTRY group.
  if (!has_country_filter &&
      opts$include_country == "no" &&
      opts$include_world_bank_class == "no")
    return(empty_result)

  countries <- read_metadata_organisationUnitGroups(metadata, "COUNTRY")
  # DHIS2 can answer a group without a member with an empty list or without
  # the list.
  if (!is.null(countries))
    countries <- countries |>
      dplyr::select(tidyselect::any_of("organisationUnits")) |>
      tidyr::unnest_longer(tidyselect::any_of("organisationUnits"))
  if (is.null(countries) || nrow(countries) == 0L || ncol(countries) == 0L)
    .abort_countries_missing(opts)

  countries <- countries |>
    tidyr::unnest_wider(1) |>
    # The request asks for a country's names only where the dataset shows them.
    dplyr::mutate(dplyr::across(!tidyselect::any_of(c("id", "name")), ordered)) |>
    dplyr::relocate("id", .before = 1) |>
    dplyr::rename(country = "id") |>
    add_key_column("country_key")

  if (opts$include_world_bank_class != "no" && !is.null(wb_country_map)) {
    countries <- countries |>
      dplyr::left_join(
        wb_country_map |>
          tidyr::unnest_longer("organisationUnits") |>
          tidyr::hoist("organisationUnits", country = list(1L)),
        dplyr::join_by("country"))
    .assert_one_class_per_country(countries)
    countries <- countries |>
      dplyr::select(!"group")
  }

  # The schema declares `world_bank_class_key` under any non-"no" WB
  # option — this is a static schema-level fact, independent of whether
  # actual WB-class metadata was present in the response. If the WB
  # metadata was empty (wb_country_map NULL or no matching rows),
  # materialize the column as NA so finalize_to_schema can select it.
  if (opts$include_world_bank_class != "no" &&
      !("world_bank_class_key" %in% names(countries)))
    countries$world_bank_class_key <- NA_integer_

  # Orchestrator-internal lookup — carries the raw DHIS2 `country` id
  # and the `code` needed for `country_filter` narrowing, `country_key` for
  # joining back to the public tibble, and the WB class for the hospitals and
  # the departments, which the public tibble does not hold where it is empty.
  # Kept outside the public schema because DHIS2 id exposure is gated
  # separately (`include_dhis2_ids == "countries"`), and `code` is internal
  # to filtering, not to the public output.
  internal_map <- countries |>
    dplyr::select(tidyselect::any_of(
      c("country", "code", "country_key", "world_bank_class_key")))

  # `country` is the raw DHIS2 org-unit id; kept only on `internal_map`
  # for orchestrator-side joins (country_filter narrowing, hospitals
  # country_key lookup). The schema deliberately doesn't expose it in
  # the public tibble (that's gated by `include_dhis2_ids == "countries"`
  # at a future Phase B sub-task), so it's `scratch` for the finalize.
  public <- countries |>
    finalize_to_schema(countries_cols, opts, scratch = "country")
  assert_schema(public, countries_cols, opts)

  list(public = public, internal_map = internal_map)
}

# Refuse metadata in which the group COUNTRY is missing or without a member,
# and name the options that need it.
.abort_countries_missing <- function(dataset_options) {
  needing <- c(
    if (length(dataset_options$country_filter) > 0L) "`country_filter`",
    if (dataset_options$include_country != "no") "`include_country`",
    if (dataset_options$include_world_bank_class != "no")
      "`include_world_bank_class`")
  rlang::abort(
    c(gettext("Invalid DHIS2 metadata. The organisation unit group COUNTRY is missing or holds no country."),
      i = gettextf("The dataset options need it: %s.",
                   paste(needing, collapse = ", "))),
    class = "neoipcr_metadata_countries_missing")
}

# Refuse metadata that place one country in 2 World Bank classes of the fiscal
# year that the import reads. The World Bank gives a country one class for each
# year, and DHIS2 does not prevent a second. Every department of the country
# would then stand twice, its patients and stays several times, and the
# validation would remove them all. `countries` holds a row for each country
# and class group; the error names every such country by its code, which
# get_metadata_request() asks for wherever a class is, and its groups.
.assert_one_class_per_country <- function(countries) {
  # An answer in which no country has a code lacks the column.
  if (!"code" %in% names(countries))
    countries$code <- NA_character_
  doubles <- countries |>
    dplyr::mutate(code = as.character(.data$code)) |>
    dplyr::summarise(groups = list(unique(.data$group)),
                     .by = c("country", "code")) |>
    dplyr::filter(lengths(.data$groups) > 1L)
  if (nrow(doubles) == 0L)
    return(invisible())
  n <- nrow(doubles)
  bullets <- vapply(seq_len(n), function(i)
    gettextf("%s stands in %d groups: %s.",
             dplyr::coalesce(doubles$code[i], doubles$country[i]),
             length(doubles$groups[[i]]),
             paste(sort(doubles$groups[[i]]), collapse = ", ")),
    character(1))
  rlang::abort(
    c(if (n == 1L)
        gettext("Invalid DHIS2 metadata. One country stands in more than one World Bank class of a fiscal year, which gives each country one class.")
      else
        gettext("Invalid DHIS2 metadata. Some countries stand in more than one World Bank class of a fiscal year, which gives each country one class."),
      rlang::set_names(bullets, rep("x", n))),
    class = "neoipcr_metadata_double_world_bank_class")
}

# Read the DHIS2 custom-attribute definitions that apply to organisation
# units.
#
# Returns a named list with two components:
#   * `public`       — schema-conformant tibble matching
#                      `compile_schema(orgUnitAttributes_cols, opts)`: 0×0
#                      unless the caller opted into an entity's attribute
#                      values, else `code`, `name`, `valueType`.
#   * `internal_map` — orchestrator-internal tibble with `attribute` (the
#                      DHIS2 UID), `code` and `valueType` for the coded
#                      definitions. Present whatever the gate says: the
#                      orchestrator resolves every value — the always-fetched
#                      `IsTestunit` included — by code through it. A
#                      definition without a code cannot be addressed by a
#                      consumer, so it is left out of the map and its values
#                      take the resolver's drop-with-log path.
read_metadata_orgUnitAttributes <- function(metadata, dataset_options)
{
  opts <- dataset_options
  empty_map <- tibble::tibble(
    attribute = character(), code = character(), valueType = character())

  attributes <- metadata |>
    purrr::pluck("attributes")

  if (rlang::is_null(attributes) || length(attributes) < 1L)
    return(list(
      public       = compile_schema(orgUnitAttributes_cols, opts),
      internal_map = empty_map))

  raw <- attributes |>
    tibble::tibble() |>
    tidyr::unnest_wider(1)

  # DHIS2 omits a field that is empty on every row; materialize the columns
  # the schema declares before reading them.
  for (col in c("code", "name", "valueType"))
    if (!(col %in% names(raw)))
      raw[[col]] <- NA_character_

  raw <- raw |>
    dplyr::rename(attribute = "id") |>
    dplyr::mutate(
      code      = as.character(.data$code),
      name      = as.character(.data$name),
      valueType = as.character(.data$valueType)) |>
    dplyr::arrange(.data$code)

  # A definition without a code cannot be addressed and its values are never
  # imported, so it is listed nowhere: the map resolves values by code, and
  # the public tibble describes the attributes whose values can arrive.
  coded <- raw |>
    dplyr::filter(!is.na(.data$code))

  internal_map <- coded |>
    dplyr::select("attribute", "code", "valueType")

  public <- coded |>
    dplyr::select("attribute", "code", "name", "valueType") |>
    finalize_to_schema(orgUnitAttributes_cols, opts, scratch = "attribute")
  assert_schema(public, orgUnitAttributes_cols, opts)

  list(public = public, internal_map = internal_map)
}

read_metadata_optionGroupSets <- function(
    metadata, filter, code_levels = NULL, ordered = FALSE)
{
  optionGroupSets <- metadata |>
    purrr::pluck("optionGroupSets")

  if(rlang::is_null(optionGroupSets))
    rlang::abort(
      gettextf("Invalid DHIS2 metadata. The %s list is missing.", "optionGroupSets"),
      "neoipcr_metadata_optionGroupSets_missing")

  optionGroupSets <- optionGroupSets |>
    tibble::tibble() |>
    tidyr::unnest_wider(1) |>
    dplyr::filter(.data$code == filter)

  if(nrow(optionGroupSets) < 1)
    rlang::abort(
      gettextf(
        "Invalid DHIS2 metadata. The %s list does not contain elements with code %s.",
        "optionGroupSets", filter), "neoipcr_metadata_optionGroupSets_code_missing")

  optionGroupSets <- optionGroupSets |>
    dplyr::select(2) |>
    tidyr::unnest_longer(1) |>
    tidyr::unnest_wider(1) |>
    dplyr::select(!"options")

  if(!rlang::is_null(code_levels))
    optionGroupSets <- optionGroupSets |>
    dplyr::mutate(
      code = factor(.data$code, levels = code_levels, ordered = ordered)) |>
    dplyr::arrange(.data$code) |>
    dplyr::mutate(
      displayName = factor(
        .data$displayName,
        levels = unique(.data$displayName),
        ordered = ordered),
      displayFormName = factor(
        .data$displayShortName,
        levels = unique(.data$displayShortName),
        ordered = ordered))

  optionGroupSets
}

read_metadata_organisationUnitGroups <- function(metadata, code_filter)
{
  organisationUnitGroups <- metadata |>
    purrr::pluck("organisationUnitGroups")

  if(rlang::is_null(organisationUnitGroups) || length(organisationUnitGroups) < 1 || length(organisationUnitGroups[[1]]) < 1)
    return(NULL)

  organisationUnitGroups |>
    tibble::tibble() |>
    tidyr::unnest_wider(1) |>
    dplyr::filter(.data$code == code_filter)
}
