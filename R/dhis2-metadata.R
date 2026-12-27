get_metadata <- function(d2_req_base, user_info, dataset_options)
{
  md_req_base <- d2_req_base |>
    httr2::req_url_query(
      paging = "false",
      translate = tolower(dataset_options$translate))

  if(dataset_options$translate &&
     rlang::is_character(dataset_options$locale, n = 1))
    md_req_base <- md_req_base |>
      httr2::req_url_query(
        locale = dataset_options$locale)

  # The department read is scoped to one capture unit per request (see
  # `get_organisationUnit_request()`); the account's capture-unit roots
  # come from the `/me` read that also drives the user tables. An account
  # with no capture unit is refused: every organisation-unit read is
  # scoped to the account's own hierarchy, and an import without
  # departments serves no report. On 2.40 and 2.41, where an empty
  # capture-unit set left `withinUserHierarchy` restricting nothing, such
  # an account read every department.
  capture_roots <- .capture_unit_roots(user_info)
  if (length(capture_roots) == 0L)
    rlang::abort(
      c(
        gettext(
          "The DHIS2 account carries no capture unit, so the organisation-unit read has no hierarchy to read within."),
        i = gettext(
          "Every organisation-unit read is scoped to the account's own hierarchy, and an import without departments serves no report.")),
      class = "neoipcr_account_without_capture_unit")

  resps <- c(
    list(get_metadata_request(md_req_base, user_info, dataset_options)),
    lapply(capture_roots, \(uid)
      get_organisationUnit_request(md_req_base, uid, dataset_options))) |>
    httr2::req_perform_parallel(on_error = "continue")

  # `req_perform_parallel(on_error = "continue")` leaves the condition a
  # failed request raised where its response would stand; each answer is
  # reported before it is read, so a failure names the request that
  # failed, the capture unit a department read was scoped to, and the
  # status the server answered.
  log_dhis2_request(resps[[1]], "metadata")
  if (rlang::is_error(resps[[1]]))
    .abort_failed_dhis2_read(
      resps[[1]], "metadata", gettext("the metadata read"))
  for (i in seq_along(capture_roots)) {
    log_dhis2_request(resps[[i + 1L]], "organisationUnits")
    if (rlang::is_error(resps[[i + 1L]]))
      .abort_failed_dhis2_read(
        resps[[i + 1L]], "organisationUnits",
        gettextf(
          "the department read for capture unit %s",
          .capture_unit_desc(capture_roots[[i]],
                             rlang::names2(capture_roots)[[i]])))
  }

  metadata <- read_metadata(
    .dhis2_json(resps[[1]], "metadata"), dataset_options)

  # Each answer is checked against the capture unit its own request named
  # before the answers combine, so an answer outside its scope names the
  # capture unit it contradicts. The `path` travelled for that check
  # alone and is dropped here, as a unit's ancestors by uid are no column
  # of the dataset.
  answers <- list()
  for (i in seq_along(capture_roots)) {
    units <- .dhis2_json(
      resps[[i + 1L]], "organisationUnits")$organisationUnits %||% list()
    .assert_org_units_within_capture_unit(
      units, capture_roots[[i]], rlang::names2(capture_roots)[[i]])
    answers[[i]] <- lapply(
      units, \(unit) unit[setdiff(names(unit), "path")])
  }

  metadata <- c(
    metadata,
    read_organisationUnits(
      list(organisationUnits = .join_org_unit_answers(answers)),
      dataset_options))

  # The second test-unit source needs the `IsTestunit` definition from the
  # metadata response, so it is a follow-up request.
  metadata$testUnitIds <- union(
    metadata$testUnitIds,
    get_test_unit_attribute_ids(
      md_req_base, metadata$.orgUnitAttributes_internal_map, capture_roots))

  assemble_metadata(metadata, user_info, dataset_options)
}

# Reports a failed DHIS2 request with the endpoint it asked and what the
# request was for: the condition raised for it names neither. A connection
# failure carries no response to report a status from; an HTTP error
# carries the one that was answered.
.abort_failed_dhis2_read <- function(resp, endpoint, purpose)
{
  if (is.null(resp$resp))
    rlang::abort(
      gettextf("DHIS2 %s (%s) could not be performed: %s",
               endpoint, purpose, conditionMessage(resp)),
      parent = resp)
  status <- tryCatch(
    httr2::resp_status(resp$resp), error = \(e) gettext("unknown"))
  rlang::abort(
    gettextf("DHIS2 %s (%s) returned HTTP %s.", endpoint, purpose, status),
    parent = resp)
}

# The parsed JSON body of `resp`, the answer to a read of `endpoint`. A body
# that does not parse is refused without the parser's own error, which quotes
# the text around the fault and so what the body holds of patients, records,
# or accounts: neither the message nor a parent condition gives it. The
# number of bytes tells an answer that was cut off from a wrong one.
.dhis2_json <- function(resp, endpoint)
{
  status <- httr2::resp_status(resp)
  if (!httr2::resp_has_body(resp))
    rlang::abort(
      gettextf("DHIS2 %s returned an empty response (HTTP %d).", endpoint, status),
      call = NULL)
  # A login or proxy page that answers in the server's place comes here.
  tryCatch(
    httr2::resp_check_content_type(
      resp, valid_types = "application/json", valid_suffix = "json"),
    error = \(cnd) rlang::abort(
      gettextf("DHIS2 %s returned a response that is not JSON (HTTP %d, content type %s).",
               endpoint, status, httr2::resp_content_type(resp)),
      call = NULL))
  tryCatch(
    httr2::resp_body_json(resp),
    error = \(cnd) rlang::abort(
      gettextf("DHIS2 %s returned a JSON response that does not parse (HTTP %d, %d bytes).",
               endpoint, status, length(httr2::resp_body_raw(resp))),
      call = NULL))
}

# The departments flagged by the `IsTestunit` custom attribute, as org-unit
# ids. DHIS2 filters metadata objects by the value of one attribute through
# `filter=<attribute uid>:eq:<value>`: dhis2-core's query parser turns a
# path that is no schema property but a valid uid into an attribute
# restriction through `asAttribute()` (`DefaultJpaQueryParser
# .getRestriction()` on 2.40 and 2.41, `DefaultQueryParser` on 2.42 and
# 2.43). The `/api/organisationUnits` lists go through
# `queryService.query()` on every line: `DefaultQueryPlanner` holds the
# attribute uid to be no persisted property and hands its criterion to the
# in-memory engine, where `InMemoryQueryEngine` reads the value of that uid
# (`filterMatchAttribute()` on 2.42 and 2.43, inline in `getValue()` on
# 2.40 and 2.41) and combines every restriction with AND; `GistPlanner`
# serves only `/gist`. So the flag is fetched as ids and paths
# alone and no other attribute value travels on behalf of a caller who did
# not opt into custom attributes. Like the department read itself the
# question is scoped to one capture unit per request and its answer checked
# against that capture unit's path (see `get_organisationUnit_request()`).
# The uid is resolved by code from the definitions of the same import; a
# caller who cannot read the definition gets no flag from this source and
# falls back to group membership.
get_test_unit_attribute_ids <- function(req_base, definitions_map, capture_roots)
{
  if (is.null(definitions_map))
    return(character())
  uid <- definitions_map$attribute[definitions_map$code %in% "IsTestunit"]
  if (length(uid) != 1L)
    return(character())

  root_names <- rlang::names2(capture_roots)
  flagged <- character()
  for (i in seq_along(capture_roots)) {
    root <- capture_roots[[i]]
    resp <- tryCatch(
      get_test_unit_attribute_request(req_base, uid, root) |>
        httr2::req_perform(),
      httr2_error = function(e) e)
    log_dhis2_request(resp, "organisationUnits")
    if (rlang::is_error(resp))
      .abort_failed_dhis2_read(
        resp, "organisationUnits",
        gettextf("the %s test-unit lookup for capture unit %s", "IsTestunit",
                 root))
    units <- .dhis2_json(resp, "organisationUnits")$organisationUnits %||%
      list()
    .assert_org_units_within_capture_unit(units, root, root_names[[i]])
    flagged <- union(flagged, read_test_unit_attribute_ids(
      list(organisationUnits = units)))
  }
  flagged
}

# Creates the overall query to get most of the NeoIPC-related metadata that
# every NeoIPC user should be allowed to see
get_metadata_request <- function(req_base, user_info, dataset_options)
{
  req <- req_base |>
    httr2::req_url_path_append("metadata")

  if(.trials_requested(dataset_options) ||
     dataset_options$include_world_bank_class != "no")
  {
    # The two group sets share one field list, so the display names are
    # requested when either is shown in full; the keys and the memberships
    # need the codes alone.
    names_shown <- dataset_options$include_world_bank_class == "full" ||
      dataset_options$include_trials == "full"
    req <- req |>
      httr2::req_url_query(
        `organisationUnitGroupSets:fields` = if (names_shown)
          "code,organisationUnitGroups[code,displayName,displayShortName,displayDescription,organisationUnits[id]]"
        else
          "code,organisationUnitGroups[code,organisationUnits[id]]",
        `organisationUnitGroupSets:filter` = if (!.trials_requested(dataset_options))
          "code:eq:WORLD_BANK_CLASSES"
        else if (dataset_options$include_world_bank_class == "no")
          "code:eq:NEOIPC_TRIALS"
        else
          "code:in:[NEOIPC_TRIALS,WORLD_BANK_CLASSES]")
  }

  if(length(dataset_options$country_filter) > 0 ||
     dataset_options$include_country != "no" ||
     dataset_options$include_world_bank_class != "no")
  {
    if(dataset_options$include_country == "full")
      req <- req |>
        httr2::req_url_query(
          `organisationUnitGroups:fields` = "code,organisationUnits[id,name,code,displayName,displayShortName,displayDescription]")
    else if(length(dataset_options$country_filter) > 0)
      req <- req |>
        httr2::req_url_query(
          `organisationUnitGroups:fields` = "code,organisationUnits[id,code]")
    else # include_country == "pseudo", or include_world_bank_class != "no"
      req <- req |>
        httr2::req_url_query(
          `organisationUnitGroups:fields` = "code,organisationUnits[id]")

    req <- req |>
      httr2::req_url_query(
        `organisationUnitGroups:filter` = "code:in:[COUNTRY,TEST_UNITS]")
  }
  else
    req <- req |>
      httr2::req_url_query(
        `organisationUnitGroups:fields` = "code,organisationUnits[id]",
        `organisationUnitGroups:filter` = "code:eq:TEST_UNITS")

  # Custom-attribute definitions travel on every import: values are resolved
  # to codes through them, and the `IsTestunit` uid drives the test-unit
  # follow-up request whether or not the caller opted into custom attributes
  # (see `get_test_unit_attribute_ids()`).
  req <- req |>
    httr2::req_url_query(
      `attributes:fields` = "id,code,name,valueType",
      `attributes:filter` = "organisationUnitAttribute:eq:true")

  req <- req |>
    httr2::req_url_query(
      `programs:fields` = "id,programTrackedEntityAttributes[trackedEntityAttribute[id,valueType,code,displayName,displayShortName,displayFormName,displayDescription,optionSet[code]]],programStages[id,code,name,displayName,displayFormName,displayDescription,programStageDataElements[dataElement[id,valueType,code,displayName,displayShortName,displayFormName,displayDescription,optionSet[code]]]]",
      `programs:filter` = "code:eq:NEOIPC_CORE",
      `trackedEntityTypes:fields` = "id",
      `trackedEntityTypes:filter` = "name:eq:NeoIPC Patient",
      `optionGroupSets:fields` = "code,optionGroups[code,displayName,displayShortName,displayDescription,options[code]]",
      `optionGroupSets:filter` = "code:in:[ATC5,WHO_AWARE]",
      `options:fields` = "code,displayName,displayFormName,displayDescription,sortOrder,optionSet[code]",
      `options:filter` = "optionSet.code:in:[NEOIPC_ASA_SCORE,NEOIPC_ADMISSION_TYPES,NEOIPC_ANTIMICROBIAL_SUBSTANCES,NEOIPC_BSI_DEVICE_ASS,NEOIPC_BSI_PATHOGEN_RECOVERED_FROM,NEOIPC_DELIVERY_MODES,NEOIPC_HAP_DEVICE_ASS,NEOIPC_HAP_RESPIRATORY_TRACT_SAMPLE_SOURCES,NEOIPC_SSI_TYPE,NEOIPC_SEX_VALUES,NEOIPC_SURVEILLANCE_END_REASON,NEOIPC_WOUND_CLASSES,NEOIPC_YES_NO_NO_FOLLOWUP,NEOIPC_YES_NO_NOT_TESTED]"
    )

  # We only read the complete user information via the metadata endpoint if we
  # have the required authorities to do so
  if (dataset_options$include_user != "no" && length(intersect(c("ALL","F_METADATA_EXPORT","F_USER_VIEW"), user_info$authorities)) > 0) {
    if(dataset_options$include_user == "full")
      req <- req |>
        httr2::req_url_query(
          `users:fields` = "id,username,firstName,surname,email,created,lastLogin,organisationUnits[id],dataViewOrganisationUnits[id],teiSearchOrganisationUnits[id],userRoles[id]")
    else # pseudonymize
      req <- req |>
        httr2::req_url_query(
          `users:fields` = "id,username")
  }
  req
}

# Assemble the public `neoipcr_metadata` shape from the parsed metadata and
# org-unit responses: users, test units, the department / country filters,
# the hierarchy joins and the schema narrowing of every org-unit tibble.
assemble_metadata <- function(metadata, user_info, dataset_options)
{
  # `metadata$.countries_internal_map` is the orchestrator-internal
  # countries lookup — it carries the raw DHIS2 `country` id + `code` +
  # `country_key` used by every post-read country/hospital/department
  # join that can't reach into `metadata$countries` (which is the
  # schema-conformant public tibble without the raw id or `code`). The
  # field is kept on `metadata` through the rest of `import_dhis2()` so
  # that request-building code (e.g. country_filter → event request
  # URLs) can consume it, and stripped at the `import_dhis2()` exit
  # just before the final dataset is assembled.

  # Users are read via one of two paths depending on caller authorities:
  # the full metadata endpoint (read earlier in `get_metadata()`) or
  # the fallback `/me` single-row path below. Either way, the reader
  # returns `list(public, internal_map)` — the public tibble matches
  # `users_cols`, the internal map carries `user_key + username + user`
  # for fact-reader FK substitution. `.users_internal_map` is threaded
  # through the orchestrator and stripped at `import_dhis2()` exit.
  if (!is.list(metadata$.users_result)) {
    metadata$.users_result <- read_user_info_table(
      user_info, dataset_options)
  }

  metadata$users                <- metadata$.users_result$public
  metadata$.users_internal_map  <- metadata$.users_result$internal_map
  metadata$.users_result        <- NULL

  assert_schema(metadata$users, users_cols, dataset_options)

  # Test-unit detection draws on two sources, both reduced to org-unit ids by
  # `get_metadata()`: membership in the TEST_UNITS org-unit group of the whole
  # instance and the `IsTestunit` attribute value of the departments within the
  # account's capture units.
  if(dataset_options$include_test_data)
    metadata$departments <- metadata$departments |>
      dplyr::mutate(isTest = .data$orgUnit %in% metadata$testUnitIds)
  else
    metadata$departments <- metadata$departments |>
      dplyr::filter(!(.data$orgUnit %in% metadata$testUnitIds))

  # Filter departments by department_filter
  if (length(dataset_options$department_filter) > 0)
    metadata$departments <- metadata$departments |>
      dplyr::filter(.data$code %in% dataset_options$department_filter)

  # Filter departments by trial_filter: a department stays when it takes part
  # in at least one of the named trials.
  if (length(dataset_options$trial_filter) > 0)
    metadata$departments <- metadata$departments |>
      dplyr::semi_join(
        metadata$.trials_internal_map |>
          dplyr::filter(.data$code %in% dataset_options$trial_filter),
        dplyr::join_by("orgUnit"))

  # Filter countries by country_filter and remove departments not in those countries
  if (length(dataset_options$country_filter) > 0 &&
      !is.null(metadata$.countries_internal_map))
  {
    surviving_keys <- metadata$.countries_internal_map |>
      dplyr::filter(.data$code %in% dataset_options$country_filter) |>
      dplyr::pull("country_key")

    # Narrow the public tibble only when it actually carries the key
    # (i.e. include_country != "no"). The map is always narrowed so
    # downstream joins see the filtered country set.
    if ("country_key" %in% names(metadata$countries))
      metadata$countries <- metadata$countries |>
        dplyr::filter(.data$country_key %in% surviving_keys)

    metadata$.countries_internal_map <- metadata$.countries_internal_map |>
      dplyr::filter(.data$country_key %in% surviving_keys)

    if (!is.null(metadata$hospitals) &&
        "hospital_key" %in% names(metadata$departments))
    {
      filtered_hospital_keys <- metadata$hospitals |>
        dplyr::semi_join(
          metadata$.countries_internal_map, dplyr::join_by("country")) |>
        dplyr::pull("hospital_key")

      if (dataset_options$include_test_data &&
          "isTest" %in% names(metadata$departments))
        metadata$departments <- metadata$departments |>
          dplyr::filter(
            .data$isTest | .data$hospital_key %in% filtered_hospital_keys)
      else
        metadata$departments <- metadata$departments |>
          dplyr::filter(.data$hospital_key %in% filtered_hospital_keys)
    }
  }

  # Filter hospitals to only those with remaining departments
  if(dataset_options$include_hospital != "no" ||
     length(dataset_options$country_filter) > 0 ||
     dataset_options$include_country != "no" ||
     dataset_options$include_world_bank_class != "no")
    metadata$hospitals <- metadata$hospitals |>
      dplyr::semi_join(
        metadata$departments |>
          dplyr::select("hospital_key"),
        dplyr::join_by("hospital_key"))

  # Join country_key into hospitals via the raw `country` id held by the
  # orchestrator-internal map. The public countries tibble no longer
  # carries `country` under the schema contract, so the join has to
  # consume the map. `metadata$hospitals` is still the reader's
  # `processed` tibble at this point (narrowed to the public schema
  # below, after all joins run).
  if ((dataset_options$include_country != "no" ||
       length(dataset_options$country_filter) > 0 ||
       dataset_options$include_world_bank_class != "no") &&
      !is.null(metadata$.countries_internal_map) &&
      "country" %in% names(metadata$hospitals))
  {
    metadata$hospitals <- metadata$hospitals |>
      dplyr::left_join(
        metadata$.countries_internal_map |>
          dplyr::select("country", "country_key"),
        dplyr::join_by("country")) |>
      dplyr::select(!"country")
  }

  # Hospitals WB-class inheritance: under `include_country = "no"` +
  # `include_world_bank_class != "no"`, countries is 0×0 so it can't
  # relay `world_bank_class_key`. The inheritance rule makes hospitals
  # carry the key directly; populate it from the raw WB-class →
  # country-id membership map held in `.wb_country_map`, joined through
  # the hospitals internal map's `country` column.
  if (dataset_options$include_world_bank_class != "no" &&
      dataset_options$include_country == "no" &&
      !is.null(metadata$.wb_country_map) &&
      !is.null(metadata$.hospitals_internal_map) &&
      "country" %in% names(metadata$.hospitals_internal_map))
  {
    wb_country_lookup <- metadata$.wb_country_map |>
      tidyr::unnest_longer("organisationUnits") |>
      tidyr::hoist("organisationUnits", country = list(1L)) |>
      dplyr::select("country", "world_bank_class_key")

    wb_hospital_lookup <- metadata$.hospitals_internal_map |>
      dplyr::left_join(wb_country_lookup, dplyr::join_by("country")) |>
      dplyr::select("hospital_key", "world_bank_class_key")

    metadata$hospitals <- metadata$hospitals |>
      dplyr::left_join(wb_hospital_lookup, dplyr::join_by("hospital_key"))
  }

  # Narrow `metadata$hospitals` from the reader's `processed` tibble to
  # the public three-mode shape declared by `hospitals_cols`. The
  # containing-entity gate on `hospitals_cols` short-circuits to 0×0
  # under `include_hospital = "no"`, dropping every internal-only
  # column in one step. Tail `assert_schema()` confirms the result.
  #
  # `country` (raw DHIS2 id from the hoisted parent reference) is
  # reader-internal scratch: consumed by the orchestrator above for the
  # country_key and WB-class inheritance joins, and explicitly not part
  # of the public schema. Declared as `scratch` so the new loud
  # finalize recognizes it as intentional, not an unintended mismatch.
  metadata$hospitals <- metadata$hospitals |>
    finalize_to_schema(hospitals_cols, dataset_options, scratch = "country")
  assert_schema(metadata$hospitals, hospitals_cols, dataset_options)

  # Hospital attribute values, for callers that opted in: resolved against the
  # full definitions for the hospitals that survived the department pruning
  # above. A hospital's `IsTestunit` value is dropped like the department's —
  # the flag lives in `isTest` only — but it is not consulted for `isTest`,
  # so the flag is identical across option sets. Without the opt-in nothing
  # is resolved, so a malformed value is only ever reported to a caller who
  # receives the values.
  metadata$hospitalAttributeValues <-
    if (.attr_entity_on(dataset_options, "hospitals", "include_hospital"))
      resolve_organisationUnit_attribute_values(
          metadata$hospitalAttributeValues,
          metadata$.orgUnitAttributes_internal_map,
          "hospital_key",
          metadata$hospitals,
          "hospitalAttributeValues") |>
        dplyr::filter(.data$attribute_code != "IsTestunit")
    else
      tibble::tibble()
  metadata$hospitalAttributeValues <- metadata$hospitalAttributeValues |>
    finalize_to_schema(hospitalAttributeValues_cols, dataset_options)
  assert_schema(
    metadata$hospitalAttributeValues, hospitalAttributeValues_cols,
    dataset_options)

  # Pre-join hierarchy into departments so that the internal map carries
  # the full chain (department → hospital → country → WB class).
  # `read_organisationUnits_departments` already joined hospital_key
  # from .hospitals_internal_map (even under include_hospital = "no"),
  # so hospital_key is available here pre-finalize. The relay walks
  # hospital → country → WB class via the internal hospital map (which
  # carries the raw `country` id) and the countries tibble.
  if ("hospital_key" %in% names(metadata$departments) &&
      !is.null(metadata$.hospitals_internal_map) &&
      "country" %in% names(metadata$.hospitals_internal_map))
  {
    # Build hospital_key → country_key relay via the raw country id.
    # metadata$countries is already finalized (scratch "country"
    # stripped), so the raw DHIS2 id lives on .countries_internal_map.
    if (!is.null(metadata$.countries_internal_map) &&
        "country_key" %in% names(metadata$.countries_internal_map)) {
      metadata$departments <- metadata$departments |>
        dplyr::left_join(
          metadata$.hospitals_internal_map |>
            dplyr::select("hospital_key", "country") |>
            dplyr::inner_join(
              metadata$.countries_internal_map |>
                dplyr::select("country_key", "country"),
              dplyr::join_by("country")) |>
            dplyr::select("hospital_key", "country_key"),
          dplyr::join_by("hospital_key"))
    }

    if ("world_bank_class_key" %in% names(metadata$countries))
      metadata$departments <- metadata$departments |>
        dplyr::left_join(
          metadata$countries |>
            dplyr::select("country_key", "world_bank_class_key"),
          dplyr::join_by("country_key"))
  }

  # Snapshot the full hierarchy lookup before finalize_to_schema strips
  # columns gated by the public schema. After the pre-join above,
  # departments carries the complete hierarchy chain regardless of
  # include_department mode. Unlike the other internal maps (which are
  # simple UID-to-key bridges), this one is the single hierarchy
  # lookup that every fact-entity reader joins on orgUnit to populate
  # all hierarchy keys consistently.
  metadata$.departments_internal_map <- metadata$departments |>
    dplyr::select("department_key", "orgUnit",
                  tidyselect::any_of(c(
                    "code", "hospital_key", "country_key",
                    "world_bank_class_key", "isTest")))

  metadata$departments <- metadata$departments |>
    finalize_to_schema(departments_cols, dataset_options)
  assert_schema(metadata$departments, departments_cols, dataset_options)

  # The trials of the departments that survived every filter above (the
  # internal map is that set): the link between the two, and the trials
  # narrowed to those with a department in it.
  department_trials <- metadata$.trials_internal_map |>
    dplyr::inner_join(
      metadata$.departments_internal_map |>
        dplyr::select("department_key", "orgUnit"),
      dplyr::join_by("orgUnit")) |>
    dplyr::select("department_key", "trial_key") |>
    dplyr::distinct()
  if ("trial_key" %in% names(metadata$trials))
    metadata$trials <- metadata$trials |>
      dplyr::semi_join(department_trials, dplyr::join_by("trial_key"))
  metadata$departmentTrials <- department_trials |>
    finalize_to_schema(departmentTrials_cols, dataset_options)
  assert_schema(
    metadata$departmentTrials, departmentTrials_cols, dataset_options)

  # Department attribute values, for callers that opted in: resolved against
  # the full definitions for the departments that survived every filter above
  # (the internal map is that set). The `IsTestunit` rows are dropped — the
  # flag is represented by `isTest`, never as a value.
  metadata$departmentAttributeValues <-
    if (.attr_entity_on(dataset_options, "departments", "include_department"))
      resolve_organisationUnit_attribute_values(
          metadata$departmentAttributeValues,
          metadata$.orgUnitAttributes_internal_map,
          "department_key",
          metadata$.departments_internal_map,
          "departmentAttributeValues") |>
        dplyr::filter(.data$attribute_code != "IsTestunit")
    else
      tibble::tibble()
  metadata$departmentAttributeValues <- metadata$departmentAttributeValues |>
    finalize_to_schema(departmentAttributeValues_cols, dataset_options)
  assert_schema(
    metadata$departmentAttributeValues, departmentAttributeValues_cols,
    dataset_options)

  # The test-unit ids answer `isTest` for every record's own unit, whatever
  # that unit is in the department hierarchy, so the readers take the marker
  # from them until the import strips this member with the other internals.
  metadata$.test_unit_ids <- metadata$testUnitIds
  metadata$testUnitIds <- NULL

  metadata
}

read_metadata <- function(metadata, dataset_options)
{
  system <- read_metadata_system(metadata)
  programId <- read_metadata_program_id(metadata)
  # The tracked-entity type is what an import of the unenrolled patients
  # requests by; without it that request would carry neither program nor
  # type, which the server refuses with a message that names neither the
  # option nor the missing type, so its absence is refused here with one
  # that does.
  trackedEntityTypeId <- metadata$trackedEntityTypes |>
    unlist(use.names = FALSE)
  if (length(trackedEntityTypeId) == 0L)
    rlang::abort(
      gettextf("Invalid DHIS2 metadata. The %s tracked-entity type is missing.",
               "NeoIPC Patient"),
      "neoipcr_metadata_tracked_entity_type_missing")
  if (length(trackedEntityTypeId) > 1L)
    rlang::abort(
      sprintf(
        ngettext(
          length(trackedEntityTypeId),
          "Invalid DHIS2 metadata. %d tracked-entity type is named %s where exactly one is expected.",
          "Invalid DHIS2 metadata. %d tracked-entity types are named %s where exactly one is expected."),
        length(trackedEntityTypeId), "NeoIPC Patient"),
      "neoipcr_metadata_tracked_entity_type_ambiguous")
  # `read_metadata_programStages()` now returns `list(public,
  # internal_map)`. `internal_map` is consumed by `read_events()` for
  # the raw programStage → event_type_key substitution regardless of
  # whether `"event_types"` is in include_dhis2_ids; `public` follows
  # the schema contract (always present; `programStage` only exposed
  # when id-opt-in fires).
  eventTypes_result <- read_metadata_programStages(metadata, dataset_options)
  dataElements <- read_metadata_dataElements(metadata)
  options <- read_metadata_options(metadata)
  admissionTypes <- read_metadata_admissionTypes(options)
  asaScores <- read_metadata_asaScores(options)
  sepsisDeviceAssociation <- read_metadata_sepsisDeviceAssociation(options)
  sepsisPathogenSources  <- read_metadata_sepsis_pathogen_sources(options)
  deliveryModes <- read_metadata_deliveryModes(options)
  pneumoniaDeviceAssociation <- read_metadata_pneumoniaDeviceAssociation(
    options)
  pneumoniaPathogenSources <- read_metadata_pneumonia_pathogen_sources(options)
  sexes <- read_metadata_sexes(options)
  ssiTypes <- read_metadata_ssiTypes(options)
  surveillanceEndReasons <- read_metadata_surveillanceEndReasons(options)
  woundClasses <- read_metadata_woundClasses(options)
  testResults <- read_metadata_testResults(options)
  surveillanceResults <- read_metadata_surveillanceResults(options)
  trackedEntityAttributes <- read_metadata_trackedEntityAttributes(metadata)
  antimicrobialSubstances <- read_metadata_AntimicrobialSubstances(metadata)
  awareCategories <- read_metadata_AWaReCategories(metadata)
  atc5Categories <- read_metadata_atc5Categories(metadata)
  testUnitIds <- read_metadata_test_unit_ids(metadata)

  # `read_metadata_users()` now returns `list(public, internal_map)`.
  # Under `include_user = "no"` or when the response lacks a `users`
  # payload, `internal_map` is NULL and the caller falls back to
  # `read_user_info_table()` in `assemble_metadata()`.
  users_result <- read_metadata_users(metadata, dataset_options)

  trials_result <- read_metadata_trials(metadata, dataset_options)

  wb_result <- read_metadata_wb_classes(metadata, dataset_options)
  world_bank_classes <- wb_result$public
  wb_country_map     <- wb_result$country_map

  countries_result <- read_metadata_countries(
    metadata, dataset_options, wb_country_map)
  countries              <- countries_result$public
  countries_internal_map <- countries_result$internal_map

  orgUnitAttributes_result <- read_metadata_orgUnitAttributes(
    metadata, dataset_options)

  ret <- list(
    system = system,
    programId = programId,
    trackedEntityTypeId = trackedEntityTypeId,
    # Public `eventTypes` tibble — three-column subset of `eventTypes_cols`,
    # `programStage` gated on `"event_types" %in% include_dhis2_ids`.
    eventTypes = eventTypes_result$public,
    # Orchestrator-internal two-column map consumed by `read_events()`
    # for the raw programStage → event_type_key substitution during
    # fact-table processing. Stripped at `import_dhis2()` exit.
    .eventTypes_internal_map = eventTypes_result$internal_map,
    options = options,
    dataElements = dataElements,
    trackedEntityAttributes = trackedEntityAttributes,
    antimicrobialSubstances = antimicrobialSubstances,
    awareCategories = awareCategories,
    atc5Categories = atc5Categories,
    testUnitIds = testUnitIds,
    admissionTypes = admissionTypes,
    asaScores = asaScores,
    sepsisDeviceAssociation = sepsisDeviceAssociation,
    sepsisPathogenSources = sepsisPathogenSources,
    deliveryModes = deliveryModes,
    pneumoniaDeviceAssociation = pneumoniaDeviceAssociation,
    pneumoniaPathogenSources = pneumoniaPathogenSources,
    sexes = sexes,
    ssiTypes = ssiTypes,
    surveillanceEndReasons = surveillanceEndReasons,
    woundClasses = woundClasses,
    testResults = testResults,
    surveillanceResults = surveillanceResults
  )

  # Thread users through only when the metadata endpoint actually
  # supplied a payload (`internal_map != NULL`). Otherwise leave the
  # orchestrator's fallback path (`read_user_info_table`) to fill in
  # from the `/me` response. `.users_result` carries the whole
  # `list(public, internal_map)` up to `assemble_metadata()`
  # where it is unpacked into `metadata$users` and
  # `metadata$.users_internal_map`.
  if (!is.null(users_result$internal_map))
    ret <- c(ret, list(.users_result = users_result))
  # `trials` follows the three-mode contract of `trials_cols`; the
  # membership map behind it serves the `trial_filter` and the
  # department–trial link in `assemble_metadata()` and is stripped at
  # `import_dhis2()` exit.
  ret <- c(ret, list(
    trials = trials_result$public,
    .trials_internal_map = trials_result$members))
  # `world_bank_classes` is always a tibble (never NULL) — the three-mode
  # shape is the signal: 0×0 under "no", 1-col under "pseudo", full schema
  # under "full". See `R/schema-orgunits.R::worldBankClasses_cols`.
  ret <- c(ret, list(worldBankClasses = world_bank_classes))
  # `countries` follows the same three-mode contract via
  # `R/schema-orgunits.R::countries_cols`. The orchestrator-internal
  # `countries_internal_map` (with raw DHIS2 `country` id + `code` used
  # by post-read joins and `country_filter`) is threaded through via
  # `.countries_internal_map` and stripped at the top of the multi-response
  # orchestrator's post-processing.
  ret <- c(ret, list(countries = countries))
  if (!is.null(countries_internal_map))
    ret <- c(ret, list(.countries_internal_map = countries_internal_map))
  # Custom-attribute definitions: the public tibble follows the
  # `include_custom_attributes` opt-in, while the internal UID → code map is
  # always present because the orchestrator resolves the always-fetched
  # `IsTestunit` value through it. Stripped at `import_dhis2()` exit.
  ret <- c(ret, list(
    orgUnitAttributes = orgUnitAttributes_result$public,
    .orgUnitAttributes_internal_map = orgUnitAttributes_result$internal_map))
  # `.wb_country_map` is the raw WB-class → country-id membership
  # lookup. Threaded through so `assemble_metadata()` can populate
  # `world_bank_class_key` on hospitals under the inheritance case
  # (`include_country = "no"` + `include_world_bank_class != "no"`)
  # where the countries tibble is empty and can't serve as a join
  # relay. Stripped at `import_dhis2()` exit.
  if (!is.null(wb_country_map))
    ret <- c(ret, list(.wb_country_map = wb_country_map))

  ret
}
