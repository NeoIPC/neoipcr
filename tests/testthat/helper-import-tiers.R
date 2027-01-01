# Mocked DHIS2 replies for the tests that compare an import's protection
# tiers: one small surveillance network whose forms carry every item the form
# schemas declare, so that a calculation over it fills every computed slot, and
# whose defects reach the validation rules that judge a column only the full
# tier returns.
#
# `tier_fixtures()` gives the fixture set for `new_dhis2_mock()`, `tier_opts()`
# the options of one import over it, and `import_tier()` runs that import.

# The seven program stages by event type: the English name and the code of the
# stage, and the prefix of its data elements' codes.
.tier_stages <- list(
  adm = c(name = "Admission", code = "NEOIPC_STG_ADM",
          prefix = "NEOIPC_ADMISSION_"),
  pro = c(name = "Surgical Procedure", code = "NEOIPC_STG_SURGERY",
          prefix = "NEOIPC_SURGERY_"),
  bsi = c(name = "Primary Sepsis/BSI", code = "NEOIPC_STG_BSI",
          prefix = "NEOIPC_BSI_"),
  nec = c(name = "Necrotizing enterocolitis", code = "NEOIPC_STG_NEC",
          prefix = "NEOIPC_NEC_"),
  ssi = c(name = "Surgical Site Infection", code = "NEOIPC_STG_SSI",
          prefix = "NEOIPC_SSI_"),
  hap = c(name = "Pneumonia", code = "NEOIPC_STG_HAP",
          prefix = "NEOIPC_HAP_"),
  end = c(name = "Surveillance-End", code = "NEOIPC_STG_SURV_END",
          prefix = "NEOIPC_SURVEILLANCE_END_"))

# The items the reader renames, by the name the schema gives them.
.tier_renamed_items <- list(
  nec = c(sec_bsi = "secondary_bsi"),
  hap = c(sec_bsi = "secondary_bsi", dev_ass = "device_association"))

# The slots the fixtures' metadata declares for infectious agents and for
# antibiotic substances. Slot 97 is a number that occurs nowhere else in the
# fixtures, so a test can look for it in a dataset that must not hold a slot.
.tier_slots <- c(1:3, 97L)
.tier_agent_parts <- c("", "_SOURCE", "_MULTIPLE", "_NAME", "_3GCR", "_CAR",
                       "_COR", "_MRSA", "_VRE")

.tier_item_code <- function(type, item) {
  renamed <- .tier_renamed_items[[type]]
  if (item %in% names(renamed)) item <- renamed[[item]]
  paste0(.tier_stages[[type]][["prefix"]], neoipcr:::.fold_identifier_upper(item))
}

.tier_agent_code <- function(type, slot, part = "", secondary = FALSE)
  paste0(.tier_stages[[type]][["prefix"]], if (secondary) "SEC_BSI_",
         "PATHOGEN_", slot, part)

.tier_substance_code <- function(slot, days = FALSE)
  sprintf("NEOIPC_SURVEILLANCE_END_AB_SUBST_%02d%s", slot,
          if (days) "_DAYS" else "")

# The data elements of a stage: one per item its form schema declares, typed
# as the schema types it, with the infectious-agent slots of the infection
# forms and the substance slots of the surveillance-end form.
.tier_data_elements <- function(type) {
  items <- neoipcr:::compile_schema(
    neoipcr:::event_data_cols_for(type), dhis2_dataset_options(
      include_patient = "full", include_enrollment = "full",
      include_event = "full"))
  items <- items[setdiff(names(items), c("event_key", "vs_days"))]
  value_type <- function(x)
    if (is.logical(x)) "BOOLEAN" else if (is.character(x)) "TEXT" else "INTEGER"
  codes <- rlang::set_names(
    vapply(items, value_type, character(1)),
    vapply(names(items), \(item) .tier_item_code(type, item), character(1)))
  # A sepsis form has no secondary-BSI slots, and an NEC form no others.
  sides <- switch(type, bsi = FALSE, nec = TRUE, hap = , ssi = c(FALSE, TRUE))
  for (secondary in sides)
    for (slot in .tier_slots)
      for (part in .tier_agent_parts)
        codes[[.tier_agent_code(type, slot, part, secondary)]] <-
          switch(part, `_NAME` = "TEXT", `_MULTIPLE` = "TRUE_ONLY", "INTEGER")
  if (type == "end")
    for (slot in .tier_slots) {
      codes[[.tier_substance_code(slot)]] <- "TEXT"
      codes[[.tier_substance_code(slot, days = TRUE)]] <- "INTEGER_POSITIVE"
    }
  codes
}

# The metadata reply: the baseline graph with the seven stages in place of its
# own, with the patient attributes the eligibility reads, and with its two
# countries in two different World Bank classes.
.tier_metadata <- function() {
  md <- jsonlite::fromJSON(
    build_metadata_response("2.40.12.0", patient_eligibility = TRUE),
    simplifyVector = FALSE)
  md$programs[[1]]$programStages <- unname(purrr::imap(
    .tier_stages, \(stage, type) {
      codes <- .tier_data_elements(type)
      list(
        id = paste0("STAGE_", type), name = stage[["name"]],
        code = stage[["code"]], displayName = stage[["name"]],
        displayFormName = stage[["name"]], displayDescription = stage[["name"]],
        programStageDataElements = unname(purrr::imap(
          codes, \(value_type, code) list(dataElement = c(
            list(id = paste0("DE_", code), code = code, valueType = value_type,
                 displayName = code, displayShortName = code,
                 displayFormName = code),
            if (code %in% .tier_substance_code(.tier_slots))
              list(optionSet = list(
                code = "NEOIPC_ANTIMICROBIAL_SUBSTANCES")))))))
    }))
  md$organisationUnitGroupSets <- list(list(
    code = "WORLD_BANK_CLASSES",
    organisationUnitGroups = purrr::imap(
      c(H = "P3M2xL6Gtbs", UM = "TS5pOUJsdoa"), \(country, class) list(
        code = paste0("WORLD_BANK_CLASS_", class, "_FY_2025"),
        organisationUnits = list(list(id = country)))) |>
      unname()))
  as.character(jsonlite::toJSON(md, auto_unbox = TRUE, null = "null"))
}

# Five departments of two countries, each in a hospital of its own.
.tier_units <- tibble::tibble(
  unit = paste0("OU_D", 1:5), code = sprintf("DEPT_%02d", 1:5),
  hospital = paste0("OU_H", 1:5),
  country = c("P3M2xL6Gtbs", "TS5pOUJsdoa")[c(1, 1, 1, 2, 2)])

.tier_unit_reply <- function()
  as.character(jsonlite::toJSON(list(organisationUnits = purrr::pmap(
    .tier_units, \(unit, code, hospital, country) list(
      id = unit, code = code, displayName = code,
      path = paste("", "haxLFU9equr", country, hospital, unit, sep = "/"),
      parent = list(id = hospital, code = hospital, displayName = hospital,
                    parent = list(id = country))))),
    auto_unbox = TRUE))

.tier_me <- function() {
  me <- jsonlite::fromJSON(read_fixture_text("me-nested.json"),
                           simplifyVector = FALSE)
  me$organisationUnits <- list(list(
    id = "haxLFU9equr", name = "NeoIPC", path = "/haxLFU9equr"))
  as.character(jsonlite::toJSON(me, auto_unbox = TRUE, null = "null"))
}

# The instants of the audit fields. Each is a second no other field holds, so
# a test can look for it: `record` stands on the tracked entities, enrolments,
# and events, `slot` on the values of a substance slot, and `value` on every
# other data value and attribute.
tier_instants <- list(record = "2023-11-14T22:13:20.000",
                      slot   = "2023-11-14T22:13:21.000",
                      value  = "2023-11-14T22:13:22.000")

# `record` with the audit fields a server returns on it: the instant `instant`
# of `tier_instants` in each of `fields` it does not hold already, and the user.
.tier_audit <- function(record, instant, fields = c("createdAt", "updatedAt"),
                        completed = FALSE) {
  user <- "neoipc_user"
  for (field in fields)
    if (is.null(record[[field]])) record[[field]] <- tier_instants[[instant]]
  record$storedBy <- user
  record$createdBy <- list(username = user)
  record$updatedBy <- list(username = user)
  if (completed) record$completedBy <- user
  record
}

.tier_value <- function(code, value) {
  if (is.logical(value)) value <- neoipcr:::.fold_identifier_lower(value)
  .tier_audit(
    list(dataElement = paste0("DE_", code), value = as.character(value)),
    if (grepl("_AB_SUBST_", code, fixed = TRUE)) "slot" else "value")
}

# One stay: the enrolment `label` of the patient `patient` in department
# number `dept`, admitted on `from` for `days` days, with the forms `...`, each
# built by `tier_form()`. `end` overrides items of the surveillance-end form,
# `substances` lists its slots as `list(slot, code, days)`, `readmitted_on` is
# the day of life of an infant admitted after its day of birth, `stored_dol` the
# day of life that the form of an infant admitted from the delivery room stores,
# and `status` the enrolment's.
tier_stay <- function(patient, dept, from, days, ..., end = list(),
                      substances = list(list(1L, "J01CA04", 5L),
                                        list(2L, "J01XA02", 4L)),
                      readmitted_on = NULL, stored_dol = 1L, label = patient,
                      status = "COMPLETED") {
  counts <- utils::modifyList(
    list(patient_days = days, cvc_days = 6L, pvc_days = 4L, inv_days = 5L,
         niv_days = 7L, ab_days = 5L, human_milk_days = 8L,
         kangaroo_care_days = 3L, probiotic_days = 2L, reason = "1"),
    end)
  slots <- purrr::list_flatten(lapply(substances, \(s) c(
    if (!is.na(s[[2]])) list(.tier_value(.tier_substance_code(s[[1]]), s[[2]])),
    if (!is.na(s[[3]]))
      list(.tier_value(.tier_substance_code(s[[1]], days = TRUE), s[[3]])))))
  list(
    patient = patient, label = label, dept = dept, from = as.Date(from),
    status = status,
    forms = c(
      list(if (is.null(readmitted_on))
             tier_form("adm", 1L, type = "1", dol = stored_dol)
           else tier_form("adm", 1L, type = "3", dol = readmitted_on)),
      list(...),
      list(tier_form("end", days, !!!counts, .values = slots))))
}

# A form of the type `.type` on day `.day` of its stay, the day of admission
# being day 1, with the items `...` under the names the form's schema gives
# them. `agents` lists infectious-agent slots as
# `list(slot, code, <part> = <value>, secondary = TRUE)`, the parts named as
# the schema names the resistance categories, `source`, `multiple`, and `name`.
tier_form <- function(.type, .day, ..., agents = list(), .values = list(),
                      .status = "COMPLETED") {
  values <- purrr::imap(rlang::list2(...), \(value, item)
    .tier_value(.tier_item_code(.type, item), value))
  for (agent in agents) {
    secondary <- isTRUE(agent$secondary)
    parts <- agent[setdiff(names(agent), c("", "secondary"))]
    values <- c(
      values,
      list(.tier_value(.tier_agent_code(.type, agent[[1]], "", secondary),
                       agent[[2]])),
      purrr::imap(parts, \(value, part) .tier_value(
        .tier_agent_code(.type, agent[[1]], paste0("_", neoipcr:::.fold_identifier_upper(part)),
                         secondary),
        value)))
  }
  list(type = .type, day = as.integer(.day), status = .status,
       values = unname(c(values, .values)))
}

# The stays without a defect: four infants in each of the five departments,
# whose infections, procedures, and days differ by the infant's number, so that
# the departments' rates spread, the tables' quartiles stand, and the
# procedures reach the minimum cell of the reference SSI rate.
.tier_sound_stays <- function() {
  agents <- c(9L, 934L, 6L)
  codes <- c("PAM.MK.AA", "DJA.MK.AA", "AAA.JB.AA")
  # The day of the stay and the day of life an event form stores for `day`.
  on_day <- function(day) list(los = day - 1L, dol = day)
  lapply(seq_len(20L), function(i) {
    agent <- agents[[i %% 3L + 1L]]
    results <- list(`3gcr` = i %% 2L, car = (i + 1L) %% 2L, cor = 0L,
                    mrsa = i %% 2L, vre = -1L)
    forms <- c(
      if (i %% 5L == 0L)
        list(tier_form(
          "bsi", 6L, !!!on_day(6L), dev_ass = "0", no_pos_culture = TRUE,
          ab_treatment = TRUE, temperature = TRUE, wbc = TRUE))
      else if (i %% 4L != 1L)
        list(tier_form(
          "bsi", 6L, !!!on_day(6L), dev_ass = "1", temperature = TRUE,
          agents = list(c(list(1L, agent, source = 1L, multiple = TRUE),
                          results)))),
      if (i %% 4L == 1L)
        list(tier_form(
          "nec", 8L, !!!on_day(8L), sec_bsi = if (i %% 8L == 1L) "1" else "0",
          pneumatosis_intestinalis_img = TRUE, abdominal_distension = TRUE,
          agents = if (i %% 8L == 1L)
            list(c(list(1L, agent, secondary = TRUE), results)))),
      if (i %% 3L == 2L)
        list(tier_form(
          "hap", 9L, !!!on_day(9L), dev_ass = "2", sec_bsi = "0",
          microbiological_test_result = "1", fever = TRUE,
          agents = list(c(list(1L, agent, source = 2L), results)))),
      list(tier_form(
        "pro", 4L, !!!on_day(4L), main_procedure_code = codes[[i %% 3L + 1L]],
        procedure_description = paste("Procedure of infant", i),
        infection_signs = "none", asa_score = "2",
        wound_class = as.character(i %% 3L + 1L), duration = 60L + i,
        implant = i %% 4L == 0L, primary_closure = TRUE,
        revision_procedure = FALSE)),
      if (i %% 6L == 2L)
        list(tier_form(
          "ssi", 12L, !!!on_day(12L), infection_type = "1", sec_bsi = "0",
          infection_present = FALSE, organisms_superf = "1",
          purulent_drainage_superf = TRUE,
          agents = list(c(list(1L, agent), results)))))
    rlang::exec(
      tier_stay, sprintf("S%02d", i), (i - 1L) %/% 4L + 1L,
      as.Date("2024-01-01") + i %% 5L, 20L + (i * 5L) %% 9L, !!!forms,
      end = list(cvc_days = 5L + i %% 7L, inv_days = 1L + i %% 6L,
                 human_milk_days = i %% 11L))
  })
}

# The stays with a defect, each patient named by the rule that finds it. Rules
# 20, 52 to 54, 59, 62, and 63 judge a column that only the full event tier
# returns; rule 49 and the readmissions need the read of the patient's every
# stay. No rule finds the last stay, whose stored values the import repairs
# before its pass.
.tier_defective_stays <- function() {
  sepsis <- function(day, ...)
    tier_form("bsi", day, los = day - 1L, dol = day, dev_ass = "0",
              agents = list(list(1L, 9L), ...))
  procedure <- function(day, name)
    tier_form("pro", day, los = day - 1L, dol = day,
              main_procedure_code = "PAM.MK.AA", procedure_description = name,
              implant = FALSE, wound_class = "1", primary_closure = TRUE,
              revision_procedure = FALSE)
  infection <- function(day, dol = day, ...)
    tier_form("ssi", day, los = day - 1L, dol = dol, infection_type = "1",
              sec_bsi = "0", infection_present = FALSE, organisms_superf = "0",
              purulent_drainage_superf = TRUE, ...)
  list(
    # An agent the list does not hold, named in free text; the second finding
    # is reviewed and kept (`tier_exceptions()`).
    tier_stay("R20", 1L, "2024-01-02", 21L,
              sepsis(6L, list(97L, 0L, name = "CANARY_NAME_1"))),
    tier_stay("R20X", 2L, "2024-01-02", 21L,
              sepsis(6L, list(97L, 0L, name = "CANARY_NAME_2"))),
    # A sepsis form without an agent that is no clinical sepsis either.
    tier_stay("R59", 5L, "2024-01-02", 20L,
              tier_form("bsi", 6L, los = 5L, dol = 6L, dev_ass = "0",
                        temperature = TRUE)),
    # A substance without days, one with more days than antibiotic days, and
    # one in two slots: within both bounds, above the antibiotic days, and
    # above the patient days where no antibiotic days are recorded.
    tier_stay("R52", 2L, "2024-01-02", 20L, substances = list(
      list(1L, "J01CA04", 5L), list(97L, "J01XA02", NA))),
    tier_stay("R53", 3L, "2024-01-02", 20L, substances = list(
      list(97L, "J01CA04", 9L))),
    tier_stay("R54", 4L, "2024-01-02", 20L, substances = list(
      list(1L, "J01CA04", 2L), list(97L, "J01CA04", 3L))),
    tier_stay("R62", 5L, "2024-01-02", 20L, substances = list(
      list(1L, "J01CA04", 4L), list(97L, "J01CA04", 3L))),
    tier_stay("R63", 1L, "2024-01-02", 10L, substances = list(
      list(1L, "J01CA04", 8L), list(97L, "J01CA04", 6L)),
      end = list(ab_days = NULL, inv_days = 2L, niv_days = 3L)),
    # The second sepsis repeats the first within 14 days and leaves alone.
    tier_stay("R49", 3L, "2024-01-02", 22L, sepsis(5L), sepsis(11L)),
    # Two procedures of one day hold the infection: warning 71 names both.
    tier_stay("R71", 4L, "2024-01-02", 24L, procedure(4L, "First of two"),
              procedure(4L, "Second of two"), infection(10L)),
    # The readmission ends after the period: its infection counts with the
    # procedure of the stay the period keeps.
    tier_stay("CARRY", 5L, "2024-01-02", 12L, procedure(8L, "Before readmission"),
              label = "CARRY_1"),
    tier_stay("CARRY", 5L, "2024-01-20", 60L, infection(3L, 21L),
              readmitted_on = 19L, label = "CARRY_2"),
    # The earlier stay ended before the period and holds the procedure of the
    # infection that the period's own stay records.
    tier_stay("EARLY", 1L, "2023-12-05", 20L, procedure(15L, "Before the period"),
              label = "EARLY_1"),
    tier_stay("EARLY", 1L, "2024-01-02", 15L, infection(3L, 31L),
              readmitted_on = 29L, label = "EARLY_2"),
    # Four reconciliations act on this stay: the day of life of its admission
    # (1) and of the sepsis that was derived from it (2), the secondary-BSI
    # agent of a surgical site infection without a secondary BSI (5), and the
    # agent of a culture-negative sepsis (6).
    tier_stay("REPAIR", 2L, "2024-01-02", 22L, procedure(4L, "Before repair"),
              tier_form("bsi", 6L, los = 5L, dol = 10L, dev_ass = "0",
                        no_pos_culture = TRUE, ab_treatment = TRUE,
                        temperature = TRUE, wbc = TRUE, agents = list(list(1L, 9L))),
              infection(12L, agents = list(list(1L, 9L, secondary = TRUE))),
              stored_dol = 5L))
}

# The finding of rule 20 on the patient `R20X`, reviewed and kept.
tier_exceptions <- function()
  tibble::tibble(
    RULE_ID = 20L, DEPARTMENT_CODE = "DEPT_02", NEOIPC_PATIENT_ID = "PAT_R20X",
    ENROLMENT_DATE = as.Date("2024-01-02"), EVENT_TYPE = "bsi",
    EVENT_DATE = as.Date("2024-01-07"))

# The birth weight in grams and the gestational age in days of patient `i`.
.tier_birth <- function(i)
  list(weight = c(620L, 840L, 1120L, 1310L, 960L, 1440L)[[i %% 6L + 1L]],
       gestation = c(172L, 186L, 201L, 214L, 190L, 220L)[[i %% 6L + 1L]])

# The fixture set of the network, or of the stays `stays` in its place. Its
# identifiers name what they stand for, so that a test can look for them: `TE_`
# a tracked entity, `ENR_` an enrolment, `EVT_` an event, `PAT_` a patient, and
# `CANARY_` a free text.
tier_fixtures <- function(
    stays = c(.tier_sound_stays(), .tier_defective_stays())) {
  reply <- function(...)
    as.character(jsonlite::toJSON(list(...), auto_unbox = TRUE, null = "null"))
  midday <- function(date) paste0(format(date), "T12:00:00.000")
  note <- function(text)
    list(list(note = "CANARY_NOTE_ID", value = text,
              storedAt = tier_instants$record, storedBy = "neoipc_user",
              createdBy = list(uid = "meUser0001", username = "neoipc_user")))
  patient_of <- vapply(stays, \(stay) stay$patient, character(1))
  first_stays <- stays[!duplicated(patient_of)]

  tracked_entities <- lapply(seq_along(first_stays), \(i) {
    stay <- first_stays[[i]]
    birth <- .tier_birth(i)
    attributes <- list(
      yQwpowV0o08 = paste0("PAT_", stay$patient),
      ZbL9VmLRB6D = as.character(birth$weight),
      qLGOhTzMVyY = sprintf("%d+%d", birth$gestation %/% 7L,
                            birth$gestation %% 7L),
      Qyu9KOWyazL = as.character(birth$gestation))
    .tier_audit(
      list(trackedEntity = paste0("TE_", stay$patient),
           orgUnit = .tier_units$unit[[stay$dept]], inactive = FALSE,
           potentialDuplicate = FALSE,
           attributes = unname(purrr::imap(attributes, \(value, id) .tier_audit(
             list(attribute = id, value = value), "value")))),
      "record", c("createdAt", "createdAtClient", "updatedAt",
                  "updatedAtClient"))
  })
  enrolments <- lapply(stays, \(stay) .tier_audit(
    list(enrollment = paste0("ENR_", stay$label),
         trackedEntity = paste0("TE_", stay$patient),
         enrolledAt = midday(stay$from), followUp = FALSE,
         orgUnit = .tier_units$unit[[stay$dept]], status = stay$status,
         notes = note("CANARY_NOTE_ENROLMENT")),
    "record", c("occurredAt", "createdAt", "createdAtClient", "updatedAt",
                "updatedAtClient", "completedAt"), completed = TRUE))
  events <- purrr::list_flatten(lapply(stays, \(stay) lapply(
    seq_along(stay$forms), \(i) {
      form <- stay$forms[[i]]
      .tier_audit(
        list(event = paste("EVT", stay$label, i, sep = "_"),
             programStage = paste0("STAGE_", form$type),
             enrollment = paste0("ENR_", stay$label),
             trackedEntity = paste0("TE_", stay$patient),
             occurredAt = midday(stay$from + form$day - 1L),
             # The creation time decides the infection rank, so it follows the
             # form's date.
             createdAt = midday(stay$from + form$day),
             followup = FALSE, orgUnit = .tier_units$unit[[stay$dept]],
             status = form$status, notes = note("CANARY_NOTE_EVENT"),
             dataValues = form$values),
        "record", c("scheduledAt", "completedAt", "createdAtClient",
                    "updatedAt", "updatedAtClient"), completed = TRUE)
    })))
  list(
    me = .tier_me(), metadata = .tier_metadata(),
    organisationUnits = .tier_unit_reply(),
    trackedEntities = reply(trackedEntities = tracked_entities),
    enrollments = reply(enrollments = enrolments),
    events = reply(events = events))
}

# The options of a validated import of the network over the first two months of
# 2024, with the patients, enrolments, and events at `tier`; `...` replaces or
# adds an option.
tier_opts <- function(tier, ...)
  rlang::exec(dhis2_dataset_options, !!!utils::modifyList(
    list(
      surveillance_end_from = as.Date("2024-01-01"),
      surveillance_end_to = as.Date("2024-02-29"),
      include_world_bank_class = "full", include_country = "full",
      include_hospital = "full", include_department = "full",
      include_patient = tier, include_enrollment = tier, include_event = tier,
      patient_columns = c("birth_weight", "gestational_age"),
      include_invalid_patients = tier_exceptions()),
    list(...)))

# Import `fixtures` under `opts`. The surrogate keys are random, and `ids` draws
# them from OpenSSL, which no seed reaches; drawn from R's own generator under
# one seed instead, two imports of the same replies give one record the same key,
# so that a test can compare their tables row by row.
import_tier <- function(opts, fixtures = tier_fixtures()) {
  random_id <- ids::random_id
  testthat::local_mocked_bindings(
    random_id = \(n = 1, bytes = 16, use_openssl = FALSE)
      random_id(n, bytes, use_openssl = FALSE),
    .package = "ids")
  m <- new_dhis2_mock(fixtures)
  withr::with_seed(1L, httr2::with_mocked_responses(m$mock, import_dhis2(
    dhis2_connection_options(session_id = "test", hostname = "dhis2.example.org"),
    opts)))
}
