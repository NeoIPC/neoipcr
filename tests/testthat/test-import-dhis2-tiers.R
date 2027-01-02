# Tests for the protection tiers of import_dhis2(): what a validated import at
# the pseudonymized tiers has in common with one at the full tiers, and what it
# must not hold. Every dataset here comes out of import_dhis2() on the mocked
# replies of helper-import-tiers.R, whose surrogate keys are the same for the
# same record in every import, so that datasets compare row by row.

# The imports several tests read, each made once.
.tier_imports <- new.env(parent = emptyenv())
network_import <- function(tier) {
  if (is.null(.tier_imports[[tier]]))
    .tier_imports[[tier]] <- import_tier(tier_opts(tier))
  .tier_imports[[tier]]
}

# Whether the rows of a table `x` are all rows of the table `y`, column by
# column and value by value.
expect_rows_among <- function(x, y, label) {
  expect_identical(lapply(x, class), lapply(y, class), label = label)
  rows <- function(table) do.call(paste, c(
    lapply(table, \(column) if (is.list(column)) vapply(
      column, \(value) paste(deparse(value), collapse = ""), character(1))
      else as.character(column)), sep = "\r"))
  if (nrow(x) > 0L)
    expect_identical(setdiff(rows(x), rows(y)), character(), label = label)
}

# Every value `x` holds at any depth, as text: the elements of lists and data
# frames, their attributes, and the contents of environments.
held_values <- function(x) {
  if (is.environment(x))
    return(unlist(lapply(as.list(x, all.names = TRUE), held_values)))
  within <- attributes(x)
  own <- if (is.list(x)) unlist(lapply(unclass(x), held_values))
    else if (inherits(x, "POSIXct")) format(x, "%Y-%m-%dT%H:%M:%S", tz = "UTC")
    else if (is.atomic(x)) as.character(unclass(x))
    else if (is.function(x) || is.language(x)) deparse(x)
  unique(c(unname(own), unlist(lapply(unname(within), held_values))))
}

test_that("a validated pseudonymized import gives every figure of the validated full one", {
  # A protection tier withholds who, never a computed figure. The network holds
  # patients that errors only the full event tier shows remove, an infection
  # carried in from a readmission after the period, and one attributed to a
  # procedure before it, so a pass that read less would keep other records.
  full <- network_import("full")
  pseudo <- network_import("pseudo")

  # The pass found the defects placed for it at both tiers, those included that
  # need the slot of an infectious agent or a substance or the free-text name.
  placed <- c(20L, 49L, 52L, 53L, 54L, 59L, 62L, 63L, 71L, 74L)
  expect_setequal(full$validationResults$rule_id, placed)
  expect_identical(pseudo$validationSummary, full$validationSummary)
  # The import repairs stored values before the pass judges them, those of the
  # enrolments and events included.
  repaired <- full$reconciliationSummary$n_repaired > 0L
  expect_identical(full$reconciliationSummary$reconciliation_id[repaired],
                   c(1L, 2L, 5L, 6L))
  expect_identical(pseudo$reconciliationSummary, full$reconciliationSummary)
  expect_identical(pseudo$patients$patient_key, full$patients$patient_key)
  expect_true(any(full$ssiAttribution$from_other_period))
  expect_true(any(full$ssiAttribution$attributed_outside_period))
  expect_identical(pseudo$ssiAttribution, full$ssiAttribution)

  # Two metadata slots differ by construction: the moment each calculation ran,
  # and the options, which name the tiers.
  slots <- function(calculated) {
    expect_identical(calculated$metadata$dataset_options$include_event,
                     calculated$metadata$dataset_options$include_patient)
    calculated$metadata[c("calculated", "dataset_options")] <- NULL
    calculated
  }
  for (calculate in list(calculate_reference_data, calculate_department_data)) {
    of_full <- slots(calculate(full, use_cache = FALSE))
    of_pseudo <- slots(calculate(pseudo, use_cache = FALSE))
    expect_named(of_pseudo, names(of_full))
    for (slot in names(of_full))
      expect_identical(of_pseudo[[slot]], of_full[[slot]], label = slot)
    # Every table holds a figure above 0, so that no comparison rests on an
    # empty one.
    for (table in grep("_table$", names(of_full), value = TRUE))
      expect_true(
        any(vapply(Filter(is.numeric, of_full[[table]]),
                   \(column) any(column > 0, na.rm = TRUE), logical(1))),
        label = table)
  }
})

test_that("a validated pseudonymized import is the full one less the columns its tiers leave out", {
  # Every table of records holds the rows of the full import's, in its order
  # and with its values, whatever the caller asks for beside the tiers. An open
  # stay, a cancelled one, and an open form stand among the records, since the
  # pass treats them apart from the completed ones.
  sepsis <- function(day, ...)
    tier_form("bsi", day, los = day - 1L, dol = day, dev_ass = "0",
              agents = list(list(1L, 9L), list(97L, 0L, name = "CANARY_NAME")), ...)
  fixtures <- tier_fixtures(c(.tier_defective_stays(), list(
    tier_stay("OPEN", 3L, "2024-01-02", 20L, sepsis(6L), status = "ACTIVE"),
    tier_stay("CANCELLED", 4L, "2024-01-02", 20L, sepsis(6L), status = "CANCELLED"),
    tier_stay("DRAFT", 5L, "2024-01-02", 20L, sepsis(6L, .status = "ACTIVE")))))
  asked <- list(
    `the period and an exception list` = list(),
    `every status` = list(
      include_incomplete = c("enrollments", "events"),
      include_cancelled_enrollments = TRUE),
    `every stay, no exception` = list(
      surveillance_end_from = NULL, surveillance_end_to = NULL,
      include_invalid_patients = FALSE, include_ineligible_patients = TRUE,
      include_unenrolled_patients = TRUE, reconcile = FALSE))
  for (what in names(asked)) {
    imports <- lapply(c(full = "full", pseudo = "pseudo"), \(tier)
      import_tier(rlang::exec(tier_opts, tier, !!!asked[[what]]), fixtures))
    slots <- setdiff(names(imports$full), c("metadata", ".cache", "validationResults"))
    expect_setequal(names(imports$pseudo), names(imports$full))
    for (slot in slots) {
      pseudo <- imports$pseudo[[slot]]
      expect_true(all(names(pseudo) %in% names(imports$full[[slot]])),
                  label = paste(what, slot))
      expect_identical(pseudo, imports$full[[slot]][names(pseudo)],
                       label = paste(what, slot))
    }
    expect_gt(nrow(imports$pseudo$infectiousAgentFindings), 0L)
  }
  # Without an exception list the reviewed finding removes its patient too.
  expect_identical(
    imports$pseudo$validationSummary$n_exempted,
    rep(0L, nrow(imports$pseudo$validationSummary)))
})

test_that("a class or range edition computes the same report on a pseudonymized import", {
  # Both kinds of edition run on a patient table that is narrower yet still
  # holds the two columns the calculation reads, brought by `patient_columns`.
  # The organisation-unit tiers stand at "pseudo" beside the others here. That
  # takes one readable slot out of the report: the countries and their World
  # Bank classes, which the full report names and the pseudonymized one leaves
  # `NULL`, since that tier withholds both labels. The figures rest on the
  # keys, which it keeps.
  full <- network_import("full")
  pseudo <- import_tier(tier_opts(
    "pseudo", include_world_bank_class = "pseudo", include_country = "pseudo",
    include_hospital = "pseudo", include_department = "pseudo"))
  expect_false("patient_id" %in% names(pseudo$patients))

  # The published route blanks the figures an edition withholds, so the
  # unwithheld one beside it is what compares them.
  editions <- list(
    class = list(birth_weight_from = 500L, birth_weight_to = 999L),
    range = list(gestational_age_from = 28L, gestational_age_to = 31L))
  runs <- expand.grid(edition = editions, calculate = list(
    calculate_reference_data, calculate_unwithheld_reference_data))
  for (i in seq_len(nrow(runs))) {
    edition <- runs$edition[[i]]
    calculate <- runs$calculate[[i]]
    of_full <- calculate(full, edition = edition, use_cache = FALSE)
    of_pseudo <- calculate(pseudo, edition = edition, use_cache = FALSE)
    if (identical(calculate, calculate_unwithheld_reference_data)) {
      expect_gt(of_full$n_patients$total, 0L)
      expect_lt(of_full$n_patients$total, nrow(full$patients))
    }
    expect_identical(as.character(of_full$metadata$countries$name),
                     c("Germany", "Switzerland"))
    expect_identical(as.character(of_full$metadata$countries$wb_class),
                     c("UM", "H"))
    expect_null(of_pseudo$metadata$countries)
    for (slot in c("calculated", "dataset_options", "countries")) {
      of_full$metadata[[slot]] <- NULL
      of_pseudo$metadata[[slot]] <- NULL
    }
    for (slot in names(of_full))
      expect_identical(of_pseudo[[slot]], of_full[[slot]], label = slot)
  }
})

test_that("a validated pseudonymized import holds nothing its unvalidated twin lacks but the pass's findings", {
  # Everything a caller can ask for beside the tiers is asked for, on stays the
  # period does not narrow, so that both imports read the same records.
  opts <- function(...) tier_opts(
    "pseudo", surveillance_end_from = NULL, surveillance_end_to = NULL,
    include_user = "full", include_timestamps = TRUE, include_test_data = TRUE,
    include_notes = c("enrollments", "events"),
    include_dhis2_ids = c("countries", "hospitals", "departments", "patients",
                          "enrollments", "events", "notes", "event_types",
                          "users"),
    ...)
  fixtures <- tier_fixtures(.tier_defective_stays())
  validated <- import_tier(opts(), fixtures)
  unvalidated <- import_tier(opts(include_invalid_patients = TRUE), fixtures)

  # The slots the pass fills. Beside keys, rule ids, and counts, they hold the
  # findings' context and the attribution's dates and form answers, which the
  # pseudonymized tier returns on the events and the forms.
  filled <- c("validationResults", "validationSummary", "validationExempted",
              "validationRemovals", "editionClassValues", "ssiAttribution")
  expect_setequal(setdiff(names(validated), filled), setdiff(names(unvalidated), filled))
  for (slot in setdiff(names(validated), c(filled, "metadata", ".cache"))) {
    # The summary counts the records each dataset holds.
    if (slot == "reconciliationSummary") next
    expect_rows_among(validated[[slot]], unvalidated[[slot]], slot)
    expect_identical(names(attributes(validated[[slot]])),
                     names(attributes(unvalidated[[slot]])), label = slot)
  }
  expect_gt(nrow(validated$infectiousAgentFindings), 0L)
  expect_gt(nrow(validated$substanceDays), 0L)
  expect_named(validated$metadata, names(unvalidated$metadata))
  expect_length(ls(validated$.cache, all.names = TRUE), 0L)

  # What the tier leaves out stands nowhere in the dataset, at whatever depth:
  # the ids of the records, the instants of the enrolments and events and of
  # the substance slots, the infectious agents' names, the notes' texts, and
  # the number of a slot. The free texts and instants of the forms' own values
  # are not among them, since the forms keep both at every tier. The full
  # import of the same replies holds each, so the search finds what is there.
  # The metadata number rows of their own, so a slot is looked for beside them.
  second <- \(kind) sub("[.]000$", "", tier_instants[[kind]])
  withheld <- c("^TE_", "^ENR_", "^EVT_", "^PAT_", "^CANARY_NAME",
                "^CANARY_NOTE", second("record"), second("slot"), "^97$")
  found <- function(ds) {
    values <- held_values(ds)
    beside <- held_values(ds[setdiff(names(ds), "metadata")])
    vapply(withheld, \(pattern) any(grepl(
      pattern, if (pattern == "^97$") beside else values)), logical(1))
  }
  expect_identical(names(which(found(validated))), character())
  full <- import_tier(utils::modifyList(opts(), list(
    include_patient = "full", include_enrollment = "full",
    include_event = "full", patient_columns = character())), fixtures)
  expect_identical(names(which(found(full))), withheld)
})

test_that("the reconciliation log names only records the returned dataset holds", {
  # The import repairs whatever it reads: here the forms and the gestational age
  # of a stay the dataset keeps, of one after the period, of one still open, and
  # of a patient the pass removes. The log is returned beside the tables, so it
  # must not name a record that they leave out.
  repaired <- function(patient, from = "2024-01-02", ...)
    tier_stay(patient, 2L, from, 20L,
              tier_form("bsi", 6L, los = 5L, dol = 10L, dev_ass = "0",
                        no_pos_culture = TRUE, ab_treatment = TRUE,
                        temperature = TRUE, wbc = TRUE, agents = list(list(1L, 9L))),
              stored_dol = 5L, ...)
  fixtures <- tier_fixtures(list(
    repaired("KEPT"), repaired("LATER", "2024-06-02"),
    repaired("OPEN", status = "ACTIVE"),
    repaired("REMOVED", substances = list(list(1L, "J01CA04", 9L)))))
  patients <- jsonlite::fromJSON(fixtures$trackedEntities, simplifyVector = FALSE)
  patients$trackedEntities <- lapply(patients$trackedEntities, \(patient) {
    total <- vapply(patient$attributes, \(a) a$attribute == "Qyu9KOWyazL", logical(1))
    patient$attributes[[which(total)]]$value <- "300"
    patient
  })
  fixtures$trackedEntities <- as.character(jsonlite::toJSON(
    patients, auto_unbox = TRUE, null = "null"))

  for (tier in c("full", "pseudo"))
    for (unvalidated in c(FALSE, TRUE)) {
      ds <- import_tier(tier_opts(tier, include_invalid_patients = unvalidated), fixtures)
      label <- paste(tier, if (unvalidated) "unvalidated" else "validated")
      # Without the pass the patient it removes stays, and so does the open
      # stay, which a server would have left out of the reply.
      expect_identical(nrow(ds$patients), if (unvalidated) 3L else 1L, label = label)
      log <- ds$reconciliationLog
      # Two reconciliations of forms act on each stay's sepsis, one on its
      # admission, and one on its patient.
      expect_setequal(log$reconciliation_id, c(1L, 2L, 3L, 6L))
      expect_identical(nrow(log), 4L * nrow(ds$patients), label = label)
      for (table in c("patients", "enrollments", "events")) {
        key <- c(patients = "patient_key", enrollments = "enrollment_key",
                 events = "event_key")[[table]]
        expect_true(all(is.na(log[[key]]) | log[[key]] %in% ds[[table]][[key]]),
                    label = paste(label, table))
      }
    }
})

test_that("a validated pseudonymized import marks the records of a test unit as the full one does", {
  # The enrolments and events carry `isTest` at every tier; the tables beneath
  # them reach the marker through their parent and carry no copy of it. The
  # parent's marker is that of the unit that recorded the row. One of the
  # five departments is a test unit here.
  fixtures <- tier_fixtures(.tier_defective_stays())
  metadata <- jsonlite::fromJSON(fixtures$metadata, simplifyVector = FALSE)
  metadata$organisationUnitGroups <- c(metadata$organisationUnitGroups, list(list(
    code = "TEST_UNITS", organisationUnits = list(list(id = "OU_D2")))))
  fixtures$metadata <- as.character(jsonlite::toJSON(
    metadata, auto_unbox = TRUE, null = "null"))
  opts <- lapply(c(full = "full", pseudo = "pseudo"), \(tier) tier_opts(
    tier, include_test_data = TRUE, include_notes = c("enrollments", "events")))
  full <- import_tier(opts$full, fixtures)
  pseudo <- import_tier(opts$pseudo, fixtures)

  of_events <- c("sepsisData", "surveillanceEndData", "infectiousAgentFindings",
                 "substanceDays", "eventNotes")
  # No child table carries its own marker at either tier; it reaches it through
  # its parent.
  for (slot in c(of_events, "enrollment_notes")) {
    expect_false("isTest" %in% names(full[[slot]]), label = slot)
    expect_false("isTest" %in% names(pseudo[[slot]]), label = slot)
  }
  # Each parent's marker is that of the unit that recorded the row, read over
  # the recording unit's department key -- not merely a parent set that happens
  # to hold both kinds, which a row reaching the wrong marker would also pass.
  recording_unit_marker <- function(ds, table, rec_key) {
    dept <- ds$metadata$departments
    expect_true("isTest" %in% names(dept), label = table)
    dept$isTest[match(ds[[table]][[rec_key]], dept$department_key)]
  }
  expect_identical(recording_unit_marker(full, "events", "event_department_key"),
                   full$events$isTest, label = "full events")
  expect_identical(recording_unit_marker(full, "enrollments", "department_key"),
                   full$enrollments$isTest, label = "full enrollments")
  expect_identical(recording_unit_marker(pseudo, "events", "event_department_key"),
                   pseudo$events$isTest, label = "pseudo events")
  expect_identical(recording_unit_marker(pseudo, "enrollments", "department_key"),
                   pseudo$enrollments$isTest, label = "pseudo enrollments")
  # The full tier's markers hold both kinds, and the pseudonymized tier's are
  # identical to the full tier's row for row.
  expect_setequal(full$events$isTest, c(TRUE, FALSE))
  expect_setequal(full$enrollments$isTest, c(TRUE, FALSE))
  for (parent in c("events", "enrollments")) {
    key <- if (parent == "events") "event_key" else "enrollment_key"
    expected <- full[[parent]]$isTest[match(pseudo[[parent]][[key]], full[[parent]][[key]])]
    expect_identical(pseudo[[parent]]$isTest, expected, label = parent)
  }
})

test_that("a finding's context holds no value of a column the returned tier leaves out", {
  # The rules judged on the slot and the free-text name, and their findings
  # stand in the pseudonymized dataset as in the full one, with the same
  # fields, but for the values of those columns. The second pair asks for the
  # audit columns too, of which the enrolments' `occurredAt` bears the name of
  # the date that rule 49 records.
  asked <- list(include_user = "full", include_timestamps = TRUE)
  fixtures <- tier_fixtures(.tier_defective_stays())
  audited <- lapply(c(full = "full", pseudo = "pseudo"), \(tier)
    import_tier(rlang::exec(tier_opts, tier, !!!asked), fixtures)$validationResults)
  bare <- lapply(c(full = "full", pseudo = "pseudo"), \(tier)
    network_import(tier)$validationResults)

  withheld <- list(`20` = c("index", "name"), `52` = "index", `53` = "index",
                   `54` = c("index", "index_other"))
  for (results in list(bare, audited)) {
    full <- results$full
    pseudo <- results$pseudo
    keys <- c("rule_id", "patient_key", "enrollment_key", "event_key")
    expect_identical(pseudo[keys], full[keys])
    for (i in seq_len(nrow(full))) {
      rule <- as.character(full$rule_id[[i]])
      of_full <- full$context[[i]]
      of_pseudo <- pseudo$context[[i]]
      expect_identical(lapply(of_pseudo, class), lapply(of_full, class), label = rule)
      kept <- setdiff(names(of_full), withheld[[rule]])
      expect_identical(of_pseudo[kept], of_full[kept], label = rule)
      for (field in withheld[[rule]]) {
        expect_false(anyNA(of_full[[field]]), label = paste(rule, field))
        expect_true(all(is.na(of_pseudo[[field]])), label = paste(rule, field))
      }
    }
    expect_true(all(c(names(withheld), "49") %in% full$rule_id))
  }
  pseudo <- bare$pseudo
  # The procedure description stays readable, so that a finding says which
  # procedure it means. These two stand in the period, on `surgeryData` too.
  named <- pseudo$context[pseudo$rule_id == 71L][[1L]]$procedure_description
  expect_setequal(named, c("First of two", "Second of two"))
  expect_true(all(named %in% network_import("pseudo")$surgeryData$procedure_description))
})

# The options of a pseudonymized import that asks for everything else, the
# columns of the enrolments' and events' audit trail and of the test units
# included, with the enrolments and the events at the tiers named.
everything_opts <- function(enrollment = "pseudo", event = "pseudo") {
  dhis2_dataset_options(
    include_patient = "pseudo", include_enrollment = enrollment,
    include_event = event, include_department = "pseudo",
    patient_columns = setdiff(neoipcr:::.patient_column_choices, "id"),
    include_incomplete = c("enrollments", "events"),
    include_user = "full", include_timestamps = TRUE, include_test_data = TRUE,
    include_dhis2_ids = c("enrollments", "events", "event_types", "users"))
}

test_that("every context field of a rule is returned, withheld, or derived from what is returned", {
  forms <- lapply(c("adm", "end", "bsi", "nec", "hap", "pro", "ssi"),
                  neoipcr:::event_data_cols_for)
  returned_under <- function(opts) unique(unlist(lapply(
    c(list(neoipcr:::patients_cols), unname(neoipcr:::.pass_wide_tables()), forms),
    neoipcr:::schema_codes, opts)))

  # A field whose value the pass computes rather than returns under the
  # column's own name names its sources here: each must be a returned
  # column, and the field one a rule records. A new field that fits
  # nowhere fails here until someone has said where its value comes from.
  derived <- list(
    # Dates and statuses under a name that says whose they are.
    admOccurredAt = "occurredAt", endOccurredAt = "occurredAt",
    bsiOccurredAt = "occurredAt", necOccurredAt = "occurredAt",
    hapOccurredAt = "occurredAt", proOccurredAt = "occurredAt",
    enrolledAt_this = "enrolledAt", enrolledAt_other = "enrolledAt",
    enrolledAt_previous = "enrolledAt", endOccurredAt_this = "occurredAt",
    endOccurredAt_other = "occurredAt", occurredAt_previous = "occurredAt",
    death_date = c("occurredAt", "reason"),
    # Warning 72's reason, which the attribution computes: the dates of
    # the surgery forms, the SSI and the surveillance end, the end form's
    # reason naming the death, the infection's depth and its
    # present-at-surgery flag, the surgery form's implant and revision
    # flags, and the three procedure-code slots the classifier reads. The
    # end form returns a column of this very name, and this check goes by
    # name, so it cannot tell the computed field from that column; a rule
    # recording the raw one would pass it too. What makes the entry mean
    # something is the enumeration: it says where the field's value comes
    # from, and the check holds each source to a returned column.
    reason = c("occurredAt", "reason", "infection_type", "infection_present",
               "implant", "revision_procedure", "main_procedure_code",
               "side_procedure_code_1", "side_procedure_code_2"),
    enrollment_status = "status", end_status = "status", bsi_status = "status",
    nec_status = "status", hap_status = "status", pro_status = "status",
    ssi_status = "status",
    # Days computed from dates.
    patient_days_calculated = c("enrolledAt", "occurredAt"),
    dol_calc = c("dol", "enrolledAt", "occurredAt"),
    los_calc = c("enrolledAt", "occurredAt"),
    dos = c("enrolledAt", "occurredAt"), days_between = "occurredAt",
    days_open = "enrolledAt",
    # Items and counts of the forms.
    ab_substance_days = "days", substance_days = "days", days_other = "days",
    device = "dev_ass",
    device_days = c("cvc_days", "pvc_days", "niv_days", "inv_days"),
    count = "patient_days", item = c("dev_ass", "sec_bsi"),
    organisms = c("pathogen_key", "secondary_bsi"),
    findings = c("temperature", "wbc"),
    imaging_count = "pneumatosis_intestinalis_img",
    clinical_count = "abdominal_distension",
    surgical_count = "bowel_necrosis",
    procedure_code = c("main_procedure_code", "side_procedure_code_1",
                       "side_procedure_code_2"),
    # The name the option set gives the substance's code.
    substance = "substance_code")

  fields <- neoipcr::validation_rule_context_fields()
  # The list names no field that no rule records.
  expect_identical(setdiff(names(derived), unlist(fields)), character())

  # A declaration names a field its rule records and a column of a table the
  # pass reads, so that a misspelt one cannot stand for a returned column.
  readable <- unlist(purrr::imap(neoipcr:::.pass_wide_tables(), \(cols, table)
    paste0(table, "$", neoipcr:::schema_codes(cols, everything_opts("full", "full")))))
  declared <- purrr::compact(rlang::set_names(
    lapply(neoipcr:::validation_rules, \(rule) rule$columns), names(fields)))
  expect_named(declared, c("3", "49", "54"))
  for (rule in names(declared)) {
    expect_true(all(names(declared[[rule]]) %in% fields[[rule]]))
    expect_true(all(declared[[rule]] %in% readable))
  }

  slots <- list(`20` = c("index", "name"), `52` = "index", `53` = "index",
                `54` = c("index", "index_other"))
  for (tiers in list(c("pseudo", "pseudo"), c("full", "pseudo"), c("pseudo", "full"))) {
    opts <- everything_opts(tiers[[1L]], tiers[[2L]])
    returned <- returned_under(opts)
    expect_true(all(unlist(derived) %in% returned))
    # A declared column is returned or withheld as its own table has it. So an
    # event's date stays, though the enrolments withhold a column of that name.
    withheld <- neoipcr:::.withheld_context_fields(opts)
    if (tiers[[2L]] == "pseudo") expect_mapequal(withheld, slots)
    else expect_length(withheld, 0L)
    for (rule in names(fields))
      expect_identical(
        setdiff(fields[[rule]],
                c(returned, withheld[[rule]], names(derived), names(declared[[rule]]))),
        character(), label = paste("rule", rule))
  }
})

test_that("a context field is withheld wherever one table withholds a column of its name", {
  # Several tables carry columns of one name, the audit columns above all, so a
  # name that one table returns says nothing about the value of another's. A
  # rule recording such a column is the next rule that could leak, so the test
  # gives one to a rule of the registry.
  registry <- neoipcr:::validation_rules
  at <- match(59L, neoipcr::validation_rule_ids())
  registry[[at]]$context <- c("findings", "createdAt")
  withheld <- function(enrollment, event) {
    testthat::local_mocked_bindings(validation_rules = registry, .package = "neoipcr")
    neoipcr:::.withheld_context_fields(everything_opts(enrollment, event))[["59"]]
  }
  expect_identical(withheld("pseudo", "pseudo"), "createdAt")
  expect_identical(withheld("full", "pseudo"), "createdAt")
  expect_identical(withheld("pseudo", "full"), "createdAt")

  # A rule that declares the table is judged by that table alone.
  registry[[at]]$columns <- c(createdAt = "events$createdAt")
  expect_identical(withheld("pseudo", "pseudo"), "createdAt")
  expect_identical(withheld("full", "pseudo"), "createdAt")
  expect_null(withheld("pseudo", "full"))
})

test_that("the columns to withhold follow the enrolment and the event tier, each table on its own", {
  withheld <- function(enrollment, event)
    neoipcr:::.withheld_tier_columns(everything_opts(enrollment, event))
  of_enrollments <- paste0("enrollments$", c(
    "enrollment", "followUp", "occurredAt", "createdAt", "storedBy"))
  of_events <- c(paste0("events$", c(
    "event", "followup", "scheduledAt", "createdAt", "storedBy")),
    "infectiousAgentFindings$index", "substanceDays$index",
    "unknownPathogenNames$name")
  expect_identical(withheld("full", "full"), character())
  expect_true(all(of_enrollments %in% withheld("pseudo", "full")))
  expect_false(any(of_events %in% withheld("pseudo", "full")))
  expect_true(all(of_events %in% withheld("full", "pseudo")))
  expect_false(any(of_enrollments %in% withheld("full", "pseudo")))
  # The date of an event stays at every tier.
  expect_false("events$occurredAt" %in% withheld("pseudo", "pseudo"))
  # The test-unit marker stays on the enrolments and the events at every tier,
  # wherever `include_test_data` opts in.
  expect_false("enrollments$isTest" %in% withheld("pseudo", "pseudo"))
  expect_false("events$isTest" %in% withheld("pseudo", "pseudo"))
})

test_that("an import returns the enrolments and events at the tier asked for, each on its own", {
  # Either tier may stand at the full one beside a pseudonymized other, and
  # the dataset says which it was asked for.
  fixtures <- tier_fixtures(.tier_defective_stays())
  figures <- network_import("full")$validationSummary
  tables <- neoipcr:::.pass_wide_tables()
  for (tiers in list(c("pseudo", "full"), c("full", "pseudo"))) {
    opts <- tier_opts("full", include_enrollment = tiers[[1L]],
                      include_event = tiers[[2L]])
    ds <- import_tier(opts, fixtures)
    expect_identical(ds$metadata$dataset_options, opts)
    for (slot in names(tables))
      expect_named(ds[[slot]], neoipcr:::schema_codes(tables[[slot]], opts))
    expect_identical(ds$validationSummary, figures)
  }
})

test_that("the returned options keep an exception list only where the dataset itself returns what the list names", {
  # The list names a patient by the id and a department by its code. The import
  # applies it at every tier, and either value stands in the returned dataset
  # at its own full tier alone.
  fixtures <- tier_fixtures(.tier_defective_stays())
  figures <- network_import("full")$validationSummary
  for (patient in c("full", "pseudo")) for (department in c("full", "pseudo")) {
    label <- paste("patients", patient, "and departments", department)
    ds <- import_tier(
      tier_opts(patient, include_department = department), fixtures)
    expect_identical(
      ds$metadata$dataset_options$include_invalid_patients,
      if (patient == "full" && department == "full") tier_exceptions()
      else "exception_list_applied",
      label = label)
    expect_identical(
      c("PAT_R20X", "DEPT_02") %in% held_values(ds),
      c(patient, department) == "full", label = label)
    expect_identical(ds$validationSummary, figures, label = label)
  }
})

test_that("a filtered import of departments without any stay returns a dataset without stays", {
  # A filtered import asks for the events of the enrolments it read. Without
  # an enrolment it asks for none: a request that names none would be answered
  # with the events of every department the account reaches.
  fixtures <- tier_fixtures(list())
  import <- function(tier, validated, ...) {
    m <- new_dhis2_mock(fixtures)
    ds <- httr2::with_mocked_responses(m$mock, import_dhis2(
      dhis2_connection_options(session_id = "test", hostname = "dhis2.example.org"),
      tier_opts(tier, include_invalid_patients = !validated, ...)))
    list(ds = ds, event_requests = sum(grepl("/tracker/events", m$urls(), fixed = TRUE)))
  }
  columns <- function(ds) lapply(ds[vapply(ds, is.data.frame, logical(1))], names)
  for (tier in c("full", "pseudo")) for (validated in c(TRUE, FALSE)) {
    label <- paste(tier, if (validated) "with" else "without", "the pass")
    expect_no_warning(
      filtered <- import(tier, validated, department_filter = "DEPT_02"))
    expect_identical(filtered$event_requests, 0L, label = label)
    ds <- filtered$ds
    expect_identical(
      c(nrow(ds$patients), nrow(ds$enrollments), nrow(ds$events)),
      c(0L, 0L, 0L), label = label)
    # Its tables have the columns of an unfiltered import that finds no stay.
    expect_identical(columns(ds), columns(import(tier, validated)$ds), label = label)
    own <- calculate_department_data(ds, use_cache = FALSE)
    expect_identical(as.integer(own$n_patients$total), 0L, label = label)
    expect_no_error(get_benchmark_data(own = own))
  }
})

test_that("the error of a refused event request names no enrolment, even where the answer repeats the address", {
  # As it was sent, encoded once more, escaped as JSON escapes it, and each of
  # them cut off within an id.
  encode <- \(url) utils::URLencode(url, reserved = TRUE, repeated = TRUE)
  repeated <- list(
    sent    = \(url) url,
    encoded = encode,
    twice   = \(url) encode(encode(url)),
    escaped = \(url) gsub("&", "\\u0026", gsub("=", "\\u003d", url, fixed = TRUE),
                          fixed = TRUE))
  for (form in names(repeated)) for (cut_off in c(FALSE, TRUE)) {
    label <- paste("the address", form, if (cut_off) "and cut off")
    fixtures <- tier_fixtures()
    fixtures$events <- function(req) {
      address <- repeated[[form]](req$url)
      if (cut_off)
        address <- substr(address, 1L, max(gregexpr("ENR_", address, fixed = TRUE)[[1]]) + 4L)
      paste("Refused:", address)
    }
    m <- new_dhis2_mock(fixtures, status = list(events = 400L))
    refusal <- conditionMessage(expect_error(
      httr2::with_mocked_responses(m$mock, import_dhis2(
        dhis2_connection_options(session_id = "test", hostname = "dhis2.example.org"),
        tier_opts("full", department_filter = "DEPT_02"))),
      "tracker/events returned HTTP 400"))
    expect_true(any(grepl("enrollments=ENR_", m$urls(), fixed = TRUE)))
    # The answer itself is still shown.
    expect_match(refusal, "Refused:", fixed = TRUE, label = label)
    expect_no_match(refusal, "ENR_", fixed = TRUE, label = label)
  }
})

test_that("the error of an answer that cannot be read quotes nothing of it", {
  # The parser's own error quotes the text around the fault. A login or proxy
  # page can answer in the server's place, and an answer can be empty.
  reads <- c(metadata = "metadata", organisationUnits = "organisationUnits",
             trackedEntities = "tracker/trackedEntities",
             enrollments = "tracker/enrollments", events = "tracker/events")
  # What each answer holds of a person, a department, or a record.
  held <- c(metadata = "neoipc_user", organisationUnits = "DEPT_01",
            trackedEntities = "PAT_S01", enrollments = "ENR_S01", events = "EVT_S01_1")
  for (read in names(reads)) {
    fixtures <- tier_fixtures()
    if (read == "metadata")
      fixtures$metadata <- sub("^\\{", '{"users":[{"username":"neoipc_user"}],', fixtures$metadata)
    at <- regexpr(held[[read]], fixtures[[read]], fixed = TRUE)
    expect_gt(at, 0L)
    cut_off <- substr(fixtures[[read]], 1L, at + nchar(held[[read]]) + 1L)
    m <- new_dhis2_mock(fixtures)
    # Import with the answer to `read` replaced by `body` of the type `type`.
    refusal <- function(body, type) {
      answered <- function(req) {
        resp <- m$mock(req)
        if (endsWith(httr2::url_parse(req$url)$path, reads[[read]])) {
          resp$body <- charToRaw(body)
          resp$headers[["Content-Type"]] <- type
        }
        resp
      }
      cnd <- expect_error(httr2::with_mocked_responses(answered, import_dhis2(
        dhis2_connection_options(session_id = "test", hostname = "dhis2.example.org"),
        tier_opts("full"))))
      expect_null(cnd$parent)
      expect_no_match(paste(format(cnd), collapse = "\n"), held[[read]], fixed = TRUE)
      conditionMessage(cnd)
    }
    said <- \(what) sprintf(paste("DHIS2 %s returned", what), reads[[read]])
    # The number of bytes tells an answer that was cut off from a wrong one.
    expect_match(refusal(cut_off, "application/json"),
                 said(paste0("a JSON response that does not parse (HTTP 200, ",
                             nchar(cut_off, "bytes"), " bytes).")),
                 fixed = TRUE)
    expect_match(refusal(paste0("<html>", held[[read]], "</html>"), "text/html;charset=UTF-8"),
                 said("a response that is not JSON (HTTP 200, content type text/html)."),
                 fixed = TRUE)
    expect_match(refusal("", "application/json"), said("an empty response (HTTP 200)."),
                 fixed = TRUE)
  }
})

test_that("validate() asks for the full tiers on a dataset a validated pseudonymized import returned", {
  # The pass judged on the full records; the dataset no longer carries what a
  # second one would read.
  pseudo <- network_import("pseudo")
  cnd <- expect_error(validate(pseudo), class = "neoipcr_unmet_import_options")
  expect_match(conditionMessage(cnd), "include_enrollment", fixed = TRUE)
  expect_match(conditionMessage(cnd), "include_event", fixed = TRUE)
  expect_match(conditionMessage(cnd), "\"full\"", fixed = TRUE)
})

test_that("a pseudonymized import that asks for the open enrolments alone is told which option it lacks", {
  # Rule 43 cannot judge that shape at any tier, so the refusal must not send
  # the caller to a full import.
  stays <- .tier_defective_stays()[1:2]
  fixtures <- tier_fixtures(stays)
  enrolments <- jsonlite::fromJSON(fixtures$enrollments, simplifyVector = FALSE)
  enrolments$enrollments[[1L]]$status <- "ACTIVE"
  fixtures$enrollments <- as.character(jsonlite::toJSON(
    enrolments, auto_unbox = TRUE, null = "null"))
  cnd <- capture_neoipcr_log_warns(
    expect_error(
      import_tier(tier_opts("pseudo", include_incomplete = "enrollments"), fixtures),
      class = "neoipcr_validation_rule_skipped"),
    expected = rule_skip_pattern(43L))$value
  expect_match(conditionMessage(cnd), "include_incomplete", fixed = TRUE)
  expect_no_match(conditionMessage(cnd), "full", fixed = TRUE)
})

# An import of `fixtures` at the pseudonymized tiers but for the organisation
# units.
import_units <- function(fixtures, country, class, hospital, ...)
  import_tier(dhis2_dataset_options(
    include_department = "pseudo", include_patient = "pseudo",
    include_enrollment = "pseudo", include_event = "pseudo",
    include_country = country, include_world_bank_class = class,
    include_hospital = hospital, ...), fixtures)

# The numbers of stays of the departments that each unit named by `key` holds.
held_by <- function(ds, key) {
  departments <- split(ds$enrollments, ds$enrollments$department_key)
  unit <- vapply(departments, \(d) unique(d[[key]]), 1L)
  held <- lapply(split(vapply(departments, nrow, 1L), unit),
                 \(stays) sort(unname(stays)))
  unname(held[order(vapply(held, sum, 1L))])
}

test_that("an import runs under every mix of the tiers of the organisation units, and places each stay alike", {
  # What the requests ask for changes with these tiers, and the mocked server
  # answers with nothing else. Two departments of each of two countries, each in a
  # hospital of its own: in Switzerland, of the class H here, with 1 and 2 stays,
  # and in Germany, of the class UM here, with 3 and 4, so that the numbers tell
  # the units apart where the dataset holds random keys alone.
  fixtures <- tier_fixtures(.tier_sound_stays()[c(1L, 5:6, 13:15, 17:20)])
  tiers <- c("no", "pseudo", "full")
  # The stays by what the dataset calls their unit, where it names it.
  stays_of <- function(ds, key, table, name) {
    unit <- match(ds$enrollments[[key]], ds$metadata[[table]][[key]])
    c(table(as.character(ds$metadata[[table]][[name]][unit])))
  }
  mixes <- expand.grid(country = tiers, class = tiers, hospital = tiers,
                       stringsAsFactors = FALSE)
  for (i in seq_len(nrow(mixes))) {
    mix <- mixes[i, ]
    label <- paste(names(mix), mix, collapse = ", ")
    ds <- expect_no_error(
      import_units(fixtures, mix$country, mix$class, mix$hospital))
    expect_equal(nrow(ds$enrollments), 10L, label = label)
    held <- c(department_key = TRUE, hospital_key = mix$hospital != "no",
              country_key = mix$country != "no",
              world_bank_class_key = mix$class != "no")
    expect_setequal(intersect(names(held), names(ds$enrollments)), names(held)[held])
    for (key in names(held)[held])
      expect_equal(
        held_by(ds, key),
        if (key %in% c("department_key", "hospital_key")) list(1L, 2L, 3L, 4L)
          else list(1:2, 3:4),
        label = paste(label, key))
    if (mix$hospital == "full")
      expect_equal(stays_of(ds, "hospital_key", "hospitals", "code"),
                   c(OU_H1 = 1L, OU_H2 = 2L, OU_H4 = 3L, OU_H5 = 4L), label = label)
    if (mix$country == "full")
      expect_equal(stays_of(ds, "country_key", "countries", "code"),
                   c(CH = 3L, DE = 7L), label = label)
    if (mix$class == "full")
      expect_equal(
        stays_of(ds, "world_bank_class_key", "worldBankClasses", "class"),
        c(H = 3L, UM = 7L), label = label)
  }
})

test_that("an import refuses countries that are missing or that stand in two World Bank classes, at every tier", {
  # What the request asks for decides whether the error can name the country, so
  # each mix of the tiers imports on its own.
  fixtures <- tier_fixtures(.tier_sound_stays()[c(1L, 13L)])
  changed <- function(change) {
    metadata <- change(jsonlite::fromJSON(fixtures$metadata, simplifyVector = FALSE))
    utils::modifyList(fixtures, list(metadata = as.character(jsonlite::toJSON(
      metadata, auto_unbox = TRUE, null = "null"))))
  }
  without_countries <- changed(\(metadata) {
    metadata$organisationUnitGroups <- Filter(
      \(group) group$code != "COUNTRY", metadata$organisationUnitGroups)
    metadata
  })
  # Germany stands in the class H beside its own, UM.
  in_two_classes <- changed(\(metadata) {
    classes <- metadata$organisationUnitGroupSets[[1L]]$organisationUnitGroups
    classes[[1L]]$organisationUnits <- c(
      classes[[1L]]$organisationUnits, classes[[2L]]$organisationUnits)
    metadata$organisationUnitGroupSets[[1L]]$organisationUnitGroups <- classes
    metadata
  })
  tiers <- c("no", "pseudo", "full")
  mixes <- expand.grid(country = tiers, class = tiers, filter = c(FALSE, TRUE),
                       stringsAsFactors = FALSE)
  for (i in seq_len(nrow(mixes))) {
    mix <- mixes[i, ]
    label <- paste(names(mix), mix, collapse = ", ")
    import <- function(fixtures)
      if (mix$filter)
        import_units(fixtures, mix$country, mix$class, "full", country_filter = "DE")
      else
        import_units(fixtures, mix$country, mix$class, "full")
    if (mix$country == "no" && mix$class == "no" && !mix$filter)
      expect_no_error(import(without_countries))
    else
      expect_error(import(without_countries), label = label,
                   class = "neoipcr_metadata_countries_missing")
    if (mix$class == "no")
      expect_no_error(import(in_two_classes))
    else
      expect_error(
        import(in_two_classes), label = label,
        "DE stands in 2 groups: WORLD_BANK_CLASS_H_FY_2025, WORLD_BANK_CLASS_UM_FY_2025.",
        fixed = TRUE, class = "neoipcr_metadata_double_world_bank_class")
  }
})

test_that("the countries' codes that an import with a World Bank class reads stand in neither the dataset nor the log", {
  log <- withr::local_tempfile()
  threshold <- logger::log_threshold(namespace = "neoipcr")
  withr::defer({
    logger::log_threshold(threshold, namespace = "neoipcr")
    logger::log_appender(logger::appender_console, namespace = "neoipcr")
  })
  logger::log_threshold(logger::TRACE, namespace = "neoipcr")
  logger::log_appender(logger::appender_file(log), namespace = "neoipcr")

  fixtures <- tier_fixtures(.tier_sound_stays()[c(1L, 13L)])
  codes <- c("CH", "DE")
  for (class in c("pseudo", "full")) for (country in c("no", "pseudo")) {
    ds <- import_units(fixtures, country, class, "full")
    expect_equal(nrow(ds$enrollments), 2L)
    expect_false(any(codes %in% held_values(ds)), label = paste(country, class))
  }
  # The dataset that names the countries holds them, so the search finds them.
  # The log names a request by its encoded address.
  logged <- vapply(readLines(log), utils::URLdecode, character(1))
  expect_true(all(codes %in% held_values(import_units(fixtures, "full", "full", "full"))))
  # The log names the fields that the import asks for, and no code.
  expect_true(any(grepl("organisationUnits[id,code]", logged, fixed = TRUE)))
  expect_false(any(grepl(paste0("\\b(", paste(codes, collapse = "|"), ")\\b"), logged)))
})

test_that("a country filter keeps a test unit of another country, which then has neither a country nor a World Bank class", {
  # A department of Switzerland with 1 stay, a test unit there with 2, and one
  # department of Germany with 3.
  fixtures <- tier_fixtures(.tier_sound_stays()[c(1L, 9:10, 13:15)])
  metadata <- jsonlite::fromJSON(fixtures$metadata, simplifyVector = FALSE)
  metadata$organisationUnitGroups <- c(metadata$organisationUnitGroups, list(list(
    code = "TEST_UNITS", organisationUnits = list(list(id = "OU_D3")))))
  fixtures$metadata <- as.character(jsonlite::toJSON(
    metadata, auto_unbox = TRUE, null = "null"))
  for (country in c("no", "pseudo", "full")) {
    ds <- expect_no_error(import_units(
      fixtures, country, "full", "full", country_filter = "DE"))
    expect_equal(held_by(ds, "department_key"), list(3L), label = country)

    ds <- expect_no_error(import_units(
      fixtures, country, "full", "full", country_filter = "DE",
      include_test_data = TRUE))
    stays <- ds$enrollments
    expect_equal(held_by(ds, "department_key"), list(2L, 3L), label = country)
    expect_equal(sum(stays$isTest), 2L, label = country)
    # The hospitals' own table says the same of their class or country as the
    # stays.
    hospitals <- ds$metadata$hospitals
    of_stay <- match(stays$hospital_key, hospitals$hospital_key)
    for (key in c("world_bank_class_key", if (country != "no") "country_key")) {
      expect_identical(is.na(stays[[key]]), stays$isTest, label = paste(country, key))
      if (key %in% names(hospitals))
        expect_identical(hospitals[[key]][of_stay], stays[[key]],
                         label = paste(country, key, "of the hospitals"))
    }
    expect_true((if (country == "no") "world_bank_class_key" else "country_key") %in%
                  names(hospitals))
  }
})

test_that("make_pseudo_calc_test_ds() has the shape a validated pseudonymized import returns", {
  # The calculation tests that build on the fixture test a dataset an import
  # can return only while this holds.
  fixture <- make_pseudo_calc_test_ds()
  opts <- fixture$metadata$dataset_options
  imported <- import_tier(opts, tier_fixtures(.tier_sound_stays()[1:4]))
  expect_setequal(names(fixture), names(imported))
  for (slot in setdiff(names(imported), c("metadata", ".cache"))) {
    expect_named(fixture[[slot]], names(imported[[slot]]), label = slot)
    expect_identical(lapply(fixture[[slot]], class), lapply(imported[[slot]], class),
                     label = slot)
  }
  for (slot in c("departments", "hospitals", "countries"))
    expect_named(fixture$metadata[[slot]], names(imported$metadata[[slot]]),
                 label = slot)
})
