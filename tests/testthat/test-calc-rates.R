# Tests for R/calc-rates.R — get_secondary_bsi_rates() and the internal rate
# and count computers, on infection forms built by make_infection_calc_test_ds()
# in helper-fixtures.R. The empty `group_cols` refusal is tested here; the other
# preconditions of the exported function and how its refusals read are in
# test-types-check.R.

no_agent <- factor(NA_character_, levels = c("no", "yes", "not_tested"))

# --- Infections with an infectious agent ------------------------------------

test_that("an infection counts as one with an infectious agent only where a finding names one", {
  # Forms 1-4 name an infectious agent: a listed one, "Not listed" (Id 0),
  # "Unidentifiable" (Id 3561), and a code the list lacks. Forms 5 and 6 hold
  # a slot without one: the source, the "recovered multiple times" item, and
  # a resistance category; and nothing at all in the findings, as a slot that
  # holds only a free-text name leaves it. Form 7 holds no slot.
  ds <- make_infection_calc_test_ds(
    forms = tibble::tibble(event_type_key = rep("bsi", 7)),
    findings = tibble::tibble(
      form         = 1:6,
      pathogen_key = c(1L, 0L, 3561L, 99999999L, NA, NA),
      source       = c("B", "B", "B", "B", "B", NA),
      multiple     = c(FALSE, FALSE, FALSE, FALSE, TRUE, NA),
      `3gcr`       = factor(c("no", "no", "no", "no", "yes", NA),
                            levels = c("no", "yes", "not_tested")),
      car = no_agent, cor = no_agent, mrsa = no_agent, vre = no_agent))

  counts <- neoipcr:::get_infection_counts(
    ds, group_cols = c("event_type_key", "with_pathogen"), use_cache = FALSE) |>
    dplyr::filter(.data$event_type_key == "bsi")

  expect_equal(counts$n[counts$with_pathogen], 4L)
  expect_equal(counts$n[!counts$with_pathogen], 3L)
})

# --- Secondary BSI ----------------------------------------------------------

test_that("a secondary-BSI slot without an infectious agent makes no secondary BSI", {
  # Each form is followed up and answered Yes, or for pneumonia No; only the
  # NEC of form 1 names an infectious agent in a secondary-BSI slot. The
  # others hold a resistance category alone there.
  ds <- make_infection_calc_test_ds(
    forms = tibble::tibble(
      event_type_key = c("nec", "nec", "hap", "ssi"),
      sec_bsi        = c("1", "1", "0", "1")),
    findings = tibble::tibble(
      form          = 1:4,
      secondary_bsi = TRUE,
      pathogen_key  = c(1L, NA, NA, NA),
      `3gcr`        = factor(c("no", "yes", "yes", "yes"),
                             levels = c("no", "yes", "not_tested"))))

  r <- get_secondary_bsi_rates(ds, use_cache = FALSE)

  expect_equal(r$n[r$event_type_key == "nec"], 1L)
  expect_equal(r$rate[r$event_type_key == "nec"], 50)
  expect_equal(r$n[r$event_type_key == "hap"], 0L)
  expect_equal(r$n[r$event_type_key == "ssi"], 0L)
})

test_that("a secondary BSI counts only on a follow-up answered Yes, whatever an exception keeps in the slots", {
  # Form 1 is answered Yes; forms 2 and 3 name an infectious agent in the
  # secondary-BSI slots although the follow-up is answered No or not done,
  # which only a validation exception lets through; form 4 is unanswered.
  ds <- make_infection_calc_test_ds(
    forms = tibble::tibble(
      event_type_key = c("nec", "nec", "nec", "nec", "hap"),
      sec_bsi        = c("1", "0", "-1", NA, "-1")),
    findings = tibble::tibble(
      form          = c(1L, 2L, 3L, 5L),
      secondary_bsi = TRUE,
      pathogen_key  = c(1L, 1L, 1L, 1L)))

  r <- get_secondary_bsi_rates(ds, use_cache = FALSE)
  nec <- r[r$event_type_key == "nec", ]

  # The infections followed up are forms 1 and 2, and only form 1 had one.
  expect_equal(nec$followup_n, 2L)
  expect_equal(nec$n, 1L)
  expect_equal(nec$rate, 50)
  expect_true(all(r$n <= r$followup_n))
  expect_equal(r$n[r$event_type_key == "hap"], 0L)
})

test_that("a secondary BSI counts only an infectious agent in a secondary-BSI slot", {
  # The pneumonia and the SSI are answered Yes but name an infectious agent
  # only in their own slots; the NECs answered Yes name "Not listed" (Id 0),
  # "Unidentifiable" (Id 3561), and a code the list lacks in their
  # secondary-BSI slots.
  ds <- make_infection_calc_test_ds(
    forms = tibble::tibble(
      event_type_key = c("hap", "ssi", "nec", "nec", "nec"),
      sec_bsi        = "1"),
    findings = tibble::tibble(
      form          = 1:5,
      secondary_bsi = c(FALSE, FALSE, TRUE, TRUE, TRUE),
      pathogen_key  = c(1L, 1L, 0L, 3561L, 99999999L)))

  r <- get_secondary_bsi_rates(ds, use_cache = FALSE)

  expect_equal(r$n[r$event_type_key == "hap"], 0L)
  expect_equal(r$n[r$event_type_key == "ssi"], 0L)
  expect_equal(r$n[r$event_type_key == "nec"], 3L)
  expect_equal(r$rate[r$event_type_key == "nec"], 100)
})

test_that("each secondary-BSI rate carries the share of the type's infections followed up, pooled and per department", {
  # Department 1: a pneumonia answered Yes with an infectious agent and one
  # not followed up; department 2: a pneumonia answered No; department 3: a
  # pneumonia not followed up and one left unanswered.
  ds <- make_infection_calc_test_ds(
    forms = tibble::tibble(
      event_type_key = "hap",
      department_key = c(1L, 1L, 2L, 3L, 3L),
      sec_bsi        = c("1", "-1", "0", "-1", NA)),
    findings = tibble::tibble(
      form = 1L, secondary_bsi = TRUE, pathogen_key = 1L))

  pooled <- get_secondary_bsi_rates(ds, use_cache = FALSE)
  hap <- pooled[pooled$event_type_key == "hap", ]
  expect_equal(hap$total_n, 5L)
  expect_equal(hap$followup_n, 2L)
  expect_equal(hap$followup_rate, 40)
  expect_equal(hap$n, 1L)
  expect_equal(hap$rate, 50)
  # A type without infections has nothing to follow up.
  nec <- pooled[pooled$event_type_key == "nec", ]
  expect_equal(nec$total_n, 0L)
  expect_identical(nec$followup_rate, NA_real_)

  by_dept <- get_secondary_bsi_rates(
    ds, group_cols = "enrollment_department_key", use_cache = FALSE) |>
    dplyr::filter(.data$event_type_key == "hap") |>
    dplyr::arrange(.data$enrollment_department_key)
  expect_equal(by_dept$enrollment_department_key, c(1, 2, 3))
  expect_equal(by_dept$total_n, c(2L, 1L, 2L))
  expect_equal(by_dept$followup_n, c(1L, 1L, 0L))
  expect_equal(by_dept$followup_rate, c(50, 100, 0))
  expect_equal(by_dept$n, c(1L, 0L, 0L))
  expect_identical(by_dept$rate, c(100, 0, NA_real_))
})

test_that("get_secondary_bsi_rates refuses an empty group_cols and names NULL as the pooled call", {
  ds <- make_infection_calc_test_ds(
    forms = tibble::tibble(event_type_key = "hap", sec_bsi = "1"),
    findings = tibble::tibble(form = 1L, secondary_bsi = TRUE, pathogen_key = 1L))

  expect_error(
    get_secondary_bsi_rates(ds, group_cols = character(0), use_cache = FALSE),
    "NULL", class = "neoipcr_invalid_group_cols")
})

test_that("grouped secondary-BSI counts list only the group-and-type combinations the dataset fills", {
  # Three departments, two with pneumonias: the grouped frame holds no row for
  # the department without an infection of the type and no row for a type the
  # dataset holds none of; the empty combinations are padded in only pooled.
  ds <- make_infection_calc_test_ds(
    forms = tibble::tibble(
      event_type_key = c("hap", "hap"),
      department_key = c(1L, 3L),
      sec_bsi        = c("1", "0")),
    findings = tibble::tibble(form = 1L, secondary_bsi = TRUE, pathogen_key = 1L),
    n_departments = 3L)

  by_dept <- get_secondary_bsi_rates(
    ds, group_cols = "enrollment_department_key", use_cache = FALSE)

  expect_identical(unique(as.character(by_dept$event_type_key)), "hap")
  expect_equal(nrow(by_dept), 2L)
  expect_equal(as.integer(unique(by_dept$enrollment_department_key)), c(1L, 3L))
})

test_that("the secondary-BSI counts recompute on a `filter_dataset()` narrowing and on a hand-narrowed copy read without the cache", {
  # The cache lives on the dataset's `.cache` environment, which a copy hand-
  # narrowed by subsetting shares. `filter_dataset()` gives its result a fresh
  # environment, and a hand-narrowed copy recomputes with `use_cache = FALSE`;
  # both are asserted against the counts the full dataset left in the cache.
  ds <- make_infection_calc_test_ds(
    forms = tibble::tibble(
      event_type_key = c("hap", "hap"),
      department_key = c(1L, 2L),
      sec_bsi        = c("1", "1")),
    findings = tibble::tibble(
      form = 1:2, secondary_bsi = TRUE, pathogen_key = c(1L, 1L)))
  full <- get_secondary_bsi_rates(ds)
  expect_equal(full$total_n[full$event_type_key == "hap"], 2L)

  ds$patients$birth_weight <- c(1500L, 900L)
  narrowed <- neoipcr:::filter_dataset(
    ds, dhis2_dataset_options(birth_weight_from = 1000L))
  from_narrowing <- get_secondary_bsi_rates(narrowed)
  expect_equal(
    from_narrowing$total_n[from_narrowing$event_type_key == "hap"], 1L)

  hand <- ds
  hand$events <- hand$events[
    hand$events$enrollment_department_key == 1L, ]
  uncached <- get_secondary_bsi_rates(hand, use_cache = FALSE)
  expect_equal(uncached$total_n[uncached$event_type_key == "hap"], 1L)
})

test_that("get_secondary_bsi_rates caches the counts it computes even under use_cache = FALSE", {
  # Unlike calculate_department_data() and calculate_reference_data(), which
  # drop to a cache private to the call under use_cache = FALSE, this rate
  # computer stores the counts on the dataset's .cache whichever way the read
  # went, which is what the use_cache help promises.
  ds <- make_infection_calc_test_ds(
    forms = tibble::tibble(event_type_key = "hap", sec_bsi = "1"),
    findings = tibble::tibble(
      form = 1L, secondary_bsi = TRUE, pathogen_key = 1L))
  expect_length(ls(ds$.cache), 0L)

  get_secondary_bsi_rates(ds, use_cache = FALSE)

  expect_gt(length(ls(ds$.cache)), 0L)
})

test_that("get_secondary_bsi_rates is exported", {
  namespace <- readLines(system.file("NAMESPACE", package = "neoipcr"))
  expect_true("export(get_secondary_bsi_rates)" %in% namespace)
})

test_that("an infection recorded outside its stay counts for the stay's department", {
  # Both sepsis episodes belong to the stay of department 1; the recording
  # desk moved them to department 2's unit, as an event recorded away from
  # its enrolment's unit is on a live DHIS2.
  ds <- make_infection_calc_test_ds(
    forms = tibble::tibble(
      event_type_key = c("bsi", "bsi"),
      department_key = c(1L, 1L)),
    findings = tibble::tibble(form = 1:2, pathogen_key = c(934L, 1807L)))
  # The surveillance-end row's AWaRe days come from the substance-days table
  # joined through its data, so the fixture gives the end event a substance.
  end_key <- ds$events$event_key[ds$events$event_type_key == "end"]
  ds$substanceDays <- make_test_substance_days(end_key)
  inf <- ds$events$event_key[
    ds$events$event_type_key %in% c("bsi", "nec", "hap", "ssi")]
  ds$events$event_department_key[ds$events$event_key %in% inf] <- 2L
  expect_equal(unique(ds$events$event_department_key[
    ds$events$event_key %in% inf]), 2L)

  counts <- neoipcr:::get_infection_counts(
    ds, group_cols = "enrollment_department_key", use_cache = FALSE)
  expect_equal(counts$enrollment_department_key, 1L)
  expect_equal(counts$n, 2L)

  density <- neoipcr:::get_incidence_density_rates(
    ds, group_cols = "enrollment_department_key", use_cache = FALSE)
  expect_equal(unique(density$enrollment_department_key), 1L)
  expect_equal(density$n[density$inf == "bsi"], 2L)

  # The stay's days follow the stay, not the recording desk.
  risk_time <- neoipcr:::get_risk_time(
    ds, group_cols = "enrollment_department_key", use_cache = FALSE)
  expect_equal(risk_time$enrollment_department_key, 1L)
})

test_that("the incidence densities count the sepsis kinds by the culture and the NEC kinds by the surgical finding", {
  r <- neoipcr:::get_incidence_density_rates(
    make_infection_kinds_test_ds(),
    group_cols = "enrollment_department_key", use_cache = FALSE)
  kind_n <- function(department, inf)
    r$n[r$enrollment_department_key == department & r$inf == inf]

  # Of the nine sepsis seven name a recognized pathogen — E. coli, S. aureus
  # beside a commensal, none named at all twice, a code the list lacks, a
  # commensal beside a code the list lacks, and "Not listed" beside
  # "Unidentifiable", which the list carries unflagged — one names only a
  # common commensal, and one carries no positive culture: the form with the
  # culture item checked, which is also how a culture without any blood
  # culture reads. The kinds add up to the parent.
  expect_equal(kind_n(1L, "bsi"), 9L)
  expect_equal(kind_n(1L, "bsi_recognized"), 7L)
  expect_equal(kind_n(1L, "bsi_commensal"), 1L)
  expect_equal(kind_n(1L, "bsi_clinical"), 1L)
  expect_equal(kind_n(1L, "bsi_recognized") + kind_n(1L, "bsi_commensal") +
                 kind_n(1L, "bsi_clinical"), kind_n(1L, "bsi"))
  # Bowel necrosis, intestinal pneumatosis at surgery, and a
  # pneumoperitoneum are surgical; pneumatosis on imaging alone and the
  # form without findings are medical.
  expect_equal(kind_n(1L, "nec"), 5L)
  expect_equal(kind_n(1L, "nec_surgical"), 3L)
  expect_equal(kind_n(1L, "nec_medical"), 2L)
  expect_equal(kind_n(1L, "nec_surgical") + kind_n(1L, "nec_medical"),
               kind_n(1L, "nec"))
  # The parent types and the composite stand as before.
  expect_equal(kind_n(1L, "hap"), 1L)
  expect_equal(kind_n(1L, "si"), kind_n(1L, "bsi") + kind_n(1L, "hap"))
  # The four positive cultures the list cannot classify — the two naming no
  # agent, the one naming a code it lacks, and the one naming a commensal
  # beside a code it lacks — count on the bsi row; "Not listed" and
  # "Unidentifiable" the list carries and classifies.
  expect_equal(r$unclassified[r$enrollment_department_key == 1L &
                                r$inf == "bsi"], 4L)
  expect_equal(sum(r$unclassified), 4L)
  # Every kind holds a row for every department, at 0 where the department
  # holds none of the kind.
  expect_equal(nrow(r), 4L * 9L)
  expect_equal(kind_n(3L, "bsi_commensal"), 0L)
})

test_that("a dataset whose forms lack the culture item reads every sepsis as culture-positive", {
  # A hand-built frame or a dataset stored before the item existed can lack
  # the "No positive blood culture" column outright; the current readers
  # materialize an older capture form's absent item all-`NA`, which the
  # coalesce reads the same way. Without the column the kinds rest on the
  # named agents alone: no sepsis is clinical, and beyond the classification
  # stand the three naming no agent, the one naming only a code the list
  # lacks, and the one naming a commensal beside such a code — five.
  ds <- make_infection_kinds_test_ds()
  ds$sepsisData[["no_pos_culture"]] <- NULL
  r <- neoipcr:::get_incidence_density_rates(
    ds, group_cols = "enrollment_department_key", use_cache = FALSE)
  kind_n <- function(department, inf)
    r$n[r$enrollment_department_key == department & r$inf == inf]
  expect_equal(kind_n(1L, "bsi_clinical"), 0L)
  expect_equal(kind_n(1L, "bsi_recognized"), 8L)
  expect_equal(kind_n(1L, "bsi_commensal"), 1L)
  expect_equal(kind_n(1L, "bsi_recognized") + kind_n(1L, "bsi_commensal"),
               kind_n(1L, "bsi"))
  expect_equal(r$unclassified[r$enrollment_department_key == 1L &
                                r$inf == "bsi"], 5L)
})

test_that("the severe infection patients hold each sepsis and pneumonia once and the NEC patient none", {
  # The report counts the patients with a sepsis or a pneumonia; a patient
  # who only holds NEC counts none. Patient 1 holds a sepsis and an NEC,
  # patient 2 a pneumonia, patient 3 two sepses, patient 4 only NEC.
  x <- list(events = tibble::tibble(
    patient_key = c(1L, 1L, 2L, 3L, 3L, 4L),
    event_type_key = c("bsi", "nec", "hap", "bsi", "bsi", "nec")))
  expect_equal(
    neoipcr:::.get_severe_infection_patient_count(x, use_cache = FALSE), 3L)
})

test_that("a department with stays but no infection counts at zero by the stay's department", {
  # Both sepsis episodes are department 2's. Department 1 holds a stay,
  # its admission and surveillance-end forms, and no infection — the
  # department a benchmark's pooled mean must still hold, at zero
  # infections.
  ds <- make_infection_calc_test_ds(
    forms = tibble::tibble(
      event_type_key = c("bsi", "bsi"),
      department_key = c(2L, 2L)),
    findings = tibble::tibble(form = 1:2, pathogen_key = c(934L, 1807L)))

  counts <- neoipcr:::get_infection_counts(
    ds, group_cols = "enrollment_department_key", use_cache = FALSE)
  expect_equal(counts$enrollment_department_key, c(1L, 2L))
  expect_equal(counts$n, c(0L, 2L))

  # The plain key counts the same stays, under the name the caller gave.
  plain <- neoipcr:::get_infection_counts(
    ds, group_cols = "department_key", use_cache = FALSE)
  expect_equal(plain$department_key, c(1L, 2L))
  expect_equal(plain$n, c(0L, 2L))
})

test_that("a dataset without infections counts zero for every stay's department", {
  # Both stays hold their admission and surveillance-end forms, and the
  # dataset records no infection at all: the frame must still hold both
  # departments at zero, and every department-and-type pair at zero, so a
  # benchmark's means and quartiles do not lose the departments over a
  # dataset no infection entered.
  ds <- make_infection_calc_test_ds(
    forms = tibble::tibble(event_type_key = "bsi", department_key = c(1L, 2L)))
  inf <- ds$events$event_key[
    ds$events$event_type_key %in% c("bsi", "nec", "hap", "ssi")]
  ds$events <- ds$events[!ds$events$event_key %in% inf, ]

  counts <- neoipcr:::get_infection_counts(
    ds, group_cols = "enrollment_department_key", use_cache = FALSE)
  expect_equal(counts$enrollment_department_key, c(1L, 2L))
  expect_equal(counts$n, c(0L, 0L))

  by_type <- neoipcr:::get_infection_counts(
    ds, group_cols = c("enrollment_department_key", "event_type_key"),
    use_cache = FALSE)
  expect_equal(nrow(by_type), 8L)
  expect_equal(unique(by_type$enrollment_department_key), c(1L, 2L))
  expect_equal(as.character(unique(by_type$event_type_key)),
               c("bsi", "nec", "hap", "ssi"))
  expect_equal(unique(by_type$n), 0L)

  # The recording side frames on the events it has: the admission and
  # surveillance-end forms' units, each at zero infections.
  recording <- neoipcr:::get_infection_counts(
    ds, group_cols = "event_department_key", use_cache = FALSE)
  expect_equal(recording$event_department_key, c(1L, 2L))
  expect_equal(recording$n, c(0L, 0L))
})

test_that("a device-associated rate over 0 device-days stands empty", {
  # The stay's sepsis counts as CVC-associated while no stay recorded a
  # CVC day: that row's rate over no device exposure stands empty, where
  # the other devices' rates read their 0 infections over the days their
  # stays hold.
  ds <- make_risk_time_test_ds(patient_days = c(10L, 15L))
  ds$surveillanceEndData$cvc_days <- 0L
  rates <- neoipcr:::get_dev_ass_incidence_density_rates(
    ds, use_cache = FALSE)
  cvc <- rates[rates$dev == "cvc", ]
  expect_equal(cvc$n, 1L)
  expect_equal(cvc$days, 0L)
  expect_identical(cvc$rate, NA_real_)
  expect_equal(rates$rate[rates$dev == "pvc"], 0)
})

test_that("grouping by the recording side counts and frames on what was recorded", {
  # Both sepsis episodes belong to stays of department 2, which also
  # holds their admissions; department 1 holds one stay, its admission
  # and surveillance-end forms, and no infection of its own.
  ds <- make_infection_calc_test_ds(
    forms = tibble::tibble(
      event_type_key = c("bsi", "bsi"),
      department_key = c(2L, 2L)),
    findings = tibble::tibble(form = 1:2, pathogen_key = c(934L, 1807L)))

  # Department 1 records its stay's forms but no infection: zero.
  before <- neoipcr:::get_infection_counts(
    ds, group_cols = "event_department_key", use_cache = FALSE)
  expect_equal(before$event_department_key, c(1L, 2L))
  expect_equal(before$n, c(0L, 2L))

  # The recording desk moves one episode to department 1's unit: it now
  # counts there, and no longer at the stay's department on this side.
  inf <- ds$events$event_key[ds$events$event_type_key == "bsi"]
  ds$events$event_department_key[ds$events$event_key == inf[1]] <- 1L
  after <- neoipcr:::get_infection_counts(
    ds, group_cols = "event_department_key", use_cache = FALSE)
  expect_equal(after$event_department_key, c(1L, 2L))
  expect_equal(after$n, c(1L, 1L))

  # The stay side never saw the drift.
  stay <- neoipcr:::get_infection_counts(
    ds, group_cols = "enrollment_department_key", use_cache = FALSE)
  expect_equal(stay$n, c(0L, 2L))
})

# --- Classified findings ----------------------------------------------------

test_that("the classified findings keep every finding that names an infectious agent, an unknown code included", {
  # Slots 1-6 name Staphylococcus aureus (934), a synonym of the herpes simplex
  # virus 1 (2617, whose concept is 3505), "Not listed" (0), "Unidentifiable"
  # (3561), and a code the list lacks; slot 6 holds a resistance category
  # alone.
  findings <- make_test_iaf(
    c(1L, 1L, 2L, 3L, 4L, 5L),
    pathogen_key = c(934L, 2617L, 0L, 3561L, 99999999L, NA))

  r <- neoipcr:::classify_infectious_agent_findings(findings)

  expect_equal(r$pathogen_key, c(934L, 2617L, 0L, 3561L, 99999999L))
  expect_equal(r$concept_key, c(934L, 3505L, 0L, 3561L, 99999999L))
  expect_equal(r$in_tree, c(TRUE, TRUE, FALSE, FALSE, FALSE))
  # The list applies every resistance category to "Not listed" and none to
  # "Unidentifiable"; a code it lacks is an infectious agent to which no
  # category applies and no common commensal.
  expect_equal(r$applies_mrsa, c(TRUE, FALSE, TRUE, FALSE, FALSE))
  expect_equal(r$applies_3gcr, c(FALSE, FALSE, TRUE, FALSE, FALSE))
  expect_equal(r$common_commensal, c(FALSE, FALSE, FALSE, FALSE, FALSE))
  expect_equal(r$gram_reaction, c("positive", NA, NA, NA, NA))
  # The findings' own columns stay.
  expect_equal(r$agent_finding_key, 1:5)
  expect_true(all(c("secondary_bsi", "3gcr", "mrsa") %in% names(r)))
})

# --- The rows of an infectious agent ----------------------------------------

test_that("the node an infectious agent is recorded at has its residual row only where a node beneath it is among the rows given", {
  # The genus Enterococcus (503) is recorded at its own node, beneath which
  # the bundled full ontology holds its species.
  agents <- neoipcr:::classify_infectious_agent_findings(
    make_test_iaf(1L, pathogen_key = 503L))
  closure <- neoipcr:::internal_infectious_agent_closure
  path <- closure$node_id[closure$version == "ontology" &
                            closure$input_id == 503L]
  residual <- "LPSN|genus/enterococcus~n.o.s."

  every_row <- neoipcr:::.infectious_agent_memberships(agents, "ontology")
  expect_setequal(every_row$node_id, c(path, residual))

  # Among the nodes of the genus's own path, none lies beneath it.
  own_path <- neoipcr:::.infectious_agent_memberships(agents, "ontology",
                                                      nodes = path)
  expect_setequal(own_path$node_id, path)
  expect_false(any(endsWith(own_path$node_id, "~n.o.s.")))
})

# --- Detections -------------------------------------------------------------

test_that("a detection is an infectious agent once per infection, tested where a slot of it has a result and resistant where one records resistance", {
  # Form 1, a pneumonia tested positive and answered Yes, names Klebsiella
  # pneumoniae (390) in its own slot, third-generation cephalosporin resistance
  # (3GCR) "Not tested" and carbapenem resistance not resistant, and in a
  # secondary-BSI slot, 3GCR resistant and carbapenem resistance blank. Form 2,
  # a sepsis, names two synonyms of the herpes simplex virus 1 (2617 and 2616,
  # whose concept is 3505); form 3, recorded culture-negative, Escherichia coli
  # (1807) where the form does not ask for it; form 4 a code the list lacks,
  # 3GCR resistant.
  ds <- make_infection_calc_test_ds(
    forms = tibble::tibble(
      event_type_key              = c("hap", "bsi", "bsi", "bsi"),
      department_key              = c(1L, 2L, 2L, 2L),
      sec_bsi                     = c("1", NA, NA, NA),
      microbiological_test_result = c("1", NA, NA, NA),
      no_pos_culture              = c(NA, FALSE, TRUE, FALSE)),
    findings = tibble::tibble(
      form          = c(1L, 1L, 2L, 2L, 3L, 4L),
      secondary_bsi = c(FALSE, TRUE, FALSE, FALSE, FALSE, FALSE),
      pathogen_key  = c(390L, 390L, 2617L, 2616L, 1807L, 99999999L),
      `3gcr`        = c("not_tested", "yes", NA, NA, "yes", "yes"),
      car           = c("no", NA, NA, NA, "yes", NA),
      cor           = NA_character_,
      mrsa          = NA_character_,
      vre           = NA_character_))

  r <- neoipcr:::get_infectious_agent_detections(ds, use_cache = FALSE) |>
    dplyr::arrange(.data$event_key)

  infections <- ds$events$event_key[ds$events$event_type_key != "adm" &
                                      ds$events$event_type_key != "end"]
  expect_equal(r$event_key, infections[c(1L, 2L, 4L)])
  expect_equal(r$department_key, c(1L, 2L, 2L))
  expect_equal(r$concept_key, c(390L, 3505L, 99999999L))
  expect_equal(r$in_tree, c(TRUE, TRUE, FALSE))
  expect_equal(r$applies_3gcr, c(TRUE, FALSE, FALSE))
  expect_equal(r$tested_3gcr, c(TRUE, FALSE, TRUE))
  expect_equal(r$resistant_3gcr, c(TRUE, FALSE, TRUE))
  expect_equal(r$tested_car, c(TRUE, FALSE, FALSE))
  expect_equal(r$resistant_car, c(FALSE, FALSE, FALSE))
  expect_equal(r$tested_cor, c(FALSE, FALSE, FALSE))
  expect_equal(r$gram_reaction, c("negative", NA, NA))
})

test_that("resistance counts group by the stay's department, not the recording desk's", {
  # Department 1's stay holds the sepsis; the recording desk moved its
  # form to department 2's unit. The resistance counts, and the testing's
  # completeness counts beside them, answer under the stay — the side the
  # same tables' patient-day denominators stand on — and the recording
  # desk holds no row.
  ds <- make_infection_calc_test_ds(
    forms = tibble::tibble(event_type_key = "bsi", department_key = 1L),
    findings = tibble::tibble(form = 1L, pathogen_key = 1807L,
                              `3gcr` = "yes"))
  inf <- ds$events$event_key[
    ds$events$event_type_key %in% c("bsi", "nec", "hap", "ssi")]
  ds$events$event_department_key[ds$events$event_key %in% inf] <- 2L

  detections <- neoipcr:::get_infectious_agent_detections(
    ds, use_cache = FALSE)
  expect_equal(unique(detections$department_key), 1L)

  rows <- neoipcr:::get_infectious_agent_resistance_rates(
    ds, use_cache = FALSE)$rows
  expect_equal(unique(rows$department_key), 1L)
  expect_equal(sum(rows$resistant[rows$abr == "3gcr" &
                                 rows$node_id == "bacteria"]), 1L)

  tests <- neoipcr:::get_resistance_test_counts(ds, use_cache = FALSE)
  expect_equal(unique(tests$department_key), 1L)
  expect_equal(tests$total[tests$abr == "3gcr" & tests$cond == "routine"], 1L)
})

# --- Departments' quartiles -------------------------------------------------

test_that("a department enters a row's quartiles with a positive denominator at the minimum, at 0 without the row's events", {
  # Departments 1-5 have 5 infections each, with 0 to 4 of the row's; 6 has 4,
  # below the minimum of a count denominator; 7 has none.
  departments <- tibble::tibble(
    row = "a",
    events = c(0L, 1L, 2L, 3L, 4L, 4L, 0L),
    denominator = c(5L, 5L, 5L, 5L, 5L, 4L, 0L))
  pooled <- tibble::tibble(row = "a", pooled = 14 / 29 * 100)

  r <- neoipcr:::.department_quartiles(
    departments, pooled, by = "row", scale = 100, type = "binomial",
    denominator = "count")

  expect_equal(r$quartile_departments, 5L)
  expect_equal(c(r$q1, r$q2, r$q3), c(20, 40, 60))
  expect_equal(
    r[c("q1_ci_lower", "q1_ci_upper", "q2_ci_lower", "q2_ci_upper",
        "q3_ci_lower", "q3_ci_upper")],
    bootstrap_quantile_ci(c(0L, 1L, 2L, 3L, 4L), rep(5L, 5L),
                          type = "binomial", multiplier = 100))
})

test_that("a day denominator enters the quartiles from 50 days", {
  departments <- tibble::tibble(
    row = "a",
    events = c(1L, 2L, 3L, 4L, 5L, 9L),
    denominator = c(50L, 60L, 70L, 80L, 100L, 49L))
  pooled <- tibble::tibble(row = "a", pooled = 24 / 409 * 1000)

  r <- neoipcr:::.department_quartiles(
    departments, pooled, by = "row", scale = 1000, type = "poisson",
    denominator = "days")

  expect_equal(r$quartile_departments, 5L)
  rates <- c(1 / 50, 2 / 60, 3 / 70, 4 / 80, 5 / 100) * 1000
  expect_equal(c(r$q1, r$q2, r$q3),
               stats::quantile(rates, c(0.25, 0.5, 0.75), names = FALSE))
  expect_equal(
    r$q2_ci_lower,
    bootstrap_quantile_ci(1:5, c(50L, 60L, 70L, 80L, 100L), type = "poisson",
                          multiplier = 1000)$q2_ci_lower)
})

test_that("a row shows its quartiles only where 5 departments enter and their median denominator exceeds the one in which the pooled rate gives 1 event", {
  # Rows a-c have 5 entering departments with a median of 5 infections; row d
  # has 4. Row a's pooled rate gives 1 event in 2.5 infections, row b's in
  # exactly 5, and row c's in none.
  departments <- dplyr::bind_rows(
    tibble::tibble(row = "a", events = c(1L, 2L, 3L, 2L, 2L),
                   denominator = 5L),
    tibble::tibble(row = "b", events = c(1L, 1L, 1L, 1L, 1L),
                   denominator = 5L),
    tibble::tibble(row = "c", events = 0L, denominator = rep(5L, 5L)),
    tibble::tibble(row = "d", events = c(1L, 2L, 3L, 4L),
                   denominator = 5L))
  pooled <- tibble::tibble(row = c("a", "b", "c", "d"),
                           pooled = c(40, 20, 0, 50))

  r <- neoipcr:::.department_quartiles(
    departments, pooled, by = "row", scale = 100, type = "binomial",
    denominator = "count")

  expect_equal(r$row, c("a", "b", "c", "d"))
  expect_equal(r$quartile_departments, c(5L, 5L, 5L, 4L))
  expect_equal(r$q2, c(40, NA, NA, NA))
  expect_equal(is.na(r$q2_ci_lower), c(FALSE, TRUE, TRUE, TRUE))
  # A row no department enters has none.
  r <- neoipcr:::.department_quartiles(
    departments[0, ], pooled[1, ], by = "row", scale = 100,
    type = "binomial", denominator = "count")
  expect_equal(r$quartile_departments, 0L)
  expect_true(is.na(r$q1))
})

test_that("the display test takes the median of the entering departments' denominators, not their smallest or their mean", {
  # Row a's pooled rate of 10% gives 1 event in 10 infections: the median of
  # 12 exceeds it, the smallest denominator, 5, does not. Row b's of 12.5%
  # gives 1 in 8: the median of 6 does not exceed it, the mean, 15.2, does.
  departments <- dplyr::bind_rows(
    tibble::tibble(row = "a", events = c(0L, 1L, 1L, 4L, 4L),
                   denominator = c(5L, 5L, 12L, 40L, 40L)),
    tibble::tibble(row = "b", events = c(1L, 1L, 1L, 4L, 3L),
                   denominator = c(5L, 5L, 6L, 30L, 30L)))
  pooled <- tibble::tibble(row = c("a", "b"), pooled = c(10, 12.5))

  r <- neoipcr:::.department_quartiles(
    departments, pooled, by = "row", scale = 100, type = "binomial",
    denominator = "count")

  expect_equal(r$quartile_departments, c(5L, 5L))
  expect_equal(
    c(r$q1[1], r$q2[1], r$q3[1]),
    stats::quantile(c(0, 20, 1 / 12 * 100, 10, 10), c(0.25, 0.5, 0.75),
                    names = FALSE))
  expect_false(is.na(r$q2_ci_lower[1]))
  expect_true(all(is.na(c(r$q1[2], r$q2[2], r$q3[2], r$q1_ci_lower[2],
                          r$q3_ci_upper[2]))))
})

test_that("type none gives a shown row its point quartiles and NA intervals", {
  departments <- tibble::tibble(
    row = "a",
    events = c(0L, 1L, 2L, 3L, 4L, 4L, 0L),
    denominator = c(5L, 5L, 5L, 5L, 5L, 4L, 0L))
  pooled <- tibble::tibble(row = "a", pooled = 14 / 29 * 100)

  r <- neoipcr:::.department_quartiles(
    departments, pooled, by = "row", scale = 100, type = "none",
    denominator = "count")

  expect_equal(r$quartile_departments, 5L)
  expect_equal(c(r$q1, r$q2, r$q3), c(20, 40, 60))
  expect_true(all(is.na(r[c("q1_ci_lower", "q1_ci_upper", "q2_ci_lower",
                            "q2_ci_upper", "q3_ci_lower", "q3_ci_upper")])))
})

# --- SSI rows of the stored attribution --------------------------------------

test_that("the infection counts hold the stored attribution's carried SSI", {
  # The SSI's own event is not in the dataset; its slot row stands on the
  # procedure it was attributed to, and counts as an infection in that
  # stay's department.
  ds <- attrib_ds(procedures = list(attrib_procedure(day = 10L)))
  ds$ssiAttribution <- attrib_slot_row(event_key = 2L, day = 15L,
                                       attributed_key = 1L)

  by_type <- neoipcr:::get_infection_counts(
    ds, group_cols = "event_type_key", use_cache = FALSE)
  expect_equal(by_type$n[by_type$event_type_key == "ssi"], 1L)
  by_dept <- neoipcr:::get_infection_counts(
    ds, group_cols = c("event_type_key", "enrollment_department_key"),
    use_cache = FALSE)
  expect_equal(by_dept$n[by_dept$event_type_key == "ssi"], 1L)
  expect_equal(by_dept$enrollment_department_key[
    by_dept$event_type_key == "ssi"], 1L)
})

test_that("the cumulative incidence counts a stored carried SSI on its attributed admission", {
  # The SSI's own event left with its readmission stay, so it is not in the
  # dataset's events; its slot row stands on the procedure it was attributed
  # to. Every other SSI figure counts that carried SSI (§13.1.5), so the
  # cumulative incidence must too: the attributed admission is infected.
  ds <- attrib_ds(procedures = list(attrib_procedure(day = 10L)))
  ds$ssiAttribution <- attrib_slot_row(event_key = 2L, day = 15L,
                                       attributed_key = 1L)
  windows <- tibble::tibble(
    department_key = 1L, window = "January",
    start = as.Date("2024-01-01"), end = as.Date("2024-01-31"))
  result <- neoipcr:::get_cumulative_incidence(ds, windows, event_types = "ssi")
  expect_equal(result$n_infected_enrollments, 1L)
  expect_equal(result$n_infected_patients, 1L)
})

test_that("the cumulative incidence leaves a carried SSI out of a window ending before its attributed procedure", {
  # The attributed procedure's event is on 2024-01-11; a window ending 01-05 is
  # before it, so it holds no infection from the carried SSI, which counts where
  # its attributed procedure stands. The next test pins that the carried row is
  # dated by that procedure and not by its own onset.
  ds <- attrib_ds(procedures = list(attrib_procedure(day = 10L)))
  ds$ssiAttribution <- attrib_slot_row(event_key = 2L, day = 15L,
                                       attributed_key = 1L)
  windows <- tibble::tibble(
    department_key = 1L, window = "Early January",
    start = as.Date("2024-01-01"), end = as.Date("2024-01-05"))
  result <- neoipcr:::get_cumulative_incidence(ds, windows, event_types = "ssi")
  expect_equal(result$n_infected_enrollments, 0L)
})

test_that("the cumulative incidence dates a carried SSI at its attributed procedure, not its own onset", {
  # The attributed procedure's event is on 2024-01-11 (day 10) and the SSI's own
  # onset on 2024-01-16 (day 15). A window ending 01-12 holds the operation but
  # not the onset, so the carried SSI counts there only because
  # `.ssi_carry_events()` dates it at its attributed procedure; dated at its own
  # onset it would fall outside the window and the count would be 0.
  ds <- attrib_ds(procedures = list(attrib_procedure(day = 10L)))
  ds$ssiAttribution <- attrib_slot_row(event_key = 2L, day = 15L,
                                       attributed_key = 1L)
  windows <- tibble::tibble(
    department_key = 1L, window = "To 12 January",
    start = as.Date("2024-01-01"), end = as.Date("2024-01-12"))
  result <- neoipcr:::get_cumulative_incidence(ds, windows, event_types = "ssi")
  expect_equal(result$n_infected_enrollments, 1L)
})

test_that("the secondary-BSI answers and the infectious-agent reading follow the stored attribution", {
  # The carried SSI answers the follow-up Yes and its form recorded a
  # positive culture and an agent in its own slot. The secondary-BSI slot's
  # own agent is not in the dataset — the SSI's findings left with its stay —
  # so no secondary BSI counts, while the answer itself and the culture
  # result do.
  ds <- attrib_ds(procedures = list(attrib_procedure(day = 10L)))
  ds$ssiAttribution <- attrib_slot_row(
    event_key = 2L, day = 15L, attributed_key = 1L,
    sec_bsi = "1", organisms_superf = "1",
    named_agent = TRUE, named_own_agent = TRUE)

  answers <- neoipcr:::.secondary_bsi_answers(ds)
  expect_equal(answers$sec_bsi[answers$event_key == 2L], "1")

  sec <- neoipcr:::get_secondary_bsi_rates(ds, use_cache = FALSE)
  expect_equal(sec$total_n[sec$event_type_key == "ssi"], 1L)
  expect_equal(sec$followup_n[sec$event_type_key == "ssi"], 1L)
  expect_equal(sec$n[sec$event_type_key == "ssi"], 0L)

  recording <- neoipcr:::.infectious_agent_recording(ds)
  expect_true(recording$primary_counts[recording$event_key == 2L])
  expect_true(recording$secondary_counts[recording$event_key == 2L])
  expect_true(recording$tested[recording$event_key == 2L])
  expect_true(recording$positive[recording$event_key == 2L])
})

test_that("a flagged stored attribution row counts in no SSI figure", {
  ds <- attrib_ds(procedures = list(attrib_procedure(day = 10L)))
  ds$ssiAttribution <- dplyr::bind_rows(
    attrib_slot_row(
      event_key = 2L, day = 15L, attributed_key = 1L,
      sec_bsi = "1", organisms_superf = "1", flagged = 61L),
    # The plain row beside the flagged one: every figure below holds it and
    # only it, so the flagged row's absence discriminates.
    attrib_slot_row(
      event_key = 4L, day = 30L, attributed_key = 1L,
      sec_bsi = "1", organisms_superf = "1"))

  by_type <- neoipcr:::get_infection_counts(
    ds, group_cols = "event_type_key", use_cache = FALSE)
  expect_equal(by_type$n[by_type$event_type_key == "ssi"], 1L)
  answers <- neoipcr:::.secondary_bsi_answers(ds)
  expect_equal(answers$event_key, 4L)
  recording <- neoipcr:::.infectious_agent_recording(ds)
  expect_equal(recording$event_key, 4L)
})

test_that("a carried SSI naming an infectious agent counts in that agent's detection rows", {
  # The SSI of a readmission outside the period names Escherichia coli (1807)
  # in its own slot. Neither the form nor its findings are in the dataset:
  # only the slot's row holds the code, so the agent's rows must read it
  # from there and hold the detection exactly as an in-period finding's would.
  ds <- attrib_ds(procedures = list(attrib_procedure(day = 10L)))
  ds$ssiAttribution <- attrib_slot_row(
    event_key = 2L, day = 15L, attributed_key = 1L,
    organisms_superf = "1",
    named_agent = TRUE, named_own_agent = TRUE,
    named_agent_keys = 1807L, named_agent_secondary = FALSE)

  closure <- neoipcr:::internal_infectious_agent_closure
  path <- closure$node_id[closure$version == "ontology" &
                          closure$input_id == 1807L]
  r <- neoipcr:::get_infectious_agent_detection_rates(
    ds, rows = "ontology", use_cache = FALSE)
  own <- r$rows[r$rows$node_id %in% path, ]
  expect_equal(nrow(own), length(path))
  expect_setequal(own$node_id, path)
  expect_equal(own$n, rep(1L, length(path)))
  expect_equal(own$event_type_key, rep("ssi", length(path)))
  expect_equal(own$department_key, rep(1L, length(path)))
  expect_equal(r$total$n, 1L)
  expect_equal(r$total$total, 1L)
})

test_that("a carried SSI's slots are detections of the concepts their stored codes name, untested where no result was stored", {
  # The slot's row holds two codes: Klebsiella pneumoniae (390) from the
  # form's own slot and Escherichia coli (1807) from its secondary-BSI slot.
  # The findings' susceptibility results left with the stay and the slot
  # stores none, so both detections read as untested in every category —
  # as an in-period finding without results would.
  ds <- attrib_ds(procedures = list(attrib_procedure(day = 10L)))
  ds$ssiAttribution <- attrib_slot_row(
    event_key = 2L, day = 15L, attributed_key = 1L,
    sec_bsi = "1", organisms_superf = "1",
    named_agent = TRUE, named_own_agent = TRUE, named_sec_agent = TRUE,
    named_agent_keys = c(390L, 1807L),
    named_agent_secondary = c(FALSE, TRUE))

  d <- neoipcr:::get_infectious_agent_detections(ds, use_cache = FALSE) |>
    dplyr::arrange(.data$concept_key)
  expect_equal(d$event_key, c(2L, 2L))
  expect_equal(d$department_key, c(1L, 1L))
  expect_equal(d$concept_key, c(390L, 1807L))
  expect_equal(d$in_tree, c(TRUE, TRUE))
  cats <- neoipcr:::infectious_agent_resistance_categories
  expect_false(any(unlist(d[paste0("tested_", cats)])))
  expect_false(any(unlist(d[paste0("resistant_", cats)])))
})

test_that("a carried SSI naming no infectious agent adds no row to the infectious-agent tables", {
  ds <- attrib_ds(procedures = list(attrib_procedure(day = 10L)))
  ds$ssiAttribution <- attrib_slot_row(
    event_key = 2L, day = 15L, attributed_key = 1L,
    organisms_superf = "1")

  r <- neoipcr:::get_infectious_agent_detection_rates(ds, use_cache = FALSE)
  expect_equal(nrow(r$rows), 0L)
  expect_equal(nrow(r$total), 0L)
  expect_equal(nrow(neoipcr:::get_infectious_agent_detections(
    ds, use_cache = FALSE)), 0L)
})
