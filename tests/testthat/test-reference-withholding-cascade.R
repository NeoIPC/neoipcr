# The ground the joint rule of API-DESIGN.md §13.11.2 decides a division
# over: the published editions by name, and the per-department denominators
# of each part of the division and its rest. The rest is the whole range less
# its two parts, so it holds the unrecorded birth weights and gestational
# ages by construction.

# Fixture: eight patients in two departments whose birth weights straddle the
# two birth-weight classes and the rest, and whose gestational age is 30+0
# everywhere, so 210 days — 30 completed weeks — inside 28–31 weeks alone.
make_division_test_ds <- function() {
  # The builders default every org-unit key to the row's own key, while the
  # metadata holds the two departments, hospitals and countries; the
  # narrowing's pre-filter would then drop every stay from 3 on for its
  # unknown country or department. All stay here in the two.
  orgs <- rep(c(1L, 2L), each = 4L)
  patients <- make_test_patients(
    n = 8L,
    department_key = orgs,
    hospital_key = orgs,
    country_key = orgs,
    world_bank_class_key = orgs,
    birth_weight = c(700L, 700L, 1200L, NA_integer_,
                     600L, 1300L, 1300L, 300L))
  enrollments <- make_test_enrollments(
    n = 8L,
    patient_keys = seq_len(8L),
    department_key = orgs,
    hospital_key = orgs,
    country_key = orgs,
    world_bank_class_key = orgs)
  adm_events <- make_test_events(
    n = 8L, enrollment_keys = seq_len(8L), patient_keys = seq_len(8L),
    event_type_keys = rep("adm", 8L))
  end_events <- make_test_events(
    n = 8L, enrollment_keys = seq_len(8L), patient_keys = seq_len(8L),
    event_type_keys = rep("end", 8L))
  end_events$event_key <- 8L + seq_len(8L)
  end_events$occurredAt <- as.Date("2024-01-15") + seq_len(8L) - 1L
  all_events <- dplyr::bind_rows(adm_events, end_events)
  md <- read_test_metadata()
  md$departments <- make_test_metadata_departments()
  md$hospitals <- make_test_metadata_hospitals()
  md$countries <- make_test_metadata_countries()
  md$worldBankClasses <- make_test_metadata_wb_classes()
  md$eventTypes <- make_test_metadata_event_types()
  md$users <- make_test_metadata_users()
  md$orgUnitAttributes <- tibble::tibble()
  md$departmentAttributeValues <- tibble::tibble()
  md$hospitalAttributeValues <- tibble::tibble()
  make_test_ds(
    metadata = md,
    patients = patients,
    enrollments = enrollments,
    events = all_events,
    admissionData = make_test_admission_data(adm_events$event_key),
    surveillanceEndData = make_test_surveillance_end_data(end_events$event_key),
    eventNotes = make_test_event_notes(all_events$event_key[1:2]))
}

test_that("the published editions are accepted by name", {
  expect_identical(neoipcr:::.edition_to_bounds("500–999 g"),
                   list(birth_weight_from = 500L, birth_weight_to = 999L))
  expect_identical(neoipcr:::.edition_to_bounds("1000–1499 g"),
                   list(birth_weight_from = 1000L, birth_weight_to = 1499L))
  expect_identical(neoipcr:::.edition_to_bounds("24–27 weeks"),
                   list(gestational_age_from = 24L, gestational_age_to = 27L))
  expect_identical(neoipcr:::.edition_to_bounds("28–31 weeks"),
                   list(gestational_age_from = 28L, gestational_age_to = 31L))
})

test_that("an unrecognized edition is refused naming the accepted names", {
  # A plain hyphen is not the en dash of the names, and the names stand
  # whole: no case, spacing, or word-order variant resolves.
  bad <- list("500-999 g", "600–999 g", " 500–999 g", "weeks 24–27",
              42, TRUE, c("500–999 g", "24–27 weeks"))
  for (value in bad) {
    expect_error(neoipcr:::.edition_to_bounds(value),
                 class = "neoipcr_invalid_edition")
    expect_error(neoipcr:::.edition_to_bounds(value), "500–999 g")
  }
})

test_that("calculate_reference_data accepts an edition name for its bounds", {
  x <- make_calc_test_ds()
  via_name <- calculate_reference_data(x, edition = "1000–1499 g",
                                       use_cache = FALSE)
  via_bounds <- calculate_reference_data(
    x, edition = list(birth_weight_from = 1000L, birth_weight_to = 1499L),
    use_cache = FALSE)
  via_name$metadata$calculated <- NULL
  via_bounds$metadata$calculated <- NULL
  expect_identical(via_name, via_bounds)
})

test_that("bounds match a published part exactly, whatever the key order", {
  expect_identical(
    neoipcr:::.published_part_of_bounds(
      list(birth_weight_to = 999L, birth_weight_from = 500L)),
    "500–999 g")
  expect_identical(
    neoipcr:::.published_part_of_bounds(
      list(gestational_age_from = 28L, gestational_age_to = 31L)),
    "28–31 weeks")
  # Bounds of no part of the table: accepted, and the joint rule withholds
  # nothing on them (API-DESIGN.md §13.11.2).
  expect_null(neoipcr:::.published_part_of_bounds(
    list(birth_weight_from = 500L, birth_weight_to = 998L)))
  expect_null(neoipcr:::.published_part_of_bounds(
    list(birth_weight_from = 500L)))
  expect_null(neoipcr:::.published_part_of_bounds(
    list(birth_weight_from = 500L, birth_weight_to = 999L,
         gestational_age_from = 24L)))
})

test_that("the birth-weight division partitions every department", {
  x <- make_division_test_ds()
  den <- neoipcr:::.division_denominators(x, "birth_weight")
  c1 <- neoipcr:::.narrow_edition_import(
    x, neoipcr:::.reference_editions[["500–999 g"]])
  c2 <- neoipcr:::.narrow_edition_import(
    x, neoipcr:::.reference_editions[["1000–1499 g"]])

  # Every per-department denominator of a part sums to that part's pooled
  # denominator: the engine decides over what the part's own dataset holds.
  expect_equal(sum(den$n_patients[den$part == "500–999 g"]),
               get_risk_population(c1, use_cache = FALSE)$n_patients)
  expect_equal(sum(den$n_patients[den$part == "1000–1499 g"]),
               get_risk_population(c2, use_cache = FALSE)$n_patients)
  expect_equal(sum(den$patient_days[den$part == "500–999 g"]),
               get_risk_time(c1, use_cache = FALSE)$patient_days)

  # Hand-computed fixture: department 1 holds 2, 1, 1 patients in
  # 500–999 g, 1000–1499 g, and the rest; department 2 holds 1, 2, 1. The
  # rest takes the unrecorded patient of department 1 and the 300 g patient
  # of department 2.
  n <- function(dept, part)
    den$n_patients[den$enrollment_department_key == dept & den$part == part]
  expect_equal(n(1L, "500–999 g"), 2L)
  expect_equal(n(1L, "1000–1499 g"), 1L)
  expect_equal(n(1L, "rest"), 1L)
  expect_equal(n(2L, "500–999 g"), 1L)
  expect_equal(n(2L, "1000–1499 g"), 2L)
  expect_equal(n(2L, "rest"), 1L)

  # Per department the whole is its two parts plus the rest, whatever the
  # measure.
  whole <- get_risk_time(x, group_cols = "enrollment_department_key",
                         use_cache = FALSE)
  whole_pop <- get_risk_population(x, group_cols = "enrollment_department_key",
                                   use_cache = FALSE)
  sum_of <- function(dept, measure) {
    sub <- den[den$enrollment_department_key == dept, ]
    sum(sub[[measure]], na.rm = TRUE)
  }
  for (dept in c(1L, 2L)) {
    expect_equal(sum_of(dept, "patient_days"),
                 whole$patient_days[whole$enrollment_department_key == dept])
    expect_equal(sum_of(dept, "n_enrollments"),
                 whole_pop$n_enrollments[whole_pop$enrollment_department_key == dept])
    expect_equal(sum_of(dept, "n_patients"),
                 whole_pop$n_patients[whole_pop$enrollment_department_key == dept])
  }
})

test_that("the gestational-age division takes the fixture in 28–31 weeks", {
  x <- make_division_test_ds()
  den <- neoipcr:::.division_denominators(x, "gestational_age")
  # 210 days are 30 completed weeks: nothing falls in 24–27 weeks, and the
  # rest stands empty because 28–31 weeks takes every patient. The empty
  # rest stands per department: the rest is the whole less its two parts,
  # so the department rows of the whole stand there at 0.
  whole <- get_risk_time(x, group_cols = "enrollment_department_key",
                         use_cache = FALSE)
  whole_pop <- get_risk_population(x, group_cols = "enrollment_department_key",
                                   use_cache = FALSE)
  rows <- function(part, dept)
    den[den$part == part & den$enrollment_department_key == dept, ]
  for (dept in c(1L, 2L)) {
    c2 <- rows("28–31 weeks", dept)
    expect_equal(nrow(c2), 1L)
    expect_equal(c2$n_patients,
                 whole_pop$n_patients[whole_pop$enrollment_department_key == dept])
    expect_equal(c2$n_enrollments,
                 whole_pop$n_enrollments[whole_pop$enrollment_department_key == dept])
    expect_equal(c2$patient_days,
                 whole$patient_days[whole$enrollment_department_key == dept])
    expect_equal(nrow(rows("24–27 weeks", dept)), 0L)
    rest <- rows("rest", dept)
    expect_equal(nrow(rest), 1L)
    expect_equal(rest$n_patients, 0L)
    expect_equal(rest$n_enrollments, 0L)
    expect_equal(rest$patient_days, 0L)
  }
})

# Fixtures for the department floor of API-DESIGN.md §13.11.2: one patient
# per department, its birth weight 700 g by default and its gestational age
# 30+0 weeks. A department whose `contribution` is FALSE keeps its enrolment
# but loses its admission form, which the post-filter drops — the department
# holds a record yet contributes none.
make_floor_test_ds <- function(departments,
                               birth_weights = rep(700L, length(departments)),
                               contribution = rep(TRUE, length(departments))) {
  patients <- make_test_patients(
    n = length(departments),
    department_key = departments,
    hospital_key = departments,
    country_key = departments,
    world_bank_class_key = departments,
    birth_weight = birth_weights,
    gest_age = rep("30+0", length(departments)))
  enrollments <- make_test_enrollments(
    n = length(departments),
    patient_keys = seq_along(departments),
    department_key = departments,
    hospital_key = departments,
    country_key = departments,
    world_bank_class_key = departments)
  adm_events <- make_test_events(
    n = length(departments), enrollment_keys = seq_along(departments),
    patient_keys = seq_along(departments), event_type_keys = rep("adm", length(departments)))
  end_events <- make_test_events(
    n = length(departments), enrollment_keys = seq_along(departments),
    patient_keys = seq_along(departments), event_type_keys = rep("end", length(departments)))
  end_events$event_key <- length(departments) + seq_along(departments)
  end_events$occurredAt <- as.Date("2024-01-15") + seq_along(departments) - 1L
  all_events <- dplyr::bind_rows(adm_events, end_events)
  md <- read_test_metadata()
  md$departments <- make_test_metadata_departments(n = max(departments))
  md$hospitals <- make_test_metadata_hospitals(n = max(departments))
  md$countries <- make_test_metadata_countries(n = max(departments))
  md$worldBankClasses <- make_test_metadata_wb_classes(n = max(departments))
  md$eventTypes <- make_test_metadata_event_types()
  md$users <- make_test_metadata_users()
  md$orgUnitAttributes <- tibble::tibble()
  md$departmentAttributeValues <- tibble::tibble()
  md$hospitalAttributeValues <- tibble::tibble()
  make_test_ds(
    metadata = md,
    patients = patients,
    enrollments = enrollments,
    events = all_events,
    admissionData = make_test_admission_data(adm_events$event_key[contribution]),
    surveillanceEndData = make_test_surveillance_end_data(end_events$event_key),
    eventNotes = make_test_event_notes(all_events$event_key[1:2]))
}

test_that("a class report publishes from 5 departments and not from 4", {
  four <- make_floor_test_ds(1:4)
  expect_false(neoipcr:::.edition_is_published(
    four, neoipcr:::.reference_editions[["500–999 g"]]))
  five <- make_floor_test_ds(1:5)
  expect_true(neoipcr:::.edition_is_published(
    five, neoipcr:::.reference_editions[["500–999 g"]]))
})

test_that("the whole report counts departments over the whole import", {
  expect_false(neoipcr:::.edition_is_published(
    make_floor_test_ds(1:4), NULL))
  expect_true(neoipcr:::.edition_is_published(
    make_floor_test_ds(1:5), NULL))
  # And only the contributing ones: department 5 loses its admission form.
  expect_false(neoipcr:::.edition_is_published(
    make_floor_test_ds(1:5, contribution = c(TRUE, TRUE, TRUE, TRUE, FALSE)),
    NULL))
})

test_that("departments, not records, reach the floor", {
  # Five enrolments in four departments: records enough for the floor,
  # departments short of it.
  expect_false(neoipcr:::.edition_is_published(
    make_floor_test_ds(c(1L, 1L, 2L, 3L, 4L)),
    neoipcr:::.reference_editions[["500–999 g"]]))
})

test_that("a class report counts its own departments, not the import's", {
  # 6 departments contribute to the import: 4 hold a 500–999 g patient and
  # 2 a 1000–1499 g one. Neither class reaches 5, although the whole does.
  x <- make_floor_test_ds(1:6, birth_weights = c(700L, 700L, 700L, 700L,
                                                 1200L, 1200L))
  expect_equal(unname(as.logical(neoipcr:::.division_publication(x, "birth_weight"))),
               c(FALSE, FALSE))
  # The 5th department moves into 500–999 g: that class publishes, and the
  # range it left does not follow it.
  y <- make_floor_test_ds(1:6, birth_weights = c(700L, 700L, 700L, 700L,
                                                 700L, 1200L))
  expect_equal(unname(as.logical(neoipcr:::.division_publication(y, "birth_weight"))),
               c(TRUE, FALSE))
})

test_that("only departments contributing records count towards the floor", {
  # Department 5 holds a patient but loses its admission form, which the
  # post-filter drops with its enrolment: 4 departments contribute.
  x <- make_floor_test_ds(1:5, contribution = c(TRUE, TRUE, TRUE, TRUE, FALSE))
  expect_false(neoipcr:::.edition_is_published(
    x, neoipcr:::.reference_editions[["500–999 g"]]))
  den <- neoipcr:::.division_denominators(x, "birth_weight")
  expect_equal(nrow(den[den$part == "500–999 g", ]), 4L)
  expect_equal(sum(den$n_patients[den$part == "500–999 g"]), 4L)
})

test_that("a part without a single department does not publish", {
  # 5 departments in 28–31 weeks, none in 24–27 weeks.
  x <- make_floor_test_ds(1:5)
  expect_equal(unname(as.logical(neoipcr:::.division_publication(x, "gestational_age"))),
               c(FALSE, TRUE))
})

test_that("the floor counts only departments with a stay that ended", {
  # §13.11.2: the floor counts the departments "that
  # contribute patient records with a stay ending in the period". Here 4
  # departments hold a stay that ended and the 5th's stay stands open, so it
  # carries no record with a stay ending: 4, not 5, contribute. A count over
  # the import's enrollments would reach 5 here, since every stay keeps its
  # enrollment whatever its events, and would publish below the floor.
  x <- make_row_test_ds(1:5, birth_weights = rep(700L, 5),
                        open_departments = 5L)
  expect_false(neoipcr:::.edition_is_published(
    x, neoipcr:::.reference_editions[["500–999 g"]]))
  expect_false(neoipcr:::.edition_is_published(x, NULL))
  # Close the 5th stay and the floor reaches 5.
  closed <- make_row_test_ds(1:5, birth_weights = rep(700L, 5))
  expect_true(neoipcr:::.edition_is_published(
    closed, neoipcr:::.reference_editions[["500–999 g"]]))
})

test_that("a stay without a department counts as none towards the floor", {
  five <- make_row_test_ds(1:5, birth_weights = rep(700L, 5))
  four <- without_department(five, 5L)
  for (bounds in list(NULL, neoipcr:::.reference_editions[["500–999 g"]])) {
    expect_true(neoipcr:::.edition_is_published(five, bounds))
    expect_false(neoipcr:::.edition_is_published(four, bounds))
  }
})

test_that("a stay without a department stands as none in the rules that withhold", {
  # In each case department 7 is the third that a rule needs. Known, it lets
  # both reports print; as stays without a department, it does not, and the
  # smaller report, 500–999 g, withholds.
  prints <- c("500–999 g" = FALSE, "1000–1499 g" = FALSE)
  withholds <- c("500–999 g" = TRUE, "1000–1499 g" = FALSE)
  expect_third_department <- function(x, decide) {
    expect_identical(decide(x), prints)
    expect_identical(decide(without_department(x, 7L)), withholds)
  }

  # The counts: the rest holds departments 1, 2, and 7.
  expect_third_department(
    make_row_test_ds(c(1:5, 1:6, 1L, 2L, 7L),
                     c(rep(700L, 5), rep(1200L, 6), rep(300L, 3))),
    \(x) neoipcr:::.counts_withheld_decisions(x, "birth_weight"))

  # A figure: of the 6 departments of 500–999 g, 1, 2, and 7 record a
  # gestational age.
  within_part <- c(1:5, 7L, 1:6, 1:3)
  weights <- c(rep(700L, 6), rep(1200L, 6), rep(300L, 3))
  figure <- make_row_test_ds(within_part, weights)
  figure$patients$total_gestation_days[3:5] <- NA_integer_
  figure$patients$gest_age[3:5] <- NA_character_
  expect_third_department(
    figure,
    \(x) neoipcr:::.figure_withheld_decisions(
      x, "birth_weight", "gestational_age", prints))

  # A row over patient-days, and a device: there, 1, 2, and 7 hold the days.
  held <- c(5L, 5L, 0L, 0L, 0L, 5L, rep(5L, 9))
  expect_third_department(
    make_row_test_ds(within_part, weights, days = held),
    \(x) neoipcr:::.row_withheld_decisions(
      x, "birth_weight", "patient_days", prints))
  device <- make_row_test_ds(within_part, weights,
                             end_data_overrides = list(cvc_days = held))
  for (answer in c("whole", "exposure"))
    expect_third_department(
      device,
      \(x) neoipcr:::.unit_withheld_decisions(
        x, "birth_weight", "cvc", prints)[[answer]])
})

test_that("a rest whose days no known department holds draws a further report in", {
  # The rest's only days are those of the stays without a department: they show
  # that it holds some, and no department that could stand for them.
  departments <- c(1:5, 1:6, 1:3, 7L)
  weights <- c(rep(700L, 5), rep(1200L, 6), rep(300L, 4))
  held <- c(rep(5L, 11), 0L, 0L, 0L, 5L)
  prints <- c("500–999 g" = FALSE, "1000–1499 g" = FALSE)
  withholds <- c("500–999 g" = TRUE, "1000–1499 g" = FALSE)
  row <- without_department(
    make_row_test_ds(departments, weights, days = held), 7L)
  expect_identical(
    neoipcr:::.row_withheld_decisions(
      row, "birth_weight", "patient_days", prints), withholds)
  device <- without_department(
    make_row_test_ds(departments, weights,
                     end_data_overrides = list(cvc_days = held)), 7L)
  expect_identical(
    neoipcr:::.unit_withheld_decisions(
      device, "birth_weight", "cvc", prints)$whole, withholds)
})

# The counts' joint rule of API-DESIGN.md §13.11.2: the overall report's
# counts less the printed parts' give back the parts that do not print them,
# the rest always among them, and with an empty rest a withheld report's, so
# these parts must together have 3 departments contributing patient records;
# where they do not, a further per-class report withholds its counts, chosen
# by its patient records, ties by the order of the report table. The fixture
# holds 30+0 weeks everywhere, so every patient of these imports stands in
# 28–31 weeks and the gestational-age rest is always empty; the
# gestational-age assertions below decide that same import's other division.

test_that("the counts stand when the non-printing parts meet the rule", {
  # Both classes publish (5 departments each) and the rest holds 3
  # departments of its own: the non-printing side meets the 3-department
  # rule before any report has to withhold.
  x <- make_floor_test_ds(1:13, birth_weights = c(rep(700L, 5), rep(1200L, 5),
                                                  300L, 300L, 300L))
  expect_equal(unname(as.logical(neoipcr:::.counts_withheld_decisions(x, "birth_weight"))),
               c(FALSE, FALSE))
})

test_that("an empty rest forces a withheld report's counts", {
  # 5 departments in each class and no rest: the non-printing side is the
  # empty rest alone, so a per-class report must withhold — the tie at 5
  # patient records goes by the order of the report table, to 500–999 g.
  x <- make_floor_test_ds(1:10, birth_weights = c(rep(700L, 5), rep(1200L, 5)))
  expect_equal(unname(as.logical(neoipcr:::.counts_withheld_decisions(x, "birth_weight"))),
               c(TRUE, FALSE))
})

test_that("the smaller patient records are chosen first", {
  # 6 departments in 500–999 g, 5 in 1000–1499 g, no rest: the choice falls
  # on the smaller denominator, not on the table order.
  x <- make_floor_test_ds(1:11, birth_weights = c(rep(700L, 6), rep(1200L, 5)))
  expect_equal(unname(as.logical(neoipcr:::.counts_withheld_decisions(x, "birth_weight"))),
               c(FALSE, TRUE))
})

test_that("a withheld class is never the only one where the other has records", {
  # 2 departments in 500–999 g keep that class unpublished, 5 in 1000–1499 g
  # publish it, and the rest is empty: the unpublished class alone holds 2
  # departments, so 1000–1499 g withholds its counts beside it.
  x <- make_floor_test_ds(1:7, birth_weights = c(700L, 700L, rep(1200L, 5)))
  expect_equal(unname(as.logical(neoipcr:::.counts_withheld_decisions(x, "birth_weight"))),
               c(TRUE, TRUE))
})

test_that("the choice stops when every class with records withholds", {
  # One department per class, no rest: both classes stand unpublished and
  # 2 departments together still fall short — no further report is left to
  # choose, and the decision stops with both withheld.
  x <- make_floor_test_ds(1:2, birth_weights = c(700L, 1200L))
  expect_equal(unname(as.logical(neoipcr:::.counts_withheld_decisions(x, "birth_weight"))),
               c(TRUE, TRUE))
})

test_that("a class without records is no withheld report of the rule", {
  # 5 departments in 500–999 g only, no rest: the class without records
  # stands withheld by the floor and protects nothing, so 500–999 g is the
  # one report with a denominator and withholds its counts alone — its flag
  # the rule's, 1000–1499 g's the floor's.
  x <- make_floor_test_ds(1:5)
  decisions <- neoipcr:::.counts_withheld_decisions(x, "birth_weight")
  expect_equal(as.logical(decisions[["500–999 g"]]), TRUE)
  expect_equal(as.logical(decisions[["1000–1499 g"]]), TRUE)
})

test_that("each division is decided on its own", {
  # The import of the never-alone test: birth weight decides 500–999 g by
  # the floor and 1000–1499 g by the rule; gestational age sees 7 departments
  # in 28–31 weeks and none in 24–27, and decides on its own denominators.
  x <- make_floor_test_ds(1:7, birth_weights = c(700L, 700L, rep(1200L, 5)))
  expect_equal(unname(as.logical(neoipcr:::.counts_withheld_decisions(x, "birth_weight"))),
               c(TRUE, TRUE))
  expect_equal(unname(as.logical(neoipcr:::.counts_withheld_decisions(x, "gestational_age"))),
               c(TRUE, TRUE))
  y <- make_floor_test_ds(1:13, birth_weights = c(rep(700L, 5), rep(1200L, 5),
                                                  300L, 300L, 300L))
  expect_equal(unname(as.logical(neoipcr:::.counts_withheld_decisions(y, "birth_weight"))),
               c(FALSE, FALSE))
  expect_equal(unname(as.logical(neoipcr:::.counts_withheld_decisions(y, "gestational_age"))),
               c(TRUE, TRUE))
})

test_that("the overall counts minus the printed classes give no class alone", {
  # The attack on the never-alone fixture: nothing prints, and the overall
  # remainder of 7 patient records is the sum of both withheld classes, not
  # one of them where the other has records.
  x <- make_floor_test_ds(1:7, birth_weights = c(700L, 700L, rep(1200L, 5)))
  den <- neoipcr:::.division_denominators(x, "birth_weight")
  total <- sum(den$n_patients[den$part == "rest"]) +
    sum(den$n_patients[den$part == "500–999 g"]) +
    sum(den$n_patients[den$part == "1000–1499 g"])
  decisions <- neoipcr:::.counts_withheld_decisions(x, "birth_weight")
  printed <- sum(den$n_patients[den$part %in% names(decisions)[!as.logical(decisions)]])
  remainder <- total - printed
  part_totals <- vapply(names(decisions), function(name)
    sum(den$n_patients[den$part == name]), numeric(1))
  # The remainder is the whole of the non-printing side (both classes and
  # the empty rest), and no single withheld class's total equals it while
  # another withheld part holds records.
  expect_equal(remainder, sum(part_totals))
  alone <- vapply(names(decisions), function(name)
    remainder == part_totals[[name]] &&
      any(part_totals[names(part_totals) != name] > 0), logical(1))
  expect_equal(any(alone), FALSE)
})

test_that("a lone class withholds its counts only when it alone has records", {
  # The attack on the empty-class fixture: 500–999 g prints nothing and its
  # total of 5 is the whole remainder, but no other part of the division
  # holds patient records — the case §13.11.2 allows to withhold alone.
  x <- make_floor_test_ds(1:5)
  den <- neoipcr:::.division_denominators(x, "birth_weight")
  decisions <- neoipcr:::.counts_withheld_decisions(x, "birth_weight")
  printed <- sum(den$n_patients[den$part %in% names(decisions)[!as.logical(decisions)]])
  total <- sum(den$n_patients)
  remainder <- total - printed
  expect_equal(remainder, sum(den$n_patients[den$part == "500–999 g"]))
  expect_equal(sum(den$n_patients[den$part == "1000–1499 g"]), 0)
  expect_equal(sum(den$n_patients[den$part == "rest"]), 0)
})

# Fixtures for the case-mix figures of API-DESIGN.md §13.11.1 and §13.11.2:
# one patient per department with its birth weight and its gestational age
# in days given; the text states those days. A patient whose `gest_days` is
# NA carries neither the stored total nor the text unless `gest_texts` gives
# one, and `filter_patients()` keeps an unrecorded patient on a birth
# weight below 1500 g; the gestational-age figures read
# such a patient as a record without their variable.
make_figure_test_ds <- function(departments, birth_weights, gest_days,
                                gest_texts = NULL) {
  if (is.null(gest_texts))
    gest_texts <- ifelse(is.na(gest_days), NA_character_,
                         paste0(gest_days %/% 7L, "+0"))
  patients <- make_test_patients(
    n = length(departments),
    department_key = departments,
    hospital_key = departments,
    country_key = departments,
    world_bank_class_key = departments,
    birth_weight = birth_weights,
    gest_age = gest_texts,
    total_gestation_days = gest_days)
  enrollments <- make_test_enrollments(
    n = length(departments),
    patient_keys = seq_along(departments),
    department_key = departments,
    hospital_key = departments,
    country_key = departments,
    world_bank_class_key = departments)
  adm_events <- make_test_events(
    n = length(departments), enrollment_keys = seq_along(departments),
    patient_keys = seq_along(departments), event_type_keys = rep("adm", length(departments)))
  end_events <- make_test_events(
    n = length(departments), enrollment_keys = seq_along(departments),
    patient_keys = seq_along(departments), event_type_keys = rep("end", length(departments)))
  end_events$event_key <- length(departments) + seq_along(departments)
  end_events$occurredAt <- as.Date("2024-01-15") + seq_along(departments) - 1L
  all_events <- dplyr::bind_rows(adm_events, end_events)
  md <- read_test_metadata()
  md$departments <- make_test_metadata_departments(n = max(departments))
  md$hospitals <- make_test_metadata_hospitals(n = max(departments))
  md$countries <- make_test_metadata_countries(n = max(departments))
  md$worldBankClasses <- make_test_metadata_wb_classes(n = max(departments))
  md$eventTypes <- make_test_metadata_event_types()
  md$users <- make_test_metadata_users()
  md$orgUnitAttributes <- tibble::tibble()
  md$departmentAttributeValues <- tibble::tibble()
  md$hospitalAttributeValues <- tibble::tibble()
  make_test_ds(
    metadata = md,
    patients = patients,
    enrollments = enrollments,
    events = all_events,
    admissionData = make_test_admission_data(adm_events$event_key),
    surveillanceEndData = make_test_surveillance_end_data(end_events$event_key),
    eventNotes = make_test_event_notes(all_events$event_key[1:2]))
}

# The case-mix figures take the same joint rule as the counts, over the
# records with the figure's variable recorded: the overall report's figure,
# which prints in every case, less the printed parts' gives back the figure
# data of the parts that do not print it, so these must together have 3
# departments contributing records to the figure; a published report prints
# its figure only where 3 departments contribute records to it, and a report
# that withholds its counts withholds both figures and every row over
# patient-days or patients (API-DESIGN.md §13.11.2).

test_that("a figure stands when the non-printing parts meet its rule", {
  # 5 departments per class and a rest of 3, all records carrying both
  # variables: the rest alone meets the 3-department rule for either figure
  # of either part.
  x <- make_figure_test_ds(1:13, birth_weights = c(rep(700L, 5), rep(1200L, 5),
                                                    300L, 300L, 300L),
                           gest_days = rep(210L, 13))
  counts <- neoipcr:::.counts_withheld_decisions(x, "birth_weight")
  expect_equal(unname(as.logical(counts)), c(FALSE, FALSE))
  decisions <- neoipcr:::.figure_withheld_decisions(
    x, "birth_weight", "gestational_age", counts)
  expect_equal(unname(as.logical(decisions)), c(FALSE, FALSE))
  decisions <- neoipcr:::.figure_withheld_decisions(
    x, "birth_weight", "birth_weight", counts)
  expect_equal(unname(as.logical(decisions)), c(FALSE, FALSE))
})

test_that("withheld counts carry both case-mix figures with them", {
  # 6 departments in 500–999 g carry the gestational age of 3, 5 in
  # 1000–1499 g all 5, and the rest is empty: the counts fall on the smaller
  # patient records, 1000–1499 g, and its counts carry both of its figures
  # — while the gestational-age figure's own choice would rather have fallen
  # on 500–999 g with its 3 figure records.
  x <- make_figure_test_ds(
    1:11, birth_weights = c(rep(700L, 6), rep(1200L, 5)),
    gest_days = c(210L, 210L, 210L, NA_integer_, NA_integer_, NA_integer_,
                  rep(210L, 5)))
  counts <- neoipcr:::.counts_withheld_decisions(x, "birth_weight")
  expect_equal(unname(as.logical(counts)), c(FALSE, TRUE))
  decisions <- neoipcr:::.figure_withheld_decisions(
    x, "birth_weight", "gestational_age", counts)
  expect_equal(unname(as.logical(decisions)), c(FALSE, TRUE))
  decisions <- neoipcr:::.figure_withheld_decisions(
    x, "birth_weight", "birth_weight", counts)
  expect_equal(unname(as.logical(decisions)), c(FALSE, TRUE))
})

# Thirteen departments of one patient each, 1 to 5 in 500–999 g, 6 to 10 in
# 1000–1499 g, and 11 to 13, which `rest` keeps, outside both classes. `operations`
# names the department of each surgical procedure.
make_operating_classes_ds <- function(operations, rest = TRUE) {
  departments <- if (rest) 1:13 else 1:10
  x <- make_clustered_calc_test_ds(
    tibble::tibble(patient_key = departments, department_key = departments,
                   patient_days = 20L),
    forms = tibble::tibble(event_type_key = "pro", stay = operations))
  x$surgeryData <- make_test_surgery_data(
    x$events$event_key[x$events$event_type_key == "pro"],
    main_procedure_code = rep("PAM.MK.AA", length(operations)))
  x$patients$birth_weight <-
    rep(c(700L, 1200L, 300L), c(5L, 5L, 3L))[x$patients$patient_key]
  x
}

test_that("a report withholds its surgical totals where few departments operate in it or in the parts that print none", {
  withheld <- function(operations, counts = c(FALSE, FALSE)) {
    names(counts) <- c("500–999 g", "1000–1499 g")
    unname(as.logical(neoipcr:::.surgical_withheld_decisions(
      make_operating_classes_ds(operations), "birth_weight", counts)))
  }
  # Every department operates.
  expect_identical(withheld(1:13), c(FALSE, FALSE))
  # Two of the first class, whose totals the rest's 3 departments join.
  expect_identical(withheld(c(1:2, 6:13)), c(TRUE, FALSE))
  # The same without an operation in the rest: the other class joins them.
  expect_identical(withheld(c(1:2, 6:10)), c(TRUE, TRUE))
  # One department of the rest: the class with fewer operations joins it.
  expect_identical(withheld(c(1:5, 6:10, 10L, 11L)), c(TRUE, FALSE))
  expect_identical(withheld(c(1:5, 5L, 6:10, 11L)), c(FALSE, TRUE))
  # No operation in the rest shows no department's.
  expect_identical(withheld(1:10), c(FALSE, FALSE))
  # A class without an operation has nothing to withhold and joins no other.
  expect_identical(withheld(c(6:10, 11L)), c(FALSE, TRUE))
  # The totals leave with the overview's counts.
  expect_identical(withheld(1:13, counts = c(TRUE, FALSE)), c(TRUE, FALSE))
})

test_that("a class report marks its surgical totals by the joint rule and with its counts, and its unwithheld twin keeps them", {
  totals <- c("n_surgical_departments", "n_surgical_patients",
              "n_surgical_procedures")
  overview <- c("n_patients", "n_enrollments", "n_patient_days")
  marked <- function(ds)
    intersect(c(overview, totals), as.character(ds$withheld$table))
  # One department outside the classes operates, so 1 class withholds its totals.
  x <- make_operating_classes_ds(c(1:5, 6:10, 10L, 11L))
  ref <- calculate_reference_data(x, edition = "500–999 g", use_cache = FALSE)
  expect_identical(marked(ref), totals)
  expect_true(is.na(ref$n_surgical_departments))
  twin <- calculate_unwithheld_reference_data(x, edition = "500–999 g",
                                              use_cache = FALSE)
  expect_identical(marked(twin), character())
  expect_equal(as.integer(twin$n_surgical_departments), 5L)
  expect_equal(twin$n_surgical_procedures$total, 5L)
  # Without a patient outside the classes, 1 class withholds its counts.
  ref <- calculate_reference_data(
    make_operating_classes_ds(c(1:5, 6:10, 10L), rest = FALSE),
    edition = "500–999 g", use_cache = FALSE)
  expect_identical(marked(ref), c(overview, totals))
})

test_that("a report prints a figure only from 3 departments of its records", {
  # 5 departments in each class and a rest of 3, but 1000–1499 g holds the
  # gestational age of only 2: that figure fails the 3 departments of the
  # report's own records, while the rest's 3 meet the joint rule, so the
  # class stands with its other variable's figure.
  x <- make_figure_test_ds(1:13, birth_weights = c(rep(700L, 5), rep(1200L, 5),
                                                    300L, 300L, 300L),
                           gest_days = c(rep(210L, 7), NA_integer_, NA_integer_,
                                         NA_integer_, rep(210L, 3)))
  counts <- neoipcr:::.counts_withheld_decisions(x, "birth_weight")
  expect_equal(unname(as.logical(counts)), c(FALSE, FALSE))
  decisions <- neoipcr:::.figure_withheld_decisions(
    x, "birth_weight", "gestational_age", counts)
  expect_equal(unname(as.logical(decisions)), c(FALSE, TRUE))
})

test_that("the figure choice falls on the smaller figure denominator", {
  # 6 departments in 500–999 g carry the gestational age of 3, 5 in
  # 1000–1499 g all 5; the rest of 3 holds no gestational age, so it meets
  # the counts' rule but stands empty to the figure — and the figure choice
  # falls on 500–999 g with its 3 records, though its patient records are
  # the more.
  x <- make_figure_test_ds(
    1:14, birth_weights = c(rep(700L, 6), rep(1200L, 5), 300L, 300L, 300L),
    gest_days = c(210L, 210L, 210L, NA_integer_, NA_integer_, NA_integer_,
                  rep(210L, 5), NA_integer_, NA_integer_, NA_integer_))
  counts <- neoipcr:::.counts_withheld_decisions(x, "birth_weight")
  expect_equal(unname(as.logical(counts)), c(FALSE, FALSE))
  den <- neoipcr:::.figure_denominators(x, "birth_weight", "gestational_age")
  expect_equal(sum(den$n_patients[den$part == "500–999 g"]), 3L)
  expect_equal(sum(den$n_patients[den$part == "1000–1499 g"]), 5L)
  expect_equal(sum(den$n_patients[den$part == "rest"]), 0L)
  decisions <- neoipcr:::.figure_withheld_decisions(
    x, "birth_weight", "gestational_age", counts)
  expect_equal(unname(as.logical(decisions)), c(TRUE, FALSE))
  # The subtraction attack: the withheld class alone holds the figure's
  # remainder — the rest contributes no record to it and the printed class
  # stands aside — the case §13.11.2 allows to withhold alone.
  printed <- sum(den$n_patients[den$part %in% names(decisions)[!as.logical(decisions)]])
  remainder <- sum(den$n_patients) - printed
  expect_equal(remainder, sum(den$n_patients[den$part == "500–999 g"]))
  expect_equal(sum(den$n_patients[den$part == "rest"]), 0L)
})

test_that("a withheld figure is never alone where another withheld part holds records", {
  # The fixture of the report's own 3 departments: only 1000–1499 g withholds
  # its gestational-age figure, and the whole remainder of 5 is its 2 records
  # beside the rest's 3 — never its figure data alone where the rest stands.
  x <- make_figure_test_ds(1:13, birth_weights = c(rep(700L, 5), rep(1200L, 5),
                                                    300L, 300L, 300L),
                           gest_days = c(rep(210L, 7), NA_integer_, NA_integer_,
                                         NA_integer_, rep(210L, 3)))
  counts <- neoipcr:::.counts_withheld_decisions(x, "birth_weight")
  den <- neoipcr:::.figure_denominators(x, "birth_weight", "gestational_age")
  decisions <- neoipcr:::.figure_withheld_decisions(
    x, "birth_weight", "gestational_age", counts)
  expect_equal(unname(as.logical(decisions)), c(FALSE, TRUE))
  printed <- sum(den$n_patients[den$part %in% names(decisions)[!as.logical(decisions)]])
  remainder <- sum(den$n_patients) - printed
  withheld_totals <- c("rest" = sum(den$n_patients[den$part == "rest"]),
                       "1000–1499 g" = sum(den$n_patients[den$part == "1000–1499 g"]))
  expect_equal(remainder, sum(withheld_totals))
  alone <- vapply(names(withheld_totals), function(name)
    remainder == withheld_totals[[name]] &&
      any(withheld_totals[names(withheld_totals) != name] > 0), logical(1))
  expect_equal(any(alone), FALSE)
})

test_that("each division decides its figures on its own", {
  # The tie fixture with 1000–1499 g short of the gestational age in 3 of
  # its departments: the birth-weight division withholds 500–999 g's counts
  # and both reports' gestational-age figures, while in the gestational-age
  # division those 3 departments stand in the rest, meet the counts' rule,
  # and protect the birth-weight figure of 28–31 weeks.
  x <- make_figure_test_ds(1:10, birth_weights = c(rep(700L, 5), rep(1200L, 5)),
                           gest_days = c(rep(210L, 7), NA_integer_, NA_integer_,
                                         NA_integer_))
  counts_bw <- neoipcr:::.counts_withheld_decisions(x, "birth_weight")
  expect_equal(unname(as.logical(counts_bw)), c(TRUE, FALSE))
  decisions <- neoipcr:::.figure_withheld_decisions(
    x, "birth_weight", "gestational_age", counts_bw)
  expect_equal(unname(as.logical(decisions)), c(TRUE, TRUE))
  decisions <- neoipcr:::.figure_withheld_decisions(
    x, "birth_weight", "birth_weight", counts_bw)
  expect_equal(unname(as.logical(decisions)), c(TRUE, FALSE))
  counts_ga <- neoipcr:::.counts_withheld_decisions(x, "gestational_age")
  expect_equal(unname(as.logical(counts_ga)), c(TRUE, FALSE))
  decisions <- neoipcr:::.figure_withheld_decisions(
    x, "gestational_age", "birth_weight", counts_ga)
  expect_equal(unname(as.logical(decisions)), c(TRUE, FALSE))
  decisions <- neoipcr:::.figure_withheld_decisions(
    x, "gestational_age", "gestational_age", counts_ga)
  expect_equal(unname(as.logical(decisions)), c(TRUE, TRUE))
})

test_that("in the gestational-age division too, withheld counts carry the birth-weight figure", {
  # 5 departments in 24–27 weeks carry the birth weight of 4 and 5 in
  # 28–31 weeks of 3, and the gestational-age rest holds 2 departments of
  # recorded birth weight: the counts' tie falls on 24–27 weeks, and its
  # counts carry the birth-weight figure — while the figure's own choice
  # would rather have fallen on 28–31 weeks with its 3 figure records.
  x <- make_figure_test_ds(1:12,
                           birth_weights = c(rep(700L, 4), NA_integer_,
                                             rep(1200L, 3), NA_integer_,
                                             NA_integer_, 300L, 300L),
                           gest_days = c(rep(175L, 5), rep(210L, 5),
                                         NA_integer_, NA_integer_))
  counts <- neoipcr:::.counts_withheld_decisions(x, "gestational_age")
  expect_equal(unname(as.logical(counts)), c(TRUE, FALSE))
  decisions <- neoipcr:::.figure_withheld_decisions(
    x, "gestational_age", "birth_weight", counts)
  expect_equal(unname(as.logical(decisions)), c(TRUE, FALSE))
})

test_that("a withheld report joins the figure's side only with its figure records", {
  # 6 departments in 24–27 weeks carry the birth weight of 3 and 5 in
  # 28–31 weeks of 2, with no gestational-age rest: the counts fall on
  # 28–31 weeks, whose 5 departments stand in the side when whole records
  # count — yet it carries the figure of only 2, short of the 3 that free
  # 24–27 weeks, so both reports print no birth-weight figure.
  x <- make_figure_test_ds(1:11,
                           birth_weights = c(rep(700L, 3), rep(NA_integer_, 3),
                                             rep(1200L, 2), rep(NA_integer_, 3)),
                           gest_days = c(rep(175L, 6), rep(210L, 5)))
  counts <- neoipcr:::.counts_withheld_decisions(x, "gestational_age")
  expect_equal(unname(as.logical(counts)), c(FALSE, TRUE))
  decisions <- neoipcr:::.figure_withheld_decisions(
    x, "gestational_age", "birth_weight", counts)
  expect_equal(unname(as.logical(decisions)), c(TRUE, TRUE))
})

test_that("a gestational age carried only as a text still counts to the figure", {
  # 7 departments at 700 g record the gestational age as a text only, the
  # stored total left empty: the figure reads what `filter_patients()`
  # judges by, the text `.gestation_days_from_text()` computes from, so all
  # 7 departments carry the variable.
  x <- make_figure_test_ds(1:7, birth_weights = rep(700L, 7),
                           gest_days = rep(NA_integer_, 7),
                           gest_texts = rep("30+0", 7))
  den <- neoipcr:::.figure_denominators(x, "birth_weight", "gestational_age")
  expect_equal(sum(den$n_patients), 7L)
})

# The row rule of API-DESIGN.md §13.11.2 over the stay days: a part prints a
# row only where its departments meet the pooled rule over the row's
# denominator — at least 3 departments, none holding more than half of it,
# and those beyond the two largest together at least 10% of the largest one's
# (§13.10.4) — and the parts that print no row, the rest always among them,
# must together meet that same rule. The 500–999 g days below are the stay
# days of its 5 departments, the 1000–1499 g ones likewise, and the rest's
# days belong to its 300 g departments.
test_that("parts meeting the department test over the stay days print their rows", {
  x <- make_row_test_ds(1:13,
                        birth_weights = c(rep(700L, 5), rep(1200L, 5), rep(300L, 3)),
                        days = c(40L, 35L, 30L, 25L, 20L,
                                 40L, 35L, 30L, 25L, 20L,
                                 30L, 20L, 10L))
  counts <- neoipcr:::.counts_withheld_decisions(x, "birth_weight")
  expect_equal(unname(as.logical(counts)), c(FALSE, FALSE))
  decisions <- neoipcr:::.row_withheld_decisions(
    x, "birth_weight", "patient_days", counts)
  expect_equal(unname(as.logical(decisions)), c(FALSE, FALSE))
})

test_that("a part holding more than half the stay days withholds its rows", {
  # The first 500–999 g department holds 80 of the part's 115 days, so the
  # part fails the pooled rule although its 5 departments reach the count
  # and the 10% term; its side over the rest's 60 days meets it again.
  x <- make_row_test_ds(1:13,
                        birth_weights = c(rep(700L, 5), rep(1200L, 5), rep(300L, 3)),
                        days = c(80L, 10L, 10L, 10L, 5L,
                                 40L, 35L, 30L, 25L, 20L,
                                 30L, 20L, 10L))
  counts <- neoipcr:::.counts_withheld_decisions(x, "birth_weight")
  decisions <- neoipcr:::.row_withheld_decisions(
    x, "birth_weight", "patient_days", counts)
  expect_equal(unname(as.logical(decisions)), c(TRUE, FALSE))
})

test_that("a part whose departments beyond the two largest fall short of 10% withholds its rows", {
  # The part's days 40, 39, 1, 1, 1: the largest 40 stands below half of the
  # total 82, but the 3 days beyond the two largest fall short of 10% of it —
  # the p% term alone withholds this part.
  x <- make_row_test_ds(1:13,
                        birth_weights = c(rep(700L, 5), rep(1200L, 5), rep(300L, 3)),
                        days = c(40L, 39L, 1L, 1L, 1L,
                                 40L, 35L, 30L, 25L, 20L,
                                 30L, 20L, 10L))
  counts <- neoipcr:::.counts_withheld_decisions(x, "birth_weight")
  decisions <- neoipcr:::.row_withheld_decisions(
    x, "birth_weight", "patient_days", counts)
  expect_equal(unname(as.logical(decisions)), c(TRUE, FALSE))
})

test_that("the row rule takes the report with which they would meet it, not the one with smaller days", {
  # The rest's 60 days against its 20 hold more than half on their own; the
  # 1000–1499 g part has the smaller 19 days, but joining it leaves the side
  # on 99 days, where its 60-day department still holds more than half — only
  # the 150 days of 500–999 g carry the side over the rule, so the choice
  # falls on the larger denominator.
  x <- make_row_test_ds(1:13,
                        birth_weights = c(rep(700L, 5), rep(1200L, 5), rep(300L, 3)),
                        days = c(40L, 35L, 30L, 25L, 20L,
                                 5L, 4L, 4L, 3L, 3L,
                                 60L, 10L, 10L))
  counts <- neoipcr:::.counts_withheld_decisions(x, "birth_weight")
  decisions <- neoipcr:::.row_withheld_decisions(
    x, "birth_weight", "patient_days", counts)
  expect_equal(unname(as.logical(decisions)), c(TRUE, FALSE))
})

test_that("when no single report would meet it, the rule withholds reports on until the days meet it", {
  # Neither part's 40 days meet the rule beside the rest's 90, which hold
  # more than half on their own: the tie of the two denominators falls on
  # 500–999 g by the order of the report table, the side still fails, and
  # the rule goes on to withhold 1000–1499 g, whose 40 days with the other
  # 130 meet it.
  x <- make_row_test_ds(1:13,
                        birth_weights = c(rep(700L, 5), rep(1200L, 5), rep(300L, 3)),
                        days = c(18L, 16L, 2L, 2L, 2L,
                                 19L, 9L, 5L, 4L, 3L,
                                 70L, 10L, 10L))
  counts <- neoipcr:::.counts_withheld_decisions(x, "birth_weight")
  decisions <- neoipcr:::.row_withheld_decisions(
    x, "birth_weight", "patient_days", counts)
  expect_equal(unname(as.logical(decisions)), c(TRUE, TRUE))
})

test_that("a row tie falls on the first part of the report table", {
  # The rest's 30 and 20 days stand in only two departments and fall to the
  # rule, and either part's 40 days complete it again: both stand before the
  # choice with equal days, the tie falls on 500–999 g by the order of the
  # report table, and the 1000–1499 g report keeps printing its rows.
  x <- make_row_test_ds(1:13,
                        birth_weights = c(rep(700L, 5), rep(1200L, 5), rep(300L, 3)),
                        days = c(18L, 16L, 2L, 2L, 2L,
                                 14L, 10L, 6L, 5L, 5L,
                                 30L, 20L, 0L))
  counts <- neoipcr:::.counts_withheld_decisions(x, "birth_weight")
  expect_equal(unname(as.logical(counts)), c(FALSE, FALSE))
  decisions <- neoipcr:::.row_withheld_decisions(
    x, "birth_weight", "patient_days", counts)
  expect_equal(unname(as.logical(decisions)), c(TRUE, FALSE))
})

test_that("withheld counts mark the report the row rule would not pick first", {
  # Two rest departments with six and two patient records bring the counts'
  # rule down on 500–999 g, the smaller of the two reports that would meet
  # it; the row rule alone would rather take the 1000–1499 g report with its
  # 26 days against the other's 46, so only the counts' carry marks 500–999
  # g's rows here and leaves the other report printing them.
  x <- make_row_test_ds(
    1:12,
    birth_weights = c(rep(700L, 5), rep(1200L, 5), rep(300L, 2)),
    days = c(10L, 0L, 10L, 0L, 10L, 8L, 8L,
             6L, 0L, 0L, 6L, 0L, 0L, 5L, 0L, 5L, 0L, 4L, 0L,
             5L, 0L, 0L, 0L, 0L, 0L, 4L, 0L),
    patients_per_department = c(2L, 2L, 1L, 1L, 1L,
                                3L, 3L, 2L, 2L, 2L,
                                6L, 2L))
  counts <- neoipcr:::.counts_withheld_decisions(x, "birth_weight")
  expect_equal(unname(as.logical(counts)), c(TRUE, FALSE))
  decisions <- neoipcr:::.row_withheld_decisions(
    x, "birth_weight", "patient_days", counts)
  expect_equal(unname(as.logical(decisions)), c(TRUE, FALSE))
})

test_that("the withheld side counts a department the reports share once", {
  # Department 1 holds 20 stay days in 500–999 g, 20 in 1000–1499 g, and 20 in
  # the rest; its patients give every part the report a narrowed import needs,
  # while the dayless patients elsewhere hold the counts' rule. 500–999 g
  # joins its 20 days with the rest's into one department of 40 days beside
  # 10, two departments short of the pooled rule; with 1000–1499 g withheld
  # too, the joined department's 60 days hold more than half of the side, so
  # both reports withhold their rows. Were the shared department's two sides
  # of the day read as two departments, the side would meet the rule at three
  # and leave 1000–1499 g printing its rows.
  x <- make_row_test_ds(
    1:11,
    birth_weights = c(700L, 1200L, 300L, 300L,
                      1200L, 1200L, 1200L, 700L, 700L, 700L, 700L,
                      1200L, 300L),
    days = c(20L, 20L, 20L, 10L,
             12L, 12L, 10L, 0L, 0L, 0L, 0L,
             0L, 0L),
    patients_per_department = c(3L, rep(1L, 10L)))
  counts <- neoipcr:::.counts_withheld_decisions(x, "birth_weight")
  expect_equal(unname(as.logical(counts)), c(FALSE, FALSE))
  decisions <- neoipcr:::.row_withheld_decisions(
    x, "birth_weight", "patient_days", counts)
  expect_equal(unname(as.logical(decisions)), c(TRUE, TRUE))
})

test_that("a part without a single day of the row is no withheld row and no candidate", {
  # The 1000–1499 g departments contribute patients but no stay days: the
  # half term fails 500–999 g alone, and the part with no day of the row is
  # neither forced by it nor chosen — it shows no department's figures.
  x <- make_row_test_ds(1:13,
                        birth_weights = c(rep(700L, 5), rep(1200L, 5), rep(300L, 3)),
                        days = c(80L, 10L, 10L, 10L, 5L,
                                 0L, 0L, 0L, 0L, 0L,
                                 0L, 0L, 0L))
  counts <- neoipcr:::.counts_withheld_decisions(x, "birth_weight")
  decisions <- neoipcr:::.row_withheld_decisions(
    x, "birth_weight", "patient_days", counts)
  expect_equal(unname(as.logical(decisions)), c(TRUE, FALSE))
})

test_that("withheld counts carry the rows over patient-days", {
  # Only two departments stand in the rest, so the counts' rule falls on
  # 500–999 g by the table order; its own row test passed, yet its days
  # stand with the parts that print no row, and the side meets the rule.
  x <- make_row_test_ds(1:12,
                        birth_weights = c(rep(700L, 5), rep(1200L, 5), rep(300L, 2)),
                        days = c(40L, 35L, 30L, 25L, 20L,
                                 40L, 35L, 30L, 25L, 20L,
                                 6L, 5L))
  counts <- neoipcr:::.counts_withheld_decisions(x, "birth_weight")
  expect_equal(unname(as.logical(counts)), c(TRUE, FALSE))
  decisions <- neoipcr:::.row_withheld_decisions(
    x, "birth_weight", "patient_days", counts)
  expect_equal(unname(as.logical(decisions)), c(TRUE, FALSE))
})

test_that("a report whose counts fell to the rule is never the only one withholding the rows", {
  # Two rest departments bring the counts' rule down on 500–999 g by the table
  # order, and its stay days alone meet the row rule — yet 1000–1499 g has a
  # denominator of the row too, and the empty rest prints nothing beside it:
  # a withheld report is never the only part not printing the row where
  # another part has a denominator of it, so 1000–1499 g withholds beside it
  # and the two parts' 300 days meet the rule together.
  x <- make_row_test_ds(1:12,
                        birth_weights = c(rep(700L, 5), rep(1200L, 5), rep(300L, 2)),
                        days = c(40L, 35L, 30L, 25L, 20L,
                                 40L, 35L, 30L, 25L, 20L,
                                 0L, 0L))
  counts <- neoipcr:::.counts_withheld_decisions(x, "birth_weight")
  expect_equal(unname(as.logical(counts)), c(TRUE, FALSE))
  decisions <- neoipcr:::.row_withheld_decisions(
    x, "birth_weight", "patient_days", counts)
  expect_equal(unname(as.logical(decisions)), c(TRUE, TRUE))
})

test_that("each division's rows are decided on their own denominators", {
  # One import, every gestational age 30+0 weeks: the birth-weight division
  # prints its rows on a rest of 3 departments meeting the rule, while the
  # gestational-age division has no rest at all, falls on its 28–31 weeks
  # with its counts, and withholds its rows with them.
  x <- make_row_test_ds(1:13,
                        birth_weights = c(rep(700L, 5), rep(1200L, 5), rep(300L, 3)),
                        days = c(40L, 35L, 30L, 25L, 20L,
                                 40L, 35L, 30L, 25L, 20L,
                                 30L, 20L, 10L))
  bw_counts <- neoipcr:::.counts_withheld_decisions(x, "birth_weight")
  expect_equal(unname(as.logical(neoipcr:::.row_withheld_decisions(
    x, "birth_weight", "patient_days", bw_counts))), c(FALSE, FALSE))
  ga_counts <- neoipcr:::.counts_withheld_decisions(x, "gestational_age")
  expect_equal(unname(as.logical(ga_counts)), c(TRUE, TRUE))
  expect_equal(unname(as.logical(neoipcr:::.row_withheld_decisions(
    x, "gestational_age", "patient_days", ga_counts))), c(TRUE, TRUE))
})

test_that("a side with patients but no day of the row completes of itself", {
  # The rest's three 300 g departments hold patients with 0 stay days, so the
  # withheld side shows no department's figures; §13.11.2 says such a part
  # makes no other part withhold it, so each part prints on its own test.
  x <- make_row_test_ds(1:13,
                        birth_weights = c(rep(700L, 5), rep(1200L, 5), rep(300L, 3)),
                        days = c(40L, 35L, 30L, 25L, 20L,
                                 40L, 35L, 30L, 25L, 20L,
                                 0L, 0L, 0L))
  counts <- neoipcr:::.counts_withheld_decisions(x, "birth_weight")
  decisions <- neoipcr:::.row_withheld_decisions(
    x, "birth_weight", "patient_days", counts)
  expect_equal(unname(as.logical(decisions)), c(FALSE, FALSE))
})

test_that("a department of open stays reads as no day and withholds no other part", {
  # Departments 11–13 carry patients but no surveillance end event, so
  # get_risk_time() gives them no row and .denominators_by_department() reads
  # them 0 patient-days, as the rate tables count them; the withheld side
  # shows no figures and completes, so 500–999 g and 1000–1499 g keep printing.
  x <- make_row_test_ds(1:13,
                        birth_weights = c(rep(700L, 5), rep(1200L, 5), rep(300L, 3)),
                        days = c(40L, 35L, 30L, 25L, 20L,
                                 40L, 35L, 30L, 25L, 20L,
                                 0L, 0L, 0L),
                        open_departments = 11:13)
  den <- neoipcr:::.division_denominators(x, "birth_weight")
  rest_11 <- den$patient_days[den$part == "rest" &
                                den$enrollment_department_key == 11L]
  expect_equal(rest_11, 0)
  counts <- neoipcr:::.counts_withheld_decisions(x, "birth_weight")
  decisions <- neoipcr:::.row_withheld_decisions(
    x, "birth_weight", "patient_days", counts)
  expect_equal(unname(as.logical(decisions)), c(FALSE, FALSE))
})

test_that("the division denominators carry the exposure day counts", {
  # The device, support, and factor days are denominators of the reports'
  # exposure tables, so the division frame carries every risk-time day count
  # and partitions it like the stay days. Each stay here holds its
  # department's number of human milk days, so 500–999 g stands at 1 + 2 + 3
  # + 4 + 5 and the rest at 11 + 12 + 13.
  x <- make_row_test_ds(1:13,
                        birth_weights = c(rep(700L, 5), rep(1200L, 5), rep(300L, 3)),
                        days = c(40L, 35L, 30L, 25L, 20L,
                                 40L, 35L, 30L, 25L, 20L,
                                 30L, 20L, 10L),
                        end_data_overrides = list(human_milk_days = 1L:13L))
  den <- neoipcr:::.division_denominators(x, "birth_weight")
  expect_true(all(neoipcr:::day_denominator_columns %in% names(den)))
  hm <- function(dept, part)
    den$human_milk_days[den$enrollment_department_key == dept &
                          den$part == part]
  expect_identical(hm(3L, "500–999 g"), 3L)
  # A department no patient of which falls in the part has no row of it.
  expect_identical(length(hm(6L, "500–999 g")), 0L)
  expect_identical(hm(11L, "rest"), 11L)

  # Every part's day count sums to the narrowed dataset's pooled one, and
  # per department the whole is its two parts plus the rest, over every day
  # count as over the stay days.
  c1 <- neoipcr:::.narrow_edition_import(
    x, neoipcr:::.reference_editions[["500–999 g"]])
  expect_equal(sum(den$human_milk_days[den$part == "500–999 g"]),
               get_risk_time(c1, use_cache = FALSE)$human_milk_days)
  whole <- get_risk_time(x, group_cols = "enrollment_department_key",
                         use_cache = FALSE)
  for (dept in seq_len(13L))
    for (column in neoipcr:::day_denominator_columns)
      expect_equal(sum(den[[column]][den$enrollment_department_key == dept]),
                   whole[[column]][whole$enrollment_department_key == dept])
})

test_that("a department of open stays reads its stay days as 0 and its unit days as none", {
  # Departments 11–13 hold patients but no surveillance end event:
  # `get_incidence_density_rates()` joins their stay days at 0, while the
  # device and usage tables show no figure at all for them — so their stay
  # days read 0 and every unit day count stands at none.
  x <- make_row_test_ds(1:13,
                        birth_weights = c(rep(700L, 5), rep(1200L, 5), rep(300L, 3)),
                        open_departments = 11:13)
  den <- neoipcr:::.division_denominators(x, "birth_weight")
  rest_11 <- den[den$part == "rest" & den$enrollment_department_key == 11L, ]
  expect_identical(rest_11$patient_days, 0L)
  for (column in neoipcr:::day_denominator_columns[-1L])
    expect_true(is.na(rest_11[[column]]))
})

test_that("a blank unit day field leaves its own stay out of the unit's days, as the device table reads them", {
  # Department 1's 1200 g stay leaves cvc_days blank: the part 1000–1499 g has
  # no other stay of the department and shows none, while the 700 g stay's 8
  # days stand in the whole and in the part 500–999 g, so the rest holds 0. The
  # stay days of both stand.
  x <- make_row_test_ds(1:3,
                        birth_weights = c(700L, 1200L, 300L, 300L),
                        days = rep(10L, 4L),
                        patients_per_department = c(2L, 1L, 1L),
                        end_data_overrides = list(
                          cvc_days = c(8L, NA_integer_, 0L, 0L)))
  den <- neoipcr:::.division_denominators(x, "birth_weight")
  cvc <- function(dept, part)
    den$cvc_days[den$enrollment_department_key == dept & den$part == part]
  expect_identical(cvc(1L, "500–999 g"), 8L)
  expect_true(is.na(cvc(1L, "1000–1499 g")))
  expect_identical(cvc(1L, "rest"), 0L)
  expect_equal(sum(den$patient_days[den$enrollment_department_key == 1L]),
               20L)
})

test_that("a blank support day field leaves its own stay out of the support's days, as the device blank does", {
  # Department 1's 1200 g stay leaves the members' days blank, so an import
  # derives blank support days for it too: the part 1000–1499 g shows none, as
  # over the device blank above, and the rest holds 0 beside the 700 g stay's 8
  # days. The stay days of both stand.
  x <- make_row_test_ds(1:3,
                        birth_weights = c(700L, 1200L, 300L, 300L),
                        days = rep(10L, 4L),
                        patients_per_department = c(2L, 1L, 1L),
                        end_data_overrides = list(
                          inv_days = c(8L, NA_integer_, 0L, 0L),
                          niv_days = c(0L, NA_integer_, 0L, 0L),
                          vs_days = c(8L, NA_integer_, 0L, 0L)))
  den <- neoipcr:::.division_denominators(x, "birth_weight")
  vs <- function(dept, part)
    den$vs_days[den$enrollment_department_key == dept & den$part == part]
  expect_identical(vs(1L, "500–999 g"), 8L)
  expect_true(is.na(vs(1L, "1000–1499 g")))
  expect_identical(vs(1L, "rest"), 0L)
  expect_equal(sum(den$patient_days[den$enrollment_department_key == 1L]),
               20L)
})

test_that("a shared department loses its exposure days part by part", {
  # Department 1 holds a 700 g and a 1200 g patient with 8 and 2 CVC days:
  # the whole's 10 stand with their patients' classes, and the department's
  # rest row keeps none, so a withheld rest cannot carry the classes' days.
  x <- make_row_test_ds(1:3,
                        birth_weights = c(700L, 1200L, 300L, 300L),
                        days = rep(10L, 4L),
                        patients_per_department = c(2L, 1L, 1L),
                        end_data_overrides = list(cvc_days = c(8L, 2L, 0L, 0L)))
  den <- neoipcr:::.division_denominators(x, "birth_weight")
  cvc <- function(dept, part)
    den$cvc_days[den$enrollment_department_key == dept & den$part == part]
  expect_identical(cvc(1L, "500–999 g"), 8L)
  expect_identical(cvc(1L, "1000–1499 g"), 2L)
  expect_identical(cvc(1L, "rest"), 0L)
  expect_identical(cvc(2L, "rest"), 0L)
  expect_identical(sum(den$cvc_days[den$enrollment_department_key == 1L]), 10L)
})

test_that("a department the dataset's own options drop stands in no rest", {
  # The dataset's options serve it as far as the 26th of January; the stay
  # of department 13 ends on the 27th, so no report over this dataset prints
  # the department, and §13.11.2 counts the withholding as the dataset it
  # covers does: the rest, the whole the parts are cut from, must not hold
  # its day either — every rest department that remains is one of the twelve.
  x <- make_row_test_ds(1:13,
                        birth_weights = c(rep(700L, 5), rep(1200L, 5),
                                          rep(300L, 3)))
  x$metadata$dataset_options$surveillance_end_to <- as.Date("2024-01-26")
  den <- neoipcr:::.division_denominators(x, "birth_weight")
  rest <- den[den$part == "rest", ]
  expect_false(13L %in% rest$enrollment_department_key)
  expect_identical(sort(unique(as.integer(rest$enrollment_department_key))),
                   1:12)
})

# The subtraction read on the row rule: the overall report's row less the
# printed parts' gives back the non-printing side, so that side may never
# stand short of the pooled rule while a report with a denominator of the row
# still prints it — the leak the rule exists to close. Checked over three
# illustrative fixtures and twenty-five random day tables.
test_that("the withheld side meets the rule, shows no department's figures, or the reports with a denominator are spent", {
  fixtures <- list(
    make_row_test_ds(1:13,
                     birth_weights = c(rep(700L, 5), rep(1200L, 5), rep(300L, 3)),
                     days = c(40L, 35L, 30L, 25L, 20L, 40L, 35L, 30L, 25L, 20L,
                              30L, 20L, 10L)),
    make_row_test_ds(1:13,
                     birth_weights = c(rep(700L, 5), rep(1200L, 5), rep(300L, 3)),
                     days = c(18L, 16L, 2L, 2L, 2L, 19L, 9L, 5L, 4L, 3L,
                              70L, 10L, 10L)),
    make_row_test_ds(1:13,
                     birth_weights = c(rep(700L, 5), rep(1200L, 5), rep(300L, 3)),
                     days = c(40L, 35L, 30L, 25L, 20L, 40L, 35L, 30L, 25L, 20L,
                              0L, 0L, 0L)))
  withr::local_seed(20261210L)
  for (i in seq_len(25L))
    fixtures[[length(fixtures) + 1L]] <- make_row_test_ds(
      1:13,
      birth_weights = c(rep(700L, 5), rep(1200L, 5), rep(300L, 3)),
      days = sample(0:90L, 13L, replace = TRUE))
  for (x in fixtures) {
    counts <- neoipcr:::.counts_withheld_decisions(x, "birth_weight")
    decisions <- neoipcr:::.row_withheld_decisions(
      x, "birth_weight", "patient_days", counts)
    den <- neoipcr:::.division_denominators(x, "birth_weight")
    side <- den$patient_days[den$part == "rest"]
    for (name in names(decisions))
      if (decisions[[name]])
        side <- c(side, den$patient_days[den$part == name])
    side <- side[side > 0]
    printing <- vapply(neoipcr:::.division_names("birth_weight"),
                       function(name) sum(den$patient_days[den$part == name]),
                       numeric(1)) > 0 &
       !decisions[neoipcr:::.division_names("birth_weight")]
    # A side with no day of the row shows no department's figures, which the
    # zero-denominator sentence of §13.11.2 holds of a part's row alike.
    expect_true(length(side) == 0L ||
                neoipcr:::.passes_department_test(side) ||
                !any(printing))
  }
})

test_that("the counts' side counts a department in the rest and a withheld part once", {
  # Department 2 holds both the only 1000–1499 g patient and an unrecorded
  # one, so it stands in the rest and in the withheld part at once; the rest
  # of department 3 makes two departments in all on the withheld side, short
  # of the three the counts' rule needs. Counting department 2 twice would
  # read the side as complete and leave the 500–999 g report printing.
  x <- make_row_test_ds(1:7,
                        birth_weights = c(700L, 1200L, NA_integer_, NA_integer_,
                                          700L, 700L, 700L, 700L),
                        patients_per_department = c(1L, 2L, 1L, 1L, 1L, 1L, 1L))
  counts <- neoipcr:::.counts_withheld_decisions(x, "birth_weight")
  expect_equal(unname(as.logical(counts)), c(TRUE, TRUE))
})

test_that("the figure's side counts a department in the rest and a withheld part once", {
  # The same shape over the birth-weight figure's own denominators: a 1000–
  # 1499 g department also holds a 1900 g patient, which carries the figure
  # and falls into the rest; with department 3 the withheld side stands at
  # two departments again, and the 500–999 g figure must fall with them.
  x <- make_row_test_ds(1:7,
                        birth_weights = c(700L, 1200L, 1900L, 1900L,
                                          700L, 700L, 700L, 700L),
                        patients_per_department = c(1L, 2L, 1L, 1L, 1L, 1L, 1L))
  decisions <- neoipcr:::.figure_withheld_decisions(
    x, "birth_weight", "birth_weight",
    c("500–999 g" = FALSE, "1000–1499 g" = FALSE))
  expect_equal(unname(as.logical(decisions)), c(TRUE, TRUE))
})

test_that("a withheld report whose side meets the rule is never the only part not printing", {
  # The 1000–1499 g part holds three departments with CVC days and meets the
  # pooled rule on its own, but the report is unpublished and the rest holds
  # no day: it would be the only part not printing while the 500–999 g report
  # still has a denominator, and the overall row less that one gives these
  # days back — so the joint rule draws the 500–999 g report in and both
  # withhold, although the single part alone already met the rule.
  x <- make_row_test_ds(1:11,
                        birth_weights = c(rep(700L, 5), rep(1200L, 3), rep(300L, 3)),
                        end_data_overrides = list(
                          cvc_days = c(10L, 10L, 10L, 10L, 10L,
                                       20L, 20L, 20L, 0L, 0L, 0L)))
  counts <- neoipcr:::.counts_withheld_decisions(x, "birth_weight")
  decisions <- neoipcr:::.unit_withheld_decisions(
    x, "birth_weight", "cvc", counts)
  expect_equal(unname(as.logical(decisions$whole)), c(TRUE, TRUE))
  expect_equal(unname(as.logical(decisions$exposure)), c(TRUE, TRUE))
})

test_that("the exposure choice ranks the reports by the days the stays state, a blank leaving its own stay alone", {
  # Department 1's one stay carries a blank count, which leaves the 60
  # antibiotic days of its other standing: 125 in the 500–999 g report against
  # the 1000–1499 g report's 75. The rest's days meet the pooled rule, but its
  # exposed patients stand short, so only the exposure choice runs, and it draws
  # in the smaller, 1000–1499 g. Without department 1's 60 days, 500–999 g would
  # be the smaller, with 65.
  x <- make_row_test_ds(1:14,
                        birth_weights = c(rep(700L, 6), rep(1200L, 7),
                                          rep(300L, 77)),
                        patients_per_department =
                          c(2L, rep(1L, 4), 2L, 2L, rep(1L, 3),
                            40L, 35L, 1L, 1L),
                        end_data_overrides = list(ab_days = c(
                          60L, NA_integer_, 25L, 20L, 20L, 0L,
                          15L, 15L, 15L, 10L, 20L, 0L, 0L,
                          rep(1L, 40), rep(1L, 35), 10L, 10L)))
  counts <- neoipcr:::.counts_withheld_decisions(x, "birth_weight")
  decisions <- neoipcr:::.unit_withheld_decisions(
    x, "birth_weight", "ab", counts)
  expect_equal(unname(as.logical(decisions$whole)), c(FALSE, FALSE))
  expect_equal(unname(as.logical(decisions$exposure)), c(FALSE, TRUE))
})
