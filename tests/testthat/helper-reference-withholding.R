# Fixtures for the row rule of API-DESIGN.md §13.11.2 over the patient-days
# denominator: one patient per department by default, its birth weight and
# the days of its stay given, its gestational age 30+0 weeks by default;
# `patients_per_department` raises the count, a `days` or `birth_weights` of
# the number of stays then standing per stay and one of the number of
# departments per department, every stay of the department carrying its
# value; `end_data_overrides` replaces a day count of the completed forms,
# each given per stay, and `open_departments` leaves a department's patients
# with no surveillance end event, hence no risk time. The 700 g departments
# stand in 500–999 g, the 1200 g ones in 1000–1499 g, and
# the 300 g ones in the birth-weight rest; three rest departments keep the
# counts' rule met, so only the row rule decides what the parts withhold.
make_row_test_ds <- function(departments,
                             birth_weights,
                             days = rep(10L, length(departments)),
                             gest_texts = rep("30+0", length(departments)),
                             patients_per_department =
                               rep(1L, length(departments)),
                             end_data_overrides = list(),
                             open_departments = integer(0)) {
  n <- sum(patients_per_department)
  patient_departments <- rep(departments, times = patients_per_department)
  stay_weights <-
    if (length(birth_weights) == n)
      birth_weights
    else
      rep(birth_weights, times = patients_per_department)
  stay_days <-
    if (length(days) == n)
      days
    else
      rep(days, times = patients_per_department)
  patients <- make_test_patients(
    n = n,
    department_key = patient_departments,
    hospital_key = patient_departments,
    country_key = patient_departments,
    world_bank_class_key = patient_departments,
    birth_weight = stay_weights,
    gest_age = rep(gest_texts, times = patients_per_department))
  enrollments <- make_test_enrollments(
    n = n,
    patient_keys = seq_len(n),
    department_key = patient_departments,
    hospital_key = patient_departments,
    country_key = patient_departments,
    world_bank_class_key = patient_departments)
  adm_events <- make_test_events(
    n = n, enrollment_keys = seq_len(n),
    patient_keys = seq_len(n),
    event_type_keys = rep("adm", n))
  closed <- which(!patient_departments %in% open_departments)
  end_events <- make_test_events(
    n = length(closed), enrollment_keys = closed,
    patient_keys = closed,
    event_type_keys = rep("end", length(closed)))
  end_events$event_key <- n + seq_len(length(closed))
  end_events$occurredAt <- as.Date("2024-01-15") + seq_len(length(closed)) - 1L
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
    surveillanceEndData = do.call(
      make_test_surveillance_end_data,
      c(list(end_events$event_key, patient_days = stay_days[closed]),
        end_data_overrides)),
    eventNotes = make_test_event_notes(all_events$event_key[1:2]))
}

# `x` with the stays of `department` recorded under none. It lacks the table of
# departments too, by which the filter of every build drops such a stay.
without_department <- function(x, department) {
  x$enrollments$department_key[
    x$enrollments$department_key %in% department] <- NA_integer_
  x$metadata$departments <- NULL
  neoipcr:::new_cache(x)
}
