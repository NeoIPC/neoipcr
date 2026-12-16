# The surgery table of operated infants: the share of patients operated on
# and the operations per patient operated on, their intervals, the operating
# departments' quartiles, and the dataset's surgical counts (API design
# §13.9).

# A dataset of departments with patients and surgical procedures: one stay
# per patient; patient 1 of a department holds the department's procedures
# beyond the first of each operated infant, so the first `dept_operated[d]`
# patients of department `d` are the ones operated on. `op_codes` cycles
# through the forms' main codes.
make_surgery_ds <- function(dept_pats, dept_operated, dept_ops,
                            op_codes = "PAM.MK.AA") {
  stopifnot(all(dept_operated <= dept_pats), all(dept_ops >= dept_operated),
            all(ifelse(dept_ops > 0, dept_operated >= 1, TRUE)))
  n_depts <- length(dept_pats)
  patient_key <- unlist(lapply(seq_len(n_depts), function(d)
    seq(sum(dept_pats[seq_len(d - 1L)]) + 1L, sum(dept_pats[seq_len(d)]))))
  dept_of_patient <- rep(seq_len(n_depts), times = dept_pats)

  # One admission and one surveillance-end form per stay; the procedures
  # follow, the first operated patient carrying the surplus.
  event_type_keys <- character(0)
  enrollment_keys <- integer(0)
  patient_keys <- integer(0)
  dept_of_event <- integer(0)
  pro_positions <- integer(0)
  pro_patient <- integer(0)
  event_key <- 0L
  for (d in seq_len(n_depts)) {
    pats <- patient_key[dept_of_patient == d]
    for (p in pats) {
      event_key <- event_key + 1L
      event_type_keys <- c(event_type_keys, "adm")
      enrollment_keys <- c(enrollment_keys, p)
      patient_keys <- c(patient_keys, p)
      dept_of_event <- c(dept_of_event, d)
      event_key <- event_key + 1L
      event_type_keys <- c(event_type_keys, "end")
      enrollment_keys <- c(enrollment_keys, p)
      patient_keys <- c(patient_keys, p)
      dept_of_event <- c(dept_of_event, d)
    }
    if (dept_ops[d] > 0) {
      ops <- dept_ops[d] - (dept_operated[d] - 1L)
      operated_patients <- pats[seq_len(dept_operated[d])]
      for (j in seq_along(operated_patients)) {
        n_here <- if (j == 1) ops else 1L
        for (k in seq_len(n_here)) {
          event_key <- event_key + 1L
          event_type_keys <- c(event_type_keys, "pro")
          enrollment_keys <- c(enrollment_keys, operated_patients[j])
          patient_keys <- c(patient_keys, operated_patients[j])
          dept_of_event <- c(dept_of_event, d)
          pro_positions <- c(pro_positions, event_key)
          pro_patient <- c(pro_patient, operated_patients[j])
        }
      }
    }
  }
  adm_keys <- which(event_type_keys == "adm")
  end_keys <- which(event_type_keys == "end")

  md <- read_test_metadata(
    dataset_options = dhis2_dataset_options(
      include_department = "full", include_country = "full"))
  md$departments      <- make_test_metadata_departments(n_depts)
  md$hospitals        <- make_test_metadata_hospitals(n_depts)
  md$countries        <- make_test_metadata_countries(n_depts)
  md$worldBankClasses <- make_test_metadata_wb_classes(n_depts)
  md$eventTypes       <- make_test_metadata_event_types()
  md$dataset_options  <- dhis2_dataset_options(
    include_department = "full",
    include_country    = "full",
    include_patient    = "full",
    include_enrollment = "full",
    include_event      = "full")

  make_test_ds(
    metadata = md,
    patients = make_test_patients(
      length(patient_key), department_key = dept_of_patient,
      birth_weight = rep(1200L, length(patient_key)),
      gest_age = rep("30+0", length(patient_key)),
      total_gestation_days = rep(210L, length(patient_key))),
    enrollments = make_test_enrollments(
      length(patient_key), patient_keys = patient_key,
      department_key = dept_of_patient,
      enrolledAt = rep(as.Date("2024-01-01"), length(patient_key))),
    events = make_test_events(
      n = length(event_type_keys),
      enrollment_keys = enrollment_keys, patient_keys = patient_keys,
      event_type_keys = event_type_keys,
      occurredAt = rep(as.Date("2024-01-10"), length(event_type_keys)),
      department_key = dept_of_event),
    admissionData = make_test_admission_data(adm_keys),
    surveillanceEndData = make_test_surveillance_end_data(
      end_keys, patient_days = rep(100L, length(end_keys))),
    surgeryData = make_test_surgery_data(
      pro_positions,
      main_procedure_code = rep_len(op_codes, length(pro_positions))))
}

test_that("the surgery table lists the overall row and every group with the
           two measures", {
  tab <- get_surgery_rate_table(make_calc_test_ds(), use_cache = FALSE)
  expect_true(all(c(
    "pro_cat", "n_patients", "n_patients_operated", "n_operations",
    "pooled_share", "ci_lower_share", "ci_upper_share",
    "pooled_operations", "ci_lower_operations", "ci_upper_operations") %in%
    names(tab)))
  # The fixed vocabulary: the overall row first, then the eight groups,
  # each even where the dataset holds no procedure of it.
  expect_identical(as.character(tab$pro_cat),
                   c("overall", as.character(neoipcr:::.procedure_group_levels)))
  # The fixture: three patients, one inguinal hernia repair on one of them.
  overall <- tab[tab$pro_cat == "overall", ]
  expect_equal(overall$n_patients, 3L)
  expect_equal(overall$n_patients_operated, 1L)
  expect_equal(overall$n_operations, 1L)
  # The share of infants operated on over all patients, on its exact
  # Clopper-Pearson bounds: the dataset edition's share counts every
  # patient once, so its design effect is 1 (§13.1.4, item 4).
  expect_equal(overall$pooled_share, 100 / 3)
  cp <- neoipcr:::.clopper_pearson_ci(1L, 3L, scale = 100)
  expect_equal(overall$ci_lower_share, cp$lower)
  expect_equal(overall$ci_upper_share, cp$upper)
  # The operations per infant operated on, on the gamma interval; the
  # single operated patient stands in for one effective operation. Its raw
  # lower limit falls below the one operation the measure can never drop
  # under, so the table cuts it there (§13.1.4).
  expect_equal(overall$pooled_operations, 1)
  g <- neoipcr:::.gamma_rate_ci(1L, 1L)
  expect_lt(g$lower, 1)
  expect_equal(overall$ci_lower_operations, 1)
  expect_equal(overall$ci_upper_operations, g$upper)
  # The group of the procedure carries the same figures; the other groups
  # stand at no infant operated on, a share of 0 whose upper limit the
  # dataset's own table keeps, and no operations figure over none.
  hernia <- tab[tab$pro_cat == "inguinal_umbilical_hernia_repair", ]
  expect_equal(hernia$n_patients_operated, 1L)
  expect_equal(hernia$n_operations, 1L)
  neuro <- tab[tab$pro_cat == "neurosurgery", ]
  expect_equal(neuro$n_patients, 3L)
  expect_equal(neuro$n_patients_operated, 0L)
  expect_equal(neuro$n_operations, 0L)
  expect_equal(neuro$pooled_share, 0)
  expect_equal(neuro$ci_lower_share, 0)
  expect_gt(neuro$ci_upper_share, 0)
  expect_identical(neuro$pooled_operations, NA_real_)
  expect_identical(neuro$ci_lower_operations, NA_real_)
})

test_that("a share of more infants operated on than patients stands without
           an interval", {
  # A surgically treated infant missing from the patient table cannot be
  # a patient of the risk population; the postfilter cascade would prune
  # its records, so only a hand-built or hand-edited dataset reaches the
  # builder this way. Its counts disagree, and the Clopper-Pearson bound
  # is a bound for a part over its whole: the row stands, with the
  # interval empty rather than an error out of a bound that cannot hold.
  ds <- make_surgery_ds(c(2L, 2L), c(2L, 2L), c(2L, 2L))
  ds$patients <- ds$patients[1L, ]
  tab <- get_surgery_rate_table(ds, use_cache = FALSE)
  overall <- tab[tab$pro_cat == "overall", ]
  expect_equal(overall$n_patients, 1L)
  expect_equal(overall$n_patients_operated, 4L)
  expect_true(is.na(overall$ci_lower_share))
  expect_true(is.na(overall$ci_upper_share))
})

test_that("a procedure's group row counts it under the classifier's group", {
  # An approach code alone places its procedure in the approach's group,
  # so the table holds two non-empty group rows beside the overall one.
  ds <- make_surgery_ds(c(4L, 4L), c(1L, 1L), c(1L, 1L),
                        op_codes = c("MAA.FA.AA", "PAM.MK.AA"))
  tab <- get_surgery_rate_table(ds, use_cache = FALSE)
  expect_equal(tab$n_operations[tab$pro_cat == "neurosurgery"], 1L)
  expect_equal(tab$n_patients_operated[tab$pro_cat == "neurosurgery"], 1L)
  expect_equal(tab$n_operations[tab$pro_cat == "inguinal_umbilical_hernia_repair"],
               1L)
  overall <- tab[tab$pro_cat == "overall", ]
  expect_equal(overall$n_patients, 8L)
  expect_equal(overall$n_patients_operated, 2L)
  expect_equal(overall$n_operations, 2L)
})

test_that("departments without a surgical procedure stay out of the
           quartiles", {
  # Six departments operate, one does not; the non-operating department's
  # zeros would drag the quartiles down if it entered them.
  ds <- make_surgery_ds(
    dept_pats = rep(10L, 7L),
    dept_operated = c(1L, 2L, 3L, 4L, 5L, 6L, 0L),
    dept_ops = c(1L, 2L, 3L, 4L, 5L, 6L, 0L))
  ref <- get_ref_surgery_rate_table(ds, use_cache = FALSE)
  overall <- ref[ref$pro_cat == "overall", ]
  # The share's quartiles stand on the six operating departments alone:
  # their rates 10 to 60 per hundred, not the seven with a zero.
  expect_equal(overall$quartile_departments_share, 6L)
  rates <- c(10, 20, 30, 40, 50, 60)
  q <- stats::quantile(rates, probs = neoipcr:::quartile_probs, names = FALSE)
  expect_equal(overall$q1_share, q[1])
  expect_equal(overall$q2_share, q[2])
  expect_equal(overall$q3_share, q[3])
  # The operations' quartiles take the departments with at least five
  # infants operated on in the group: the last two.
  expect_equal(overall$quartile_departments_operations, 2L)
  expect_identical(overall$q1_operations, NA_real_)
})

test_that("a department enters the share's quartiles at five infants and the
           operations' at five infants operated on", {
  ds <- make_surgery_ds(
    dept_pats = c(4L, 6L, 6L, 6L, 6L),
    dept_operated = c(3L, 4L, 5L, 5L, 6L),
    dept_ops = c(5L, 6L, 7L, 5L, 6L))
  ref <- get_ref_surgery_rate_table(ds, use_cache = FALSE)
  overall <- ref[ref$pro_cat == "overall", ]
  # The first department stands below the five infants; the second leaves
  # the operations' quartiles with its four infants operated on.
  expect_equal(overall$quartile_departments_share, 4L)
  expect_equal(overall$quartile_departments_operations, 3L)
  # Too few enter either, so neither row shows its quartiles or intervals.
  expect_identical(overall$q1_share, NA_real_)
  expect_identical(overall$q1_operations, NA_real_)
  expect_identical(overall$q2_ci_lower_share, NA_real_)
  expect_identical(overall$q1_ci_upper_operations, NA_real_)
})

test_that("the quartile points and their interval rank one set of
           departments: zeros of a group row enter, and a department left
           without patients in it leaves", {
  # Seven departments, six infants each: two of them repair inguinal hernia
  # in three of their infants each, one in a single infant, three operate
  # one neurosurgery apiece, and one repairs hernia in two of its infants
  # besides a neurosurgery in a third. All seven clear the entry minimum of
  # five patients and enter the hernia row's quartiles: the three zeros of
  # the neurosurgery-only departments are the lowest ranks, and the
  # department at two of six stands at the upper rank of the Q1 interval.
  # The neurosurgery row counts the same seven departments and shows
  # nothing: its pooled share of four over forty-two gives one operation in
  # more infants than the entering departments' median denominator. When
  # the dataset loses the department that repairs hernia in two of its
  # infants besides its neurosurgery, the surgery counts keep its
  # procedures but the risk population leaves it no denominator, it drops
  # out of both rows, and the points and their order-statistic interval
  # stand over the remaining six departments.
  ds <- make_surgery_ds(
    dept_pats = rep(6L, 7L),
    dept_operated = c(3L, 3L, 1L, 1L, 1L, 1L, 3L),
    dept_ops = c(3L, 3L, 1L, 1L, 1L, 1L, 3L),
    op_codes = c(rep("PAM.MK.AA", 7L), rep("MAA.FA.AA", 3L),
                 "PAM.MK.AA", "PAM.MK.AA", "MAA.FA.AA"))
  ref <- get_ref_surgery_rate_table(ds, use_cache = FALSE)
  hernia <- ref[ref$pro_cat == "inguinal_umbilical_hernia_repair", ]
  neuro <- ref[ref$pro_cat == "neurosurgery", ]
  expect_equal(hernia$quartile_departments_share, 7L)
  # The three zero shares are the lowest ranks: they stand in the points.
  q7 <- stats::quantile(c(0, 0, 0, 1, 2, 3, 3) / 6 * 100,
                        probs = neoipcr:::quartile_probs, names = FALSE)
  expect_equal(hernia$q1_share, q7[1])
  expect_equal(hernia$q2_share, q7[2])
  expect_equal(hernia$q3_share, q7[3])
  # The note's counts enter that same set: the three neurosurgery-only
  # departments stand in the hernia row's denominator at their 0, so seven
  # departments enter the hernia interval and three of them recorded none.
  # Dropping the departments that never operated the group from the
  # denominator would leave four and no zero.
  expect_equal(hernia$entering_departments_share, 7L)
  expect_equal(hernia$zero_departments_share, 3L)
  ci7 <- neoipcr:::.order_statistic_quartile_ci(
    c(0L, 0L, 0L, 1L, 2L, 3L, 3L), rep(6L, 7L), multiplier = 100)
  expect_equal(hernia$q1_ci_lower_share, ci7$q1_ci_lower)
  expect_equal(hernia$q1_ci_upper_share, ci7$q1_ci_upper)
  expect_equal(hernia$q2_ci_lower_share, ci7$q2_ci_lower)
  expect_equal(hernia$q2_ci_upper_share, ci7$q2_ci_upper)
  expect_equal(hernia$q3_ci_lower_share, ci7$q3_ci_lower)
  expect_equal(hernia$q3_ci_upper_share, ci7$q3_ci_upper)
  # The neurosurgery row takes the three hernia-only departments at their 0
  # too, seven in all; it stays hidden on the display test above.
  expect_equal(neuro$quartile_departments_share, 7L)
  expect_identical(neuro$q1_share, NA_real_)

  # The department that repairs hernia in two of its infants besides its
  # neurosurgery now operates without patients: the surgery counts keep
  # its procedures, the risk population no longer counts its infants, and
  # its share is undefined.
  ds$patients <- ds$patients[ds$patients$patient_key <= 36L, ]
  ref2 <- get_ref_surgery_rate_table(ds, use_cache = FALSE)
  hernia2 <- ref2[ref2$pro_cat == "inguinal_umbilical_hernia_repair", ]
  neuro2 <- ref2[ref2$pro_cat == "neurosurgery", ]
  expect_equal(hernia2$quartile_departments_share, 6L)
  q6 <- stats::quantile(c(0, 0, 0, 1, 3, 3) / 6 * 100,
                        probs = neoipcr:::quartile_probs, names = FALSE)
  expect_equal(hernia2$q1_share, q6[1])
  expect_equal(hernia2$q2_share, q6[2])
  expect_equal(hernia2$q3_share, q6[3])
  ci6 <- neoipcr:::.order_statistic_quartile_ci(
    c(0L, 0L, 0L, 1L, 3L, 3L), rep(6L, 6L), multiplier = 100)
  expect_equal(hernia2$q1_ci_lower_share, ci6$q1_ci_lower)
  expect_equal(hernia2$q1_ci_upper_share, ci6$q1_ci_upper)
  expect_equal(hernia2$q2_ci_lower_share, ci6$q2_ci_lower)
  expect_equal(hernia2$q2_ci_upper_share, ci6$q2_ci_upper)
  expect_equal(hernia2$q3_ci_lower_share, ci6$q3_ci_lower)
  expect_equal(hernia2$q3_ci_upper_share, ci6$q3_ci_upper)
  # The dropping department stood at the Q1 interval's upper rank and near
  # the median's: its leaving widens that interval and moves the median, so
  # the six's reading is not the seven's and the drop out above is not
  # vacuous.
  expect_gt(hernia2$q1_ci_upper_share, hernia$q1_ci_upper_share)
  expect_lt(hernia2$q2_share, hernia$q2_share)
  expect_equal(neuro2$quartile_departments_share, 6L)
  expect_identical(neuro2$q1_share, NA_real_)
})

test_that("the quartile gate is the engine's strict test on the entering
           departments", {
  # The rounded gate drops what the shared rule shows: five departments of
  # five patients each hold one operated infant, the sixth of nine holds
  # two, the pooled share of seven over thirty-four stands at 20.6, and
  # the entering departments' median of five infants passes the strict
  # test of the 4.86 infants in which it gives one operation.
  ds <- make_surgery_ds(
    dept_pats = c(5L, 5L, 5L, 5L, 5L, 9L),
    dept_operated = c(1L, 1L, 1L, 1L, 1L, 2L),
    dept_ops = c(1L, 1L, 1L, 1L, 1L, 2L))
  ref <- get_ref_surgery_rate_table(ds, use_cache = FALSE)
  overall <- ref[ref$pro_cat == "overall", ]
  expect_equal(overall$quartile_departments_share, 6L)
  expect_false(is.na(overall$q1_share))
  expect_equal(overall$q1_share, 20)
  expect_equal(overall$q3_share, 20)
})

test_that("the quartiles' intervals are the order-statistic ones", {
  # Twenty operating departments of a hundred patients each, one operated
  # infant more than the last: the quartiles' intervals run between the
  # rates of two departments, from the innermost ranks whose binomial
  # tails hold at most 2.5% (§13.1.4, item 1).
  ds <- make_surgery_ds(
    dept_pats = rep(100L, 20L),
    dept_operated = seq_len(20L),
    dept_ops = seq_len(20L))
  ref <- get_ref_surgery_rate_table(ds, use_cache = FALSE)
  overall <- ref[ref$pro_cat == "overall", ]
  expect_equal(overall$quartile_departments_share, 20L)
  rates <- seq_len(20L)
  q <- stats::quantile(rates, probs = neoipcr:::quartile_probs, names = FALSE)
  expect_equal(overall$q1_share, q[1])
  ci <- neoipcr:::.order_statistic_quartile_ci(
    seq_len(20L), rep(100L, 20L), multiplier = 100)
  expect_equal(overall$q1_ci_lower_share, ci$q1_ci_lower)
  expect_equal(overall$q1_ci_upper_share, ci$q1_ci_upper)
  # A quartile's point stands between the two ranks bounding its interval.
  expect_gte(overall$q2_share, overall$q2_ci_lower_share)
  expect_lte(overall$q2_share, overall$q2_ci_upper_share)
  expect_gte(overall$q2_operations, overall$q2_ci_lower_operations)
  expect_lte(overall$q2_operations, overall$q2_ci_upper_operations)
  # The operations' quartiles: sixteen departments enter at their five
  # infants operated on; every department operates once per infant
  # operated on, so the point quartiles stand at 1 and Q1's lower limit
  # rests on the lowest rank and stays open.
  expect_equal(overall$quartile_departments_operations, 16L)
  expect_equal(overall$q1_operations, 1)
  expect_equal(overall$q2_operations, 1)
  expect_identical(overall$q1_ci_lower_operations, NA_real_)
  # The operations note: no department's ratio stands at 0 (every department
  # operates once per infant operated on, so the first quartile needs no zero
  # note), and the sixteen that enter the interval are the note's entering
  # count. Pinning the values, not just their presence: a share note read
  # through here, or the entering count swapped with the quartile count, would
  # move these.
  expect_equal(overall$zero_departments_operations, 0L)
  expect_equal(overall$entering_departments_operations, 16L)
})

test_that("with at least eight degrees of freedom the operations measure keeps
           its own design effect", {
  # Nine departments of two patients each, both operated on, three
  # operations to a department: eighteen patients operated on stand at
  # the rate of two or one operation apiece, an own effect resting on
  # seventeen degrees of freedom and standing below the fallback of one
  # effective operation per patient operated on. At eight degrees of
  # freedom or more the figure keeps its own, however the fallback
  # stands above it (§13.1.4, item 4).
  ds <- make_surgery_ds(rep(2L, 9L), rep(2L, 9L), rep(3L, 9L))
  de <- neoipcr:::.design_effect(rep(c(2, 1), 9L), rep(1, 18L),
                                 family = "poisson")
  fallback <- 27 / 18
  expect_identical(de$status, "ok")
  expect_gte(de$df, 8)
  expect_lt(de$effect, fallback)
  tab <- get_surgery_rate_table(ds, use_cache = FALSE)
  overall <- tab[tab$pro_cat == "overall", ]
  expect_equal(overall$n_patients_operated, 18L)
  expect_equal(overall$n_operations, 27L)
  g <- neoipcr:::.gamma_rate_ci(27 / de$effect, 18 / de$effect, multiplier = 1)
  expect_equal(overall$ci_upper_operations, g$upper)
  expect_equal(overall$ci_lower_operations, max(1, g$lower))
  # The effective count the flags test, the degrees of freedom the interval
  # takes, and the flag they drive: a raw n_operations in place of the
  # operations over the effect would leave the limits above unchanged, since
  # they divide the same counts by the same effect. Eighteen patients
  # operated on give seventeen degrees of freedom, at or above eight, so the
  # figure keeps its own effect and its flag reads not sparse.
  expect_equal(overall$ci_df_operations, 17)
  expect_equal(overall$effective_value_operations, 27 / de$effect)
  expect_identical(overall$df_low_operations, FALSE)
  expect_false(overall$sparse_data_operations)
})

test_that("below eight degrees of freedom the operations measure takes its
           own effect when that is the larger", {
  # Three patients operated on in one department, the first carrying ten
  # operations: the operations concentrate in one patient, so the own
  # effect far exceeds the fallback of one effective operation per
  # patient operated on. On two degrees of freedom, below eight, the
  # figure takes the larger of the two, so that no interval falls below
  # the figure's own estimate (§13.1.4, item 4).
  ds <- make_surgery_ds(3L, 3L, 12L)
  de <- neoipcr:::.design_effect(c(10, 1, 1), rep(1, 3L), family = "poisson")
  fallback <- 12 / 3
  expect_identical(de$status, "ok")
  expect_lt(de$df, 8)
  expect_gt(de$effect, fallback)
  tab <- get_surgery_rate_table(ds, use_cache = FALSE)
  overall <- tab[tab$pro_cat == "overall", ]
  g <- neoipcr:::.gamma_rate_ci(12 / de$effect, 3 / de$effect, multiplier = 1)
  expect_equal(overall$ci_upper_operations, g$upper)
  expect_equal(overall$ci_lower_operations, max(1, g$lower))
  # Below eight degrees of freedom the larger of the two effects takes the
  # interval, and here that is the own effect; the flag still tests the figure's
  # own degrees of freedom. Three patients operated on give two degrees of
  # freedom, below eight. The fallback's divisor, or a raw count, would move
  # the effective count and the degrees of freedom below.
  expect_equal(overall$ci_df_operations, 2)
  expect_equal(overall$effective_value_operations, 12 / de$effect)
  expect_identical(overall$df_low_operations, TRUE)
  expect_true(overall$sparse_data_operations)
})

test_that("below eight degrees of freedom the operations measure takes the
           fallback when that is the larger", {
  # Four departments of two patients each, both operated on, three
  # operations to a department: the patients stand at two and one
  # operation apiece, an own effect resting on seven degrees of freedom,
  # below eight, and standing below the fallback of one and a half
  # effective operations per patient operated on. The larger of the two
  # is the fallback (§13.1.4, item 4).
  ds <- make_surgery_ds(rep(2L, 4L), rep(2L, 4L), rep(3L, 4L))
  de <- neoipcr:::.design_effect(rep(c(2, 1), 4L), rep(1, 8L),
                                 family = "poisson")
  fallback <- 12 / 8
  expect_identical(de$status, "ok")
  expect_lt(de$df, 8)
  expect_lt(de$effect, fallback)
  tab <- get_surgery_rate_table(ds, use_cache = FALSE)
  overall <- tab[tab$pro_cat == "overall", ]
  g <- neoipcr:::.gamma_rate_ci(12 / fallback, 8 / fallback, multiplier = 1)
  expect_equal(overall$ci_upper_operations, g$upper)
  expect_equal(overall$ci_lower_operations, max(1, g$lower))
})

test_that("the operations fallback row flags the count its interval takes and
           its own degrees of freedom", {
  # The fixture of the test above: eight patients operated on hold twelve
  # operations, the own effect below the fallback of one and a half effective
  # operations on seven degrees of freedom, so the interval divides by the
  # fallback and rests on eight effective operations. §13.1.2 flags the count
  # the interval takes, not the raw twelve, so the row stands sparse on eight
  # effective operations; and it tests the figure's own degrees of freedom
  # whatever effect the figure takes, so the seven own degrees of freedom
  # stand low even though the interval the fallback leaves stores no
  # design-effect degrees of freedom.
  ds <- make_surgery_ds(rep(2L, 4L), rep(2L, 4L), rep(3L, 4L))
  tab <- get_surgery_rate_table(ds, use_cache = FALSE)
  overall <- tab[tab$pro_cat == "overall", ]
  expect_equal(overall$effective_value_operations, overall$n_patients_operated)
  expect_equal(overall$effective_value_operations, 8)
  expect_true(overall$sparse_data_operations)
  expect_true(overall$df_low_operations)
  expect_true(is.na(overall$ci_df_operations))
})

test_that("the share quartiles stand on the table's own percent scale", {
  # The scale pin: six departments of five infants each, operated on 1,
  # 1, 2, 2, 3 and 3: the departments' shares are 20, 20, 40, 40, 60 and
  # 60 per cent, and their quartiles 25, 40 and 55 — quartiles taken over
  # the raw share would be a hundredth of these. The pooled share of
  # twelve over thirty infants passes the display test over the entering
  # departments' median of five, so the row shows its quartiles.
  ds <- make_surgery_ds(
    dept_pats = rep(5L, 6L),
    dept_operated = c(1L, 1L, 2L, 2L, 3L, 3L),
    dept_ops = c(1L, 1L, 2L, 2L, 3L, 3L))
  ref <- get_ref_surgery_rate_table(ds, use_cache = FALSE)
  overall <- ref[ref$pro_cat == "overall", ]
  expect_equal(overall$quartile_departments_share, 6L)
  expect_equal(overall$q1_share, 25)
  expect_equal(overall$q2_share, 40)
  expect_equal(overall$q3_share, 55)
  # The note's counts stand beside the quartiles: all six departments hold
  # patients and operate, so all enter and none enters at zero.
  expect_equal(overall$entering_departments_share, 6L)
  expect_equal(overall$zero_departments_share, 0L)
})

test_that("no reference interval stands where no variance can be estimated", {
  # A single department leaves no variance between departments to
  # estimate a design effect from (§13.1.4, item 2).
  single <- make_surgery_ds(c(5L), c(2L), c(3L))
  ref <- get_ref_surgery_rate_table(single, use_cache = FALSE)
  overall <- ref[ref$pro_cat == "overall", ]
  expect_equal(overall$pooled_share, 40)
  expect_identical(overall$ci_lower_share, NA_real_)
  expect_identical(overall$ci_upper_share, NA_real_)
  expect_identical(overall$ci_lower_operations, NA_real_)
  expect_identical(overall$ci_upper_operations, NA_real_)

  # A pooled share of 100% and a pooled 0 alike leave none.
  full <- make_surgery_ds(rep(3L, 3), rep(3L, 3), rep(3L, 3))
  ref_full <- get_ref_surgery_rate_table(full, use_cache = FALSE)
  overall_full <- ref_full[ref_full$pro_cat == "overall", ]
  expect_equal(overall_full$pooled_share, 100)
  expect_identical(overall_full$ci_lower_share, NA_real_)
  expect_identical(overall_full$ci_upper_share, NA_real_)

  no_ops <- make_surgery_ds(rep(3L, 3), rep(0L, 3), rep(0L, 3))
  ref_none <- get_ref_surgery_rate_table(no_ops, use_cache = FALSE)
  overall_none <- ref_none[ref_none$pro_cat == "overall", ]
  expect_equal(overall_none$pooled_share, 0)
  expect_identical(overall_none$ci_lower_share, NA_real_)
  expect_identical(overall_none$ci_upper_share, NA_real_)
  # The dataset's own table keeps the interval of a 0 (§13.1.4): the
  # upper limit of the share stands above it.
  own <- get_surgery_rate_table(full, use_cache = FALSE)
  zero_row <- own[own$pro_cat == "neurosurgery", ]
  expect_equal(zero_row$pooled_share, 0)
  expect_equal(zero_row$ci_lower_share, 0)
  expect_gt(zero_row$ci_upper_share, 0)
})

test_that("the operations per infant operated on never prints below one
           operation", {
  # Each measure's lower limit stands at its minimum where the interval
  # would fall below it: an infant operated on holds at least one
  # operation, so 1 is the minimum of this measure (§13.1.4).
  ds <- make_surgery_ds(c(5L, 5L), c(1L, 1L), c(1L, 1L))
  ref <- get_ref_surgery_rate_table(ds, use_cache = FALSE)
  overall <- ref[ref$pro_cat == "overall", ]
  expect_equal(overall$pooled_operations, 1)
  expect_equal(overall$ci_lower_operations, 1)
  expect_gt(overall$ci_upper_operations, 1)
  # The dataset edition's own figure, standing on the fallback of one
  # effective operation per infant operated on, cuts the same way.
  own <- get_surgery_rate_table(ds, use_cache = FALSE)
  own_overall <- own[own$pro_cat == "overall", ]
  expect_equal(own_overall$ci_lower_operations, 1)
})

test_that("the surgical counts come from the surgery table's overall row", {
  # Two departments operate, one does not; one of the patients operated
  # on is in a stay whose surveillance-end form is missing, which no
  # rule of this table asks for.
  ds <- make_surgery_ds(
    dept_pats = c(6L, 6L, 6L),
    dept_operated = c(2L, 3L, 0L),
    dept_ops = c(4L, 3L, 0L))
  # The second patient of the first department is operated on; its stay's
  # surveillance-end form goes, and the surgical counts stand regardless.
  end_keys <- ds$events$event_key[ds$events$event_type_key == "end"]
  ds$surveillanceEndData <- ds$surveillanceEndData[
    ds$surveillanceEndData$event_key != end_keys[2L], ]
  ref <- calculate_reference_data(ds, use_cache = FALSE)
  tab <- get_surgery_rate_table(ds, use_cache = FALSE)
  overall <- tab[tab$pro_cat == "overall", ]
  # The totals are the overall row's, the orphaned operation included.
  expect_equal(as.integer(ref$n_surgical_departments), 2L)
  expect_equal(ref$n_surgical_patients$total, overall$n_patients_operated)
  expect_equal(ref$n_surgical_procedures$total, overall$n_operations)
  # The per-department mean and quartiles take every department, the one
  # that does not operate at 0.
  operated_by_dept <- c(2L, 3L, 0L)
  expect_equal(ref$n_surgical_patients$pooled_mean,
               as.integer(round(mean(operated_by_dept))))
  expect_equal(ref$n_surgical_patients$q1,
               as.integer(stats::quantile(operated_by_dept, 0.25)))
  expect_equal(ref$n_surgical_patients$q3,
               as.integer(stats::quantile(operated_by_dept, 0.75)))
  # And the table its slots stand on.
  expect_equal(tab$n_patients[tab$pro_cat == "overall"], 18L)
})

test_that("the surgery tables survive empty data", {
  # Neither edition asks for a design effect over no department, and the
  # overall row's counts stand at zero with no interval over none.
  empty_ds <- make_empty_calc_test_ds()
  dept <- get_surgery_rate_table(empty_ds, use_cache = FALSE)
  expect_s3_class(dept, "tbl_df")
  expect_true(all(c("n_patients_operated", "n_operations", "pooled_share",
                    "ci_lower_share", "pooled_operations",
                    "ci_lower_operations") %in% names(dept)))
  ref_tab <- get_ref_surgery_rate_table(empty_ds, use_cache = FALSE)
  expect_s3_class(ref_tab, "tbl_df")
  expect_true(all(c("q1_share", "q3_share", "q1_operations",
                    "q3_operations") %in% names(ref_tab)))
  # The overall row states its zero counts, not empty figures.
  empty_overall <- dept[dept$pro_cat == "overall", ]
  expect_identical(empty_overall$n_patients_operated, 0L)
  expect_identical(empty_overall$n_operations, 0L)
})

test_that("both editions of the surgery table read a pseudonymized dataset", {
  # The surgery table needs no `pathogen_key`: like the other tables of the
  # pseudonymized tier, it computes over the materialized hierarchy keys of
  # the form-data tables its measures read.
  ds <- make_surgery_ds(c(4L, 4L), c(1L, 2L), c(2L, 3L))
  ds$metadata$dataset_options$include_event <- "pseudo"
  tab <- expect_no_error(get_surgery_rate_table(ds, use_cache = FALSE))
  expect_equal(tab$n_patients_operated[tab$pro_cat == "overall"], 3L)
  expect_no_error(get_ref_surgery_rate_table(ds, use_cache = FALSE))
})

test_that("the dataset surgery table carries the §13.1.2 columns of both measures", {
  # The share counts every patient once, so its effective number is its
  # patients, it is never few_patients, and it contributes its patients; the
  # ratio rests on its patients operated on for few_patients and its
  # contributing patients. The fixture's overall row: 3 patients, 1 operated.
  own <- get_surgery_rate_table(make_calc_test_ds(), use_cache = FALSE)
  overall <- own[own$pro_cat == "overall", ]
  expect_false(overall$no_interval_share)
  expect_equal(overall$effective_value_share, 3)
  expect_true(is.na(overall$ci_df_share))
  expect_true(overall$sparse_data_share)          # 3 patients, below 16
  expect_false(overall$df_low_share)
  expect_false(overall$few_patients_share)         # a patients-once share
  expect_identical(overall$n_contributing_patients_share, 3L)
  # The operations ratio over one patient operated on: no clustering effect to
  # divide, so the effective count is its operation, and one patient is few.
  expect_false(overall$no_interval_operations)
  expect_equal(overall$effective_value_operations, 1)
  expect_true(is.na(overall$ci_df_operations))
  expect_true(overall$sparse_data_operations)
  expect_false(overall$df_low_operations)
  expect_true(overall$few_patients_operations)
  expect_identical(overall$n_contributing_patients_operations, 1L)
})

test_that("a reference's surgery figures rest on the design effect of its departments", {
  # The two departments make the share's clustering estimable, so its pooled
  # figure keeps an interval and its effective number is the patients divided
  # by the effect, below its three raw patients; a pooled row stores no
  # contributing patients and is never few_patients. The ratio rests on the
  # single patient operated on, an effect no cluster count estimates, so it
  # prints no interval and its effective number is its raw operation.
  ref <- get_ref_surgery_rate_table(make_calc_test_ds(), use_cache = FALSE)
  overall <- ref[ref$pro_cat == "overall", ]
  expect_false(overall$no_interval_share)
  expect_false(is.na(overall$ci_lower_share))
  expect_lt(overall$effective_value_share, overall$n_patients)
  # The estimable design effect leaves its degrees of freedom behind for the
  # flag: the share's ci_df is the department effect's, not `NA`, and the
  # df_low flag tests that very number (.figure_flags() tests the own df, and
  # a reference share's own df is the stored department effect's).
  expect_false(is.na(overall$ci_df_share))
  expect_identical(overall$df_low_share, neoipcr:::.df_below8(overall$ci_df_share))
  # Golden of this fixture's estimable row: its two departments cluster the
  # share into a design effect on one degree of freedom, well below the eight
  # the flag tests, so ci_df is 1 and df_low is TRUE. A change in the effect's
  # degrees of freedom moves the golden and turns the row red.
  expect_equal(overall$ci_df_share, 1)
  expect_true(overall$df_low_share)
  expect_true(overall$sparse_data_share)
  expect_false(overall$few_patients_share)
  expect_identical(overall$n_contributing_patients_share, NA_integer_)
  expect_true(overall$no_interval_operations)
  expect_equal(overall$effective_value_operations, 1)
  expect_identical(overall$n_contributing_patients_operations, NA_integer_)
  expect_false(overall$few_patients_operations)    # never for a reference
})

test_that("a reference's operations ratio takes its departments' estimable effect", {
  # Four departments, every one of them operated on by five patients or more,
  # whose operations-per-operated-patient ratios differ (1, 2, 2, 2): the
  # clustering of the operations across the departments is estimable, so the
  # pooled ratio takes that design effect as its divisor, keeps an interval,
  # stores the effect's degrees of freedom, and is flagged on the operations
  # over the effect rather than its raw count. A reference that kept the
  # fallback of one effective operation per patient operated on in place of the
  # estimable effect would divide by 130/70 here, not by the effect, and these
  # pins would fail (§13.1.4 items 2 and 4).
  ds <- make_surgery_ds(
    dept_pats = rep(100L, 4L),
    dept_operated = c(10L, 20L, 15L, 25L),
    dept_ops = c(10L, 40L, 30L, 50L))
  de <- neoipcr:::.design_effect(c(10, 40, 30, 50), c(10, 20, 15, 25),
                                 family = "poisson")
  expect_identical(de$status, "ok")
  tab <- get_ref_surgery_rate_table(ds, use_cache = FALSE)
  overall <- tab[tab$pro_cat == "overall", ]
  expect_equal(overall$n_patients_operated, 70L)
  expect_equal(overall$n_operations, 130L)
  g <- neoipcr:::.gamma_rate_ci(130 / de$effect, 70 / de$effect, multiplier = 1)
  expect_equal(overall$ci_upper_operations, g$upper)
  expect_equal(overall$ci_lower_operations, max(1, g$lower))
  # The estimable effect's degrees of freedom ride beside the share's: the
  # operations' clustering across the four departments leaves a design effect on
  # its own fractional degrees of freedom (the Satterthwaite df the estimator
  # returns), below the eight the flag tests, and the effective number the flag
  # reads is the operations over the effect, not the raw hundred and thirty.
  expect_equal(overall$ci_df_operations, de$df)
  expect_equal(overall$effective_value_operations, 130 / de$effect)
  expect_true(overall$df_low_operations)
})

test_that("the surgery editions carry the open-side quartile storage by edition", {
  # The dataset edition shows no quartiles, so it holds none of their open
  # sides nor the note's counts; the reference edition carries, per measure,
  # the six open flags, the zero-note, and the zero and entering department
  # counts the note names, and an open side is exactly a missing limit.
  own <- get_surgery_rate_table(make_calc_test_ds(), use_cache = FALSE)
  ref <- get_ref_surgery_rate_table(make_calc_test_ds(), use_cache = FALSE)
  openside <- paste0("q", rep(1:3, each = 2L), "_ci_",
                     rep(c("lower", "upper"), 3L), "_open")
  expect_false(any(paste0(openside, "_share") %in% names(own)))
  expect_false(any(paste0(
    rep(c("zero_departments", "entering_departments"), each = 2L),
    c("_share", "_operations")) %in% names(own)))
  for (fam in c("share", "operations")) {
    expect_true(all(c(paste0(openside, "_", fam),
                      paste0("q1_zero_note_", fam),
                      paste0(c("zero_departments", "entering_departments"),
                             "_", fam)) %in% names(ref)))
    for (side in openside) {
      limit <- sub("_open$", "", side)
      expect_identical(is.na(ref[[paste0(limit, "_", fam)]]),
                       ref[[paste0(side, "_", fam)]],
                       info = paste(side, fam))
    }
  }
  # The fixture's departments never reach five, so every quartile stands
  # hidden: its limits are open and its zero-note is off.
  overall <- ref[ref$pro_cat == "overall", ]
  expect_true(all(overall[[paste0("q1_ci_lower_open", "_share")]]))
  expect_true(is.na(overall$q1_ci_lower_share))
  expect_false(overall$q1_zero_note_share)
  # A hidden quartile stores the note's counts empty too, per measure: there
  # is no entering or zero department count of a quartile it does not show.
  for (fam in c("share", "operations")) {
    expect_true(is.na(overall[[paste0("zero_departments_", fam)]]), label = fam)
    expect_true(is.na(overall[[paste0("entering_departments_", fam)]]), label = fam)
  }
})

test_that("the surgery table flags a group with no procedures as a zero row", {
  # A group the dataset holds no procedure of keeps its share over the
  # patients but makes no ratio over none: its operations flag says so, and its
  # effective count stands empty rather than dividing nothing.
  ds <- make_calc_test_ds()
  own <- get_surgery_rate_table(ds, use_cache = FALSE)
  group <- own[own$pro_cat != "overall", ][1, ]
  expect_identical(group$n_patients_operated, 0L)
  expect_false(group$no_interval_share)            # a 0 share keeps its interval
  expect_equal(group$effective_value_share, group$n_patients)
  expect_false(group$few_patients_share)
  expect_true(group$no_interval_operations)        # no ratio over none
  expect_true(is.na(group$effective_value_operations))
  expect_identical(group$n_contributing_patients_operations, 0L)
})

test_that("pretty_names renames the reference surgery table's twelve measured columns", {
  # The method is the reporting layer's only handle on this table's headers,
  # so its rewrite for the two measures is pinned name by name: the twelve
  # measured columns take their labels, the intervals, the quartiles' own
  # intervals, and the entering-department counts keep theirs, and the rows
  # read under the pretty procedure-group vocabulary. The labels are asserted
  # untranslated, as under `R CMD check`'s C locale, by the LANGUAGE the
  # gettext catalogues select on.
  withr::local_envvar(LANGUAGE = "C")
  ds <- make_calc_test_ds()
  ref <- calculate_reference_data(ds, use_cache = FALSE)
  pretty <- pretty_names(ref$surgery_rate_table)
  renamed <- c(
    pro_cat = "Procedure category",
    n_patients = "Patients",
    n_patients_operated = "Patients operated on",
    n_operations = "Operations",
    pooled_share = "Patients operated on (%)",
    pooled_operations = "Operations per patient operated on",
    q1_share = "Q1 patients operated on (%)",
    q2_share = "Q2 patients operated on (%)",
    q3_share = "Q3 patients operated on (%)",
    q1_operations = "Q1 operations per patient operated on",
    q2_operations = "Q2 operations per patient operated on",
    q3_operations = "Q3 operations per patient operated on")
  for (machine in names(renamed)) {
    expect_true(renamed[[machine]] %in% names(pretty), info = machine)
  }
  expect_true(all(c("ci_lower_share", "ci_upper_share",
                    "ci_lower_operations", "ci_upper_operations",
                    "q1_ci_lower_share", "q3_ci_upper_share",
                    "q1_ci_lower_operations", "q3_ci_upper_operations",
                    "quartile_departments_share",
                    "quartile_departments_operations") %in% names(pretty)))
  expect_false("overall" %in% pretty[["Procedure category"]])
  expect_true("Overall" %in% pretty[["Procedure category"]])
})

test_that("a reference's category figure divides by every department holding patients, entering at 0", {
  # The fixture's hernia stands in one department and an abdominal procedure
  # in another. A department that never operated a category still enters that
  # category's reference figure at 0 over its patients, as its zero rows do
  # everywhere else: each category pools over both departments, so the two
  # departments leave a design effect to estimate and the figure keeps an
  # interval resting on an effective number below its raw patients. Dropping a
  # never-operated department from a category's denominator would leave that
  # category a single cluster, no variance, and no interval.
  ds <- make_calc_test_ds()
  pro_row <- ds$events[match(ds$surgeryData$event_key, ds$events$event_key), ]
  other <- ds$events[ds$events$patient_key == 3L, ][1, ]
  pro_row$event_key <- 98L
  pro_row$patient_key <- 3L
  for (col in intersect(c("department_key", "enrollment_department_key"),
                        names(pro_row)))
    pro_row[[col]] <- other[[col]]
  ds$events <- dplyr::bind_rows(ds$events, pro_row)
  pro <- ds$surgeryData[1, ]
  pro$event_key <- 98L
  pro$main_procedure_code <- "KBF.LI.AA"
  ds$surgeryData <- dplyr::bind_rows(ds$surgeryData, pro)

  ref <- get_ref_surgery_rate_table(ds, use_cache = FALSE)
  hernia <- ref[ref$pro_cat == "inguinal_umbilical_hernia_repair", ]
  abdominal <- ref[ref$pro_cat == "abdominal_surgery", ]
  expect_false(hernia$no_interval_share)
  expect_false(abdominal$no_interval_share)
  expect_lt(hernia$effective_value_share, hernia$n_patients)
  expect_lt(abdominal$effective_value_share, abdominal$n_patients)
})

test_that("the dataset surgery table hands back its classed table through the cache", {
  # The classed table is what the cache stores, so the second read — served
  # from the dataset's cache rather than recomputed — carries neoipcr_tbl_sr
  # like the first and is the very object the first call stored. Dropping the
  # add_class ahead of cache() leaves the cached read unclassed, and this test
  # goes red.
  ds <- make_calc_test_ds()
  fresh <- get_surgery_rate_table(ds, use_cache = TRUE)
  again <- get_surgery_rate_table(ds, use_cache = TRUE)
  expect_s3_class(again, "neoipcr_tbl_sr")
  expect_identical(again, fresh)
})


