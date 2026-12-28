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
  # Six departments operate, one does not, three times over; the
  # non-operating departments' zeros would drag the first quartile and the
  # median down if they entered them.
  ds <- repeat_departments(make_surgery_ds(
    dept_pats = rep(10L, 7L),
    dept_operated = c(1L, 2L, 3L, 4L, 5L, 6L, 0L),
    dept_ops = c(1L, 2L, 3L, 4L, 5L, 6L, 0L)))
  ref <- get_ref_surgery_rate_table(ds, use_cache = FALSE)
  overall <- ref[ref$pro_cat == "overall", ]
  # The share's quartiles stand on the 18 operating departments alone:
  # their rates 10 to 60 per hundred, not the 21 with three zeros.
  expect_equal(overall$quartile_departments_share, 18L)
  rates <- rep(c(10, 20, 30, 40, 50, 60), 3)
  q <- stats::quantile(rates, probs = neoipcr:::quartile_probs, names = FALSE)
  expect_equal(overall$q1_share, q[1])
  expect_equal(overall$q2_share, q[2])
  expect_equal(overall$q3_share, q[3])
  # The operations' quartiles take the departments with at least five
  # infants operated on in the group: the last two operating ones, three
  # times over.
  expect_equal(overall$quartile_departments_operations, 6L)
  expect_identical(overall$q1_operations, NA_real_)
})

test_that("a department enters the share's quartiles at five infants and the
           operations' at five infants operated on", {
  ds <- make_surgery_ds(
    dept_pats = c(4L, rep(6L, 15L)),
    dept_operated = c(3L, 4L, rep(5L, 14L)),
    dept_ops = c(5L, 6L, rep(6L, 14L)))
  ref <- get_ref_surgery_rate_table(ds, use_cache = FALSE)
  overall <- ref[ref$pro_cat == "overall", ]
  # The first department stands below the five infants; the second leaves
  # the operations' quartiles with its four infants operated on.
  expect_equal(overall$quartile_departments_share, 15L)
  expect_equal(overall$quartile_departments_operations, 14L)
  # The 15 of the share are enough for its quartiles and intervals, and the 14
  # of the operations are one too few, though their median of five infants
  # operated on would do.
  expect_identical(overall$q1_share, 83.3)
  expect_identical(overall$q2_ci_lower_share, 83.3)
  expect_identical(overall$q1_operations, NA_real_)
  expect_identical(overall$q1_ci_upper_operations, NA_real_)
})

test_that("stays without a department enter no quartile of the surgery table", {
  # Fifteen departments of six infants each, five of them operated on. The last
  # one's stays are recorded under no department: they count in the pooled
  # figures, and the 14 departments that are left show no quartiles.
  ds <- make_surgery_ds(rep(6L, 15L), rep(5L, 15L), rep(5L, 15L))
  for (slot in c("patients", "enrollments", "events"))
    for (key in grep("department_key$", names(ds[[slot]]), value = TRUE))
      ds[[slot]][[key]][ds[[slot]][[key]] %in% 15L] <- NA_integer_
  ref <- get_ref_surgery_rate_table(ds, use_cache = FALSE)
  overall <- ref[ref$pro_cat == "overall", ]
  expect_equal(overall$n_patients, 90L)
  expect_equal(overall$n_patients_operated, 75L)
  expect_equal(overall$quartile_departments_share, 14L)
  expect_equal(overall$quartile_departments_operations, 14L)
  expect_identical(overall$q1_share, NA_real_)
  expect_identical(overall$q1_operations, NA_real_)
})

test_that("the quartile points and their interval rank one set of
           departments: zeros of a group row enter, and a department left
           without patients in it leaves", {
  # Seven departments, six infants each: two of them repair inguinal hernia
  # in three of their infants each, one in a single infant, three operate
  # one neurosurgery apiece, and one repairs hernia in two of its infants
  # besides a neurosurgery in a third. Three times over they are 21, which
  # all clear the entry minimum of five patients and enter the hernia row's
  # quartiles: the nine zeros of the neurosurgery-only departments are the
  # lowest ranks, and the Q1 interval's upper rank, the 10th, falls on the
  # first department above them.
  # The neurosurgery row counts the same 21 departments and shows
  # nothing: its pooled share of 12 over 126 gives one operation in
  # more infants than the entering departments' median denominator. When
  # the dataset loses the patients of the three departments that repair
  # hernia in two of their infants besides their neurosurgery, the surgery
  # counts keep their procedures but the risk population leaves them no
  # denominator, they drop out of both rows, and the points and their
  # order-statistic interval stand over the remaining 18 departments.
  ds <- repeat_departments(make_surgery_ds(
    dept_pats = rep(6L, 7L),
    dept_operated = c(3L, 3L, 1L, 1L, 1L, 1L, 3L),
    dept_ops = c(3L, 3L, 1L, 1L, 1L, 1L, 3L),
    op_codes = c(rep("PAM.MK.AA", 7L), rep("MAA.FA.AA", 3L),
                 "PAM.MK.AA", "PAM.MK.AA", "MAA.FA.AA")))
  ref <- get_ref_surgery_rate_table(ds, use_cache = FALSE)
  hernia <- ref[ref$pro_cat == "inguinal_umbilical_hernia_repair", ]
  neuro <- ref[ref$pro_cat == "neurosurgery", ]
  expect_equal(hernia$quartile_departments_share, 21L)
  # The nine zero shares are the lowest ranks: they stand in the points,
  # stored at 1 decimal as their limits are, which are rounded outwards.
  q21 <- round(stats::quantile(rep(c(0, 0, 0, 1, 2, 3, 3), 3) / 6 * 100,
                               probs = neoipcr:::quartile_probs, names = FALSE), 1)
  expect_equal(hernia$q1_share, q21[1])
  expect_equal(hernia$q2_share, q21[2])
  expect_equal(hernia$q3_share, q21[3])
  # The note's counts enter that same set: the nine neurosurgery-only
  # departments stand in the hernia row's denominator at their 0, so 21
  # departments enter the hernia interval and nine of them recorded none.
  # Dropping the departments that never operated the group from the
  # denominator would leave 12 and no zero.
  expect_equal(hernia$entering_departments_share, 21L)
  expect_equal(hernia$zero_departments_share, 9L)
  ci21 <- neoipcr:::.order_statistic_quartile_ci(
    rep(c(0L, 0L, 0L, 1L, 2L, 3L, 3L), 3), rep(6L, 21L), multiplier = 100)
  expect_equal(hernia$q1_ci_lower_share, ci21$q1_ci_lower)
  expect_equal(hernia$q1_ci_upper_share, ceiling(ci21$q1_ci_upper * 10) / 10)
  expect_equal(hernia$q2_ci_lower_share, ci21$q2_ci_lower)
  expect_equal(hernia$q2_ci_upper_share, ci21$q2_ci_upper)
  expect_equal(hernia$q3_ci_lower_share, floor(ci21$q3_ci_lower * 10) / 10)
  expect_equal(hernia$q3_ci_upper_share, ci21$q3_ci_upper)
  # The neurosurgery row takes the nine hernia-only departments at their 0
  # too, 21 in all; it stays hidden on the display test above.
  expect_equal(neuro$quartile_departments_share, 21L)
  expect_identical(neuro$q1_share, NA_real_)

  # The departments that repair hernia in two of their infants besides
  # their neurosurgery now operate without patients: the surgery counts
  # keep their procedures, the risk population no longer counts their
  # infants, and their share is undefined.
  ds$patients <- ds$patients[
    !ds$patients$department_key %in% c(7L, 14L, 21L), ]
  ref2 <- get_ref_surgery_rate_table(ds, use_cache = FALSE)
  hernia2 <- ref2[ref2$pro_cat == "inguinal_umbilical_hernia_repair", ]
  neuro2 <- ref2[ref2$pro_cat == "neurosurgery", ]
  expect_equal(hernia2$quartile_departments_share, 18L)
  q18 <- round(stats::quantile(rep(c(0, 0, 0, 1, 3, 3), 3) / 6 * 100,
                               probs = neoipcr:::quartile_probs, names = FALSE), 1)
  expect_equal(hernia2$q1_share, q18[1])
  expect_equal(hernia2$q2_share, q18[2])
  expect_equal(hernia2$q3_share, q18[3])
  ci18 <- neoipcr:::.order_statistic_quartile_ci(
    rep(c(0L, 0L, 0L, 1L, 3L, 3L), 3), rep(6L, 18L), multiplier = 100)
  expect_equal(hernia2$q1_ci_lower_share, ci18$q1_ci_lower)
  expect_equal(hernia2$q1_ci_upper_share, ci18$q1_ci_upper)
  expect_equal(hernia2$q2_ci_lower_share, ci18$q2_ci_lower)
  expect_equal(hernia2$q2_ci_upper_share, ci18$q2_ci_upper)
  expect_equal(hernia2$q3_ci_lower_share, floor(ci18$q3_ci_lower * 10) / 10)
  expect_equal(hernia2$q3_ci_upper_share, ci18$q3_ci_upper)
  # Without the dropping departments the Q1 interval's upper rank is the
  # 9th, the last of the zeros, and the median falls between the zeros and
  # the departments at one of six: both move down, so the reading of the 18
  # is not that of the 21 and the drop out above is not vacuous.
  expect_lt(hernia2$q1_ci_upper_share, hernia$q1_ci_upper_share)
  expect_lt(hernia2$q2_share, hernia$q2_share)
  expect_equal(neuro2$quartile_departments_share, 18L)
  expect_identical(neuro2$q1_share, NA_real_)
})

test_that("the quartile gate is the engine's strict test on the entering
           departments", {
  # The rounded gate drops what the shared rule shows: five departments of
  # five patients each hold one operated infant, the sixth of nine holds
  # two, all three times over, the pooled share of 21 over 102 stands at
  # 20.6, and the entering departments' median of five infants passes the
  # strict test of the 4.86 infants in which it gives one operation. Of the
  # 18 shares the lowest 15 are 20 per cent, and both outer quartiles fall
  # among them.
  ds <- repeat_departments(make_surgery_ds(
    dept_pats = c(5L, 5L, 5L, 5L, 5L, 9L),
    dept_operated = c(1L, 1L, 1L, 1L, 1L, 2L),
    dept_ops = c(1L, 1L, 1L, 1L, 1L, 2L)))
  ref <- get_ref_surgery_rate_table(ds, use_cache = FALSE)
  overall <- ref[ref$pro_cat == "overall", ]
  expect_equal(overall$quartile_departments_share, 18L)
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
  expect_equal(overall$q1_share, round(q[1], 1))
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
  # stand low, and the row stores them beside the flag they raise.
  ds <- make_surgery_ds(rep(2L, 4L), rep(2L, 4L), rep(3L, 4L))
  tab <- get_surgery_rate_table(ds, use_cache = FALSE)
  overall <- tab[tab$pro_cat == "overall", ]
  expect_equal(overall$effective_value_operations, overall$n_patients_operated)
  expect_equal(overall$effective_value_operations, 8)
  expect_true(overall$sparse_data_operations)
  expect_true(overall$df_low_operations)
  expect_equal(overall$ci_df_operations, 7)
})

test_that("the share quartiles stand on the table's own percent scale", {
  # The scale pin: six departments of five infants each, operated on 1,
  # 1, 2, 2, 3 and 3, three times over: six departments each have a share
  # of 20, 40, and 60 per cent, and the quartiles, at the ranks 5.25, 9.5,
  # and 13.75 of the 18, are 20, 40, and 60 — quartiles taken over
  # the raw share would be a hundredth of these. The pooled share of
  # 36 over 90 infants passes the display test over the entering
  # departments' median of five, so the row shows its quartiles.
  ds <- repeat_departments(make_surgery_ds(
    dept_pats = rep(5L, 6L),
    dept_operated = c(1L, 1L, 2L, 2L, 3L, 3L),
    dept_ops = c(1L, 1L, 2L, 2L, 3L, 3L)))
  ref <- get_ref_surgery_rate_table(ds, use_cache = FALSE)
  overall <- ref[ref$pro_cat == "overall", ]
  expect_equal(overall$quartile_departments_share, 18L)
  expect_equal(overall$q1_share, 20)
  expect_equal(overall$q2_share, 40)
  expect_equal(overall$q3_share, 60)
  # The note's counts stand beside the quartiles: all 18 departments hold
  # patients and operate, so all enter and none enters at zero.
  expect_equal(overall$entering_departments_share, 18L)
  expect_equal(overall$zero_departments_share, 0L)
})

test_that("no reference interval stands where no variance can be estimated", {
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
  ds <- make_surgery_ds(rep(5L, 5), rep(1L, 5), rep(1L, 5))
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

# A dataset with 1 patient and 1 operation per element of `groups`, a named list
# of the departments that operate in each procedure group.
make_groups_ds <- function(groups) {
  codes <- c(neurosurgery = "MAA.FA.AA", abdominal_surgery = "PAK.FC.AA",
             inguinal_umbilical_hernia_repair = "PAM.MK.AA")
  make_ssi_min_ds(code = rep(unname(codes[names(groups)]), lengths(groups)),
                  department = unlist(groups, use.names = FALSE))
}

# The rows of a reference's table with operations, or without a value, by their
# number of operations.
operations_by_row <- function(ds) {
  tbl <- get_ref_surgery_rate_table(ds, use_cache = FALSE)
  shown <- !tbl$n_operations %in% 0L
  stats::setNames(tbl$n_operations[shown], tbl$pro_cat[shown])
}

test_that("a reference joins the procedure groups of fewer than 3 departments into one row", {
  # Abdominal surgery in departments 1 and 2, hernias in 3 alone: together 3.
  ds <- make_groups_ds(list(
    neurosurgery = c(1:4, 1:4), abdominal_surgery = c(1L, 1L, 2L),
    inguinal_umbilical_hernia_repair = 3L))
  tbl <- get_ref_surgery_rate_table(ds, use_cache = FALSE)
  expect_identical(operations_by_row(ds),
                   c(overall = 12L, neurosurgery = 8L, joined = 4L))
  # The joined row stands last and names its groups in their fixed order. Neither
  # of them has a row, a contributors entry, or any other trace of its own; a
  # group without an operation keeps its row at 0.
  joined <- c("abdominal_surgery", "inguinal_umbilical_hernia_repair")
  expect_identical(
    as.character(tbl$pro_cat),
    c("overall", setdiff(neoipcr:::.procedure_group_levels, joined), "joined"))
  expect_identical(tbl$joined_groups,
                   c(rep(NA, 7L), paste(joined, collapse = ",")))
  ref <- calculate_reference_data(ds, use_cache = FALSE)
  entries <- ref$table_contributors
  expect_setequal(stats::na.omit(entries$row[entries$table == "surgery_rate_table"]),
                  as.character(tbl$pro_cat))
  expect_identical(calculate_unwithheld_reference_data(ds, use_cache = FALSE)$surgery_rate_table,
                   ref$surgery_rate_table)
})

test_that("the joined row takes the smallest further groups until it holds 2 groups and 3 departments", {
  # One group alone: the smaller of the two others joins it.
  expect_identical(
    operations_by_row(make_groups_ds(list(
      neurosurgery = c(1:5, 1:3), abdominal_surgery = 1:4,
      inguinal_umbilical_hernia_repair = c(1L, 1L, 2L)))),
    c(overall = 15L, neurosurgery = 8L, joined = 7L))
  # Two groups of the same 2 departments: a third one joins, and its
  # departments make 3, though the table then says no more than its overall row.
  expect_identical(
    operations_by_row(make_groups_ds(list(
      neurosurgery = 1:3, abdominal_surgery = 1:2,
      inguinal_umbilical_hernia_repair = 1:2))),
    c(overall = 7L, joined = 7L))
  # Of 2 groups with as many operations, the earlier one joins.
  tbl <- get_ref_surgery_rate_table(make_groups_ds(list(
    neurosurgery = 1:4, abdominal_surgery = 1:4,
    inguinal_umbilical_hernia_repair = 1L)), use_cache = FALSE)
  expect_identical(tbl$joined_groups[tbl$pro_cat == "joined"],
                   "neurosurgery,inguinal_umbilical_hernia_repair")
  # Nothing joins where each group has 3 departments.
  each_three <- make_groups_ds(list(
    neurosurgery = 1:3, abdominal_surgery = 1:3,
    inguinal_umbilical_hernia_repair = 2:4))
  tbl <- get_ref_surgery_rate_table(each_three, use_cache = FALSE)
  expect_identical(as.character(tbl$pro_cat), neoipcr:::.surgery_row_levels)
  expect_true(all(is.na(tbl$joined_groups)))
})

test_that("the joined row counts a patient operated on in several of its groups once, and forms its figures like any other row", {
  # Departments 1 to 6 with 4 patients each: hernias in 1 and 2, abdominal
  # surgery in 3 to 6 but 1 operation, which is a second one of a patient of
  # department 1 with a hernia.
  ds <- make_ssi_min_ds(
    code = c(rep(c("PAM.MK.AA", "PAM.MK.AA", "PAK.FC.AA", "PAK.FC.AA"), 6L)),
    department = rep(1:6, each = 4L))
  pro <- ds$surgeryData$event_key
  ds$surgeryData$main_procedure_code <- rep(
    c("PAM.MK.AA", "MAA.FA.AA"), c(8L, 16L))
  # The second operation of department 1's first patient, a neurosurgical one.
  second <- ds$events$event_key == pro[[2L]]
  ds$events$patient_key[second] <- 1L
  ds$events$enrollment_key[second] <- 1L
  ds$surgeryData$main_procedure_code[[2L]] <- "PAK.FC.AA"
  tbl <- get_ref_surgery_rate_table(neoipcr:::new_cache(ds), use_cache = FALSE)
  # Hernias and abdominal surgery stand in 1 and 2 departments, so the 16
  # neurosurgical operations of the 4 others join them: 24 operations on 23
  # patients.
  row <- tbl[tbl$pro_cat == "joined", ]
  overall <- tbl[tbl$pro_cat == "overall", ]
  expect_identical(c(row$n_operations, row$n_patients_operated), c(24L, 23L))
  columns <- setdiff(names(tbl), c("pro_cat", "joined_groups",
                                   "quartile_departments_operations"))
  expect_equal(as.list(row[columns]), as.list(overall[columns]))
})

test_that("the joined row does not say how many departments enter the quartiles of its operations", {
  # Abdominal surgery in 3 departments with 1 operation each, hernias in 1 with
  # 20, neurosurgery in all: 1 department enters in the joined row.
  few <- make_groups_ds(list(
    neurosurgery = rep(1:4, 6L), abdominal_surgery = 1:3,
    inguinal_umbilical_hernia_repair = rep(4L, 20L)))
  # Hernias in 2 of 20 departments, each of which does 5 abdominal operations,
  # so that the joined row, the abdominal ones among it, has its quartiles.
  many <- make_groups_ds(list(
    neurosurgery = rep(1:20, 6L), abdominal_surgery = rep(1:20, 5L),
    inguinal_umbilical_hernia_repair = 1:2))
  for (ds in list(few, many)) {
    tbl <- get_ref_surgery_rate_table(ds, use_cache = FALSE)
    number <- stats::setNames(tbl$quartile_departments_operations, tbl$pro_cat)
    expect_identical(number[["joined"]], NA_integer_)
    expect_false(anyNA(number[names(number) != "joined"]))
  }
  # The quartiles themselves stand wherever enough departments enter.
  expect_identical(tbl$q2_operations[tbl$pro_cat == "joined"], 1)
})

test_that("a reference withholds its numbers of operations where fewer than 3 departments operate", {
  ds <- make_groups_ds(list(neurosurgery = c(1L, 1L, 2L), abdominal_surgery = 2L))
  # A third department that does not operate.
  idle <- make_surgery_ds(c(4L, 4L, 4L), c(2L, 1L, 0L), c(3L, 1L, 0L))
  totals <- c("n_surgical_departments", "n_surgical_patients",
              "n_surgical_procedures")
  shown <- calculate_reference_data(make_groups_ds(list(neurosurgery = 1:3)),
                                    use_cache = FALSE)$surgery_rate_table
  for (few in list(ds, idle)) {
    ref <- calculate_reference_data(few, use_cache = FALSE)
    tbl <- ref$surgery_rate_table
    expect_identical(as.character(tbl$pro_cat), "overall")
    expect_true(all(is.na(tbl[setdiff(names(tbl), "pro_cat")])))
    expect_identical(lapply(tbl, typeof), lapply(shown, typeof))
    expect_true(all(is.na(unlist(ref[totals]))))
    expect_true(neoipcr:::withheld_is_withheld(
      ref$withheld, "surgery_rate_table", keys = c(pro_cat = "overall")))
    for (slot in totals)
      expect_true(neoipcr:::withheld_is_withheld(ref$withheld, slot), label = slot)
    # The department keeps its own numbers, and the benchmark fills nothing in.
    own <- calculate_department_data(few, use_cache = FALSE, ref = ref)
    bench <- get_benchmark_data(own = own, ref = ref)
    expect_identical(bench$surgery_rate_table$n_operations_own,
                     own$surgery_rate_table$n_operations)
    expect_true(all(is.na(bench$surgery_rate_table$n_operations_ref)))
    expect_true(all(is.na(bench$surgery_rate_table$pooled_share_ref)))
    expect_identical(bench$n_surgical_patients$total_ref, NA_integer_)
  }
  # Where nobody operates, a 0 tells nothing of a single department.
  none <- calculate_reference_data(
    make_surgery_ds(c(4L, 4L, 4L), integer(3), integer(3)), use_cache = FALSE)
  expect_identical(unlist(none[totals], use.names = FALSE), c(0L, 0L, 0L))
  expect_identical(nrow(none$surgery_rate_table), 9L)
})

test_that("a reference's table of the surgical site infections has the withheld overall row alone where fewer than 3 departments operate", {
  # Abdominal surgery alone, in 2 of 4 departments.
  ds <- make_surgery_ds(c(4L, 4L, 4L, 4L), c(3L, 2L, 0L, 0L), c(4L, 2L, 0L, 0L))
  ref <- calculate_reference_data(ds, use_cache = FALSE)
  for (tbl in list(ref$ssi_rate_table, get_ref_ssi_rate_table(ds, use_cache = FALSE))) {
    expect_identical(as.character(tbl$row_kind), "overall")
    expect_true(all(is.na(tbl[setdiff(names(tbl), c("row_kind", "row_id"))])))
  }
  # Neither the contributors nor the index of the withheld cells names a group.
  entries <- ref$table_contributors
  expect_setequal(entries$row[entries$table == "ssi_rate_table"], c(NA, "overall"))
  expect_true(neoipcr:::withheld_is_withheld(
    ref$withheld, "ssi_rate_table",
    keys = c(row_kind = "overall", level = NA, parent_group = NA)))
  named <- unlist(ref$withheld[ref$withheld$table == "ssi_rate_table",
                               c("key_column", "key_value")])
  expect_false(any(neoipcr:::.procedure_group_levels %in% named))

  # A department keeps its own rows, and the benchmark fills nothing in beside
  # them.
  own <- calculate_department_data(ds, use_cache = FALSE, ref = ref)
  bench <- get_benchmark_data(own = own, ref = ref)$ssi_rate_table
  expect_identical(bench$n_procedures_own, own$ssi_rate_table$n_procedures)
  expect_true(all(is.na(bench$n_procedures_ref)))
  expect_true(all(is.na(bench$pooled_ref)))

  # Where nobody operates, every group stands at 0, as in the other table.
  none <- calculate_reference_data(
    make_surgery_ds(c(4L, 4L, 4L), integer(3), integer(3)), use_cache = FALSE)
  groups <- none$ssi_rate_table$row_kind == "group"
  expect_identical(none$ssi_rate_table$n_procedures[groups], integer(8))
})

test_that("a department's own table joins no groups, and its benchmark leaves empty what the reference joined", {
  ds <- make_groups_ds(list(
    neurosurgery = c(1:4, 1:4), abdominal_surgery = c(1L, 1L, 2L),
    inguinal_umbilical_hernia_repair = 3L))
  ref <- calculate_reference_data(ds, use_cache = FALSE)
  own <- calculate_department_data(
    make_groups_ds(list(neurosurgery = 1L, abdominal_surgery = c(1L, 1L))),
    use_cache = FALSE, ref = ref)
  expect_identical(as.character(own$surgery_rate_table$pro_cat),
                   neoipcr:::.surgery_row_levels)
  expect_false("joined_groups" %in% names(own$surgery_rate_table))
  for (bench in list(get_benchmark_data(own = own, ref = ref),
                     get_benchmark_data(ref = ref, own = own))) {
    tbl <- bench$surgery_rate_table
    expect_identical(as.character(tbl$pro_cat),
                     c(neoipcr:::.surgery_row_levels, "joined"))
    of <- \(row, column) tbl[[column]][tbl$pro_cat == row]
    # The joined group: the department's own numbers, and nothing of the
    # reference, no 0 either.
    expect_identical(of("abdominal_surgery", "n_operations_own"), 2L)
    expect_identical(of("abdominal_surgery", "n_operations_ref"), NA_integer_)
    expect_identical(of("abdominal_surgery", "pooled_share_ref"), NA_real_)
    # The joined row: the reference's numbers, and nothing of the department.
    expect_identical(of("joined", "n_operations_ref"), 4L)
    expect_identical(of("joined", "n_operations_own"), NA_integer_)
    expect_identical(of("joined", "pooled_share_own"), NA_real_)
    # A group in which the network did not operate keeps its true 0.
    expect_identical(of("cardiac_great_vessel_surgery", "n_operations_ref"), 0L)
  }
})

test_that("a group that the table of the operations joins has no row of its own in the table of the surgical site infections", {
  # Neurosurgery and abdominal surgery have enough departments and procedures for
  # a row there; hernias in 2 departments pull the smaller abdominal one along.
  ds <- make_groups_ds(list(
    neurosurgery = rep(1:5, 8L), abdominal_surgery = rep(1:5, 5L),
    inguinal_umbilical_hernia_repair = rep(1:2, 2L)))
  surgery <- get_ref_surgery_rate_table(ds, use_cache = FALSE)
  joined <- "abdominal_surgery,inguinal_umbilical_hernia_repair"
  expect_identical(surgery$joined_groups[surgery$pro_cat == "joined"], joined)
  ssi <- get_ref_ssi_rate_table(ds, use_cache = FALSE)
  expect_identical(ssi$pooled_groups[ssi$row_kind == "pooled"], joined)
  expect_identical(ssi$n_procedures[ssi$row_kind == "pooled"], 29L)
  expect_true(is.na(ssi$n_procedures[ssi$row_kind == "group" &
                                       ssi$level == "abdominal_surgery"]))
  # Without the hernias, both have their rows.
  both <- get_ref_ssi_rate_table(make_groups_ds(list(
    neurosurgery = rep(1:5, 8L), abdominal_surgery = rep(1:5, 5L))),
    use_cache = FALSE)
  expect_false("pooled" %in% both$row_kind)
  expect_identical(both$n_procedures[both$row_kind == "group" &
                                       both$level == "abdominal_surgery"], 25L)

  # Neurosurgery in 1 department goes with abdominal surgery in 3, this one among
  # them, whose 17 procedures would keep their row by this table's own minimum.
  ds <- make_groups_ds(list(
    neurosurgery = rep(1L, 10L), abdominal_surgery = rep(1:3, c(8L, 5L, 4L)),
    inguinal_umbilical_hernia_repair = rep(1:5, 6L)))
  surgery <- get_ref_surgery_rate_table(ds, use_cache = FALSE)
  expect_identical(surgery$joined_groups[surgery$pro_cat == "joined"],
                   "neurosurgery,abdominal_surgery")
  ssi <- get_ref_ssi_rate_table(ds, use_cache = FALSE)
  expect_true(is.na(ssi$n_procedures[ssi$row_kind == "group" &
                                       ssi$level == "abdominal_surgery"]))
})

test_that("the surgical counts come from the surgery table's overall row", {
  # Three departments operate, one does not; one of the patients operated
  # on is in a stay whose surveillance-end form is missing, which no
  # rule of this table asks for.
  ds <- make_surgery_ds(
    dept_pats = c(6L, 6L, 6L, 6L),
    dept_operated = c(2L, 3L, 1L, 0L),
    dept_ops = c(4L, 3L, 1L, 0L))
  # The second patient of the first department is operated on; its stay's
  # surveillance-end form goes, and the surgical counts stand regardless.
  end_keys <- ds$events$event_key[ds$events$event_type_key == "end"]
  ds$surveillanceEndData <- ds$surveillanceEndData[
    ds$surveillanceEndData$event_key != end_keys[2L], ]
  ref <- calculate_reference_data(ds, use_cache = FALSE)
  tab <- get_surgery_rate_table(ds, use_cache = FALSE)
  overall <- tab[tab$pro_cat == "overall", ]
  # The totals are the overall row's, the orphaned operation included.
  expect_equal(as.integer(ref$n_surgical_departments), 3L)
  expect_equal(ref$n_surgical_patients$total, overall$n_patients_operated)
  expect_equal(ref$n_surgical_procedures$total, overall$n_operations)
  # And the table its slots stand on.
  expect_equal(tab$n_patients[tab$pro_cat == "overall"], 24L)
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

test_that("both editions of the surgery table compute over a genuinely pseudonymized dataset", {
  # The surgery table needs no `pathogen_key`: like the other tables of the
  # pseudonymized tier, it computes over the materialized hierarchy keys of
  # the form-data tables its measures read, and its entry check asks every tier
  # it reads from the pseudonymized tier up. The fixture narrows every tibble
  # through its own pseudonymized schema, so the raw event and patient identifiers
  # are gone and only the birth-weight and gestational-age columns the fixture
  # opts into remain: this exercises the pseudonymized schema path, not a full
  # dataset relabelled with pseudo options.
  ds <- make_pseudo_calc_test_ds()
  tab <- expect_no_error(get_surgery_rate_table(ds, use_cache = FALSE))
  # The overall row is present even for a dataset with no surgery, so an
  # existence check would pass on an empty fixture; assert that the narrowed
  # surgery data is actually counted, so a fixture that dropped the surgery rows
  # fails here rather than reading as a clean pseudonymized compute.
  expect_gt(tab$n_operations[tab$pro_cat == "overall"], 0L)
  expect_gt(tab$n_patients_operated[tab$pro_cat == "overall"], 0L)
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
  # Five departments of 20 patients each, 2, 4, 6, 8, and 10 of them operated
  # on: the share's clustering is estimable, so its pooled figure of 30 in 100
  # keeps an interval on the patients divided by the departments' effect; a
  # pooled row stores no contributing patients and is never few_patients. Every
  # patient operated on has one operation but one patient of department 1 with
  # two.
  ds <- make_surgery_ds(rep(20L, 5), c(2L, 4L, 6L, 8L, 10L),
                        c(3L, 4L, 6L, 8L, 10L))
  ref <- get_ref_surgery_rate_table(ds, use_cache = FALSE)
  overall <- ref[ref$pro_cat == "overall", ]
  de <- neoipcr:::.design_effect(c(2, 4, 6, 8, 10), rep(20, 5), "binomial")
  # Equal denominators leave the departments less one, below the eight the
  # flag tests; a change in the effect's degrees of freedom turns the row red.
  expect_equal(de$df, 4)
  ci <- neoipcr:::.pooled_limits(30, 100, de$effect, "binomial",
                                 multiplier = 100)
  expect_false(overall$no_interval_share)
  # The effective 20.9 patients are not sparse, so the limits keep 1 decimal.
  expect_equal(overall$ci_lower_share, floor(ci$lower * 10) / 10)
  expect_equal(overall$ci_upper_share, ceiling(ci$upper * 10) / 10)
  expect_true(overall$df_low_share)
  expect_gt(100 / de$effect, 16)
  expect_false(overall$sparse_data_share)
  expect_false(overall$few_patients_share)
  expect_identical(overall$n_contributing_patients_share, NA_integer_)
  expect_false(overall$no_interval_operations)
  expect_identical(overall$n_contributing_patients_operations, NA_integer_)
  expect_false(overall$few_patients_operations)    # never for a reference

  # Four departments are fewer than an interval needs, whatever they leave to
  # estimate.
  few <- get_ref_surgery_rate_table(
    make_surgery_ds(rep(20L, 4), c(2L, 4L, 6L, 8L), c(3L, 4L, 6L, 8L)),
    use_cache = FALSE)
  few <- few[few$pro_cat == "overall", ]
  for (measure in c("_share", "_operations")) {
    expect_false(is.na(few[[paste0("pooled", measure)]]), info = measure)
    expect_true(few[[paste0("no_interval", measure)]], info = measure)
    expect_true(few[[paste0("few_departments", measure)]], info = measure)
    expect_true(is.na(few[[paste0("ci_upper", measure)]]), info = measure)
    expect_true(few[[paste0("sparse_data", measure)]], info = measure)
  }
})

test_that("a reference's operations ratio takes its departments' estimable effect", {
  # Five departments, every one of them operated on by five patients or more,
  # whose operations-per-operated-patient ratios differ (1, 4, 1, 3, 1): the
  # clustering of the operations across the departments is estimable, so the
  # pooled ratio takes that design effect as its divisor, keeps an interval,
  # and is flagged on the operations over the effect rather than its raw count.
  # A reference that kept the
  # fallback of one effective operation per patient operated on in place of the
  # estimable effect would divide by 50/25 here, not by the effect, and these
  # pins would fail (§13.1.4 items 2 and 4).
  ds <- make_surgery_ds(
    dept_pats = rep(20L, 5L),
    dept_operated = rep(5L, 5L),
    dept_ops = c(5L, 20L, 5L, 15L, 5L))
  de <- neoipcr:::.design_effect(c(5, 20, 5, 15, 5), rep(5, 5),
                                 family = "poisson")
  expect_identical(de$status, "ok")
  tab <- get_ref_surgery_rate_table(ds, use_cache = FALSE)
  overall <- tab[tab$pro_cat == "overall", ]
  expect_equal(overall$n_patients_operated, 25L)
  expect_equal(overall$n_operations, 50L)
  g <- neoipcr:::.pooled_limits(50, 25, de$effect, "poisson")
  expect_equal(overall$ci_upper_operations, ceiling(g$upper * 10) / 10)
  expect_equal(overall$ci_lower_operations, max(1, floor(g$lower * 10) / 10))
  # The flags test what the reference does not store: 50 operations over the
  # effect, below 16 where the raw count and the fallback's 25 are not, and the
  # effect's 4 degrees of freedom.
  expect_lt(50 / de$effect, 16)
  expect_true(overall$sparse_data_operations)
  expect_true(overall$df_low_operations)
  expect_false(any(c("effective_value_operations", "ci_df_operations") %in%
                     names(tab)))
})

test_that("the surgery editions carry the open-side quartile storage by edition", {
  # The dataset edition shows no quartiles, so it holds none of their open
  # sides nor the note's counts; the reference edition carries, per measure,
  # the six open flags, the zero-note, and the zero and entering department
  # counts the note names, and an open side is exactly a missing limit.
  own <- get_surgery_rate_table(make_calc_test_ds(), use_cache = FALSE)
  ref <- get_ref_surgery_rate_table(
    make_groups_ds(list(neurosurgery = 1:4)), use_cache = FALSE)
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

test_that("both editions of the surgery table refuse an import below a tier they read", {
  # get_surgery_rate_table() and get_ref_surgery_rate_table() read patients,
  # events, the enrolments' department linkage, and departments. Given an import
  # that leaves one of them at "no", they refuse at the entry with the classed
  # refusal naming the option, as their siblings do, instead of failing deep in
  # the denominator join. The fixture's tibbles are full, so only the
  # precondition refuses the dataset.
  for (fn in list(get_surgery_rate_table, get_ref_surgery_rate_table)) {
    for (opt in c("include_patient", "include_enrollment",
                  "include_event", "include_department")) {
      ds <- make_calc_test_ds()
      ds$metadata$dataset_options[[opt]] <- "no"
      cnd <- expect_error(fn(ds, use_cache = FALSE),
                          class = "neoipcr_unmet_import_options")
      expect_match(conditionMessage(cnd), opt, fixed = TRUE)
    }
  }
})

test_that("get_ref_surgery_rate_table refuses a dataset that carries a deleted record", {
  # The reference edition reads the same cells as the dataset edition, so the same
  # fit gate stands here: a dataset that still carries a deleted patient is refused
  # rather than divided, a deleted record standing in no numerator and no
  # denominator. The dataset edition's refusal is its own; this pins the reference
  # getter. The stored-slot path of a classed reference dataset stays ungated.
  ds <- make_surgery_ds(c(4L, 4L), c(1L, 2L), c(2L, 3L))
  ds$metadata$dataset_options$include_deleted <- TRUE
  ds$patients$deleted <- seq_len(nrow(ds$patients)) == 1L
  cnd <- expect_error(
    get_ref_surgery_rate_table(ds, use_cache = FALSE),
    class = "neoipcr_unmet_import_options")
  expect_match(conditionMessage(cnd), "get_ref_surgery_rate_table", fixed = TRUE)
  expect_match(conditionMessage(cnd), "include_deleted", fixed = TRUE)
  expect_match(conditionMessage(cnd), "filter_for_calculation", fixed = TRUE)
})

test_that("get_surgery_rate_table refuses a dataset that carries a deleted record", {
  # The dataset edition reads the same cells as the reference edition and shares
  # the fit gate: a full-tier dataset that still carries a deleted patient is
  # refused at the entry, naming this function and the way to drop the record,
  # rather than dividing with a deleted record standing in no numerator and no
  # denominator.
  ds <- make_surgery_ds(c(4L, 4L), c(1L, 2L), c(2L, 3L))
  ds$metadata$dataset_options$include_deleted <- TRUE
  ds$patients$deleted <- seq_len(nrow(ds$patients)) == 1L
  cnd <- expect_error(
    get_surgery_rate_table(ds, use_cache = FALSE),
    class = "neoipcr_unmet_import_options")
  expect_match(conditionMessage(cnd), "get_surgery_rate_table", fixed = TRUE)
  expect_match(conditionMessage(cnd), "filter_for_calculation", fixed = TRUE)
})

test_that("the surgery getter refuses a stored pseudonymized dataset that asked for deleted records", {
  # A dataset a build persisted before dhis2_dataset_options() began refusing
  # include_deleted below the full tier can carry those options at the
  # pseudonymized tier, where no deleted column exists to tell a deleted record
  # apart. The fit gate refuses it for the calculation rather than read its
  # records as live.
  ds <- make_pseudo_ssi_ds()
  ds$metadata$dataset_options$include_deleted <- TRUE
  cnd <- expect_error(
    get_surgery_rate_table(ds, use_cache = FALSE),
    class = "neoipcr_unmet_import_options")
  expect_match(conditionMessage(cnd), "include_deleted", fixed = TRUE)
})

test_that("the surgery guard runs ahead of the cache", {
  # A table already cached for the full dataset must not be served to a caller
  # who has lowered a tier the calculation reads: the options guard runs before
  # the cache lookup, so the lowered import is refused even though a full table
  # sits in the cache under the same key.
  ds <- make_calc_test_ds()
  expect_no_error(get_surgery_rate_table(ds, use_cache = TRUE))
  expect_true(any(startsWith(ls(ds$.cache), "surgery_rate_table.v")))
  ds$metadata$dataset_options$include_patient <- "no"
  cnd <- expect_error(
    get_surgery_rate_table(ds, use_cache = TRUE),
    class = "neoipcr_unmet_import_options")
  expect_match(conditionMessage(cnd), "include_patient", fixed = TRUE)
})

test_that("the reference surgery guard runs ahead of the cache", {
  # The reference edition caches its table under its own key, as the dataset
  # edition does, so one already cached for the full dataset must not be served
  # to a caller who has lowered a tier this calculation reads: the options
  # guard runs before the cache lookup, so the lowered import is refused even
  # though a full reference table sits in the cache under the same key.
  ds <- make_calc_test_ds()
  expect_no_error(get_ref_surgery_rate_table(ds, use_cache = TRUE))
  expect_true(any(startsWith(ls(ds$.cache), "ref_surgery_rate_table.v")))
  ds$metadata$dataset_options$include_patient <- "no"
  cnd <- expect_error(
    get_ref_surgery_rate_table(ds, use_cache = TRUE),
    class = "neoipcr_unmet_import_options")
  expect_match(conditionMessage(cnd), "include_patient", fixed = TRUE)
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
  ds <- make_groups_ds(list(neurosurgery = 1:4, abdominal_surgery = 1:4,
                            inguinal_umbilical_hernia_repair = 1L))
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
  expect_true("Other procedures" %in% pretty[["Procedure category"]])
})

test_that("a reference's category figure divides by every department holding patients, entering at 0", {
  # Five departments of 10 patients each; departments 1 to 3 operate on 4, 1, and
  # 1 patients for a hernia, the others on none. A department that never operated
  # a category still enters that category's reference figure at 0 over its
  # patients, as its zero rows do everywhere else: the category pools over all
  # five, whose clustering its interval rests on. Dropping the never-operated
  # departments from the category's denominator would leave it too few clusters
  # for an interval.
  ds <- make_surgery_ds(rep(10L, 5), c(4L, 1L, 1L, 0L, 0L),
                        c(4L, 1L, 1L, 0L, 0L))
  ref <- get_ref_surgery_rate_table(ds, use_cache = FALSE)
  hernia <- ref[ref$pro_cat == "inguinal_umbilical_hernia_repair", ]
  de <- neoipcr:::.design_effect(c(4, 1, 1, 0, 0), rep(10, 5), "binomial")
  ci <- neoipcr:::.pooled_limits(6, 50, de$effect, "binomial",
                                 multiplier = 100)
  expect_equal(hernia$pooled_share, 12)
  expect_false(hernia$no_interval_share)
  # The share is sparse and its limits stand in whole percents.
  expect_true(hernia$sparse_data_share)
  expect_equal(hernia$ci_upper_share, ceiling(ci$upper))
  # The operations per patient operated on have the three departments' patients
  # as their denominator, too few departments for an interval.
  expect_true(hernia$no_interval_operations)
  expect_true(hernia$few_departments_operations)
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


