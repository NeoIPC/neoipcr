# Tests of the SSI rate computers in R/calc-rates.R: the numerator cells that
# place each SSI at the attribution levels its candidates share, and the
# design-effect interval that turns a row's counts into its gamma interval and
# sparse flag (§13.10.1, §13.1.4 item 4).

# An SSI the candidates of one date share counts once: in the overall row, in
# the group's row only where those candidates share the group, and in the
# stratum's row only where they also share the stratum (§13.10.1).
test_that("an SSI attributed to one procedure falls in its group and stratum", {
  wc <- \(v) factor(v, levels = c("1", "2", "3", "4"))
  ds <- make_test_ds(
    patients = make_test_patients(1),
    enrollments = make_test_enrollments(1),
    events = make_test_events(
      n = 2, enrollment_keys = c(1L, 1L), patient_keys = c(1L, 1L),
      event_type_keys = c("pro", "ssi"),
      occurredAt = as.Date("2024-01-01") + c(10L, 15L),
      enrollment_department_key = c(1L, 1L)),
    surgeryData = make_test_surgery_data(
      1L, main_procedure_code = "PAK.FC.AA", wound_class = wc("2")),
    ssiData = make_test_ssi_data(
      2L, infection_type = attrib_ssi_type("1"), infection_present = FALSE))

  num <- neoipcr:::.ssi_numerator_cells(ds)

  expect_identical(nrow(num), 1L)
  expect_identical(num$department_key, 1L)
  expect_identical(as.character(num$shared_group), "abdominal_surgery")
  expect_identical(as.character(num$shared_stratum), "clean_contaminated")
})

test_that("an SSI two candidates of different groups share names no shared group or stratum", {
  ds <- attrib_ds(
    procedures = list(
      attrib_procedure(day = 10L, main = "PAK.FC.AA"),
      attrib_procedure(day = 10L, main = "PAM.MK.AA")),
    ssis = list(attrib_ssi(day = 15L, type = "1", present = FALSE)))

  num <- neoipcr:::.ssi_numerator_cells(ds)

  expect_identical(nrow(num), 1L)
  # No group and no stratum: it rides the overall row alone.
  expect_identical(num$shared_group, factor(NA, levels = .procedure_group_levels))
  expect_identical(as.character(num$shared_stratum), NA_character_)
  # Both attributed procedures are default surgery forms (wound class I, not
  # closed primarily) that stand in no stratum, yet the candidates span two
  # groups and share none, so it reaches no group's remainder — it rides the
  # overall row. Reading the remainder from every candidate, not the attributed
  # procedure, is what keeps it out of a remainder it cannot reach.
  expect_false(num$all_in_remainder)
})

test_that("two SSIs two same-group candidates share land in the shared group and stratum at their depths", {
  wc <- \(v) factor(v, levels = c("1", "2", "3", "4"))
  ds <- make_test_ds(
    patients = make_test_patients(1),
    enrollments = make_test_enrollments(1),
    events = make_test_events(
      n = 4, enrollment_keys = rep(1L, 4), patient_keys = rep(1L, 4),
      event_type_keys = c("pro", "pro", "ssi", "ssi"),
      occurredAt = as.Date("2024-01-01") + c(10L, 10L, 15L, 20L),
      enrollment_department_key = rep(1L, 4)),
    surgeryData = make_test_surgery_data(
      1:2, main_procedure_code = c("PAK.FC.AA", "PAK.FC.AA"),
      wound_class = wc(c("2", "2"))),
    ssiData = make_test_ssi_data(
      3:4, infection_type = attrib_ssi_type(c("1", "2")),
      infection_present = c(FALSE, FALSE)))

  num <- neoipcr:::.ssi_numerator_cells(ds)

  expect_identical(nrow(num), 2L)
  expect_identical(as.character(num$shared_group),
                   c("abdominal_surgery", "abdominal_surgery"))
  expect_identical(as.character(num$shared_stratum),
                   c("clean_contaminated", "clean_contaminated"))
  expect_identical(as.character(num$infection_type), c("1", "2"))
})

test_that("an SSI dated on a stay of another department takes its attributed procedure's department", {
  # One patient, two stays: a clean-contaminated procedure in department 1, and an
  # SSI five days later dated on a stay in department 2. The attribution reaches
  # the procedure by patient, so the SSI's cell stands in the procedure's
  # department (§13.10.1): the rate counts the infection against the surgery it
  # follows, not against wherever its own form was filed. Reading the department
  # from the SSI's dated stay would give department 2 here, unseen by any test
  # whose SSI sits in the same department as its procedure.
  wc <- \(v) factor(v, levels = c("1", "2", "3", "4"))
  ds <- make_test_ds(
    patients = make_test_patients(1),
    enrollments = make_test_enrollments(2, patient_keys = c(1L, 1L)),
    events = make_test_events(
      n = 2, enrollment_keys = c(1L, 2L), patient_keys = c(1L, 1L),
      event_type_keys = c("pro", "ssi"),
      occurredAt = as.Date("2024-01-01") + c(10L, 15L),
      enrollment_department_key = c(1L, 2L)),
    surgeryData = make_test_surgery_data(
      1L, main_procedure_code = "PAK.FC.AA", wound_class = wc("2")),
    ssiData = make_test_ssi_data(
      2L, infection_type = attrib_ssi_type("1"), infection_present = FALSE))

  num <- neoipcr:::.ssi_numerator_cells(ds)

  expect_identical(nrow(num), 1L)
  # The attributed procedure, not the SSI's stay, decides the department.
  expect_identical(unname(num$department_key), 1L)
})

test_that("a row's interval rests on its own clustered design effect and its sparse flag on the effective count", {
  # The interval and flag of a row, driven as the rate table drives them: one row
  # and one cluster per patient with a positive denominator (§13.1.4 item 4). Two
  # rows over twelve patients each. Row a clusters its SSIs (six patients with four,
  # six with none) so its design effect is above 1; the pin below is the gamma interval
  # of the SSI and procedure counts divided by that effect, not the narrower d = 1 pair,
  # and the 24 SSIs over that effect fall to 8.7 effective, below 16, so its flag stands
  # up. Row b spreads 8 SSIs over each of twelve patients so its effective count sits
  # well above 16: its flag stands down. Ignoring the design effect, or reading the flag
  # off the raw count, breaks one bound or one flag.
  mk <- function(key, ssis, procs) {
    tibble::tibble(key = key, patient_key = as.character(seq_along(ssis)),
                   n_procedures = procs, n_ssi = ssis)
  }
  a <- mk("group:a", c(rep(4L, 6), rep(0L, 6)), rep(5L, 12))
  b <- mk("group:b", rep(8L, 12), rep(20L, 12))
  rows <- tibble::tibble(
    key = c("group:a", "group:b"),
    n_ssi = c(sum(a$n_ssi), sum(b$n_ssi)),
    n_procedures = c(sum(a$n_procedures), sum(b$n_procedures)))
  clusters <- dplyr::bind_rows(a, b)

  ci <- neoipcr:::.ssi_rate_ci(rows, clusters)

  de_a <- neoipcr:::.design_effect(a$n_ssi, a$n_procedures, family = "poisson")
  expect_gt(de_a$effect, 1)
  expect_gte(de_a$df, 8)
  pin_a <- neoipcr:::.gamma_rate_ci(sum(a$n_ssi) / de_a$effect,
                                    sum(a$n_procedures) / de_a$effect,
                                    multiplier = 100)
  expect_equal(ci$ci_lower[[1]], pin_a$lower, tolerance = 1e-6)
  expect_equal(ci$ci_upper[[1]], pin_a$upper, tolerance = 1e-6)
  expect_true(ci$sparse_data[[1]])
  # The effective count is the 24 SSIs over the divisor the interval was built
  # on, the independently computed effect (here above 1), so a column that
  # stopped carrying that value would go red, not just a bound.
  expect_equal(ci$effective_value[[1]], 24 / de_a$effect, tolerance = 1e-9)
  expect_lt(ci$effective_value[[1]], 24)

  de_b <- neoipcr:::.design_effect(b$n_ssi, b$n_procedures, family = "poisson")
  pin_b <- neoipcr:::.gamma_rate_ci(sum(b$n_ssi) / de_b$effect,
                                    sum(b$n_procedures) / de_b$effect,
                                    multiplier = 100)
  expect_equal(ci$ci_lower[[2]], pin_b$lower, tolerance = 1e-6)
  expect_equal(ci$ci_upper[[2]], pin_b$upper, tolerance = 1e-6)
  expect_false(ci$sparse_data[[2]])
})

test_that(".ssi_rate_ci keeps a low-df design effect above the d = 1 fallback", {
  # A row that reaches the interval with an effect on few degrees of freedom.
  # .cr2_effect floors every effect at 1 and widens it, so an estimable effect is
  # always the larger of it and the d = 1 fallback and the interval divides by it
  # whole at any degrees of freedom. This five-patient row, clustered so its effect
  # is above 1 on df under 8, keeps that effect: the pin is the gamma interval
  # divided by the effect, not by 1. Reaching for the d = 1 fallback whenever df
  # fall under 8 — rather than only where no effect is estimable — moves both bounds
  # onto the narrower d = 1 pair (§13.1.4 item 4).
  cl <- tibble::tibble(
    key = "group:c", patient_key = as.character(1:5),
    n_procedures = c(1L, 1L, 3L, 2L, 1L), n_ssi = c(0L, 1L, 3L, 1L, 0L))
  rows <- tibble::tibble(key = "group:c", n_ssi = sum(cl$n_ssi),
                         n_procedures = sum(cl$n_procedures))

  ci <- neoipcr:::.ssi_rate_ci(rows, cl)
  de <- neoipcr:::.design_effect(cl$n_ssi, cl$n_procedures, family = "poisson")

  # The branch the 8-df rows above never reach: a clustered estimate on few degrees.
  expect_gt(de$effect, 1)
  expect_lt(de$df, 8)

  pin_eff <- neoipcr:::.gamma_rate_ci(sum(cl$n_ssi) / de$effect,
                                      sum(cl$n_procedures) / de$effect,
                                      multiplier = 100)
  pin_one <- neoipcr:::.gamma_rate_ci(sum(cl$n_ssi), sum(cl$n_procedures),
                                      multiplier = 100)
  # The interval is the effect-divided one, not the d = 1 fallback it would drop to.
  expect_equal(ci$ci_lower, pin_eff$lower, tolerance = 1e-6)
  expect_equal(ci$ci_upper, pin_eff$upper, tolerance = 1e-6)
  expect_false(isTRUE(all.equal(ci$ci_lower, pin_one$lower)))
  expect_false(isTRUE(all.equal(ci$ci_upper, pin_one$upper)))
})

test_that("an SSI with no infection type counts in the overall row and in no depth", {
  # The three depths split the overall row by infection type, and a completed SSI
  # form requires its type on completion — so among fully recorded forms every
  # eligible SSI stands in exactly one depth. Only an import that bypassed that
  # completion validation could leave an SSI without a type (§13.10.2 row 2); such
  # an SSI stands in the overall row and in no depth, so the depths fall short of the
  # overall count by it. The depths match the type with a NA-dropping sum; dropping
  # the na.rm leaves an NA comparison in every depth and no integer count stands.
  ds <- attrib_ds(
    procedures = list(attrib_procedure(day = 5L, main = "PAK.FC.AA")),
    ssis = list(attrib_ssi(day = 15L, type = "1", present = FALSE),
                attrib_ssi(day = 16L, type = NA_character_, present = FALSE)))
  tbl <- get_ssi_rate_table(ds)
  overall <- tbl[tbl$row_kind == "overall", ]
  depth <- function(lv) tbl[tbl$row_kind == "depth" & tbl$level == lv, ]

  expect_identical(unname(overall$n_ssi), 2L)
  expect_identical(unname(depth("superficial_incisional")$n_ssi), 1L)
  expect_identical(unname(depth("deep_incisional")$n_ssi), 0L)
  expect_identical(unname(depth("organ_space")$n_ssi), 0L)
})

# The direct tests of `.ssi_unpaired_death_procedure_keys()`, the helper that
# decides which unpaired procedures on a death date leave the denominator.

test_that(".ssi_unpaired_death_procedure_keys takes the earliest death date and skips paired procedures", {
  # Procedures placed on the patient's earliest death-form date that carry no SSI
  # the attribution paired to them leave the denominator (§13.10.1). Two completed
  # death forms give an earliest and a later date: keys 1 and 2 stand on the
  # earliest, key 3 on the later. Reading only the earliest, key 3 must stay; and
  # of the two earliest-date procedures, key 1 is already paired (it stands in the
  # death_paired set) and only the unpaired key 2 leaves.
  ds <- attrib_ds(
    procedures = list(
      attrib_procedure(day = 20L, main = "PAK.FC.AA"),
      attrib_procedure(day = 20L, main = "PAK.FC.AA"),
      attrib_procedure(day = 30L, main = "PAK.FC.AA")),
    death = c(20L, 30L), end_enrollment = c(1L, 1L))

  expect_identical(
    neoipcr:::.ssi_unpaired_death_procedure_keys(ds, death_paired = 1L), 2L)
})

test_that(".ssi_unpaired_death_procedure_keys leaves a procedure whose end form records no death", {
  # A completed surveillance-end form recording a reason other than Death
  # establishes no death date, so the procedure on its date stays in the
  # denominator (§13.10.1: a procedure leaves only on the date of an end form that
  # records death). An end form of reason "1" on the procedure's day leaves nothing;
  # the same fixture with the death reason takes it, so the empty result is the
  # death-reason filter at work and not the fixture's shape. Counting any completed
  # end form as a death, not only the reason-Death one, pulls a discharged patient's
  # procedure into the removal.
  discharged <- attrib_ds(
    procedures = list(attrib_procedure(day = 20L, main = "PAK.FC.AA")),
    death = 20L, end_enrollment = 1L, end_reason = "1")
  expect_identical(
    neoipcr:::.ssi_unpaired_death_procedure_keys(
      discharged, death_paired = integer(0)),
    integer(0))

  dead <- attrib_ds(
    procedures = list(attrib_procedure(day = 20L, main = "PAK.FC.AA")),
    death = 20L, end_enrollment = 1L)
  expect_identical(
    neoipcr:::.ssi_unpaired_death_procedure_keys(dead, death_paired = integer(0)),
    1L)
})

test_that(".ssi_unpaired_death_procedure_keys reads only completed death forms", {
  # A death form not yet completed is no death form: it establishes no date, so the
  # procedure on its date stays in the denominator and nothing leaves. The completed
  # control proves the fixture yields the procedure when the form is complete, so
  # the ACTIVE form's empty result is the completion filter at work, not the shape.
  live <- attrib_ds(
    procedures = list(attrib_procedure(day = 20L, main = "PAK.FC.AA")),
    death = 20L, end_enrollment = 1L)
  expect_identical(
    neoipcr:::.ssi_unpaired_death_procedure_keys(live, death_paired = integer(0)),
    1L)

  active <- attrib_ds(
    procedures = list(attrib_procedure(day = 20L, main = "PAK.FC.AA")),
    death = 20L, end_enrollment = 1L,
    event_st = c("COMPLETED", "ACTIVE"))
  expect_identical(
    neoipcr:::.ssi_unpaired_death_procedure_keys(active, death_paired = integer(0)),
    integer(0))
})

test_that(".ssi_unpaired_death_procedure_keys ignores a death form on a cancelled stay", {
  # A death form standing on a cancelled stay is no window (the attribution reads no
  # cancelled stay): the procedure on a live stay keeps its date and no death date is
  # established for it. The live-stay control proves the procedure leaves when the
  # death form's stay is not cancelled, so the cancelled stay's empty result is the
  # stay filter at work.
  live <- attrib_ds(
    procedures = list(attrib_procedure(
      day = 20L, main = "PAK.FC.AA", enrollment = 1L)),
    death = 20L, n_enrollments = 2L, end_enrollment = 2L,
    enrollment_st = c("COMPLETED", "COMPLETED"))
  expect_identical(
    neoipcr:::.ssi_unpaired_death_procedure_keys(live, death_paired = integer(0)),
    1L)

  cancelled <- attrib_ds(
    procedures = list(attrib_procedure(
      day = 20L, main = "PAK.FC.AA", enrollment = 1L)),
    death = 20L, n_enrollments = 2L, end_enrollment = 2L,
    enrollment_st = c("COMPLETED", "CANCELLED"))
  expect_identical(
    neoipcr:::.ssi_unpaired_death_procedure_keys(cancelled, death_paired = integer(0)),
    integer(0))
})

# The department edition's design effect (§13.1.4 item 4). A row's own
# effect is kept at 8 or more degrees of freedom; below 8, and for a 0 or a single
# patient, the row takes the network's design effect that the reference edition
# stores in place of its own. Where that stores none, the row takes 1, and a row of
# two or more patients the larger of 1 and its own. `ref_de` carries the reference's
# `design_effect` per row by the internal key; without it (NULL, every row NA) the
# engine keeps its own effect or 1, the single-dataset behaviour.

test_that(".ssi_rate_ci takes a below-8 df row to a larger reference design effect", {
  # A department row clustering its SSIs so its own effect rests on fewer than 8
  # degrees of freedom (five patients, the own-or-1 fixture above). The engine
  # divides the counts by the reference effect, not by the narrower own one.
  cl <- tibble::tibble(
    key = "group:c", patient_key = as.character(1:5),
    n_procedures = c(1L, 1L, 3L, 2L, 1L), n_ssi = c(0L, 1L, 3L, 1L, 0L))
  rows <- tibble::tibble(key = "group:c", n_ssi = sum(cl$n_ssi),
                         n_procedures = sum(cl$n_procedures))
  own <- neoipcr:::.design_effect(cl$n_ssi, cl$n_procedures, family = "poisson")
  expect_gt(own$effect, 1)
  expect_lt(own$df, 8)
  ref_effect <- own$effect + 2

  ci <- neoipcr:::.ssi_rate_ci(
    rows, cl, ref_de = tibble::tibble(key = "group:c", ref_effect = ref_effect,
                                      ref_withheld = FALSE, donor_effect = NA_real_))

  pin_ref <- neoipcr:::.gamma_rate_ci(sum(cl$n_ssi) / ref_effect,
                                      sum(cl$n_procedures) / ref_effect,
                                      multiplier = 100)
  pin_own <- neoipcr:::.gamma_rate_ci(sum(cl$n_ssi) / own$effect,
                                      sum(cl$n_procedures) / own$effect,
                                      multiplier = 100)
  expect_equal(ci$ci_lower[[1]], pin_ref$lower, tolerance = 1e-6)
  expect_equal(ci$ci_upper[[1]], pin_ref$upper, tolerance = 1e-6)
  expect_false(isTRUE(all.equal(ci$ci_lower[[1]], pin_own$lower)))
})

test_that(".ssi_rate_ci takes a below-8 df row to a smaller reference design effect, and keeps its own where the reference stores none", {
  # The same below-8 df row with a reference effect below its own: the network's
  # effect stands in place of the row's own, though its interval is the narrower
  # (§13.1.4 item 4). Without one, the row keeps the larger of 1 and its own.
  cl <- tibble::tibble(
    key = "group:c", patient_key = as.character(1:5),
    n_procedures = c(1L, 1L, 3L, 2L, 1L), n_ssi = c(0L, 1L, 3L, 1L, 0L))
  rows <- tibble::tibble(key = "group:c", n_ssi = sum(cl$n_ssi),
                         n_procedures = sum(cl$n_procedures))
  own <- neoipcr:::.design_effect(cl$n_ssi, cl$n_procedures, family = "poisson")
  expect_gt(own$effect, 1.1)
  taken <- function(ref_effect)
    neoipcr:::.ssi_rate_ci(
      rows, cl, ref_de = tibble::tibble(
        key = "group:c", ref_effect = ref_effect, ref_withheld = FALSE,
        donor_effect = NA_real_))
  # 5 SSIs in 8 procedures.
  limits <- function(d)
    stats::qgamma(c(0.025, 0.975), 5 / d + c(0, 1)) / (8 / d) * 100

  smaller <- taken(1.1)
  expect_equal(c(smaller$ci_lower, smaller$ci_upper), limits(1.1))
  # The degrees of freedom stay those of the row's own effect.
  expect_equal(smaller$ci_df, own$df)
  expect_true(smaller$df_low)
  none <- taken(NA_real_)
  expect_equal(c(none$ci_lower, none$ci_upper), limits(own$effect))
})

test_that(".ssi_rate_ci takes a zero-SSI row to the reference design effect when it stands", {
  # A 0 leaves nothing to estimate an own effect from, so it takes the network's
  # effect (§13.1.4 item 4): the upper limit widens over the d = 1 pair by that
  # effect, and the row stays flagged (its effective count is 0).
  cl <- tibble::tibble(
    key = "group:z", patient_key = as.character(1:4),
    n_procedures = c(2L, 3L, 1L, 4L), n_ssi = c(0L, 0L, 0L, 0L))
  rows <- tibble::tibble(key = "group:z", n_ssi = 0L, n_procedures = 10L)
  ref_effect <- 2.5

  ci <- neoipcr:::.ssi_rate_ci(
    rows, cl, ref_de = tibble::tibble(key = "group:z", ref_effect = ref_effect,
                                      ref_withheld = FALSE, donor_effect = NA_real_))

  pin_ref <- neoipcr:::.gamma_rate_ci(0 / ref_effect, 10 / ref_effect, multiplier = 100)
  pin_one <- neoipcr:::.gamma_rate_ci(0, 10, multiplier = 100)
  expect_equal(ci$ci_upper[[1]], pin_ref$upper, tolerance = 1e-6)
  expect_false(isTRUE(all.equal(ci$ci_upper[[1]], pin_one$upper)))
  expect_true(ci$sparse_data[[1]])
})

test_that(".ssi_rate_ci takes a zero-SSI row to 1 where the reference stores none", {
  # Where the reference stores no effect for the row (NA), the SSI rate counts
  # procedures and so takes the "any other" fallback of 1, not a network effect it
  # does not have: the interval is the plain d = 1 pair (§13.1.4 item 4).
  cl <- tibble::tibble(
    key = "group:z", patient_key = as.character(1:4),
    n_procedures = c(2L, 3L, 1L, 4L), n_ssi = c(0L, 0L, 0L, 0L))
  rows <- tibble::tibble(key = "group:z", n_ssi = 0L, n_procedures = 10L)

  ci <- neoipcr:::.ssi_rate_ci(
    rows, cl,
    ref_de = tibble::tibble(key = "group:z", ref_effect = NA_real_,
                            ref_withheld = FALSE, donor_effect = NA_real_))

  pin_one <- neoipcr:::.gamma_rate_ci(0, 10, multiplier = 100)
  expect_equal(ci$ci_lower[[1]], pin_one$lower, tolerance = 1e-6)
  expect_equal(ci$ci_upper[[1]], pin_one$upper, tolerance = 1e-6)
})

test_that(".ssi_rate_ci takes a withheld row to the fallback effect where one stands", {
  # The reference withheld this row's own effect (§13.10.4), so its stored
  # design_effect is blanked and the row's ref_effect is NA — but the cause is a
  # withholding, not a missing estimate, and the row then takes the fallback the
  # reference resolution worked out for it: the effect of the pooled row it went
  # into, or of its nearest standing ancestor (§13.1.4 item 4). The interval is
  # the pair at that effect, not the plain d = 1 pair.
  cl <- tibble::tibble(
    key = "group:z", patient_key = as.character(1:4),
    n_procedures = c(2L, 3L, 1L, 4L), n_ssi = c(0L, 0L, 0L, 0L))
  rows <- tibble::tibble(key = "group:z", n_ssi = 0L, n_procedures = 10L)
  donor_effect <- 2.5

  ci <- neoipcr:::.ssi_rate_ci(
    rows, cl,
    ref_de = tibble::tibble(key = "group:z", ref_effect = NA_real_,
                            ref_withheld = TRUE, donor_effect = donor_effect))

  pin_donor <- neoipcr:::.gamma_rate_ci(0 / donor_effect, 10 / donor_effect,
                                        multiplier = 100)
  pin_one <- neoipcr:::.gamma_rate_ci(0, 10, multiplier = 100)
  expect_equal(ci$ci_lower[[1]], pin_donor$lower, tolerance = 1e-6)
  expect_equal(ci$ci_upper[[1]], pin_donor$upper, tolerance = 1e-6)
  expect_false(isTRUE(all.equal(ci$ci_upper[[1]], pin_one$upper)))
})

test_that(".ssi_rate_ci keeps a withheld row at 1 where no fallback stands", {
  # Nothing stood above this row — no pooled row, no standing ancestor — so the
  # withheld row still falls to 1, the last resort §13.1.4 item 4 keeps as the
  # last of the chain.
  cl <- tibble::tibble(
    key = "group:z", patient_key = as.character(1:4),
    n_procedures = c(2L, 3L, 1L, 4L), n_ssi = c(0L, 0L, 0L, 0L))
  rows <- tibble::tibble(key = "group:z", n_ssi = 0L, n_procedures = 10L)

  ci <- neoipcr:::.ssi_rate_ci(
    rows, cl,
    ref_de = tibble::tibble(key = "group:z", ref_effect = NA_real_,
                            ref_withheld = TRUE, donor_effect = NA_real_))

  pin_one <- neoipcr:::.gamma_rate_ci(0, 10, multiplier = 100)
  expect_equal(ci$ci_lower[[1]], pin_one$lower, tolerance = 1e-6)
  expect_equal(ci$ci_upper[[1]], pin_one$upper, tolerance = 1e-6)
})

test_that(".ssi_rate_ci keeps a non-estimable row at 1 beside a standing fallback", {
  # The distinction the §13.10.4 control makes necessary: a row the reference
  # never estimated and did not withhold (ref_withheld false) keeps the 1
  # fallback even where a fallback effect stands beside its row — the change is
  # for the withheld cause alone. The state is forced here: the resolver yields
  # no donor for a row it does not mark withheld, so this pair pins that the
  # ladder branches on the mark and not on the donor's presence.
  cl <- tibble::tibble(
    key = "group:z", patient_key = as.character(1:4),
    n_procedures = c(2L, 3L, 1L, 4L), n_ssi = c(0L, 0L, 0L, 0L))
  rows <- tibble::tibble(key = "group:z", n_ssi = 0L, n_procedures = 10L)

  ci <- neoipcr:::.ssi_rate_ci(
    rows, cl,
    ref_de = tibble::tibble(key = "group:z", ref_effect = NA_real_,
                            ref_withheld = FALSE, donor_effect = 2.5))

  pin_one <- neoipcr:::.gamma_rate_ci(0, 10, multiplier = 100)
  expect_equal(ci$ci_lower[[1]], pin_one$lower, tolerance = 1e-6)
  expect_equal(ci$ci_upper[[1]], pin_one$upper, tolerance = 1e-6)
})

test_that(".ssi_ref_fallback maps a withheld pooled member to its pooled row's effect", {
  # The reference's own table names the pooled row's members in pooled_groups
  # and publishes the pooled row's effect, so a member whose row the minimum
  # cell withheld takes that effect (§13.1.4 item 4) from the table alone; the
  # withheld index of §13.10.4 says which rows were withheld and which the
  # reference merely could not estimate.
  rows <- tibble::tibble(
    key = c("overall", "group:abdominal_surgery"),
    row_kind = c("overall", "group"),
    level = c(NA_character_, "abdominal_surgery"),
    parent_group = c(NA_character_, NA_character_))
  reference_table <- tibble::tibble(
    row_kind = c("overall", "pooled", "group"),
    level = c(NA_character_, NA_character_, "abdominal_surgery"),
    parent_group = c(NA_character_, NA_character_, NA_character_),
    design_effect = c(1.08, 1.18, NA_real_),
    pooled_groups = c(NA_character_,
                      "abdominal_surgery,inguinal_umbilical_hernia_repair",
                      NA_character_))
  withheld <- neoipcr:::withheld_mark(
    neoipcr:::withheld_index(), "ssi_rate_table",
    keys = c(row_kind = "group", level = "abdominal_surgery",
             parent_group = NA_character_))

  fb <- neoipcr:::.ssi_ref_fallback(rows, reference_table, withheld)

  expect_identical(fb$key, rows$key)
  expect_equal(fb$ref_effect, c(1.08, NA_real_))
  expect_identical(fb$ref_withheld, c(FALSE, TRUE))
  expect_equal(fb$donor_effect, c(NA_real_, 1.18))
})

test_that(".ssi_ref_fallback walks a member past a pooled row whose effect does not stand", {
  # A pool of groups whose rows hold no SSIs publishes no design effect; the
  # member then takes the first effect that stands above it — §13.1.4 item 4's
  # 1 applies only where none of these stand. Here the overall row's stands.
  rows <- tibble::tibble(
    key = "group:abdominal_surgery",
    row_kind = "group",
    level = "abdominal_surgery",
    parent_group = NA_character_)
  reference_table <- tibble::tibble(
    row_kind = c("overall", "pooled", "group"),
    level = c(NA_character_, NA_character_, "abdominal_surgery"),
    parent_group = c(NA_character_, NA_character_, NA_character_),
    design_effect = c(4, NA_real_, NA_real_),
    pooled_groups = c(NA_character_,
                      "abdominal_surgery,inguinal_umbilical_hernia_repair",
                      NA_character_))
  withheld <- neoipcr:::withheld_mark(
    neoipcr:::withheld_index(), "ssi_rate_table",
    keys = c(row_kind = "group", level = "abdominal_surgery",
             parent_group = NA_character_))

  fb <- neoipcr:::.ssi_ref_fallback(rows, reference_table, withheld)

  expect_equal(fb$donor_effect, 4)
})

test_that(".ssi_ref_fallback walks a withheld row to the nearest ancestor whose effect stands", {
  # Outside any pool, a withheld row takes the effect of the nearest ancestor
  # row whose own stands, along the parent chain the disclosure control itself
  # uses: a stratum first its group, then the overall row. A blanked or
  # not-estimable ancestor is walked past, a standing one stops the walk, and a
  # row the reference never estimated and did not withhold is resolved to no
  # fallback at all.
  rows <- tibble::tibble(
    key = c("group:neurosurgery", "stratum:neurosurgery:clean",
            "stratum:cardiac_great_vessel_surgery:clean",
            "depth:deep_incisional"),
    row_kind = c("group", "stratum", "stratum", "depth"),
    level = c("neurosurgery", "clean", "clean", "deep_incisional"),
    parent_group = c(NA_character_, "neurosurgery",
                     "cardiac_great_vessel_surgery", NA_character_))
  reference_table <- tibble::tibble(
    row_kind = c("overall", "group", "group", "stratum", "stratum", "depth"),
    level = c(NA_character_, "neurosurgery", "cardiac_great_vessel_surgery",
              "clean", "clean", "deep_incisional"),
    parent_group = c(NA_character_, NA_character_, NA_character_,
                     "neurosurgery", "cardiac_great_vessel_surgery",
                     NA_character_),
    design_effect = c(4, 2, NA_real_, NA_real_, NA_real_, NA_real_),
    pooled_groups = rep(NA_character_, 6L))
  withheld <- neoipcr:::withheld_index()
  for (i in c(2L, 3L)) # the two withheld strata
    withheld <- neoipcr:::withheld_mark(
      withheld, "ssi_rate_table",
      keys = c(row_kind = rows$row_kind[[i]], level = rows$level[[i]],
               parent_group = rows$parent_group[[i]]))

  fb <- neoipcr:::.ssi_ref_fallback(rows, reference_table, withheld)

  expect_identical(fb$key, rows$key)
  expect_equal(fb$ref_effect, c(2, NA_real_, NA_real_, NA_real_))
  expect_identical(fb$ref_withheld, c(FALSE, TRUE, TRUE, FALSE))
  # The neurosurgery stratum stops at its standing group's 2; the cardiac
  # stratum walks past its blanked group to the overall 4; the rows the
  # reference could not estimate receive no fallback.
  expect_equal(fb$donor_effect, c(NA_real_, 2, 4, NA_real_))
})

test_that(".ssi_ref_fallback walks a withheld depth row to the overall effect", {
  # A withheld depth row has no group above it in the cascade: its parent is
  # the overall row, so it takes the overall row's published effect (§13.1.4
  # item 4). Dropping `depth` from the chain leaves this row no fallback and
  # turns this test red.
  rows <- tibble::tibble(
    key = "depth:deep_incisional",
    row_kind = "depth",
    level = "deep_incisional",
    parent_group = NA_character_)
  reference_table <- tibble::tibble(
    row_kind = c("overall", "depth"),
    level = c(NA_character_, "deep_incisional"),
    parent_group = c(NA_character_, NA_character_),
    design_effect = c(4, NA_real_),
    pooled_groups = rep(NA_character_, 2L))
  withheld <- neoipcr:::withheld_mark(
    neoipcr:::withheld_index(), "ssi_rate_table",
    keys = c(row_kind = "depth", level = "deep_incisional",
             parent_group = NA_character_))

  fb <- neoipcr:::.ssi_ref_fallback(rows, reference_table, withheld)

  expect_identical(fb$ref_withheld, TRUE)
  expect_equal(fb$donor_effect, 4)
})

test_that(".ssi_ref_fallback reads a factor pooled_groups column by its labels", {
  # A stored reference table can carry a factor where the package wrote a
  # character column, and `strsplit()` refuses a factor outright — the member
  # names must reach it as labels, not codes or an error.
  rows <- tibble::tibble(
    key = "group:abdominal_surgery",
    row_kind = "group",
    level = "abdominal_surgery",
    parent_group = NA_character_)
  reference_table <- tibble::tibble(
    row_kind = c("overall", "pooled", "group"),
    level = c(NA_character_, NA_character_, "abdominal_surgery"),
    parent_group = c(NA_character_, NA_character_, NA_character_),
    design_effect = c(1.08, 1.18, NA_real_))
  reference_table$pooled_groups <- factor(c(
    NA, "abdominal_surgery,inguinal_umbilical_hernia_repair", NA))
  withheld <- neoipcr:::withheld_mark(
    neoipcr:::withheld_index(), "ssi_rate_table",
    keys = c(row_kind = "group", level = "abdominal_surgery",
             parent_group = NA_character_))

  fb <- neoipcr:::.ssi_ref_fallback(rows, reference_table, withheld)

  expect_equal(fb$donor_effect, 1.18)
})

test_that(".ssi_ref_fallback reads a reference table without a pooled_groups column as no pool", {
  # A reference table stored after the ladder's `design_effect` but before the
  # pooled rows introduced `pooled_groups` has no such column and holds no
  # pool: the resolver reads the absent column through .ref_pooled_groups() as
  # no members and walks the withheld row to its ancestor, here the overall
  # row's 4. The department build reads the same column at its table's cache
  # key; test-calc-api-ssi-department.R covers its absence there.
  rows <- tibble::tibble(
    key = "group:abdominal_surgery",
    row_kind = "group",
    level = "abdominal_surgery",
    parent_group = NA_character_)
  reference_table <- tibble::tibble(
    row_kind = c("overall", "group"),
    level = c(NA_character_, "abdominal_surgery"),
    parent_group = c(NA_character_, NA_character_),
    design_effect = c(4, NA_real_))
  withheld <- neoipcr:::withheld_mark(
    neoipcr:::withheld_index(), "ssi_rate_table",
    keys = c(row_kind = "group", level = "abdominal_surgery",
             parent_group = NA_character_))

  fb <- neoipcr:::.ssi_ref_fallback(rows, reference_table, withheld)

  expect_identical(fb$ref_withheld, TRUE)
  expect_equal(fb$donor_effect, 4)
})

test_that(".ssi_ref_fallback takes a whole-row and a design_effect mark alike as withheld", {
  # The resolver queries the index for the row's design effect: the control's
  # whole-row mark and a `withhold_cells()` mark on the effect answer it, a
  # mark on another part of the row does not — its published effect stands.
  rows <- tibble::tibble(
    key = c("group:a", "group:b", "group:c"),
    row_kind = rep("group", 3L),
    level = c("a", "b", "c"),
    parent_group = rep(NA_character_, 3L))
  reference_table <- tibble::tibble(
    row_kind = c("overall", "group", "group", "group"),
    level = c(NA_character_, "a", "b", "c"),
    parent_group = rep(NA_character_, 4L),
    design_effect = c(4, NA_real_, NA_real_, 2),
    pooled_groups = rep(NA_character_, 4L))
  withheld <- neoipcr:::withheld_index()
  withheld <- neoipcr:::withheld_mark(
    withheld, "ssi_rate_table",
    keys = c(row_kind = "group", level = "a", parent_group = NA_character_))
  withheld <- neoipcr:::withheld_mark(
    withheld, "ssi_rate_table", part = "design_effect",
    keys = c(row_kind = "group", level = "b", parent_group = NA_character_))
  withheld <- neoipcr:::withheld_mark(
    withheld, "ssi_rate_table", part = "n_ssi",
    keys = c(row_kind = "group", level = "c", parent_group = NA_character_))

  fb <- neoipcr:::.ssi_ref_fallback(rows, reference_table, withheld)

  # The whole-row and the design_effect marks reach the effect; the mark on
  # another measure leaves the row's own published effect standing.
  expect_identical(fb$ref_withheld, c(TRUE, TRUE, FALSE))
  expect_equal(fb$donor_effect, c(4, 4, NA_real_))
})

test_that(".ssi_ref_fallback resolves nothing where no effect stands above the row", {
  # The withheld overall row has no ancestor, and a withheld group beneath it
  # has none that stands: both resolve to no fallback, and the 1 is the
  # ladder's (§13.1.4 item 4), not the resolver's.
  rows <- tibble::tibble(
    key = c("overall", "group:abdominal_surgery"),
    row_kind = c("overall", "group"),
    level = c(NA_character_, "abdominal_surgery"),
    parent_group = c(NA_character_, NA_character_))
  reference_table <- tibble::tibble(
    row_kind = c("overall", "group"),
    level = c(NA_character_, "abdominal_surgery"),
    parent_group = c(NA_character_, NA_character_),
    design_effect = c(NA_real_, NA_real_),
    pooled_groups = rep(NA_character_, 2L))
  withheld <- neoipcr:::withheld_index()
  for (i in c(1L, 2L))
    withheld <- neoipcr:::withheld_mark(
      withheld, "ssi_rate_table",
      keys = c(row_kind = rows$row_kind[[i]], level = rows$level[[i]],
               parent_group = rows$parent_group[[i]]))

  fb <- neoipcr:::.ssi_ref_fallback(rows, reference_table, withheld)

  expect_identical(fb$ref_withheld, c(TRUE, TRUE))
  expect_equal(fb$donor_effect, c(NA_real_, NA_real_))
})

test_that(".ssi_rate_ci keeps a row's own effect at 8 df or more against a larger reference", {
  # The decisive branch §13.1.4 item 4 gives a row of 8 or more degrees of freedom:
  # it keeps its own effect with a reference or without, even one larger than its own.
  # Twelve clustered patients put the own effect above 1 on 8 or more degrees of
  # freedom; a reference above it must NOT widen the row — dropping the degree-of-
  # freedom gate and always taking the larger would widen it and go red here.
  mk <- function(key, ssis, procs) {
    tibble::tibble(key = key, patient_key = as.character(seq_along(ssis)),
                   n_procedures = procs, n_ssi = ssis)
  }
  cl <- mk("group:a", c(rep(4L, 6), rep(0L, 6)), rep(5L, 12))
  rows <- tibble::tibble(key = "group:a", n_ssi = sum(cl$n_ssi),
                         n_procedures = sum(cl$n_procedures))
  own <- neoipcr:::.design_effect(cl$n_ssi, cl$n_procedures, family = "poisson")
  expect_gt(own$effect, 1)
  expect_gte(own$df, 8)
  ref_effect <- own$effect + 2

  ci <- neoipcr:::.ssi_rate_ci(
    rows, cl, ref_de = tibble::tibble(key = "group:a", ref_effect = ref_effect,
                                      ref_withheld = FALSE, donor_effect = NA_real_))

  pin_own <- neoipcr:::.gamma_rate_ci(sum(cl$n_ssi) / own$effect,
                                      sum(cl$n_procedures) / own$effect,
                                      multiplier = 100)
  pin_ref <- neoipcr:::.gamma_rate_ci(sum(cl$n_ssi) / ref_effect,
                                      sum(cl$n_procedures) / ref_effect,
                                      multiplier = 100)
  expect_equal(ci$ci_lower[[1]], pin_own$lower, tolerance = 1e-6)
  expect_equal(ci$ci_upper[[1]], pin_own$upper, tolerance = 1e-6)
  expect_false(isTRUE(all.equal(ci$ci_upper[[1]], pin_ref$upper)))
})

test_that(".ssi_rate_ci takes a row the reference lacks to the no-reference fallback", {
  # A department row whose key the reference table does not carry joins no
  # reference effect and so falls back as if the reference stored none: a 0 counts
  # its procedures independent (1), not a default the join might otherwise supply.
  # This drives the join miss, distinct from an explicit NA the reference stores.
  cl <- tibble::tibble(
    key = "group:z", patient_key = as.character(1:4),
    n_procedures = c(2L, 3L, 1L, 4L), n_ssi = c(0L, 0L, 0L, 0L))
  rows <- tibble::tibble(key = "group:z", n_ssi = 0L, n_procedures = 10L)

  ci <- neoipcr:::.ssi_rate_ci(
    rows, cl,
    ref_de = tibble::tibble(key = "group:other", ref_effect = 3.5,
                            ref_withheld = FALSE, donor_effect = NA_real_))

  pin_one <- neoipcr:::.gamma_rate_ci(0, 10, multiplier = 100)
  expect_equal(ci$ci_upper[[1]], pin_one$upper, tolerance = 1e-6)
  expect_true(ci$sparse_data[[1]])
})

test_that(".ssi_unpaired_death_procedure_keys reads the stored death date where a slot stands", {
  # The patient's death form stood on a stay the period dropped, so the dataset
  # holds no death form and the recompute sees no death, keeping the day-30
  # procedure. The slot row carries the patient's earliest death date as the wide
  # read found it, and the unpaired procedure that shares it leaves (§13.10.1).
  # The day-30 procedure carries no SSI, so it is unpaired; the SSI stands on the
  # earlier procedure. A patient with no SSI at all holds no slot row and so no
  # stored death date — that boundary is named in the slot's schema comment.
  ds <- attrib_ds(procedures = list(
    attrib_procedure(day = 0L, main = "PAK.FC.AA"),
    attrib_procedure(day = 30L, main = "PAK.FC.AA")))
  ds$ssiAttribution <- attrib_slot_row(
      event_key = 3L, day = 5L, attributed_key = 1L) |>
    dplyr::mutate(patient_death_date = as.Date("2024-01-01") + 30L)

  expect_identical(
    neoipcr:::.ssi_unpaired_death_procedure_keys(ds, death_paired = integer(0)),
    2L)
})

test_that(".ssi_unpaired_death_procedure_keys recomputes a death date the slot holds no row for", {
  # A patient who died with no SSI holds no slot row, so no stored death date:
  # their death form stands on a stay the period kept, and their unpaired
  # procedure on that date still leaves the denominator, found from the death
  # form's own date and not from the attribution. The foreign patient's slot row
  # here keeps the stored path taken, so the slot's narrower verdict must not
  # hide this patient's recomputed death date (§13.10.1, the schema comment).
  ds <- attrib_ds(
    procedures = list(attrib_procedure(day = 20L, main = "PAK.FC.AA")),
    death = 20L, end_enrollment = 1L)
  ds$ssiAttribution <- attrib_slot_row(
      event_key = 99L, day = 5L, attributed_key = 1L, patient_key = 99L) |>
    dplyr::mutate(patient_death_date = as.Date("2024-01-01") + 3L)

  expect_identical(
    neoipcr:::.ssi_unpaired_death_procedure_keys(ds, death_paired = integer(0)),
    1L)
})

test_that(".ssi_unpaired_death_procedure_keys takes the stored death date over a contradictory kept form", {
  # A second, contradictory death form survived on a kept stay at a later date,
  # while the wide read's earliest death date (a dropped earlier form) is the
  # earlier one the slot stores. The recompute would exclude the procedure on the
  # kept later date; the stored wide verdict excludes the procedure on the earlier
  # date instead, and the SSI with its procedure stays in the rate.
  ds <- attrib_ds(
    procedures = list(
      attrib_procedure(day = 10L, main = "PAK.FC.AA"),
      attrib_procedure(day = 20L, main = "PAK.FC.AA")),
    death = 20L, end_enrollment = 1L)
  # The SSI is paired to the day-20 procedure; the day-10 procedure is the
  # unpaired one on the wide earliest death date the slot stores.
  ds$ssiAttribution <- attrib_slot_row(
      event_key = 3L, day = 25L, attributed_key = 2L) |>
    dplyr::mutate(patient_death_date = as.Date("2024-01-01") + 10L)

  expect_identical(
    neoipcr:::.ssi_unpaired_death_procedure_keys(ds, death_paired = 2L),
    1L)
})

# The direct test of `.ssi_leaving_procedures()`, the slot's present-at-surgery
# read of the forms that leave the rate with their procedures.

test_that(".ssi_leaving_procedures removes a present-at-surgery procedure only the slot carries", {
  # A present-at-surgery SSI whose form left the dataset with its stay is known
  # only to the stored slot, which carries the form's own infection_present on its
  # row. Its attributed procedure leaves the rate with the SSI (§13.10.1); a
  # present-at-surgery read that looked only in x$ssiData, where that form no
  # longer stands, would keep the procedure and count its SSI in the rate.
  ds <- attrib_ds(procedures = list(
    attrib_procedure(day = 10L, main = "PAK.FC.AA")))
  ds$ssiAttribution <- attrib_slot_row(
    event_key = 2L, day = 12L, attributed_key = 1L, present = TRUE)

  expect_identical(
    neoipcr:::.ssi_leaving_procedures(ds, neoipcr:::.ssi_attribution_source(ds)),
    1L)
})

test_that("the SSI numerator attributes over what a dataset without the stored attribution holds", {
  # A persisted dataset predating the slot is attributed as it always was,
  # on what it holds.
  # NEOIPC-PERMANENT(dataset-format): the fallback it pins is the reader
  # `.ssi_attribution_source()` in R/ssi-attribution.R.
  ds <- attrib_ds(procedures = list(attrib_procedure(day = 10L)),
                  ssis = list(attrib_ssi(day = 15L)))
  expect_null(ds$ssiAttribution)

  num <- neoipcr:::.ssi_numerator_cells(ds)
  expect_identical(nrow(num), 1L)
})

test_that("the SSI numerator counts the stored attribution's rows the events do not carry", {
  # The SSI stands on a stay outside the dataset: only the slot row names it,
  # attributed to the one procedure the dataset holds. The stored shared verdict
  # comes with the row, as the import writes it.
  ds <- attrib_ds(procedures = list(attrib_procedure(day = 10L)))
  ds$ssiAttribution <- attrib_slot_row(event_key = 2L, day = 15L,
                                       attributed_key = 1L) |>
    dplyr::mutate(
      shared_group = factor("inguinal_umbilical_hernia_repair",
                            levels = .procedure_group_levels))

  num <- neoipcr:::.ssi_numerator_cells(ds)
  expect_identical(nrow(num), 1L)
  expect_identical(unname(num$department_key), 1L)
  expect_identical(as.character(num$shared_group),
                   "inguinal_umbilical_hernia_repair")
})

test_that("the SSI numerator reads the stored shared verdict, not a recompute over what the dataset holds", {
  # The slot stores the shared group, stratum, and remainder the import computed
  # over the wide read (§13.10.1). A same-date candidate that stood on a stay the
  # period dropped is absent from the dataset's procedures, so recomputing
  # .ssi_shared_levels() over those procedures reads the dropped candidate's group
  # as NA and lets the SSI fall to the overall row alone. Reading the stored
  # verdict keeps it in the group the import placed it in. The stored
  # `same_date_keys` are candidate identifiers the reader does not re-resolve
  # against the narrowed data; the key 99 names a procedure the dataset does not
  # hold.
  ds <- attrib_ds(procedures = list(attrib_procedure(day = 10L)))
  ds$ssiAttribution <- attrib_slot_row(
      event_key = 2L, day = 15L, attributed_key = 1L) |>
    dplyr::mutate(
      same_date_keys = list(as.integer(c(1L, 99L))),
      shared_group = factor("inguinal_umbilical_hernia_repair",
                            levels = .procedure_group_levels),
      shared_stratum = factor("clean", levels = .ssi_stratum_levels),
      all_in_remainder = FALSE)

  num <- neoipcr:::.ssi_numerator_cells(ds)
  # The recomputed group for the key 99 candidate is NA; the stored verdict is the
  # group. Reading NA here would place the SSI in no group row.
  expect_identical(as.character(num$shared_group),
                   "inguinal_umbilical_hernia_repair")
  expect_identical(as.character(num$shared_stratum), "clean")
})

test_that("the SSI numerator leaves out the stored attribution's ineligible and flagged rows", {
  ds <- attrib_ds(procedures = list(attrib_procedure(day = 10L)))
  ds$ssiAttribution <- dplyr::bind_rows(
    # Voided, so ineligible: attributed but out of the rate.
    attrib_slot_row(event_key = 2L, day = 15L, attributed_key = 1L,
                    eligible = FALSE, voided = TRUE),
    # A repeat the import's pass flagged: out of the tables and the rate.
    attrib_slot_row(event_key = 3L, day = 40L, attributed_key = 1L,
                    flagged = 49L),
    # The plain row beside them: the two above leave this single one.
    attrib_slot_row(event_key = 4L, day = 20L, attributed_key = 1L))

  num <- neoipcr:::.ssi_numerator_cells(ds)
  expect_identical(nrow(num), 1L)
  expect_identical(num$event_key[[1L]], 4L)
})
