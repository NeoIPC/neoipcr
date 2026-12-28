# --- neoipc_poisson_ci() ---------------------------------------------------

test_that("neoipc_poisson_ci returns correct structure", {
  result <- neoipc_poisson_ci(47, 28904)
  expect_type(result, "list")
  expect_named(result, c("rate", "lower", "upper"))
  expect_true(is.numeric(result$rate))
  expect_true(is.numeric(result$lower))
  expect_true(is.numeric(result$upper))
})

test_that("neoipc_poisson_ci matches known poisson.test result", {
  # Verify against direct poisson.test() call
  pt <- stats::poisson.test(47, T = 28904, conf.level = 0.95)
  result <- neoipc_poisson_ci(47, 28904, multiplier = 1000)
  expect_equal(result$rate, 47 / 28904 * 1000)
  expect_equal(result$lower, pt$conf.int[1] * 1000)
  expect_equal(result$upper, pt$conf.int[2] * 1000)
})

test_that("neoipc_poisson_ci handles zero events", {
  result <- neoipc_poisson_ci(0, 5000, multiplier = 1000)
  expect_equal(result$rate, 0)
  expect_equal(result$lower, 0)
  expect_true(result$upper > 0)
})

test_that("neoipc_poisson_ci handles single event", {
  result <- neoipc_poisson_ci(1, 10000, multiplier = 1000)
  expect_equal(result$rate, 0.1)
  expect_true(result$lower < result$rate)
  expect_true(result$upper > result$rate)
})

test_that("neoipc_poisson_ci respects multiplier", {
  r1000 <- neoipc_poisson_ci(50, 10000, multiplier = 1000)
  r100  <- neoipc_poisson_ci(50, 10000, multiplier = 100)
  r1    <- neoipc_poisson_ci(50, 10000, multiplier = 1)
  expect_equal(r1000$rate, r100$rate * 10)
  expect_equal(r1000$rate, r1$rate * 1000)
  expect_equal(r1000$lower, r100$lower * 10)
  expect_equal(r1000$upper, r100$upper * 10)
})

test_that("neoipc_poisson_ci respects conf.level", {
  ci95 <- neoipc_poisson_ci(47, 28904)
  ci99 <- neoipc_poisson_ci(47, 28904, conf.level = 0.99)
  # 99% CI must be wider than 95% CI
  expect_true(ci99$lower < ci95$lower)
  expect_true(ci99$upper > ci95$upper)
})

test_that("neoipc_poisson_ci CI ordering is consistent", {
  result <- neoipc_poisson_ci(3, 10, multiplier = 1000)
  expect_true(result$lower <= result$rate)
  expect_true(result$upper >= result$rate)
})

test_that("neoipc_poisson_ci validates inputs", {
  expect_error(neoipc_poisson_ci(-1, 100))
  expect_error(neoipc_poisson_ci(2.5, 100))
  expect_error(neoipc_poisson_ci(5, 0))
  expect_error(neoipc_poisson_ci(5, -10))
  expect_error(neoipc_poisson_ci("a", 100))
})

test_that("neoipc_poisson_ci errors on zero exposure", {
  expect_error(neoipc_poisson_ci(0, 0))
})

# --- neoipc_wilson_ci() ----------------------------------------------------

test_that("neoipc_wilson_ci returns correct structure", {
  result <- neoipc_wilson_ci(220, 283)
  expect_type(result, "list")
  expect_named(result, c("proportion", "lower", "upper"))
  expect_true(is.numeric(result$proportion))
  expect_true(is.numeric(result$lower))
  expect_true(is.numeric(result$upper))
})

test_that("neoipc_wilson_ci matches known Wilson formula result", {
  # x = 220, n = 283 — verify against hand-computed Wilson score
  z <- stats::qnorm(0.975)
  p_hat <- 220 / 283
  denom <- 1 + z^2 / 283
  center <- (p_hat + z^2 / (2 * 283)) / denom
  margin <- z * sqrt((p_hat * (1 - p_hat) + z^2 / (4 * 283)) / 283) / denom
  expected_lower <- center - margin
  expected_upper <- center + margin

  result <- neoipc_wilson_ci(220, 283)
  expect_equal(result$proportion, 220 / 283)
  expect_equal(result$lower, expected_lower)
  expect_equal(result$upper, expected_upper)
})

test_that("neoipc_wilson_ci handles zero successes", {
  result <- neoipc_wilson_ci(0, 50)
  expect_equal(result$proportion, 0)
  # Wilson score: when x = 0, margin = center exactly, so lower = 0
  expect_equal(result$lower, 0)
  expect_true(result$upper > 0)
})

test_that("neoipc_wilson_ci handles all successes", {
  result <- neoipc_wilson_ci(50, 50)
  expect_equal(result$proportion, 1)
  # Wilson score: when x = n, center + margin = 1 exactly
  expect_equal(result$upper, 1)
  expect_true(result$lower < 1)
})

test_that("neoipc_wilson_ci handles small sample", {
  result <- neoipc_wilson_ci(1, 3)
  expect_equal(result$proportion, 1 / 3)
  expect_true(result$lower < result$proportion)
  expect_true(result$upper > result$proportion)
  # Wide CI for small sample
  expect_true((result$upper - result$lower) > 0.3)
})

test_that("neoipc_wilson_ci handles n = 1 edge cases", {
  r0 <- neoipc_wilson_ci(0, 1)
  expect_equal(r0$proportion, 0)
  expect_true(r0$upper > 0)

  r1 <- neoipc_wilson_ci(1, 1)
  expect_equal(r1$proportion, 1)
  expect_true(r1$lower < 1)
})

test_that("neoipc_wilson_ci CI ordering is consistent", {
  result <- neoipc_wilson_ci(15, 100)
  expect_true(result$lower <= result$proportion)
  expect_true(result$upper >= result$proportion)
})

test_that("neoipc_wilson_ci respects conf.level", {
  ci95 <- neoipc_wilson_ci(100, 200)
  ci99 <- neoipc_wilson_ci(100, 200, conf.level = 0.99)
  expect_true(ci99$lower < ci95$lower)
  expect_true(ci99$upper > ci95$upper)
})

test_that("neoipc_wilson_ci validates inputs", {
  expect_error(neoipc_wilson_ci(10, 5))   # x > n
  expect_error(neoipc_wilson_ci(-1, 10))  # negative x
  expect_error(neoipc_wilson_ci(0, 0))    # zero n
  expect_error(neoipc_wilson_ci(5, -1))   # negative n
  expect_error(neoipc_wilson_ci("a", 10)) # non-numeric
})

# --- poisson_ci_cols() (internal vectorized wrapper) ------------------------

test_that("poisson_ci_cols returns correct structure", {
  result <- neoipcr:::poisson_ci_cols(c(10, 20), c(1000, 2000), multiplier = 1000)
  expect_s3_class(result, "tbl_df")
  expect_named(result, c("ci_lower", "ci_upper"))
  expect_equal(nrow(result), 2)
})

test_that("poisson_ci_cols handles zero events with valid exposure", {
  result <- neoipcr:::poisson_ci_cols(c(0, 5), c(1000, 1000), multiplier = 1000)
  expect_equal(result$ci_lower[1], 0)
  expect_true(result$ci_upper[1] > 0)
  expect_true(result$ci_lower[2] > 0)
})

test_that("poisson_ci_cols returns NA for NA/zero-exposure inputs", {
  result <- neoipcr:::poisson_ci_cols(c(5, NA, 0, 3), c(1000, 1000, 0, NA),
                                       multiplier = 1000)
  expect_equal(nrow(result), 4)
  expect_false(is.na(result$ci_lower[1]))
  expect_true(is.na(result$ci_lower[2]))
  expect_true(is.na(result$ci_lower[3]))
  expect_true(is.na(result$ci_lower[4]))
})

test_that("poisson_ci_cols handles scalar exposure (recycled)", {
  result <- neoipcr:::poisson_ci_cols(c(5, 10, 15), 1000, multiplier = 1000)
  expect_equal(nrow(result), 3)
  expect_true(all(!is.na(result$ci_lower)))
})

# --- wilson_ci_cols() (internal vectorized wrapper) -------------------------

test_that("wilson_ci_cols returns correct structure", {
  result <- neoipcr:::wilson_ci_cols(c(10, 20), c(50, 100), scale = 100)
  expect_s3_class(result, "tbl_df")
  expect_named(result, c("ci_lower", "ci_upper"))
  expect_equal(nrow(result), 2)
})

test_that("wilson_ci_cols applies scale correctly", {
  raw <- neoipcr:::wilson_ci_cols(c(10), c(50), scale = 1)
  scaled <- neoipcr:::wilson_ci_cols(c(10), c(50), scale = 100)
  expect_equal(scaled$ci_lower, raw$ci_lower * 100)
  expect_equal(scaled$ci_upper, raw$ci_upper * 100)
})

test_that("wilson_ci_cols handles zero successes with valid n", {
  result <- neoipcr:::wilson_ci_cols(c(0, 10), c(50, 50), scale = 100)
  expect_equal(result$ci_lower[1], 0)
  expect_true(result$ci_upper[1] > 0)
})

test_that("wilson_ci_cols returns NA for NA/zero-n inputs", {
  result <- neoipcr:::wilson_ci_cols(c(5, NA, 0), c(50, 50, 0), scale = 100)
  expect_equal(nrow(result), 3)
  expect_false(is.na(result$ci_lower[1]))
  expect_true(is.na(result$ci_lower[2]))
  expect_true(is.na(result$ci_lower[3]))
})

test_that("wilson_ci_cols passes conf.level through to the interval", {
  ci95 <- neoipcr:::wilson_ci_cols(10, 50, scale = 100)
  ci99 <- neoipcr:::wilson_ci_cols(10, 50, scale = 100, conf.level = 0.99)
  expect_true(ci99$ci_lower < ci95$ci_lower)
  expect_true(ci99$ci_upper > ci95$ci_upper)
})

test_that("poisson_ci_cols returns 0x2 tibble for empty input", {
  result <- neoipcr:::poisson_ci_cols(integer(), numeric(), 1000)
  expect_s3_class(result, "tbl_df")
  expect_named(result, c("ci_lower", "ci_upper"))
  expect_equal(nrow(result), 0L)
})

test_that("wilson_ci_cols returns 0x2 tibble for empty input", {
  result <- neoipcr:::wilson_ci_cols(integer(), integer())
  expect_s3_class(result, "tbl_df")
  expect_named(result, c("ci_lower", "ci_upper"))
  expect_equal(nrow(result), 0L)
})

test_that("poisson_ci_cols CI ordering is consistent", {
  events <- c(0, 1, 5, 50, 200)
  exposure <- c(1000, 1000, 1000, 1000, 1000)
  result <- neoipcr:::poisson_ci_cols(events, exposure, multiplier = 1000)
  rates <- events / exposure * 1000
  for (i in seq_along(events)) {
    expect_true(result$ci_lower[i] <= rates[i])
    expect_true(result$ci_upper[i] >= rates[i])
  }
})

# --- The exported intervals ---------------------------------------------------

test_that("the package exports the interval of one rate and of one share, and none of quartiles", {
  # A quartile's interval comes with its table, which knows how many departments
  # entered it and which side is open (§13.1.4).
  expect_setequal(
    grep("_ci$", getNamespaceExports("neoipcr"), value = TRUE),
    c("neoipc_poisson_ci", "neoipc_wilson_ci"))
})

# --- .order_statistic_quartile_ci() -------------------------------------------

test_that(".order_statistic_quartile_ci takes the decided ranks at 5, 15 and 30 departments", {
  # The rank table of the API design's §13.1.4 item 1, on strictly
  # increasing rates: the r-th order statistic is the r-th value.
  res5 <- neoipcr:::.order_statistic_quartile_ci(1:5, rep(1, 5))
  expect_equal(res5$q1_ci_lower, NA_real_)
  expect_true(res5$q1_ci_lower_open)
  expect_equal(res5$q1_ci_upper, 4)
  expect_false(res5$q1_ci_upper_open)
  expect_equal(res5$q2_ci_lower, NA_real_)
  expect_true(res5$q2_ci_lower_open)
  expect_equal(res5$q2_ci_upper, NA_real_)
  expect_true(res5$q2_ci_upper_open)
  expect_equal(res5$q3_ci_lower, 2)
  expect_false(res5$q3_ci_lower_open)
  expect_equal(res5$q3_ci_upper, NA_real_)
  expect_true(res5$q3_ci_upper_open)
  expect_equal(res5$entering_departments, 5L)

  res15 <- neoipcr:::.order_statistic_quartile_ci(1:15, rep(1, 15))
  expect_true(res15$q1_ci_lower_open)
  expect_equal(res15$q1_ci_upper, 8)
  expect_equal(res15$q2_ci_lower, 4)
  expect_equal(res15$q2_ci_upper, 12)
  expect_equal(res15$q3_ci_lower, 8)
  expect_true(res15$q3_ci_upper_open)

  res30 <- neoipcr:::.order_statistic_quartile_ci(1:30, rep(1, 30))
  expect_false(res30$q1_ci_lower_open)
  expect_equal(res30$q1_ci_lower, 3)
  expect_equal(res30$q1_ci_upper, 13)
  expect_equal(res30$q2_ci_lower, 10)
  expect_equal(res30$q2_ci_upper, 21)
  expect_equal(res30$q3_ci_lower, 18)
  expect_equal(res30$q3_ci_upper, 28)
  expect_false(res30$q3_ci_upper_open)
})

test_that(".order_statistic_quartile_ci keeps the open sides the API design names", {
  # Q1's lower and Q3's upper limit close from 20 departments, each limit of
  # Q2 from 9; the ranks before that do not exist or fall on the lowest or
  # highest department, so the side is open.
  for (n in 5:19) {
    res <- neoipcr:::.order_statistic_quartile_ci(seq_len(n), rep(1, n))
    expect_true(res$q1_ci_lower_open, info = paste0("Q1 lower open at n = ", n))
    expect_true(res$q3_ci_upper_open, info = paste0("Q3 upper open at n = ", n))
  }
  res20 <- neoipcr:::.order_statistic_quartile_ci(1:20, rep(1, 20))
  expect_false(res20$q1_ci_lower_open)
  expect_equal(res20$q1_ci_lower, 2)
  expect_false(res20$q3_ci_upper_open)
  expect_equal(res20$q3_ci_upper, 19)

  for (n in 5:8) {
    res <- neoipcr:::.order_statistic_quartile_ci(seq_len(n), rep(1, n))
    expect_true(res$q2_ci_lower_open, info = paste0("Q2 lower open at n = ", n))
    expect_true(res$q2_ci_upper_open, info = paste0("Q2 upper open at n = ", n))
  }
  res9 <- neoipcr:::.order_statistic_quartile_ci(1:9, rep(1, 9))
  expect_equal(res9$q2_ci_lower, 2)
  expect_equal(res9$q2_ci_upper, 8)
})

test_that(".order_statistic_quartile_ci widens when the departments differ", {
  # Same pooled figure and same median, the departments' spread differing:
  # the interval runs between order statistics, so a wider spread of the
  # departments' rates widens it.
  exposure <- rep(1000, 30)
  even <- rep(100, 30)
  spread <- round(seq(20, 180, length.out = 30))
  expect_equal(sum(spread), sum(even))
  res_even <- neoipcr:::.order_statistic_quartile_ci(even, exposure)
  res_spread <- neoipcr:::.order_statistic_quartile_ci(spread, exposure)
  expect_equal(res_even$q2_ci_lower, res_even$q2_ci_upper)
  expect_true((res_spread$q2_ci_upper - res_spread$q2_ci_lower) >
                (res_even$q2_ci_upper - res_even$q2_ci_lower))
  expect_true((res_spread$q1_ci_upper - res_spread$q1_ci_lower) >
                (res_even$q1_ci_upper - res_even$q1_ci_lower))
})

test_that(".order_statistic_quartile_ci reports the Q1 of 0 with the interval [0, 0] and its note", {
  # Eight zero departments of 15: as many as Q1's upper rank, so the printed
  # Q1 is 0 with the interval [0, 0] and the note counts the zeros.
  events <- c(rep(0, 8), rep(50, 7))
  res <- neoipcr:::.order_statistic_quartile_ci(events, rep(1000, 15))
  expect_equal(res$q1_ci_lower, NA_real_)
  expect_true(res$q1_ci_lower_open)
  expect_equal(res$q1_ci_upper, 0)
  expect_true(res$q1_zero_note)
  expect_equal(res$zero_departments, 8L)
  expect_equal(res$entering_departments, 15L)

  # Seven zeros: x(8) is a positive rate, so the interval is not [0, 0] and
  # the note does not apply even though the Q1 is 0.
  events7 <- c(rep(0, 7), rep(50, 8))
  res7 <- neoipcr:::.order_statistic_quartile_ci(events7, rep(1000, 15))
  expect_equal(res7$q1_ci_upper, 50 / 1000)
  expect_false(res7$q1_zero_note)
  expect_equal(res7$zero_departments, 7L)
})

test_that(".order_statistic_quartile_ci scales by the multiplier", {
  # Nine departments: the median's interval [x(2), x(8)], on rates
  # events / exposure * multiplier.
  res <- neoipcr:::.order_statistic_quartile_ci(seq(2, 18, by = 2),
                                                 rep(1000, 9), multiplier = 1000)
  expect_equal(res$q2_ci_lower, 4)
  expect_equal(res$q2_ci_upper, 16)
})

test_that(".order_statistic_quartile_ci drops NA pairs", {
  # Thirteen departments enter and the ranks follow n = 13: Q1's lower limit
  # rests on the lowest rank and stays open, its upper limit is x(7) because
  # P(B <= 6) = 0.9757 already clears the 97.5% bound.
  events <- c(1:13, NA, NA)
  res_na <- neoipcr:::.order_statistic_quartile_ci(events, rep(1, 15))
  expect_equal(res_na$entering_departments, 13L)
  expect_true(res_na$q1_ci_lower_open)
  expect_equal(res_na$q1_ci_upper, 7)
})

test_that(".order_statistic_quartile_ci validates its inputs", {
  expect_error(neoipcr:::.order_statistic_quartile_ci(c(-1, 5), c(100, 100)),
               "non-negative")
  expect_error(neoipcr:::.order_statistic_quartile_ci(c(5, 5), c(0, 100)),
               "strictly positive")
  expect_error(neoipcr:::.order_statistic_quartile_ci(c(5, 5), c(100)),
               "same length")
  expect_error(neoipcr:::.order_statistic_quartile_ci(c(5, NA), c(100, "x")),
               "numeric vector")
})

# --- .gamma_rate_ci() ---------------------------------------------------------

test_that(".gamma_rate_ci equals the exact Poisson interval on whole counts", {
  # Fay and Feuer's interval at a design effect of 1 is the exact (Garwood)
  # Poisson interval, which stats::poisson.test() computes.
  pt <- stats::poisson.test(47, T = 28904, conf.level = 0.95)
  ci <- neoipcr:::.gamma_rate_ci(47, 28904, multiplier = 1000)
  expect_equal(ci$rate, 47 / 28904 * 1000)
  expect_equal(ci$lower, pt$conf.int[1] * 1000)
  expect_equal(ci$upper, pt$conf.int[2] * 1000)
})

test_that(".gamma_rate_ci takes fractional effective counts", {
  # The effective counts are the counts divided by a design effect and are
  # almost never whole; poisson.test() refuses them, qgamma() does not.
  expect_error(stats::poisson.test(2.5, T = 10))
  ci <- neoipcr:::.gamma_rate_ci(47 / 2.5, 28904 / 2.5, multiplier = 1000)
  expect_true(is.finite(ci$lower) && is.finite(ci$upper))
  whole <- neoipcr:::.gamma_rate_ci(47, 28904, multiplier = 1000)
  expect_equal(ci$rate, whole$rate)
  expect_true(ci$lower < whole$lower && ci$upper > whole$upper)

  ci_zero <- neoipcr:::.gamma_rate_ci(0.4, 500, multiplier = 100)
  expect_true(ci_zero$lower >= 0 && ci_zero$upper > ci_zero$rate)
})

test_that(".gamma_rate_ci handles zero events", {
  ci <- neoipcr:::.gamma_rate_ci(0, 5000, multiplier = 1000)
  expect_equal(ci$rate, 0)
  expect_equal(ci$lower, 0)
  expect_equal(ci$upper, stats::qgamma(0.975, shape = 1) / 5000 * 1000)
})

test_that(".gamma_rate_ci validates its inputs", {
  expect_error(neoipcr:::.gamma_rate_ci(-1, 100), "larger than or equal to 0")
  expect_error(neoipcr:::.gamma_rate_ci(5, 0), "not the number 0")
  expect_error(neoipcr:::.gamma_rate_ci(5, -10), "not the number -10")
})

# --- .clopper_pearson_ci() -----------------------------------------------------

test_that(".clopper_pearson_ci equals the exact binomial interval on whole counts", {
  bt <- stats::binom.test(12, 40, conf.level = 0.95)$conf.int
  ci <- neoipcr:::.clopper_pearson_ci(12, 40, scale = 100)
  expect_equal(ci$proportion, 12 / 40 * 100)
  expect_equal(ci$lower, bt[1] * 100)
  expect_equal(ci$upper, bt[2] * 100)
})

test_that(".clopper_pearson_ci takes fractional effective counts", {
  ci <- neoipcr:::.clopper_pearson_ci(12 / 2.5, 40 / 2.5, scale = 1)
  expect_true(is.finite(ci$lower) && is.finite(ci$upper))
  expect_true(ci$lower < 12 / 40 && ci$upper > 12 / 40)
})

test_that(".clopper_pearson_ci keeps a share inside its bounds", {
  lo <- neoipcr:::.clopper_pearson_ci(0, 50, scale = 100)
  expect_equal(lo$lower, 0)
  expect_true(lo$upper > 0 && lo$upper <= 100)
  hi <- neoipcr:::.clopper_pearson_ci(50, 50, scale = 100)
  expect_equal(hi$upper, 100)
  expect_true(hi$lower < 100)
  # Where the exact Poisson rate interval on the same counts would pass the
  # whole, the share's interval stops at it.
  expect_gt(neoipcr:::.gamma_rate_ci(50, 50, multiplier = 100)$upper, 100)
  expect_lte(hi$upper, 100)
})

test_that(".clopper_pearson_ci validates its inputs", {
  expect_error(neoipcr:::.clopper_pearson_ci(30, 20), "must be <=")
  expect_error(neoipcr:::.clopper_pearson_ci(-1, 10), "larger than or equal to 0")
  expect_error(neoipcr:::.clopper_pearson_ci(5, 0), "not the number 0")
})

# --- .design_effect(): the seven steps ------------------------------------------

# The matrix form of the API design's steps 3 to 5, written as the matrices
# they describe, for the closed form to be checked against.
matrix_design_effect <- function(y, w, family = c("poisson", "binomial")) {
  family <- match.arg(family)
  G <- length(y)
  S <- sum(w)
  Y <- sum(y)
  R <- Y / S
  b <- if (family == "poisson") R else R * (1 - R)
  tau2 <- max(0, (sum(w * (y / w - R)^2) - (G - 1) * b) / (S - sum(w^2) / S))
  phi <- b / w + tau2
  H <- matrix(w / S, nrow = G, ncol = G, byrow = TRUE)
  A <- diag(G) - H
  M <- A %*% diag(phi, G) %*% t(A)
  MiM <- diag(M)
  v <- sum((y - R * w)^2 * (phi / MiM)) / S^2
  cc <- (w^2 * phi) / (MiM * S^2)
  P <- diag(sqrt(phi), G) %*% t(A) %*% diag(cc, G) %*% A %*% diag(sqrt(phi), G)
  df <- sum(diag(P))^2 / sum(diag(P %*% P))
  t975 <- stats::qt(0.975, df = df)
  d <- if (family == "poisson") {
    max(1, v * S^2 / Y) * (t975 / stats::qnorm(0.975))^2
  } else {
    max(1, v * S / (R * (1 - R))) * (t975 / stats::qnorm(0.975))^2
  }
  list(effect = d, df = df, variance = v, tau2 = tau2)
}

test_that(".design_effect matches the matrix form on Poisson clusters", {
  y <- c(5, 0, 12, 3, 8, 20)
  w <- c(1000, 800, 1200, 600, 900, 1500)
  expected <- matrix_design_effect(y, w, "poisson")
  got <- neoipcr:::.design_effect(y, w, family = "poisson")
  expect_equal(got$status, "ok")
  expect_equal(got$tau2, expected$tau2)
  expect_equal(got$variance, expected$variance)
  expect_equal(got$df, expected$df)
  expect_equal(got$effect, expected$effect)
})

test_that(".design_effect matches the matrix form on binomial clusters", {
  y <- c(15, 8, 22, 5, 18, 30)
  w <- c(20, 10, 25, 8, 20, 35)
  expected <- matrix_design_effect(y, w, "binomial")
  got <- neoipcr:::.design_effect(y, w, family = "binomial")
  expect_equal(got$status, "ok")
  expect_equal(got$tau2, expected$tau2)
  expect_equal(got$variance, expected$variance)
  expect_equal(got$df, expected$df)
  expect_equal(got$effect, expected$effect)
})

test_that(".design_effect matches the matrix form on strongly unequal denominators", {
  # A denominator of a million beside one of fifty: the squared Frobenius
  # norm of P is then a small sum among large products, and a closed form
  # that regroups the squares into products of sums loses their leading
  # digits - it has even turned the trace negative here.
  y <- c(100000, 45)
  w <- c(1000000, 50)
  for (family in c("poisson", "binomial")) {
    expected <- matrix_design_effect(y, w, family)
    got <- neoipcr:::.design_effect(y, w, family = family)
    expect_equal(got$status, "ok")
    expect_equal(got$tau2, expected$tau2)
    expect_equal(got$variance, expected$variance)
    expect_equal(got$df, expected$df)
    expect_equal(got$effect, expected$effect)
  }
})

test_that("two clusters give one degree of freedom whatever their denominators", {
  # With two clusters the leverage sandwich I - H has rank 1, so P does
  # and tr P^2 = (tr P)^2: the degrees of freedom are 1 even where one
  # denominator dwarfs the other.
  got <- neoipcr:::.design_effect(c(100000, 45), c(1000000, 50), "binomial")
  expect_equal(got$df, 1, tolerance = 1e-6)
})

test_that(".design_effect keeps its digits across a battery of unequal denominators", {
  set.seed(7)
  for (i in seq_len(8)) {
    G <- sample(3:12, 1)
    w <- round(10^runif(G, 1, 6))
    family <- c("poisson", "binomial")[sample(2, 1)]
    y <- if (family == "binomial") {
      round(pmin(w, w * runif(1, 0.05, 0.5) * runif(G, 0.2, 1.6)))
    } else {
      round(w * runif(1, 0.005, 0.05) * runif(G, 0.3, 1.7))
    }
    if (sum(y) == 0) next
    expected <- matrix_design_effect(y, w, family)
    got <- neoipcr:::.design_effect(y, w, family = family)
    expect_equal(got$df, expected$df, tolerance = 1e-6)
    expect_equal(got$effect, expected$effect, tolerance = 1e-6)
  }
})

test_that(".design_effect is at least 1 and widens with the clustering", {
  w <- rep(1000, 10)
  unclustered <- neoipcr:::.design_effect(rep(10, 10), w, "poisson")
  clustered <- neoipcr:::.design_effect(c(0, 50, 0, 50, 0, 50, 0, 50, 0, 50), w,
                                        "poisson")
  expect_gte(unclustered$effect, 1)
  expect_gte(clustered$effect, 1)
  expect_gt(clustered$effect, unclustered$effect)

  # The design effect never below 1 leaves the gamma interval never narrower
  # than the exact Poisson interval on the summed counts.
  ci_exact <- neoipcr:::.gamma_rate_ci(100, 10000, multiplier = 1000)
  ci_de <- neoipcr:::.gamma_rate_ci(100 / clustered$effect, 10000 / clustered$effect,
                                    multiplier = 1000)
  expect_lte(ci_exact$upper - ci_exact$lower, ci_de$upper - ci_de$lower)
})

test_that(".design_effect gives the degrees of freedom of equal denominators exactly", {
  got <- neoipcr:::.design_effect(c(3, 5), c(100, 100), "poisson")
  expect_equal(round(got$df, 6), 1)  # G - 1 in exact arithmetic
})

test_that(".design_effect reports the figures that leave no variance to estimate from", {
  expect_equal(neoipcr:::.design_effect(c(0, 0, 0), c(100, 200, 150), "poisson")$status,
               "zero_events")
  expect_equal(neoipcr:::.design_effect(c(20, 20), c(20, 20), "binomial")$status,
               "full_share")
  expect_equal(neoipcr:::.design_effect(c(30, 25), c(20, 20), "binomial")$status,
               "share_exceeded")
  # A single cluster's events over its own denominator beside a pooled
  # share below 100 %: §13.1.2's no-interval case is the figure's days
  # exceeding their denominator - the pooled Y against the pooled S - and
  # a cluster above its own denominator leaves the figure an interval.
  y <- c(3, 1, 1)
  w <- c(2, 10, 10)
  one_over <- neoipcr:::.design_effect(y, w, "binomial")
  expect_equal(one_over$status, "ok")
  expect_gte(one_over$effect, 1)
  expect_equal(one_over$effect, matrix_design_effect(y, w, "binomial")$effect)
  expect_equal(neoipcr:::.design_effect(7, 100, "poisson")$status, "few_clusters")
  expect_equal(neoipcr:::.design_effect(c(0, 0), c(20, 20), "binomial")$status,
               "zero_events")
  expect_true(is.na(neoipcr:::.design_effect(c(0, 0), c(100, 200), "poisson")$effect))
})

# --- .design_effect_mean() -------------------------------------------------------

test_that(".design_effect_mean rests on 1 when every patient has the same days", {
  # Every exposed patient the same days: no variance anywhere, and the
  # design effect is 1, read from the values themselves.
  clusters <- list(rep(7, 5), rep(7, 6), rep(7, 4))
  got <- neoipcr:::.design_effect_mean(clusters)
  expect_equal(got$status, "ok")
  expect_equal(got$effect, 1)
  expect_equal(got$df, NA_real_)
  expect_equal(got$variance, 0)
})

test_that(".design_effect_mean reads the equal days from the values, not the variances", {
  # Equal fractional days: the cluster totals round apart where the values
  # do not, leaving a tiny between-cluster variance over a baseline of no
  # variance at all - the design effect still stands at 1.
  got <- neoipcr:::.design_effect_mean(list(rep(0.1, 3), rep(0.1, 2),
                                            rep(0.1, 7)))
  expect_equal(got$status, "ok")
  expect_equal(got$effect, 1)
  expect_equal(got$df, NA_real_)
  expect_equal(got$variance, 0)
})

test_that(".design_effect_mean refuses unequal days whose variance underflows to nothing", {
  # Unequal days scaled past the range where a squared deviation stays a
  # number: the variance with the patients as clusters underflows to 0, as
  # the equal days leave theirs, and no baseline is left to estimate
  # against - the values themselves say these days are not equal.
  clusters <- list(c(2, 9, 4), c(5, 5, 30), c(1, 2), c(8, 7, 6, 5))
  got <- neoipcr:::.design_effect_mean(lapply(clusters, function(x) x * 1e-170))
  expect_equal(got$status, "not_estimable")
})

test_that(".design_effect_mean exceeds 1 when the departments' means differ", {
  set.seed(1)
  low <- stats::rgamma(10, shape = 2, rate = 0.5)
  high <- stats::rgamma(10, shape = 2, rate = 0.15)
  got <- neoipcr:::.design_effect_mean(list(low, high))
  expect_gt(got$effect, 1)
  # Two clusters give one degree of freedom in exact arithmetic.
  expect_gt(got$df, 0.999)
  expect_equal(neoipcr:::.design_effect_mean(list(low))$status, "few_clusters")
})

test_that(".design_effect_mean divides the CR2 variance by the patients' variance when the days are equal within departments", {
  # Two patients of two days each, two of five: the CR2 variance of the
  # pooled mean is 2.25, the variance with the patients as clusters is the
  # days' variance over their number, 3 / 4, and equal denominators leave
  # one degree of freedom - the seven steps' closed form by hand.
  got <- neoipcr:::.design_effect_mean(list(c(2, 2), c(5, 5)))
  expect_equal(got$variance, 2.25)
  expect_equal(got$df, 1)
  expect_equal(got$effect, 3 * (stats::qt(0.975, df = 1) / stats::qnorm(0.975))^2)
})

test_that(".design_effect_mean's baseline is the whole days' variance, not the within-department one", {
  # Days differing within each department too, of c(1, 3) and c(5, 7): the
  # CR2 variance is 4 and the variance with the patients as clusters is
  # (9 + 1 + 1 + 9) / 3 / 4, the whole variance of the days, while the
  # within-department variance 2 only feeds the working model.
  got <- neoipcr:::.design_effect_mean(list(c(1, 3), c(5, 7)))
  expect_equal(got$variance, 4)
  expect_equal(got$df, 1)
  expect_equal(got$effect, 2.4 * (stats::qt(0.975, df = 1) / stats::qnorm(0.975))^2)
})

test_that("the widening takes both quantiles at the level", {
  # §13.1.4 step 6 gives t and z one probability, 1 - (1 - level)/2, of the
  # t distribution on the degrees of freedom and of the normal: at 90% both
  # move to the 95th percentile of their distribution, and the factor tends
  # to 1 as the degrees of freedom grow. The hand-computed case of the
  # two-department rows above, one degree of freedom.
  got <- neoipcr:::.design_effect_mean(list(c(2, 2), c(5, 5)),
                                       conf.level = 0.90)
  expect_equal(got$effect,
               3 * (stats::qt(0.95, df = 1) / stats::qnorm(0.95))^2)
})

test_that("the count engine takes its widening at the level too", {
  # Two clusters of one shared denominator leave tau2 at 0, since the
  # weighted squared deviations 100 * 0.01^2 + 100 * 0.01^2 = 0.02 equal
  # (G - 1) * b = 0.02, and the equal denominators leave one degree of
  # freedom. The residuals (1, -1) and working variance 0.02 / 100 give a
  # CR2 variance of 2 * 2 / 200^2 = 1e-4 over the baseline 0.02 / 200 =
  # 1e-4, a base ratio of 1, so the effect is the widening alone, (t / z)^2
  # at the level's quantile.
  got <- neoipcr:::.design_effect(c(3, 1), c(100, 100), "poisson",
                                  conf.level = 0.90)
  expect_equal(got$status, "ok")
  expect_equal(got$df, 1)
  expect_equal(got$effect, (stats::qt(0.95, df = 1) / stats::qnorm(0.95))^2)
})

test_that(".design_effect_mean validates its clusters", {
  expect_error(neoipcr:::.design_effect_mean(list(c(1, NA), c(2, 3))),
               "hold only finite values")
  expect_error(neoipcr:::.design_effect_mean(list(c(-1, -1), c(-1, -1))),
               "non-negative")
  expect_error(neoipcr:::.design_effect_mean(list(c(-1, 2), c(3, 4))),
               "non-negative")
  expect_error(neoipcr:::.design_effect_mean(list(numeric(0), c(1, 2))),
               "at least one value")
  expect_error(neoipcr:::.design_effect_mean(c(1, 2, 3)),
               "list of numeric vectors")
})

test_that("the interval engines refuse a missing confidence level", {
  # A missing level is a value no interval rests on: every engine refuses
  # it at its entry, before any estimate is reported with it.
  expect_error(neoipcr:::.design_effect_mean(list(c(1, 3), c(5, 7)),
                                             conf.level = NA_real_),
               "not a numeric")
  expect_error(neoipcr:::.design_effect(c(5, 0, 12), c(1000, 800, 1200),
                                        "poisson", conf.level = NA_real_),
               "not a numeric")
  expect_error(neoipcr:::.gamma_rate_ci(5, 100, conf.level = NA_real_),
               "not a numeric")
  expect_error(neoipcr:::.clopper_pearson_ci(5, 20, conf.level = NA_real_),
               "not a numeric")
  expect_error(neoipcr:::.order_statistic_quartile_ci(
    events = c(5, 12, 30, 8), exposure = c(100, 200, 300, 150),
    conf.level = NA_real_), "not a numeric")
})

test_that("the interval engines refuse infinite inputs", {
  # An infinite count or denominator is a caller bug, not a degenerate
  # figure: the interval it would leave has no rate in it. A NaN is a
  # corrupt value too, not the structurally absent NA the quartile engine
  # admits.
  expect_error(neoipcr:::.clopper_pearson_ci(Inf, Inf), "not `Inf`")
  expect_error(neoipcr:::.clopper_pearson_ci(10, Inf), "not `Inf`")
  expect_error(neoipcr:::.gamma_rate_ci(5, Inf), "not `Inf`")
  expect_error(neoipcr:::.gamma_rate_ci(Inf, 100), "not `Inf`")
  expect_error(neoipcr:::.design_effect(c(1, 2), c(Inf, 100), "poisson"),
               "must be finite")
  expect_error(neoipcr:::.design_effect(c(1, Inf), c(100, 100), "poisson"),
               "must be finite")
  expect_error(neoipcr:::.design_effect_mean(list(c(1, Inf), c(2, 3))),
               "hold only finite values")
  expect_error(neoipcr:::.order_statistic_quartile_ci(c(1, Inf), c(100, 100)),
               "hold finite values")
  expect_error(neoipcr:::.order_statistic_quartile_ci(c(1, 2), c(100, Inf)),
               "hold finite values")
  expect_error(neoipcr:::.order_statistic_quartile_ci(c(1, NaN), c(100, 100)),
               "hold finite values")
  expect_error(neoipcr:::.order_statistic_quartile_ci(c(1, 2), c(100, 100),
                                                      multiplier = Inf),
               "not `Inf`")
})

test_that("both engines read the all-zero state alike", {
  # The same status vocabulary for the same degenerate input: no events, and
  # nothing for the design effect to estimate.
  expect_equal(
    neoipcr:::.design_effect(c(0, 0, 0), c(3, 3, 3), "poisson")$status,
    "zero_events")
  expect_equal(
    neoipcr:::.design_effect_mean(list(c(0, 0, 0), c(0, 0, 0)))$status,
    "zero_events")
})

test_that("the engines refuse a result the traces leave without a value", {
  # Denominators small enough for the working variance to overflow leave the
  # traces NaN; that is not an estimated design effect.
  got <- neoipcr:::.design_effect(c(1, 1), c(1e-200, 1e-200), "poisson")
  expect_equal(got$status, "not_estimable")
  expect_true(is.na(got$effect))
  expect_true(is.na(got$df))
  # The same class wherever an intermediate overflows: a pooled rate whose
  # own division overflows, and a within-department sum of squares that does.
  expect_equal(neoipcr:::.design_effect(c(2, 3), c(1e-320, 1e-320),
                                        "poisson")$status, "not_estimable")
  expect_equal(neoipcr:::.design_effect_mean(list(c(1e155, 1), c(1, 1)))$status,
               "not_estimable")
  # And its mirror: inputs that fit in doubles while their pooled sums do
  # not, leaving no pooled figure to estimate - where the sums stay finite,
  # as for every figure of ordinary size, the estimable zero keeps its own
  # status.
  expect_equal(neoipcr:::.design_effect(c(1, 2), c(1e308, 1e308),
                                        "poisson")$status, "not_estimable")
  expect_equal(neoipcr:::.design_effect(c(1, 2), c(9e307, 9e307),
                                        "binomial")$status, "not_estimable")
  expect_equal(
    neoipcr:::.design_effect_mean(list(c(1e308, 1e308), c(1, 1)))$status,
    "not_estimable")
  # And the shape of it where the products overflow to infinity without a
  # missing value anywhere: every sum and the design effect's intermediates
  # stay finite while the CR2 variance itself overflows, which an infinite
  # design effect would divide the counts away in the interval.
  expect_equal(neoipcr:::.design_effect(c(2e154, 0, 0), rep(1e150, 3),
                                        "poisson")$status, "not_estimable")
})

# --- .kish_effective_number() -----------------------------------------------------

test_that(".kish_effective_number is the squared sum over the sum of squares", {
  expect_equal(neoipcr:::.kish_effective_number(c(10, 20, 30)),
               (10 + 20 + 30)^2 / (10^2 + 20^2 + 30^2))
  # One infant is one effective infant however long its stay.
  expect_equal(neoipcr:::.kish_effective_number(250), 1)
  # Equal stays give the headcount.
  expect_equal(neoipcr:::.kish_effective_number(rep(40, 12)), 12)
  expect_error(neoipcr:::.kish_effective_number(c(10, -1)), "non-negative")
  expect_error(neoipcr:::.kish_effective_number(c(0, 0)),
               "at least one positive")
})

# --- the department figure's choice of design effect ------------------------------

test_that(".department_design_effect keeps a design effect of 1 for a share of patients", {
  got <- neoipcr:::.department_design_effect(
    own = list(effect = 9, df = 4), network = 25, has_reference = TRUE,
    counts_patients_once = TRUE)
  expect_equal(got$effect, 1)
  expect_equal(got$source, "patients_once")
  expect_equal(got$df, NA_real_)
  # The share carries no degrees of freedom: §13.1.2 keeps its flag on the
  # effective denominator alone, so the discarded design effect's own
  # degrees of freedom must not reach the degrees-of-freedom flag.
  expect_true(is.na(got$own_df))
  expect_false(neoipcr:::.figure_flags(df = got$own_df)$df_low)
})

test_that(".department_design_effect keeps its own when the degrees of freedom carry", {
  own <- list(effect = 7.5, df = 12.4)
  got <- neoipcr:::.department_design_effect(
    own = own, network = 25, has_reference = TRUE)
  expect_equal(got$effect, 7.5)
  expect_equal(got$source, "own")
  # Exactly 8 degrees of freedom are enough: 9 patients of equal denominators
  # give them, a hair off in binary fractions.
  for (df in c(8, 8 - 1e-9))
    expect_equal(neoipcr:::.department_design_effect(
      own = list(effect = 7.5, df = df), network = 25)$source, "own")
  expect_equal(neoipcr:::.department_design_effect(
    own = list(effect = 7.5, df = 7.99), network = 25)$source, "network")
  # With a reference or without, 8 or more degrees of freedom keep their own.
  got_no_ref <- neoipcr:::.department_design_effect(
    own = own, network = NULL, has_reference = FALSE, counts_days = TRUE,
    denominator = 1000, kish = 400)
  expect_equal(got_no_ref$effect, 7.5)
})

test_that(".department_design_effect declines an own design effect it cannot read", {
  # A degenerate engine result carries NA effect and degrees of freedom: it
  # is not a design effect of its own, and the figure takes the network's.
  got <- neoipcr:::.department_design_effect(
    own = list(effect = NA_real_, df = NA_real_), network = 3,
    has_reference = TRUE)
  expect_equal(got$effect, 3)
  expect_equal(got$source, "network")
})

test_that("the degrees-of-freedom flag tests the figure's own degrees of freedom", {
  # The API design's §13.1.2: a department's figure whose own design effect
  # rests below 8 degrees of freedom carries the flag even where the figure
  # then takes the network's or the fallback design effect, so the ladder
  # hands the own degrees of freedom along with its choice.
  with_network <- neoipcr:::.department_design_effect(
    own = list(effect = 42, df = 4), network = 25, has_reference = TRUE,
    counts_days = TRUE, denominator = 1000, kish = 2.6)
  expect_equal(with_network$source, "network")
  expect_equal(with_network$own_df, 4)
  expect_true(neoipcr:::.figure_flags(df = with_network$own_df)$df_low)

  kept_own <- neoipcr:::.department_design_effect(
    own = list(effect = 7.5, df = 12.4), network = 25, has_reference = TRUE)
  expect_equal(kept_own$source, "own")
  expect_equal(kept_own$own_df, 12.4)
  expect_false(neoipcr:::.figure_flags(df = kept_own$own_df)$df_low)

  # Where the figure has no design effect of its own there is nothing for
  # the flag to test.
  no_own <- neoipcr:::.department_design_effect(
    own = NULL, network = 25, has_reference = TRUE)
  expect_true(is.na(no_own$own_df))
})

test_that(".department_design_effect takes the network's where its own leaves too little", {
  # A 0, a share of 100%, a figure from a single patient and a figure below 8
  # degrees of freedom take the network's design effect where a reference
  # stores one.
  for (case in list(
    list(own = NULL, is_zero = TRUE),
    list(own = NULL, is_full_share = TRUE),
    list(own = NULL, is_zero = FALSE, n_patients = 1),
    list(own = list(effect = 42, df = 1), is_zero = FALSE))) {
    got <- do.call(neoipcr:::.department_design_effect, c(
      case, list(network = 25, has_reference = TRUE, counts_days = TRUE,
                 denominator = 1000, kish = 2.6)))
    expect_equal(got$effect, 25)
    expect_equal(got$source, "network")
  }
})

test_that(".department_design_effect falls back without a reference by the row's kind", {
  # A 0 of a row that counts days takes Kish's effective number of the
  # department's patients: S / kish.
  kish <- (500 + 300 + 200)^2 / (500^2 + 300^2 + 200^2)
  days <- neoipcr:::.department_design_effect(
    own = NULL, network = NULL, has_reference = FALSE, counts_days = TRUE,
    is_zero = TRUE, denominator = 1000, kish = kish)
  expect_equal(days$effect, 1000 / kish)
  expect_equal(days$source, "fallback")

  # A 0 of a row that does not count days counts its events as independent.
  other <- neoipcr:::.department_design_effect(
    own = NULL, network = NULL, has_reference = FALSE, counts_days = FALSE,
    is_zero = TRUE, denominator = 800, n_patients = 4)
  expect_equal(other$effect, 1)
  expect_equal(other$source, "fallback")

  # The mean days per exposed patient and the operations per patient operated
  # on take an effective count equal to their number of patients, 1 for one.
  mean_days <- neoipcr:::.department_design_effect(
    own = NULL, network = NULL, has_reference = FALSE,
    effective_count_patients = TRUE, is_zero = FALSE,
    numerator = 260, n_patients = 8)
  expect_equal(mean_days$effect, 260 / 8)
  single <- neoipcr:::.department_design_effect(
    own = NULL, network = NULL, has_reference = FALSE,
    effective_count_patients = TRUE, is_zero = FALSE,
    numerator = 45, n_patients = 1)
  expect_equal(single$effect, 45)
})

test_that(".department_design_effect takes the larger of fallback and own without a reference", {
  # The API design's §13.1.4 item 4: without a reference, a figure of 2 or
  # more patients with a design effect of its own takes the larger of that
  # fallback and its own.
  kish <- (500 + 300 + 200)^2 / (500^2 + 300^2 + 200^2)
  fallback_larger <- neoipcr:::.department_design_effect(
    own = list(effect = 50, df = 2.3), network = NULL, has_reference = FALSE,
    counts_days = TRUE, denominator = 1000, kish = kish, n_patients = 3)
  expect_equal(fallback_larger$effect, 1000 / kish)
  expect_equal(fallback_larger$source, "fallback")

  own_larger <- neoipcr:::.department_design_effect(
    own = list(effect = 4000, df = 2.3), network = NULL, has_reference = FALSE,
    counts_days = TRUE, denominator = 1000, kish = kish, n_patients = 3)
  expect_equal(own_larger$effect, 4000)
  expect_equal(own_larger$source, "own")
})

test_that(".department_design_effect reads a reference storing no number as none", {
  # network = NA is a reference that stores no number for the row: the
  # figure falls as a row without a reference does, rather than carrying an
  # NA effect into the effective value its flag would have to test.
  got <- neoipcr:::.department_design_effect(
    own = NULL, network = NA_real_, has_reference = TRUE, is_zero = TRUE)
  expect_equal(got$source, "fallback")
  expect_equal(got$effect, 1)
  # Were the NA let through, the effective value it leaves would carry no
  # proof of a count up to the threshold; the flag refuses to read it as
  # enough.
  expect_true(neoipcr:::.figure_flags(effective_value = NA_real_)$sparse_data)
})

test_that(".department_design_effect asks its callers for the values a branch needs", {
  # Each branch refuses where it needs what the call left out, so a missing
  # argument cannot read as a design effect of 1 on a row counting days of
  # nothing or of 9 on nothing.
  expect_error(neoipcr:::.department_design_effect(
    own = NULL, network = NULL, has_reference = FALSE, counts_days = TRUE,
    is_zero = TRUE, denominator = 1000),
  "kish` is required")                       # no kish
  expect_error(neoipcr:::.department_design_effect(
    own = NULL, network = NULL, has_reference = FALSE, counts_days = TRUE,
    is_zero = TRUE, kish = 400),
  "denominator` is required")                # no denominator
  expect_error(neoipcr:::.department_design_effect(
    own = NULL, network = NULL, has_reference = FALSE,
    effective_count_patients = TRUE, is_zero = FALSE, numerator = 260),
  "n_patients` are required")
  expect_error(neoipcr:::.department_design_effect(
    own = NULL, network = NULL, has_reference = FALSE,
    effective_count_patients = TRUE, is_zero = FALSE, n_patients = 8),
  "numerator` and `n_patients` are required")
  # The own-versus-fallback comparison needs the patient count too.
  expect_error(neoipcr:::.department_design_effect(
    own = list(effect = 42, df = 4), network = NULL, has_reference = FALSE,
    counts_days = TRUE, denominator = 1000, kish = 400),
  "n_patients` is required beside")
  # No effect a figure takes sits below 1: a reference storing one, or a
  # row whose fallback comes below it, contradicts its own row.
  expect_error(neoipcr:::.department_design_effect(
    own = NULL, network = 0.5, has_reference = TRUE),
  "must be at least 1")
  expect_error(neoipcr:::.department_design_effect(
    own = NULL, network = NULL, has_reference = FALSE, counts_days = TRUE,
    is_zero = TRUE, denominator = 100, kish = 400),
  "must be at least 1")
})

test_that(".department_design_effect takes nothing that is not a finite number at or above 1", {
  # The refusal covers the non-finite as much as the small: a value that is
  # no value divides nothing, and one without bound divides the counts away
  # - either way the effective value and the flags are left without a
  # figure to read.
  expect_error(neoipcr:::.department_design_effect(
    own = NULL, network = Inf, has_reference = TRUE))
  expect_error(neoipcr:::.department_design_effect(
    own = NULL, network = NULL, has_reference = FALSE, counts_days = TRUE,
    is_zero = TRUE, denominator = 1e308, kish = 1e-308))
  expect_error(neoipcr:::.department_design_effect(
    own = NULL, network = NULL, has_reference = FALSE, counts_days = TRUE,
    is_zero = TRUE, denominator = NaN, kish = 400))
  expect_error(neoipcr:::.department_design_effect(
    own = list(effect = Inf, df = 20), network = NULL, has_reference = FALSE,
    counts_days = TRUE, denominator = 1000, kish = 400, n_patients = 3))
  # No number stands with a reference: a NaN stored for the row reads as
  # none, as NA does, and the figure falls rather than taking it.
  expect_equal(neoipcr:::.department_design_effect(
    own = NULL, network = NaN, has_reference = TRUE, is_zero = TRUE)$source,
    "fallback")
})

# --- the flags -------------------------------------------------------------------

test_that(".figure_flags marks the effective value below 16, never at 16", {
  expect_true(neoipcr:::.figure_flags(effective_value = 15.999)$sparse_data)
  expect_false(neoipcr:::.figure_flags(effective_value = 16)$sparse_data)
  expect_true(neoipcr:::.figure_flags(effective_value = 0)$sparse_data)
  # The threshold is configurable; 16 is its default.
  expect_false(neoipcr:::.figure_flags(effective_value = 15.999, threshold = 10)$sparse_data)
  # Raising the threshold past a count makes that count sparse. The surgery
  # table's backfilled own zero derives its sparse flag from .figure_flags()
  # rather than a literal, so this configurable threshold — not a second
  # hard-coded 16 — is the bar the backfill will ride.
  expect_false(neoipcr:::.figure_flags(effective_value = 16, threshold = 16)$sparse_data)
  expect_true(neoipcr:::.figure_flags(effective_value = 16, threshold = 20)$sparse_data)
  # A value given but missing proves nothing; one not given leaves nothing
  # for the flag to test.
  expect_true(neoipcr:::.figure_flags(effective_value = NA_real_)$sparse_data)
  expect_false(neoipcr:::.figure_flags()$sparse_data)
})

test_that(".figure_flags marks the degrees of freedom below 8 after rounding", {
  expect_true(neoipcr:::.figure_flags(df = 7.9999991)$df_low)
  # Equal denominators give G - 1 only in exact arithmetic: a 7.9999996
  # rounds to 8 at six places and is not marked, while a 7.9999991 rounds
  # to 7.999999 and is.
  expect_false(neoipcr:::.figure_flags(df = 7.9999996)$df_low)
  expect_false(neoipcr:::.figure_flags(df = 8)$df_low)
  expect_false(neoipcr:::.figure_flags(df = NA_real_)$df_low)
})

test_that(".figure_flags marks a figure from fewer than 9 patients", {
  expect_true(neoipcr:::.figure_flags(n_patients = 8)$few_patients)
  expect_false(neoipcr:::.figure_flags(n_patients = 9)$few_patients)
  # A share whose denominator counts the patients once carries the flag on
  # its effective denominator alone.
  expect_false(neoipcr:::.figure_flags(effective_value = 5, n_patients = 5,
                                       counts_patients_once = TRUE)$few_patients)
  expect_error(neoipcr:::.figure_flags(n_patients = NA_real_), "whole number")
})

test_that(".figure_flags always marks a figure without an interval", {
  # A pooled 0, a pooled share of 100%, a pooled figure from fewer than 2
  # departments and a share whose days exceed its denominator.
  expect_true(neoipcr:::.figure_flags(no_interval = TRUE)$sparse_data)
  expect_true(neoipcr:::.figure_flags(no_interval = TRUE,
                                      effective_value = 500)$sparse_data)
})

# --- the lower limit's cut ---------------------------------------------------------

test_that(".cut_ci_lower never lets a lower limit below the measure's minimum", {
  expect_equal(neoipcr:::.cut_ci_lower(c(0.4, 1.5, 0), 1), c(1, 1.5, 1))
  expect_equal(neoipcr:::.cut_ci_lower(c(97.2, 100), 100), c(100, 100))
  expect_equal(neoipcr:::.cut_ci_lower(c(0, 3), 0), c(0, 3))
  expect_equal(neoipcr:::.cut_ci_lower(NA_real_, 1), NA_real_)
})

test_that(".cut_ci_upper never lets an upper limit above the most that a measure can take", {
  expect_equal(neoipcr:::.cut_ci_upper(c(7960.5, 599.9, 600), 600), c(600, 599.9, 600))
  expect_equal(neoipcr:::.cut_ci_upper(NA_real_, 600), NA_real_)
  # A measure without such a value keeps its limit.
  expect_equal(neoipcr:::.cut_ci_upper(7960.5, Inf), 7960.5)
})

test_that(".measure_minimum knows the measures whose minimum is not 0", {
  expect_equal(neoipcr:::.measure_minimum("rate"), 0)
  expect_equal(neoipcr:::.measure_minimum("operations_per_patient"), 1)
  expect_equal(neoipcr:::.measure_minimum("mean_days_exposed"), 1)
  expect_equal(neoipcr:::.measure_minimum("agents_per_infection"), 100)
  expect_error(neoipcr:::.measure_minimum("share"), "must be one of")
})

# --- determinism, the untouched RNG, and the shared invariants -----------------------

test_that("the interval machinery is deterministic and leaves the RNG alone", {
  set.seed(999)
  expected <- stats::runif(1)
  set.seed(999)
  args <- list(y = c(5, 0, 12, 3, 8, 20), w = c(1000, 800, 1200, 600, 900, 1500))
  first <- do.call(neoipcr:::.design_effect, c(args, list(family = "poisson")))
  second <- do.call(neoipcr:::.design_effect, c(args, list(family = "poisson")))
  quartiles <- neoipcr:::.order_statistic_quartile_ci(args$y, args$w, multiplier = 1000)
  expect_equal(first, second)
  expect_equal(quartiles,
               neoipcr:::.order_statistic_quartile_ci(args$y, args$w, multiplier = 1000))
  actual <- stats::runif(1)
  expect_equal(actual, expected)
})

test_that("the interval machinery never consumes the RNG", {
  # The intervals are closed-form, and the API design's per-row budget
  # follows from that: a regression into resampling would consume the RNG,
  # which this catches on any machine at any load, unlike a timed bound.
  set.seed(999)
  expected <- stats::runif(3)
  set.seed(999)
  w30 <- rep(c(800, 950, 1100, 1300), length.out = 30)
  y30 <- seq(2, 31)
  neoipcr:::.gamma_rate_ci(37, 12345, multiplier = 1000)
  neoipcr:::.clopper_pearson_ci(12, 40, scale = 100)
  neoipcr:::.order_statistic_quartile_ci(y30, w30, multiplier = 1000)
  neoipcr:::.design_effect(y30, w30, "poisson")
  neoipcr:::.design_effect_mean(split(y30, rep(1:6, each = 5)))
  neoipcr:::.kish_effective_number(y30)
  expect_equal(stats::runif(3), expected)
})

test_that(".design_effect's closed form matches the matrix form at 30 clusters", {
  w30 <- rep(c(800, 950, 1100, 1300), length.out = 30)
  y30 <- seq(2, 31)
  expected <- matrix_design_effect(y30, w30, "poisson")
  got <- neoipcr:::.design_effect(y30, w30, family = "poisson")
  expect_equal(got$tau2, expected$tau2)
  expect_equal(got$variance, expected$variance)
  expect_equal(got$df, expected$df)
  expect_equal(got$effect, expected$effect)
})

test_that(".design_effect's closed form matches the matrix form at patient size", {
  # A department's patient clusters, denominators small counts of days: the
  # closed form sums its pair terms over the distinct denominators weighted
  # by their multiplicities, the matrix form knows only the clusters.
  set.seed(11)
  for (G in c(200L, 500L)) {
    w <- sample(1:20, G, replace = TRUE)
    y <- sample(0:3, G, replace = TRUE)
    if (sum(y) == 0) y[1] <- 1
    expected <- matrix_design_effect(y, w, "poisson")
    got <- neoipcr:::.design_effect(y, w, family = "poisson")
    expect_equal(got$df, expected$df, tolerance = 1e-6)
    expect_equal(got$effect, expected$effect, tolerance = 1e-6)
  }
  # One denominator value, many clusters: the within-value pair term with a
  # multiplicity the tests' small cases never reach.
  y <- sample(0:5, 300, replace = TRUE)
  expected <- matrix_design_effect(y, rep(1000, 300), "poisson")
  got <- neoipcr:::.design_effect(y, rep(1000, 300), family = "poisson")
  expect_equal(got$df, expected$df, tolerance = 1e-6)
  expect_equal(got$effect, expected$effect, tolerance = 1e-6)
})

test_that("a denominator shared by 46,342 clusters keeps the multiplicity in doubles", {
  # The within-value pair term multiplies mult (mult - 1) for a denominator
  # shared by mult clusters: taken in tabulate's integers the product
  # overflows to NA from 46,342 clusters, a size a network's share over
  # patients each exposed a day reaches.
  y <- rep(c(0, 1, 2, 3), length.out = 46342)
  got <- neoipcr:::.design_effect(y, rep(10, 46342), "poisson")
  expect_equal(got$status, "ok")
  expect_equal(round(got$df, 6), 46341)  # G - 1 in exact arithmetic
  expect_gte(got$effect, 1)
  expect_true(is.finite(got$variance))
})

test_that("a wired figure over no positive denominator counts contributors by role and flags its few patients when own", {
  own <- neoipcr:::.wired_rate_figure(0, 0, role = "own", basis = "count")
  ref <- neoipcr:::.wired_rate_figure(0, 0, role = "reference", basis = "count")

  expect_true(own$no_interval)
  expect_true(own$sparse_data)
  expect_equal(own$n_contributing_patients, 0L)
  expect_true(own$few_patients)
  expect_true(is.na(ref$n_contributing_patients))
  expect_false(ref$few_patients)
})

test_that("an interval is never empty and a share stays inside its bounds", {
  y <- c(5, 0, 12, 3, 8, 20)
  w <- c(1000, 800, 1200, 600, 900, 1500)
  de <- neoipcr:::.design_effect(y, w, "poisson")
  ci <- neoipcr:::.gamma_rate_ci(sum(y) / de$effect, sum(w) / de$effect,
                                 multiplier = 1000)
  expect_lte(ci$lower, ci$rate)
  expect_gte(ci$upper, ci$rate)

  ys <- c(15, 8, 22, 5, 18, 30)
  ws <- c(20, 10, 25, 8, 20, 35)
  de_s <- neoipcr:::.design_effect(ys, ws, "binomial")
  ci_s <- neoipcr:::.clopper_pearson_ci(sum(ys) / de_s$effect, sum(ws) / de_s$effect,
                                        scale = 100)
  expect_gte(ci_s$lower, 0)
  expect_lte(ci_s$upper, 100)
})

# The share rows of a wired table take the binomial design effect and
# Clopper-Pearson's interval on their effective days (§13.1.4 items 2 and 3);
# rows counting days per measure stay on the Poisson effect and the gamma
# interval. These tests pin the row's method, the flags on the effective
# count of days, and the row that a missing day count leaves behind.

test_that("a share row takes the binomial design effect and its Clopper-Pearson bounds", {
  # Twenty patients of 25 days, nineteen of them at 25 device-days and one at
  # 6: the share stands at 96.2 % over spread no Poisson working variance
  # would think large, so the binomial design effect parts ways with the
  # Poisson one and the interval is Clopper-Pearson's on the effective days.
  y <- c(6, rep(25, 19))
  w <- rep(25, 20)
  de_b <- neoipcr:::.design_effect(y, w, "binomial")
  de_p <- neoipcr:::.design_effect(y, w, "poisson")
  expect_gt(de_b$effect, de_p$effect)

  row <- neoipcr:::.wired_rate_figure(
    y, w, multiplier = 100, role = "reference", counts_days = TRUE,
    family = "binomial", basis = "count")
  ci <- neoipcr:::.clopper_pearson_ci(sum(y) / de_b$effect,
                                      sum(w) / de_b$effect, scale = 100)
  pooled <- neoipcr:::.pooled_limits(sum(y), sum(w), de_b$effect, "binomial",
                                     multiplier = 100)
  # The reference stores the limits at 1 decimal, rounded outwards.
  expect_equal(row$ci_lower, floor(pooled$lower * 10) / 10)
  expect_equal(row$ci_upper, ceiling(ci$upper * 10) / 10)
  expect_lte(row$ci_upper, 100)
  # The same clusters as a department's patients store them in full, with the
  # effective count beside them.
  own <- neoipcr:::.wired_rate_figure(
    y, w, multiplier = 100, role = "own", counts_days = TRUE,
    family = "binomial", basis = "count")
  expect_equal(own$ci_lower, ci$lower)
  expect_equal(own$ci_upper, ci$upper)
  expect_equal(own$effective_value, sum(y) / de_b$effect)
})

test_that("a pooled rate's upper limit takes the design effect of the rate it stands at", {
  # Ten departments of 1,000 days with 3 to 27 events, 10 per 1,000 days in
  # all: rates that differ this much spread wider still around a higher rate.
  y <- c(3, 4, 5, 6, 7, 8, 10, 12, 18, 27)
  w <- rep(1000, 10)
  effect <- neoipcr:::.design_effect(y, w, "poisson")$effect
  at_estimate <- neoipcr:::.gamma_rate_ci(100 / effect, 1e4 / effect,
                                          multiplier = 1000)
  expect_lt(at_estimate$upper, 20)
  at_limit <- 1 + (effect - 1) * at_estimate$upper / 10
  upper <- stats::qgamma(0.975, 100 / at_limit + 1) / (1e4 / at_limit) * 1000
  expect_gt(upper, at_estimate$upper + 1)

  row <- neoipcr:::.wired_rate_figure(y, w, multiplier = 1000,
                                      role = "reference", basis = "count")
  # The row is sparse, so its upper limit has 2 digits.
  expect_true(row$sparse_data)
  expect_equal(row$ci_upper, ceiling(upper))
  expect_gt(row$ci_upper, ceiling(at_estimate$upper))
  # Below the figure the spread is narrower; no limit moves towards the figure.
  expect_equal(row$ci_lower, floor(at_estimate$lower * 10) / 10)

  # A department's own figure, its patients the clusters, keeps the effect of
  # its figure at both limits.
  own <- neoipcr:::.wired_rate_figure(y, w, multiplier = 1000, role = "own",
                                      basis = "count")
  expect_equal(own$ci_lower, at_estimate$lower)
  expect_equal(own$ci_upper, at_estimate$upper)
})

test_that("the part of a pooled design effect above 1 at most doubles at a limit", {
  # Two events in 26 departments of 100 days: the first upper limit lies more
  # than 3 times above the rate, for want of events and not for a spread.
  y <- c(1, 1, rep(0, 24))
  w <- rep(100, 26)
  effect <- neoipcr:::.design_effect(y, w, "poisson")$effect
  first <- stats::qgamma(0.975, 2 / effect + 1) / (2600 / effect)
  expect_gt(first, 3 * 2 / 2600)
  at_limit <- 1 + (effect - 1) * 2
  row <- neoipcr:::.wired_rate_figure(y, w, multiplier = 1000,
                                      role = "reference", basis = "count")
  expect_equal(
    row$ci_upper,
    ceiling(stats::qgamma(0.975, 2 / at_limit + 1) / (2600 / at_limit) * 1e4) / 10)
})

test_that("a pooled share's limit towards 50% takes the design effect of the share it stands at", {
  # Ten departments of 50, 16% of them in all.
  y <- c(1, 2, 3, 4, 5, 6, 8, 10, 14, 27)
  w <- rep(50, 10)
  row <- function(y) neoipcr:::.wired_rate_figure(
    y, w, multiplier = 100, role = "reference", family = "binomial",
    basis = "count")
  effect <- neoipcr:::.design_effect(y, w, "binomial")$effect
  at_estimate <- neoipcr:::.clopper_pearson_ci(80 / effect, 500 / effect)
  p <- at_estimate$upper
  at_limit <- 1 + (effect - 1) * p * (1 - p) / (0.16 * 0.84)
  upper <- neoipcr:::.clopper_pearson_ci(80 / at_limit, 500 / at_limit,
                                         scale = 100)$upper
  expect_gt(upper, p * 100 + 1)

  low <- row(y)
  expect_equal(low$ci_upper, ceiling(upper * 10) / 10)
  expect_equal(low$ci_lower, floor(at_estimate$lower * 1000) / 10)
  # The share of the others is the same table read the other way round.
  high <- row(w - y)
  expect_equal(high$ci_lower, 100 - low$ci_upper)
  expect_equal(high$ci_upper, 100 - low$ci_lower)

  # At 50%, where the spread of a share is widest, neither limit moves.
  half <- c(5, 10, 15, 20, 25, 25, 30, 35, 40, 45)
  effect <- neoipcr:::.design_effect(half, w, "binomial")$effect
  ci <- neoipcr:::.clopper_pearson_ci(250 / effect, 500 / effect, scale = 100)
  expect_equal(row(half)$ci_lower, floor(ci$lower * 10) / 10)
  expect_equal(row(half)$ci_upper, ceiling(ci$upper * 10) / 10)
})

test_that("a pooled rate's interval holds the true rate in 95 of 100 networks, whose departments differ strongly too", {
  # 26 departments of 2,700 days, their rates log-normal around 7 per 1,000
  # with a standard deviation of 1. The design effect of the figure at both
  # limits holds the true rate in about 91 of 100 such networks.
  withr::local_seed(20261228)
  days <- rep(2700, 26)
  holds <- vapply(seq_len(1500), function(i) {
    events <- stats::rpois(26, 0.007 * exp(stats::rnorm(26) - 0.5) * days)
    row <- neoipcr:::.wired_rate_figure(events, days, multiplier = 1000,
                                        role = "reference", basis = "count")
    row$ci_lower <= 7 && 7 <= row$ci_upper
  }, logical(1))
  expect_gt(mean(holds), 0.93)
})

test_that("a stored design effect is rounded up to 1 decimal, and one that has 1 decimal stands", {
  # 1.13 rounds up, not to the nearest. 1 + 0.1 + 0.1 is a hair above 1.2 in
  # binary fractions and still 1.2.
  expect_equal(neoipcr:::.stored_design_effect(
    c(1, 1.13, 1 + 0.1 + 0.1, 3.0001, NA)), c(1, 1.2, 1.2, 3.1, NA),
    tolerance = 1e-12)
})

test_that("a reference's limits are rounded outwards, one that has their precision stands", {
  # 0.1 + 0.2 is a hair above 0.3 in binary fractions and still 0.3, as
  # 0.57 * 100 is a hair below 57 and still 57.
  expect_equal(neoipcr:::.stored_lower_limit(c(0.0463, 5.39, 5.4, NA)),
               c(0, 5.3, 5.4, NA), tolerance = 1e-12)
  expect_equal(neoipcr:::.stored_upper_limit(c(0.0463, 70.91, 0.1 + 0.2, NA)),
               c(0.1, 71, 0.3, NA), tolerance = 1e-12)
  expect_equal(neoipcr:::.stored_lower_limit(c(5.9, 0.57 * 100, 0), "whole"),
               c(5, 57, 0), tolerance = 1e-12)
  expect_equal(neoipcr:::.stored_upper_limit(c(70.1, 100), "whole"),
               c(71, 100), tolerance = 1e-12)
  # At most 2 digits: 1 decimal below 10, and whole tens from 100 on.
  expect_equal(neoipcr:::.stored_lower_limit(c(0, 0.19, 5.39, 12.9, 57, 157, NA), "digits"),
               c(0, 0.1, 5.3, 12, 57, 150, NA), tolerance = 1e-12)
  expect_equal(neoipcr:::.stored_upper_limit(c(0, 0.11, 9.91, 9.97, 10.1, 99.2, 131, NA), "digits"),
               c(0, 0.2, 10, 10, 11, 100, 140, NA), tolerance = 1e-12)
})

test_that("the upper limit of a pooled rate has at most 2 digits from fewer than 8 departments and in a sparse row", {
  # `events` of each of `n` departments, alike but for the first two, over 100
  # each: the limits before the rounding come from the gamma quantiles, the upper
  # one on the design effect that it has there.
  limits <- function(n, events, multiplier = 100, ...) {
    y <- rep(events, n) + c(1, -1, rep(0, n - 2L))
    w <- rep(100, n)
    d <- neoipcr:::.design_effect(y, w)$effect
    upper <- \(d) stats::qgamma(0.975, sum(y) / d + 1) / (sum(w) / d)
    there <- 1 + (d - 1) * upper(d) / (sum(y) / sum(w))
    raw <- c(stats::qgamma(0.025, sum(y) / d) / (sum(w) / d), upper(there)) *
      multiplier
    row <- neoipcr:::.wired_rate_figure(
      y, w, multiplier = multiplier, role = "reference", basis = "count", ...)
    list(raw = raw, stored = c(row$ci_lower, row$ci_upper), sparse = row$sparse_data)
  }
  tenths <- \(x) c(floor(x[[1L]] * 10), ceiling(x[[2L]] * 10)) / 10

  # 7 departments: whole numbers from 10 on, tens from 100 on. The lower limit
  # keeps its decimal.
  few <- limits(7L, 30)
  expect_false(few$sparse)
  expect_gt(few$raw[[1L]], 10)
  expect_equal(few$stored, c(tenths(few$raw)[[1L]], ceiling(few$raw[[2L]])))
  expect_false(isTRUE(all.equal(few$stored, tenths(few$raw))))
  hundreds <- limits(7L, 30, multiplier = 1000)
  expect_equal(hundreds$stored[[2L]], ceiling(hundreds$raw[[2L]] / 10) * 10)
  # Below 10, 1 decimal says no more than 2 digits.
  small <- limits(7L, 30, multiplier = 10)
  expect_equal(small$stored, tenths(small$raw))
  # 8 departments: 1 decimal, but in a sparse row.
  enough <- limits(8L, 33)
  expect_false(enough$sparse)
  expect_equal(enough$stored, tenths(enough$raw))
  expect_false(enough$stored[[2L]] == round(enough$stored[[2L]]))
  sparse <- limits(8L, 33, threshold = 1e6)
  expect_true(sparse$sparse)
  expect_equal(sparse$stored, c(tenths(sparse$raw)[[1L]], ceiling(sparse$raw[[2L]])))
  # A figure whose table asks for it has the 2 digits whatever its row.
  coarse <- limits(8L, 33, minimum = list(departments = 0, denominator = 0,
                                          coarse_ratio = TRUE))
  expect_equal(coarse$stored, c(tenths(coarse$raw)[[1L]], ceiling(coarse$raw[[2L]])))
  # A department's own limits stand in full, and a share's keep 1 decimal.
  own <- neoipcr:::.wired_rate_figure(rep(30, 7), rep(100, 7), multiplier = 100,
                                      role = "own", basis = "count")
  expect_false(own$ci_upper == round(own$ci_upper, 1))
  for (basis in c("count", "denominator")) {
    share <- neoipcr:::.wired_rate_figure(
      c(31, 29, rep(30, 5)), rep(100, 7), multiplier = 100, role = "reference",
      family = "binomial", basis = basis)
    expect_false(share$sparse_data)
    expect_equal(share$ci_upper, round(share$ci_upper, 1))
    expect_false(share$ci_upper == round(share$ci_upper))
  }
})

test_that("a sparse share's limits stand in whole percents, a share's of days at 1 decimal, and a rate's upper one with 2 digits", {
  # Seven events over 26 of the denominator in 5 departments. The limits before
  # the rounding come from the beta and gamma quantiles on the counts over the
  # design effect.
  y <- c(1, 2, 0, 3, 1)
  w <- c(4, 6, 5, 7, 4)
  limits <- function(family, pooled = TRUE) {
    d <- neoipcr:::.design_effect(y, w, family = family)$effect
    on <- function(d) {
      events <- sum(y) / d
      exposure <- sum(w) / d
      if (family == "binomial")
        c(stats::qbeta(0.025, events, exposure - events + 1),
          stats::qbeta(0.975, events + 1, exposure - events))
      else
        c(stats::qgamma(0.025, events), stats::qgamma(0.975, events + 1)) / exposure
    }
    first <- on(d)
    if (!pooled) return(100 * first)
    # Above the figure of 7 in 26, the upper limit of a pooled one stands on
    # the design effect there.
    unit <- function(x) if (family == "binomial") x * (1 - x) else x
    there <- 1 + (d - 1) * min(2, unit(first[[2L]]) / unit(7 / 26))
    100 * c(first[[1L]], on(there)[[2L]])
  }
  stored <- function(family, basis, threshold, role = "reference") {
    row <- neoipcr:::.wired_rate_figure(
      y, w, multiplier = 100, role = role, family = family, basis = basis,
      threshold = threshold)
    expect_identical(row$sparse_data, threshold > 1)
    c(row$ci_lower, row$ci_upper)
  }
  at <- function(x, steps) c(floor(x[[1L]] * steps), ceiling(x[[2L]] * steps)) / steps
  share <- limits("binomial")
  rate <- limits("poisson")
  expect_equal(stored("binomial", "denominator", 1000), at(share, 1))
  expect_equal(stored("binomial", "denominator", 1), at(share, 10))
  expect_equal(stored("binomial", "count", 1000), at(share, 10))
  coarser <- c(at(rate, 10)[[1L]], at(rate, 1)[[2L]])
  expect_equal(stored("poisson", "count", 1000), coarser)
  expect_equal(stored("poisson", "denominator", 1000), coarser)
  # A department's own limits are not rounded.
  expect_equal(stored("binomial", "denominator", 1000, role = "own"),
               limits("binomial", pooled = FALSE))
})

test_that("a day-count row keeps the Poisson design effect and the gamma interval", {
  y <- c(5, 0, 12, 3, 8, 20)
  w <- c(1000, 800, 1200, 600, 900, 1500)
  row <- neoipcr:::.wired_rate_figure(y, w, multiplier = 1000,
                                      role = "reference", counts_days = TRUE,
                                      basis = "count")
  de <- neoipcr:::.design_effect(y, w, "poisson")
  ci <- neoipcr:::.gamma_rate_ci(sum(y) / de$effect, sum(w) / de$effect,
                                 multiplier = 1000)
  expect_equal(row$ci_lower, floor(ci$lower * 10) / 10)
  pooled <- neoipcr:::.pooled_limits(sum(y), sum(w), de$effect, "poisson",
                                     multiplier = 1000)
  # Above 10, with 2 digits from 6 departments.
  expect_equal(row$ci_upper, ceiling(pooled$upper))
  # 7.1 effective counts: the flag tests them though the reference stores
  # neither them nor the degrees of freedom.
  expect_lt(sum(y) / de$effect, 16)
  expect_true(row$sparse_data)
  expect_false(any(c("effective_value", "ci_df") %in% names(row)))
})

test_that("a share above its whole stores no limits, own and pooled alike", {
  # 135 recorded device-days over 120 patient-days in ten patients: rule 51's
  # exception lets such a stay through, and no printed interval may exclude
  # its own figure (§13.1.4 item 3, §13.1.2).
  y <- c(14, 14, 14, 14, 14, 13, 13, 13, 13, 13)
  w <- rep(12, 10)
  own <- neoipcr:::.wired_rate_figure(y, w, multiplier = 100, role = "own",
                                      counts_days = TRUE,
                                      family = "binomial", basis = "count")
  ref <- neoipcr:::.wired_rate_figure(y, w, multiplier = 100,
                                      role = "reference", counts_days = TRUE,
                                      family = "binomial", basis = "count")
  for (row in list(own, ref)) {
    expect_equal(row$pooled, 112.5)
    expect_true(row$no_interval)
    expect_true(row$sparse_data)
    expect_true(all(is.na(c(row$ci_lower, row$ci_upper))))
  }
})

test_that("a row that counts days is flagged on its effective count of days, the 0 included", {
  # Twenty patients of 25 days, none with the device: Kish's effective number
  # is the full 20 and the fallback effect divides the denominator's days
  # down to it - above the threshold - while the effective count of days the
  # flag tests is the 0 itself, so the row is flagged (§13.1.2).
  y <- rep(0, 20)
  w <- rep(25, 20)
  own <- neoipcr:::.wired_rate_figure(
    y, w, multiplier = 100, role = "own", counts_days = TRUE, basis = "count")
  expect_equal(own$effective_value, 0)
  expect_true(own$sparse_data)
  expect_false(own$few_patients)
  # The upper limit stands on the 20 patients, not the 500 days.
  expect_equal(own$ci_upper, stats::qgamma(0.975, 1) / 20 * 100)

  # The same on a nonzero row: the flag stands on the numerator's days,
  # which the row's own design effect divides down.
  y2 <- rep(20, 20)
  own2 <- neoipcr:::.wired_rate_figure(
    y2, w, multiplier = 100, role = "own", counts_days = TRUE,
    family = "binomial", basis = "count")
  de2 <- neoipcr:::.design_effect(y2, w, "binomial")
  expect_equal(own2$effective_value, sum(y2) / de2$effect)
  expect_lt(own2$effective_value, sum(y2))
})

test_that("a missing day count leaves the row no figure and a flag, and an absent denominator enters nothing", {
  # A cluster's missing day count leaves the row's numerator unknown: the row
  # stores no figure and is flagged rather than dividing by what the data
  # does not say.
  row <- neoipcr:::.wired_rate_figure(c(10, NA, 12, 8), c(100, 90, 80, 70),
                                      multiplier = 100, role = "own",
                                      counts_days = TRUE, basis = "count")
  expect_true(is.na(row$pooled))
  expect_true(row$no_interval)
  expect_true(row$sparse_data)
  expect_true(all(is.na(c(row$ci_lower, row$ci_upper))))
  expect_equal(row$n_contributing_patients, 4L)

  # A cluster whose denominator is missing enters no figure at all; the row
  # stands on the clusters that count, so its own role row is the figure the
  # known clusters give.
  known <- neoipcr:::.wired_rate_figure(c(10, 12, 8), c(100, 80, 70),
                                        multiplier = 100, role = "own",
                                        counts_days = TRUE, basis = "count")
  na_denom <- neoipcr:::.wired_rate_figure(c(10, 99, 12, 8),
                                           c(100, NA, 80, 70),
                                           multiplier = 100, role = "own",
                                           counts_days = TRUE, basis = "count")
  expect_equal(na_denom$pooled, known$pooled)
  expect_equal(na_denom$ci_upper, known$ci_upper)
  expect_equal(na_denom$n_contributing_patients, 3L)
})

test_that("the events of a cluster at a denominator of 0 count in the figure and in no design effect", {
  # Ten patients of 11 device-days, two of them with one infection each, and
  # an eleventh with one infection and no device-day: 3 infections over 110
  # days are 27.3 per 1000 (§13.1.4). The eleventh patient is no cluster: the
  # design effect, its degrees of freedom, and the contributing patients are
  # those of the ten.
  y <- c(1, 1, rep(0, 8), 1)
  w <- c(rep(11, 10), 0)
  de <- neoipcr:::.design_effect(y[1:10], w[1:10], "poisson")
  expect_gt(de$df, 8)
  own <- neoipcr:::.wired_rate_figure(y, w, multiplier = 1000, role = "own",
                                      basis = "count")
  expect_equal(own$pooled, 3 / 110 * 1000)
  expect_equal(own$effective_value, 3 / de$effect)
  expect_equal(own$ci_df, de$df)
  expect_equal(own$n_contributing_patients, 10L)
  ref <- neoipcr:::.wired_rate_figure(y, w, multiplier = 1000,
                                      role = "reference", basis = "count")
  expect_equal(ref$pooled, 3 / 110 * 1000)
  expect_equal(ref$ci_lower, floor(own$ci_lower * 10) / 10)
  expect_equal(
    ref$ci_upper,
    ceiling(neoipcr:::.pooled_limits(3, 110, de$effect, "poisson", 1000)$upper / 10) * 10)

  # An infection only a patient without a device-day has is no 0: the figure
  # stands at 1 over the ten's days, on the fallback of an effect of 1.
  lone <- neoipcr:::.wired_rate_figure(c(rep(0, 10), 1), w, multiplier = 1000,
                                       role = "own", basis = "count")
  expect_equal(lone$pooled, 1 / 110 * 1000)
  expect_equal(lone$ci_lower, stats::qgamma(0.025, 1) / 110 * 1000)
  expect_true(is.na(lone$ci_df))
})

test_that("a department's row stores the degrees of freedom its flag tests, whatever effect its interval takes", {
  # Four patients of 40 patient-days with 10, 11, 9, and 10 device-days: their
  # own effect rests on 3 degrees of freedom and falls below the
  # fallback's 40, Kish's 4 patients over 160 days, which the interval takes.
  # The degrees of freedom beside the flag stay the own effect's (§13.1.2).
  y <- c(10, 11, 9, 10)
  w <- rep(40, 4)
  de <- neoipcr:::.design_effect(y, w, "binomial")
  row <- neoipcr:::.wired_rate_figure(y, w, multiplier = 100, role = "own",
                                      counts_days = TRUE, family = "binomial",
                                      basis = "count")
  expect_lt(de$effect, 40)
  expect_equal(row$effective_value, 40 / 40)
  expect_true(row$df_low)
  expect_equal(row$ci_df, de$df)
})

test_that("a figure whose sums overflow or whose variance leaves no effect stores no limits", {
  # Two inputs the interval cannot be built from: denominators whose
  # working-variance ratio overflows, leaving `.design_effect` nothing to
  # widen, and denominators whose sum overflows to `Inf`, leaving no pooled
  # figure at all. Both store no limits and are flagged; the own role keeps
  # its fallback instead of dividing by an infinite sum or aborting on it. Five
  # departments contribute, so it is not their number that leaves none.
  tiny <- neoipcr:::.wired_rate_figure(1:5, 1:5 * 1e-308,
                                        multiplier = 100, role = "reference",
                                        counts_days = TRUE, basis = "count")
  expect_true(tiny$no_interval)
  expect_false(tiny$few_departments)
  expect_true(all(is.na(c(tiny$ci_lower, tiny$ci_upper))))
  expect_true(tiny$sparse_data)

  huge_own <- neoipcr:::.wired_rate_figure(c(1, 2), c(1.5e308, 1.5e308),
                                            multiplier = 100, role = "own",
                                            counts_days = TRUE,
                                            basis = "count")
  expect_true(is.na(huge_own$pooled))
  expect_true(huge_own$no_interval)
  expect_true(all(is.na(c(huge_own$ci_lower, huge_own$ci_upper))))
  expect_true(huge_own$sparse_data)
})

test_that("the wired engine refuses a multiplier that scales nothing", {
  # A row scaled by 0 or below is a bug in its builder, not a figure: the
  # engine refuses at its entry, as its sibling engines do.
  expect_error(neoipcr:::.wired_rate_figure(1, 1, multiplier = 0,
                                            basis = "count"),
               "`multiplier`")
  expect_error(neoipcr:::.wired_rate_figure(1, 1, multiplier = -100,
                                            basis = "count"),
               "`multiplier`")
  expect_error(neoipcr:::.wired_rate_figure(1, 1, multiplier = "1000",
                                            basis = "count"),
               "`multiplier`")
})

test_that("the wired engine refuses a figure whose basis it cannot read", {
  # The basis carries no default so that every call states its own row's,
  # and §13.1.2 flags a count on its effective count and any other share on
  # its effective denominator; an absent or misspelled basis is refused at the
  # engine's entry rather than guessed, as its sibling engines refuse a bad
  # multiplier.
  expect_error(neoipcr:::.wired_rate_figure(1, 1, multiplier = 100,
                                            role = "reference",
                                            family = "binomial"),
               "basis")
  expect_error(neoipcr:::.wired_rate_figure(1, 1, multiplier = 100,
                                            role = "reference",
                                            family = "binomial",
                                            basis = "numerator"),
               "basis")
})
