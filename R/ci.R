#' Exact Poisson confidence interval
#'
#' Computes exact Poisson confidence intervals for count-over-exposure metrics
#' (incidence densities, utilization densities, procedure rates, antibiotic
#' treatment days, agents per infection). Uses [stats::poisson.test()] which
#' handles zero events gracefully.
#'
#' @param events Integer. Number of observed events (infections, device-days,
#'   procedures, etc.). Must be non-negative.
#' @param exposure Numeric. Total exposure time or denominator (patient-days,
#'   device-days, number of infections, number of patients). Must be positive.
#' @param multiplier Numeric. Scaling factor for the rate. Default 1000
#'   (per 1,000 patient-days). Use 100 for utilization densities and procedure
#'   rates.
#' @param conf.level Numeric. Confidence level. Default 0.95.
#'
#' @returns A named list with three elements:
#'   \describe{
#'     \item{rate}{The point estimate: `events / exposure * multiplier`}
#'     \item{lower}{Lower bound of the confidence interval, scaled by multiplier}
#'     \item{upper}{Upper bound of the confidence interval, scaled by multiplier}
#'   }
#'
#' @examples
#' # BSI incidence: 47 infections over 28,904 patient-days
#' neoipc_poisson_ci(47, 28904, multiplier = 1000)
#'
#' # Zero events: returns valid CI with lower = 0
#' neoipc_poisson_ci(0, 5000, multiplier = 1000)
#'
#' # Usage density (per 100 patient-days)
#' neoipc_poisson_ci(350, 5000, multiplier = 100)
#'
#' @export
neoipc_poisson_ci <- function(events, exposure,
                               multiplier = 1000,
                               conf.level = 0.95) {
  check_number_whole(events, min = 0)
  check_number_decimal(exposure, min = .Machine$double.eps)
  check_number_decimal(multiplier, min = .Machine$double.eps)
  check_number_decimal(conf.level, min = .Machine$double.eps, max = 1 - .Machine$double.eps)

  pt <- stats::poisson.test(events, T = exposure, conf.level = conf.level)
  list(
    rate  = events / exposure * multiplier,
    lower = pt$conf.int[1] * multiplier,
    upper = pt$conf.int[2] * multiplier
  )
}

#' Wilson binomial confidence interval
#'
#' Computes Wilson score confidence intervals for true proportions (detection
#' rates, patient proportions). Implements the Wilson score formula directly,
#' which provides better coverage properties than exact (Clopper-Pearson)
#' intervals, particularly for small samples.
#'
#' At the boundaries (`x = 0` or `x = n`) the Wilson interval is degenerate:
#' `margin == center` so the lower bound is exactly 0 at `x = 0` and the upper
#' bound is exactly 1 at `x = n`. In the interior the Wilson interval is
#' narrower than the Clopper-Pearson interval, which gives it superior
#' coverage properties for typical sample sizes.
#'
#' @param x Integer. Number of successes (infections with pathogen, patients
#'   with antibiotic). Must be non-negative.
#' @param n Integer. Number of trials (total infections, total patients).
#'   Must be positive and >= x.
#' @param conf.level Numeric. Confidence level. Default 0.95.
#'
#' @returns A named list with three elements:
#'   \describe{
#'     \item{proportion}{The point estimate: `x / n`}
#'     \item{lower}{Lower bound of the Wilson confidence interval}
#'     \item{upper}{Upper bound of the Wilson confidence interval}
#'   }
#'
#' @examples
#' # Detection rate: 220 infections with pathogen out of 283 total
#' neoipc_wilson_ci(220, 283)
#'
#' # Zero successes: lower bound is exactly 0 at the boundary
#' neoipc_wilson_ci(0, 50)
#'
#' # All successes: upper bound is exactly 1 at the boundary
#' neoipc_wilson_ci(50, 50)
#'
#' @export
neoipc_wilson_ci <- function(x, n, conf.level = 0.95) {
  check_number_whole(x, min = 0)
  check_number_whole(n, min = 1)
  if (x > n) rlang::abort(gettextf("%s must be <= %s.", "`x`", "`n`"))
  check_number_decimal(conf.level, min = .Machine$double.eps, max = 1 - .Machine$double.eps)

  z <- stats::qnorm(1 - (1 - conf.level) / 2)
  p_hat <- x / n
  denom <- 1 + z^2 / n
  center <- (p_hat + z^2 / (2 * n)) / denom
  margin <- z * sqrt((p_hat * (1 - p_hat) + z^2 / (4 * n)) / n) / denom

  list(
    proportion = p_hat,
    lower      = center - margin,
    upper      = center + margin
  )
}

# --- Internal vectorized wrappers for table generators ---

#' Compute Poisson CI columns for a vector of events/exposure pairs
#'
#' Returns a two-column tibble (`ci_lower`, `ci_upper`) suitable for
#' `dplyr::bind_cols()`. Rows with NA events, NA exposure, or zero exposure
#' return NA — these represent structurally absent metrics, not zero-event
#' observations.
#'
#' @param events Integer vector.
#' @param exposure Numeric vector (or scalar, recycled).
#' @param multiplier Numeric scalar.
#' @returns A tibble with columns `ci_lower` and `ci_upper`.
#' @noRd
poisson_ci_cols <- function(events, exposure, multiplier) {
  if (length(events) == 0L)
    return(tibble::tibble(ci_lower = numeric(), ci_upper = numeric()))
  purrr::pmap(
    list(events = events, exposure = exposure),
    function(events, exposure) {
      if (is.na(events) || is.na(exposure) || exposure == 0) {
        return(tibble::tibble(ci_lower = NA_real_, ci_upper = NA_real_))
      }
      ci <- neoipc_poisson_ci(events, exposure, multiplier = multiplier)
      tibble::tibble(ci_lower = ci$lower, ci_upper = ci$upper)
    }) |>
    purrr::list_rbind()
}

#' Compute Wilson CI columns for a vector of x/n pairs
#'
#' Returns a two-column tibble (`ci_lower`, `ci_upper`) suitable for
#' `dplyr::bind_cols()`. Bounds are multiplied by `scale` to match the
#' rate column's unit (e.g., scale = 100 for percentages). Rows with NA x,
#' NA n, or zero n return NA.
#'
#' @param x Integer vector of successes.
#' @param n Integer vector of trials.
#' @param scale Numeric scalar. Multiplier for the CI bounds. Default 1.
#' @param conf.level Numeric scalar. Confidence level passed on to
#'   [neoipc_wilson_ci()]. Default 0.95.
#' @returns A tibble with columns `ci_lower` and `ci_upper`.
#' @noRd
wilson_ci_cols <- function(x, n, scale = 1, conf.level = 0.95) {
  if (length(x) == 0L)
    return(tibble::tibble(ci_lower = numeric(), ci_upper = numeric()))
  purrr::pmap(
    list(x = x, n = n),
    function(x, n) {
      if (is.na(x) || is.na(n) || n == 0) {
        return(tibble::tibble(ci_lower = NA_real_, ci_upper = NA_real_))
      }
      ci <- neoipc_wilson_ci(x, n, conf.level = conf.level)
      tibble::tibble(ci_lower = ci$lower * scale, ci_upper = ci$upper * scale)
    }) |>
    purrr::list_rbind()
}

#' Two-level parametric bootstrap CI for the quartiles of department rates
#'
#' Computes confidence intervals for the departmental quartiles (Q1, Q2, Q3)
#' of a surveillance metric. This is the only CI method in the package that
#' uses simulation, because no closed-form solution exists for the two-layer
#' uncertainty structure: within-department sampling noise and cross-department
#' quantile estimation uncertainty. No table builder calls it: every reference
#' table's quartiles take the order-statistic interval of §13.1.4.
#'
#' Uses Jeffreys non-informative priors to propagate parameter uncertainty even
#' for zero-count departments. For Poisson rates, the prior is
#' `Gamma(0.5, 0)`; for binomial proportions, `Beta(0.5, 0.5)`. This ensures
#' honest uncertainty propagation where naive resampling from `Poisson(0)`
#' would always return 0.
#'
#' @param events Integer vector. Observed event counts per department. Must be
#'   non-negative.
#' @param exposure Numeric vector. Denominators per department (patient-days,
#'   device-days, total infections, etc.). Must be strictly positive. Same
#'   length as `events`. Departments with zero denominators must be excluded
#'   upstream.
#' @param type Character. Rate type: `"poisson"` for count-over-exposure
#'   densities, `"binomial"` for true proportions. Determines the resampling
#'   distribution.
#' @param multiplier Numeric. Scaling factor applied to bootstrap rates before
#'   quantile computation. Default 1. Use 1000 for incidence densities, 100
#'   for utilization densities.
#' @param B Integer. Number of bootstrap iterations. Default 2000.
#' @param conf.level Numeric. Confidence level. Default 0.95.
#' @param seed Numeric or NULL. RNG seed for reproducibility. Default 42.
#'   Set to NULL to skip seeding (non-deterministic).
#'
#' @returns A one-row tibble with six columns:
#'   `q1_ci_lower`, `q1_ci_upper`, `q2_ci_lower`, `q2_ci_upper`,
#'   `q3_ci_lower`, `q3_ci_upper`.
#'
#' @examples
#' # Poisson: 6 departments with infection counts over patient-days
#' bootstrap_quantile_ci(
#'   events = c(5, 0, 12, 3, 8, 20),
#'   exposure = c(1000, 800, 1200, 600, 900, 1500),
#'   type = "poisson", multiplier = 1000)
#'
#' # Binomial: detection proportions
#' bootstrap_quantile_ci(
#'   events = c(15, 8, 22, 5, 18, 30),
#'   exposure = c(20, 10, 25, 8, 20, 35),
#'   type = "binomial", multiplier = 100)
#'
#' @export
bootstrap_quantile_ci <- function(events, exposure,
                                   type = c("poisson", "binomial"),
                                   multiplier = 1,
                                   B = 2000,
                                   conf.level = 0.95,
                                   seed = 42) {
  type <- rlang::arg_match(type)
  check_number_decimal(multiplier, min = .Machine$double.eps)
  check_number_whole(B, min = 1)
  check_number_decimal(conf.level, min = .Machine$double.eps, max = 1 - .Machine$double.eps)

  if (length(events) != length(exposure)) {
    rlang::abort(gettextf("%s and %s must have the same length.",
                          "`events`", "`exposure`"))
  }
  if (!is.numeric(events) || any(stats::na.omit(events) != as.integer(stats::na.omit(events)))) {
    rlang::abort(gettextf("%s must be a vector of whole numbers (%s allowed).",
                          "`events`", "`NA`"))
  }
  if (!is.numeric(exposure)) {
    rlang::abort(gettextf("%s must be a numeric vector (%s allowed).",
                          "`exposure`", "`NA`"))
  }

  # Filter out NA pairs — departments without this metric are structurally
  # absent, not zero-event observations
  valid <- !is.na(events) & !is.na(exposure)
  events <- events[valid]
  exposure <- exposure[valid]

  if (any(events < 0)) {
    rlang::abort(gettextf("%s must be non-negative.", "`events`"))
  }
  if (any(exposure <= 0)) {
    rlang::abort(gettextf("%s must be strictly positive.", "`exposure`"))
  }
  if (type == "binomial" && any(events > exposure)) {
    rlang::abort(gettextf("%s must be <= %s for binomial type.",
                          "`events`", "`exposure`"))
  }
  if (type == "binomial" && any(exposure != as.integer(exposure))) {
    rlang::abort(c(
      gettextf("%s must be whole numbers for binomial type.", "`exposure`"),
      "i" = gettextf("%s is the trial count %s; non-integer values would be coerced by %s.",
                     "`exposure`", "`n`", "`stats::rbinom()`")))
  }

  k <- length(events)
  if (k < 2) {
    return(tibble::tibble(
      q1_ci_lower = NA_real_, q1_ci_upper = NA_real_,
      q2_ci_lower = NA_real_, q2_ci_upper = NA_real_,
      q3_ci_lower = NA_real_, q3_ci_upper = NA_real_))
  }
  alpha <- 1 - conf.level

  # RNG isolation: save and restore .Random.seed
  if (!is.null(seed)) {
    if (exists(".Random.seed", envir = globalenv())) {
      old_seed <- get(".Random.seed", envir = globalenv())
      on.exit(assign(".Random.seed", old_seed, envir = globalenv()))
    } else {
      on.exit(rm(".Random.seed", envir = globalenv()))
    }
    set.seed(seed)
  }

  # Pre-allocate bootstrap quantile storage
  boot_q <- matrix(NA_real_, nrow = B, ncol = 3)

  for (b in seq_len(B)) {
    if (type == "poisson") {
      # Jeffreys posterior: λ ~ Gamma(events + 0.5, exposure)
      lambda <- stats::rgamma(k, shape = events + 0.5, rate = exposure)
      boot_events <- stats::rpois(k, lambda = lambda * exposure)
      boot_rates <- boot_events / exposure * multiplier
    } else {
      # Jeffreys posterior: p ~ Beta(events + 0.5, exposure - events + 0.5)
      p <- stats::rbeta(k,
                        shape1 = events + 0.5,
                        shape2 = exposure - events + 0.5)
      boot_events <- stats::rbinom(k, size = exposure, prob = p)
      boot_rates <- boot_events / exposure * multiplier
    }
    boot_q[b, ] <- stats::quantile(boot_rates, probs = c(0.25, 0.5, 0.75),
                                    names = FALSE)
  }

  tibble::tibble(
    q1_ci_lower = stats::quantile(boot_q[, 1], probs = alpha / 2, names = FALSE),
    q1_ci_upper = stats::quantile(boot_q[, 1], probs = 1 - alpha / 2, names = FALSE),
    q2_ci_lower = stats::quantile(boot_q[, 2], probs = alpha / 2, names = FALSE),
    q2_ci_upper = stats::quantile(boot_q[, 2], probs = 1 - alpha / 2, names = FALSE),
    q3_ci_lower = stats::quantile(boot_q[, 3], probs = alpha / 2, names = FALSE),
    q3_ci_upper = stats::quantile(boot_q[, 3], probs = 1 - alpha / 2, names = FALSE)
  )
}

# --- Intervals on effective counts -------------------------------------------
#
# The methods of the confidence intervals that account for the clustering of
# episodes within infants and within departments: an order-statistic interval
# for the departments' quartiles, the exact gamma and Clopper-Pearson
# intervals on counts divided by a design effect for every pooled and
# department figure, the CR2 design effect itself, and the flags that tell a
# reader when an interval rests on too little to carry its own width. They
# are closed-form in base R's stats, deterministic, and need no seed.

#' Order-statistic confidence interval for the departments' quartiles
#'
#' The 95% interval of each quartile (Q1, Q2 and Q3) runs between two order
#' statistics of the departments' rates, with the ranks from the binomial
#' distribution so that each tail holds at most 2.5%. Each department's rate
#' counts once, so the interval carries the clustering within patients and
#' within departments and the uncertainty of quartiles from few departments.
#' A side is open where its rank does not exist or would rest on the lowest
#' or highest department alone; an open limit is stored as `NA` with its side
#' flagged open, and prints as the measure's minimum (lower) or as open
#' (upper). A Q1 of 0 with the interval [0, 0] carries `q1_zero_note`, whose
#' note counts the departments that recorded none of the row's events.
#'
#' @param events Numeric vector. Event counts per department. Non-negative,
#'   `NA` allowed: a department missing this metric is structurally absent.
#' @param exposure Numeric vector. Denominators per department, strictly
#'   positive for the same reason as in [bootstrap_quantile_ci()].
#' @param multiplier Numeric scalar. Scaling factor for the rates.
#' @param conf.level Numeric scalar. Confidence level. Default 0.95.
#'
#' @returns A one-row tibble: `q1_ci_lower`, `q1_ci_upper`, `q2_ci_lower`,
#'   `q2_ci_upper`, `q3_ci_lower`, `q3_ci_upper`; the open-side flags
#'   `q1_ci_lower_open`, `q1_ci_upper_open`, `q2_ci_lower_open`,
#'   `q2_ci_upper_open`, `q3_ci_lower_open`, `q3_ci_upper_open`;
#'   `q1_zero_note`, `zero_departments` and `entering_departments`.
#'
#' @noRd
.order_statistic_quartile_ci <- function(events, exposure,
                                         multiplier = 1,
                                         conf.level = 0.95) {
  check_number_decimal(multiplier, min = .Machine$double.eps,
                       allow_infinite = FALSE)
  check_number_decimal(conf.level, min = .Machine$double.eps, max = 1 - .Machine$double.eps)

  if (length(events) != length(exposure)) {
    rlang::abort("`events` and `exposure` must have the same length.",
                 .internal = TRUE)
  }
  if (!is.numeric(events)) {
    rlang::abort("`events` must be a numeric vector (`NA` allowed).",
                 .internal = TRUE)
  }
  if (!is.numeric(exposure)) {
    rlang::abort("`exposure` must be a numeric vector (`NA` allowed).",
                 .internal = TRUE)
  }
  # NA is a department structurally absent; NaN or Inf is a corrupt value
  # that would enter the quartiles at rate 0 or Inf, or vanish as if absent,
  # and the other internal engines refuse it at their entry.
  if (any(is.nan(events)) || any(is.infinite(events))) {
    rlang::abort("`events` must hold finite values or `NA`.", .internal = TRUE)
  }
  if (any(is.nan(exposure)) || any(is.infinite(exposure))) {
    rlang::abort("`exposure` must hold finite values or `NA`.", .internal = TRUE)
  }

  valid <- !is.na(events) & !is.na(exposure)
  events <- events[valid]
  exposure <- exposure[valid]

  if (any(events < 0)) {
    rlang::abort("`events` must be non-negative.", .internal = TRUE)
  }
  if (any(exposure <= 0)) {
    rlang::abort("`exposure` must be strictly positive.", .internal = TRUE)
  }

  n <- length(events)
  zero_departments <- sum(events == 0)
  if (n == 0L) {
    return(tibble::tibble(
      q1_ci_lower = NA_real_, q1_ci_upper = NA_real_,
      q2_ci_lower = NA_real_, q2_ci_upper = NA_real_,
      q3_ci_lower = NA_real_, q3_ci_upper = NA_real_,
      q1_ci_lower_open = TRUE, q1_ci_upper_open = TRUE,
      q2_ci_lower_open = TRUE, q2_ci_upper_open = TRUE,
      q3_ci_lower_open = TRUE, q3_ci_upper_open = TRUE,
      q1_zero_note = FALSE,
      zero_departments = 0L, entering_departments = 0L))
  }

  rates <- sort(events / exposure * multiplier)
  tail_prob <- (1 - conf.level) / 2

  # The innermost ranks whose binomial tails hold at most tail_prob each:
  # P(r <= B < s) covers the quantile, B binomial on n trials and the
  # quantile's probability. A rank of 1 (lower) or n (upper) rests on the
  # lowest or highest department alone and opens its side; so does a side
  # with no rank at all.
  side_ranks <- function(p) {
    cdf <- stats::pbinom(seq_len(n) - 1L, size = n, prob = p)
    r <- if (any(cdf <= tail_prob)) max(which(cdf <= tail_prob)) else NA_integer_
    s <- if (any(cdf >= 1 - tail_prob)) min(which(cdf >= 1 - tail_prob)) else NA_integer_
    lower_open <- is.na(r) || r == 1L
    upper_open <- is.na(s) || s == n
    list(r = r, s = s, lower_open = lower_open, upper_open = upper_open)
  }
  limit <- function(rank, open) if (open) NA_real_ else rates[[rank]]

  q1 <- side_ranks(0.25)
  q2 <- side_ranks(0.50)
  q3 <- side_ranks(0.75)

  tibble::tibble(
    q1_ci_lower = limit(q1$r, q1$lower_open),
    q1_ci_upper = limit(q1$s, q1$upper_open),
    q2_ci_lower = limit(q2$r, q2$lower_open),
    q2_ci_upper = limit(q2$s, q2$upper_open),
    q3_ci_lower = limit(q3$r, q3$lower_open),
    q3_ci_upper = limit(q3$s, q3$upper_open),
    q1_ci_lower_open = q1$lower_open, q1_ci_upper_open = q1$upper_open,
    q2_ci_lower_open = q2$lower_open, q2_ci_upper_open = q2$upper_open,
    q3_ci_lower_open = q3$lower_open, q3_ci_upper_open = q3$upper_open,
    q1_zero_note = !q1$upper_open && zero_departments >= q1$s,
    zero_departments = as.integer(zero_departments),
    entering_departments = as.integer(n))
}

#' Exact gamma (Fay-Feuer) interval for a rate or ratio
#'
#' The gamma interval on the given counts and exposure, which may be the
#' effective counts of a clustered row: [F^-1(alpha/2; y), F^-1(1-alpha/2;
#' y+1)] / n on a rate y/n, F^-1 the gamma quantile with unit scale. On whole
#' counts it is the exact Poisson (Garwood) interval of
#' [stats::poisson.test()], which `stats::poisson.test()` cannot compute on
#' the fractional effective counts.
#'
#' @param events Numeric scalar >= 0. Count or effective count.
#' @param exposure Numeric scalar > 0. Denominator or effective denominator.
#' @param multiplier Numeric scalar. Scaling factor. Default 1.
#' @param conf.level Numeric scalar. Default 0.95.
#'
#' @returns A named list: `rate`, `lower`, `upper`.
#'
#' @noRd
.gamma_rate_ci <- function(events, exposure,
                           multiplier = 1,
                           conf.level = 0.95) {
  check_number_decimal(events, min = 0, allow_infinite = FALSE)
  check_number_decimal(exposure, min = .Machine$double.eps, allow_infinite = FALSE)
  check_number_decimal(multiplier, min = .Machine$double.eps, allow_infinite = FALSE)
  check_number_decimal(conf.level, min = .Machine$double.eps, max = 1 - .Machine$double.eps)

  alpha <- 1 - conf.level
  list(
    rate  = events / exposure * multiplier,
    lower = stats::qgamma(alpha / 2, shape = events) / exposure * multiplier,
    upper = stats::qgamma(1 - alpha / 2, shape = events + 1) / exposure * multiplier
  )
}

#' Exact Clopper-Pearson interval for a share
#'
#' The Clopper-Pearson interval on the given successes and trials, which may
#' be effective counts: the equal-tailed beta quantiles, computed with
#' [stats::qbeta()] directly because `stats::binom.test()` and the Wilson
#' function refuse fractional counts. Its bounds stay inside the share: the
#' upper limit of a share never passes its whole.
#'
#' @param x Numeric scalar >= 0. Successes or effective successes.
#' @param n Numeric scalar > 0. Trials or effective trials, >= x.
#' @param scale Numeric scalar. Multiplier for the bounds and proportion.
#'   Default 1; use 100 for percentages.
#' @param conf.level Numeric scalar. Default 0.95.
#'
#' @returns A named list: `proportion`, `lower`, `upper`.
#'
#' @noRd
.clopper_pearson_ci <- function(x, n,
                                scale = 1,
                                conf.level = 0.95) {
  check_number_decimal(x, min = 0, allow_infinite = FALSE)
  check_number_decimal(n, min = .Machine$double.eps, allow_infinite = FALSE)
  if (x > n) rlang::abort("`x` must be <= `n`.", .internal = TRUE)
  check_number_decimal(scale, min = .Machine$double.eps, allow_infinite = FALSE)
  check_number_decimal(conf.level, min = .Machine$double.eps, max = 1 - .Machine$double.eps)

  alpha <- 1 - conf.level
  lower <- if (x == 0) 0 else stats::qbeta(alpha / 2, x, n - x + 1)
  upper <- if (x == n) 1 else stats::qbeta(1 - alpha / 2, x + 1, n - x)
  list(
    proportion = x / n * scale,
    lower      = lower * scale,
    upper      = upper * scale
  )
}

#' Design effect from the seven steps of the API design
#'
#' The bias-reduced cluster-robust (CR2) variance of Bell and McCaffrey over
#' the Poisson or binomial variance of the pooled figure, at least 1 and
#' widened for its Bell-McCaffrey degrees of freedom, as the API design's
#' §13.1.4 gives the steps: the DerSimonian-Laird moment estimator of the
#' variance between the clusters, the working variance of each cluster's own
#' figure, the ratio estimator's leverage, the CR2 variance in
#' Pustejovsky and Tipton's weighted form, and the design effect times
#' (t / z)^2 on those degrees of freedom, t and z the quantile
#' `1 - (1 - conf.level) / 2` of the t distribution and of the normal, z
#' being 1.96 rounded at 95%.
#' Closed form: every step from
#' sums over the clusters, no matrix built. With clusters as the departments
#' it gives the design effect of a reference's pooled figure; with a
#' department's patients as the clusters, the department's own; and with the
#' patients of all departments, the network's.
#'
#' @param y Numeric vector >= 0. Each cluster's events (effective counts
#'   allowed).
#' @param w Numeric vector > 0. Each cluster's denominator, same length.
#' @param family `"poisson"` for rates and ratios, `"binomial"` for shares.
#' @param conf.level Numeric scalar. Both quantiles of the widening follow
#'   it, as §13.1.4 step 6 gives them. Default 0.95.
#'
#' @returns A named list: `status` (`"ok"`, `"few_clusters"`,
#'   `"zero_events"`, `"full_share"`, `"share_exceeded"` or
#'   `"not_estimable"`), and `effect`, `df`, `variance`, `tau2` and the
#'   pooled figure `pooled` (all five `NA` unless `status` is `"ok"`).
#'
#' @noRd
.design_effect <- function(y, w,
                           family = c("poisson", "binomial"),
                           conf.level = 0.95) {
  family <- rlang::arg_match(family)
  check_number_decimal(conf.level, min = .Machine$double.eps, max = 1 - .Machine$double.eps)
  if (length(y) != length(w)) {
    rlang::abort("`y` and `w` must have the same length.", .internal = TRUE)
  }
  if (!is.numeric(y) || !is.numeric(w)) {
    rlang::abort("`y` and `w` must be numeric vectors.", .internal = TRUE)
  }
  if (length(y) == 0L) {
    rlang::abort("`y` and `w` must not be empty.", .internal = TRUE)
  }
  if (any(!is.finite(y)) || any(!is.finite(w))) {
    rlang::abort("`y` and `w` must be finite.", .internal = TRUE)
  }
  if (any(y < 0)) rlang::abort("`y` must be non-negative.", .internal = TRUE)
  if (any(w <= 0)) rlang::abort("`w` must be strictly positive.", .internal = TRUE)

  G <- length(y)
  S <- sum(w)
  Y <- sum(y)
  if (!is.finite(S) || !is.finite(Y)) {
    # The inputs fit in doubles and their sums do not: no pooled denominator
    # or count is left to estimate a figure from.
    return(.degenerate_effect("not_estimable"))
  }
  R <- Y / S
  if (G < 2L) return(.degenerate_effect("few_clusters"))
  if (Y == 0) return(.degenerate_effect("zero_events"))
  if (family == "binomial") {
    # The figure's own share is what exceeds its whole, not a single
    # cluster's share beside a valid pooled one: §13.1.2's no-interval case
    # is the days exceeding their denominator, which is Y against S.
    if (Y > S) return(.degenerate_effect("share_exceeded"))
    if (R == 1) return(.degenerate_effect("full_share"))
  }

  b <- if (family == "poisson") R else R * (1 - R)
  e <- .cr2_effect(y, w, b, conf.level = conf.level)
  if (!is.finite(e$effect) || !is.finite(e$df) || !is.finite(e$variance)) {
    # Denominators small enough, or large enough, for the working variance
    # or a later product to overflow - leaving no value, or one without
    # bound - leave the seven steps nothing to estimate; an interval widened
    # by an infinite design effect would divide the counts away.
    return(.degenerate_effect("not_estimable"))
  }
  list(status = "ok", effect = e$effect, df = e$df,
       variance = e$variance, tau2 = e$tau2, pooled = R)
}

#' The result shape of the engines when no design effect can be estimated
#'
#' @param status One of `few_clusters`, `zero_events`, `full_share`,
#'   `share_exceeded` or `not_estimable`.
#'
#' @returns A named list with `effect`, `df`, `variance`, `tau2` and `pooled`
#'   all `NA`.
#'
#' @noRd
.degenerate_effect <- function(status) {
  list(status = status, effect = NA_real_, df = NA_real_,
       variance = NA_real_, tau2 = NA_real_, pooled = NA_real_)
}

#' The design effect from the CR2 core of one working variance
#'
#' The widening of step 6, shared by the count families and the mean: the
#' CR2 variance over a baseline variance of the pooled figure, at least 1
#' and times (t / z)^2 on the Bell-McCaffrey degrees of freedom, t and z
#' the quantile `1 - (1 - conf.level) / 2` of the t distribution on those
#' degrees of freedom and of the normal, z being 1.96 rounded at 95%. The
#' baseline is the Poisson or binomial variance `b / sum(w)` of a count
#' family and, for the mean, the variance of the days over their number,
#' which is what the CR2 variance itself gives with every patient a cluster
#' of one value.
#'
#' @param y Numeric vector >= 0. Each cluster's events or totals.
#' @param w Numeric vector > 0. Each cluster's denominator, same length.
#' @param b Numeric scalar >= 0. The working variance parameter of the
#'   pooled figure: cluster `i` carries `b / w[i]`.
#' @param baseline Numeric scalar >= 0 or `NULL`. The baseline variance the
#'   CR2 variance is taken over; `NULL` takes `b / sum(w)`.
#' @param conf.level Numeric scalar. Default 0.95.
#'
#' @returns A named list: `effect`, `df`, `variance` and `tau2`.
#'
#' @noRd
.cr2_effect <- function(y, w, b, baseline = NULL, conf.level = 0.95) {
  G <- length(y)
  S <- sum(w)
  if (is.null(baseline)) baseline <- b / S
  core <- .cr2_core(y, w, b, S, G)
  if (!is.finite(core$v)) {
    return(list(effect = NA_real_, df = NA_real_, variance = NA_real_,
                tau2 = core$tau2))
  }
  widened <- (stats::qt(1 - (1 - conf.level) / 2, df = core$df) /
                stats::qnorm(1 - (1 - conf.level) / 2))^2
  list(effect = max(1, core$v / baseline) * widened, df = core$df,
       variance = core$v, tau2 = core$tau2)
}

#' CR2 core of the seven steps, shared by the count and mean engines
#'
#' With the working variance of each cluster's own figure `b / w[i] + tau2`,
#' the DerSimonian-Laird moment estimator for `tau2`, the leverage rows
#' `1 - w / S` and the CR2 variance `sum(u^2 * phi / M) / S^2`. With the
#' leverage `h = w / S` and `c = h^2 phi / M`, the sandwich `P` equals
#' `diag(c) - c h^T - h c^T + C0 h h^T` for `C0 = sum(c)`, sandwiched:
#' `diag(sqrt(phi)) B diag(sqrt(phi))`, so `tr P = sum(c phi (1 - 2h)) +
#' C0 sum(phi h^2)` and `tr P^2` is the squared Frobenius norm of `P`,
#' summed below as squares alone.
#'
#' @param y Numeric vector >= 0. Each cluster's events or totals.
#' @param w Numeric vector > 0. Each cluster's denominator, same length.
#' @param b Numeric scalar >= 0. The working variance parameter, cluster `i`
#'   carrying `b / w[i]`.
#' @param S Numeric scalar. `sum(w)`, the pooled denominator.
#' @param G Integer. `length(y)`, the number of clusters.
#'
#' @returns A named list: `v`, the CR2 variance; `tau2`; `df`, the
#'   Bell-McCaffrey degrees of freedom; and the traces `trP` and `trP2`.
#'
#' @noRd
.cr2_core <- function(y, w, b, S, G) {
  R <- sum(y) / S
  u <- y - R * w
  # DerSimonian and Laird's tau2, with its numerator written as the squares
  # sum(w (y/w - R)^2) - (G - 1) b and its denominator as sum(w (1 - w/S)) -
  # the same values, but sums of squares and products that keep their digits
  # where the differences of large sums lose them.
  tau2 <- max(0, (sum(w * (y / w - R)^2) - (G - 1) * b) /
                 sum(w * (1 - w / S)))
  phi <- b / w + tau2
  if (any(!is.finite(phi))) {
    # A working variance that overflowed - to no value at all or to
    # infinity - leaves the traces without one too; the caller reads it as
    # nothing estimable.
    return(list(v = NA_real_, tau2 = tau2, df = NA_real_, trP = NA_real_,
                trP2 = NA_real_))
  }
  h <- w / S
  if (all(phi == 0)) {
    # No working variance and no variance between the clusters: the traces
    # have nothing to sum, and the caller reads the missing degrees of
    # freedom as nothing estimable.
    return(list(v = 0, tau2 = tau2, df = NA_real_, trP = 0, trP2 = 0))
  }
  # M[i, i] = sum over k of (I(k == i) - h[k])^2 phi[k], every summand
  # positive: the diagonal of the leverage sandwich, stable where a leverage
  # stands near 1 and phi (1 - 2h) nearly cancels against a power sum. The
  # off-i sum is linear, not a loop over the vector: every residual but the
  # largest term's own contains that term and so keeps its digits against
  # the whole, while the largest term's own residual is summed without it -
  # a difference from the total would cancel its digits exactly where the
  # denominators grow strongly unequal.
  hp2phi <- h^2 * phi
  om <- 1 - h
  big <- which.max(hp2phi)
  mii <- sum(hp2phi) - hp2phi + om^2 * phi
  mii[big] <- sum(hp2phi[-big]) + om[big]^2 * phi[big]
  v <- sum(u^2 * phi / mii) / S^2
  cc <- h^2 * phi / mii
  # P's diagonal phi[i] (cc[i] (1 - h[i])^2 + h[i]^2 sum(cc[-i])), the
  # regrouped cc[i] (1 - 2 h[i]) + C0 h[i]^2 with all-positive summands,
  # and tr P and tr P^2 the sums of P's elements over every pair of
  # clusters, squares and products alone: an expansion into power sums
  # would regroup these squares into products of sums whose leading digits
  # cancel once the denominators grow strongly unequal, and can even turn
  # the squared Frobenius norm of P negative in double precision. The pair
  # terms depend on the two clusters only through their denominators -
  # phi, h, cc and scc are each a function of w alone - so they are summed
  # over pairs of distinct denominators weighted by their multiplicities:
  # patient denominators are small counts of days, so the distinct values
  # are few however many the patients, and departments, whose denominators
  # differ, are themselves few.
  bigc <- which.max(cc)
  scc <- sum(cc) - cc
  scc[bigc] <- sum(cc[-bigc])
  Pii <- phi * (cc * om^2 + h^2 * scc)
  trP <- sum(Pii)
  trP2 <- sum(Pii^2)
  uv <- unique(w)
  keep <- match(uv, w)
  # Doubles, not tabulate's integers: one denominator shared by past
  # 46,341 clusters overflows the integer product mult (mult - 1) to NA.
  mult <- as.numeric(tabulate(match(w, uv)))
  pg <- phi[keep]
  hg <- h[keep]
  cg <- cc[keep]
  ag <- hg * scc[keep] - cg * om[keep]
  # a pair of equal denominators entering mult (mult - 1) times:
  trP2 <- trP2 + sum(mult * (mult - 1L) * pg^2 * (ag * hg - hg * cg)^2)
  for (p in seq_along(uv)[-1L]) {
    q <- seq_len(p - 1L)
    bij <- ag[q] * hg[p] - hg[q] * cg[p]
    trP2 <- trP2 + 2 * mult[p] * sum(mult[q] * pg[q] * pg[p] * bij^2)
  }
  df <- trP^2 / trP2
  list(v = v, tau2 = tau2, df = df, trP = trP, trP2 = trP2)
}

#' Design effect of the pooled mean days with the departments as clusters,
#' for the flag alone
#'
#' The flag on the pooled mean days per exposed patient divides the CR2
#' variance of the pooled mean, with the departments as clusters, by its
#' variance with the patients as clusters: the steps of [.design_effect()]
#' with the working variance `b / n[i]` for `b` the pooled within-department
#' variance of the days, over the variance of the days over their number,
#' which is what those steps give with each patient a cluster of one value.
#' Where every exposed patient has the same days, read from the values, the
#' design effect is 1; unequal days whose variance underflows to nothing
#' estimate nothing.
#'
#' @param clusters List of numeric vectors >= 0, the values of one department
#'   each.
#' @param conf.level Numeric scalar. Default 0.95.
#'
#' @returns The same shape as [.design_effect()].
#'
#' @noRd
.design_effect_mean <- function(clusters, conf.level = 0.95) {
  check_number_decimal(conf.level, min = .Machine$double.eps, max = 1 - .Machine$double.eps)
  if (!is.list(clusters) || !all(vapply(clusters, is.numeric, logical(1)))) {
    rlang::abort("`clusters` must be a list of numeric vectors.", .internal = TRUE)
  }
  if (any(vapply(clusters, function(x) !all(is.finite(x)), logical(1)))) {
    rlang::abort("`clusters` must hold only finite values.", .internal = TRUE)
  }
  if (any(vapply(clusters, function(x) any(x < 0), logical(1)))) {
    rlang::abort("`clusters` must hold only non-negative values.", .internal = TRUE)
  }
  G <- length(clusters)
  if (G < 2L) return(.degenerate_effect("few_clusters"))
  ns <- vapply(clusters, length, integer(1))
  if (any(ns < 1L)) {
    rlang::abort("`clusters` must hold at least one value per cluster.", .internal = TRUE)
  }
  totals <- vapply(clusters, sum, numeric(1))
  if (any(!is.finite(totals)) || !is.finite(sum(totals))) {
    # A cluster total that overflows leaves no pooled mean to estimate.
    return(.degenerate_effect("not_estimable"))
  }
  if (sum(totals) == 0) return(.degenerate_effect("zero_events"))
  N <- sum(ns)
  M <- sum(totals) / N
  first <- clusters[[1]][1]
  if (all(vapply(clusters, function(x) all(x == first), logical(1)))) {
    # Every patient the same days: the design effect is 1 on no variance
    # and no degrees of freedom. Decided from the values - a zero variance
    # is no mark of equality, underflowing away for tiny unequal days and
    # rounding away for equal fractional ones.
    return(list(status = "ok", effect = 1, df = NA_real_, variance = 0,
                tau2 = 0, pooled = M))
  }
  within_ss <- sum(vapply(clusters, function(x) sum((x - mean(x))^2), numeric(1)))
  b <- if (N > G) within_ss / (N - G) else 0
  # With every patient a cluster of one value the CR2 variance of the days
  # is their variance over their number, whatever the working variance:
  # §13.1.2's variance with the patients as clusters.
  baseline <- stats::var(unlist(clusters)) / N
  if (baseline == 0) {
    # Unequal days whose squared deviations all underflow to nothing: no
    # baseline is left for the CR2 variance to be taken over.
    return(.degenerate_effect("not_estimable"))
  }
  e <- .cr2_effect(totals, as.numeric(ns), b, baseline = baseline,
                   conf.level = conf.level)
  # The equal-days state returned above, so every state reaching here
  # carries its degrees of freedom: an effect, variance or leverage left
  # without a value or without bound by an overflow estimates nothing.
  if (!is.finite(e$effect) || !is.finite(e$df) || !is.finite(e$variance)) {
    return(.degenerate_effect("not_estimable"))
  }
  list(status = "ok", effect = e$effect, df = e$df,
       variance = e$variance, tau2 = e$tau2, pooled = M)
}

#' Kish's effective number of a department's patients
#'
#' (sum m)^2 / sum m^2 over the patients' days at risk - patient-days for a
#' share of patient-days, substance-days for the Access share. It is the
#' effective number the day-clustered design effect gives when every patient
#' was exposed on all or none of its days, the worst case for the clustering
#' within patients where exposure is unrelated to the length of stay.
#'
#' @param m Numeric vector >= 0. Each patient's days.
#'
#' @returns A numeric scalar.
#'
#' @noRd
.kish_effective_number <- function(m) {
  if (!is.numeric(m) || length(m) == 0L || any(!is.finite(m))) {
    rlang::abort("`m` must be a non-empty finite numeric vector.", .internal = TRUE)
  }
  if (any(m < 0)) rlang::abort("`m` must be non-negative.", .internal = TRUE)
  if (sum(m) == 0) {
    rlang::abort("`m` must hold at least one positive value.", .internal = TRUE)
  }
  sum(m)^2 / sum(m^2)
}

#' Whether degrees of freedom rest below 8
#'
#' Equal denominators give exactly G - 1 degrees of freedom only in exact
#' arithmetic, so the comparison with 8 happens after rounding to 6 decimal
#' places, as the API design's §13.1.4 states.
#'
#' @param df Numeric scalar or `NA`.
#'
#' @returns A logical scalar.
#'
#' @noRd
.df_below8 <- function(df) {
  !is.na(df) && round(df, 6) < 8
}

#' The design effect a department's figure takes
#'
#' The choice of §13.1.4 item 4: a share whose denominator counts the
#' department's patients once takes 1, since its patients are its clusters
#' and leave no clustering to correct for. A figure of 0, a share of 100%, a
#' figure from a single patient and one whose own design effect rests below 8
#' degrees of freedom take the network's where a reference stores it, and
#' otherwise the fallback for rows without a reference: Kish's effective
#' number of the patients for a row that counts days, an effective count
#' equal to the number of patients for the mean days per exposed patient and
#' the operations per patient operated on, and 1 otherwise. A figure of 2 or
#' more patients with a design effect of its own, without a reference, takes
#' the larger of that fallback and its own, so that no interval falls below
#' the figure's own estimate.
#'
#' @param own Named list `list(effect, df)` or `NULL` where the figure has
#'   no design effect of its own.
#' @param network Numeric scalar or `NULL`. The reference's design effect
#'   for the row, as [.table_network()] gives it: `NA` or `NULL` where the
#'   figure takes what it takes without a reference.
#' @param has_reference Logical. Whether a reference dataset feeds this
#'   figure.
#' @param counts_days Logical. Whether the row counts days over
#'   patient-days (a share of days, an AWaRe or ATC group's use rate).
#' @param effective_count_patients Logical. Whether the measure takes an
#'   effective count equal to its number of patients (mean days per exposed
#'   patient, operations per patient operated on).
#' @param counts_patients_once Logical. Whether the denominator counts each
#'   patient once.
#' @param is_zero,is_full_share Logical. Whether the figure is a 0 or a
#'   share of 100%.
#' @param denominator,numerator Numeric scalars or `NULL`. The figure's raw
#'   totals, `denominator` required on the fallback of a row that counts
#'   days and `numerator` on that of a measure whose effective count is its
#'   number of patients.
#' @param n_patients Integer or `NULL`. The department's patients with a
#'   positive denominator of the row, required wherever a fallback or the
#'   figure's own effect decides.
#' @param kish Numeric scalar or `NULL`. The department's Kish effective
#'   number of its patients, required when `counts_days` is `TRUE`.
#'
#' @returns A named list: `effect`, the design effect the figure takes; `df`,
#'   the degrees of freedom of that effect (a number only with `source`
#'   `"own"`, `NA` otherwise); `own_df`, the degrees of freedom of the
#'   figure's own design effect as given, which the flag of §13.1.2 tests
#'   whatever effect the figure takes save a share of patients, which keeps
#'   the flag on its effective denominator alone and so carries `NA` here;
#'   and `source` (`"own"`, `"network"`, `"fallback"` or `"patients_once"`).
#'
#' @noRd
.department_design_effect <- function(own = NULL,
                                      network = NULL,
                                      has_reference = TRUE,
                                      counts_days = FALSE,
                                      effective_count_patients = FALSE,
                                      counts_patients_once = FALSE,
                                      is_zero = FALSE,
                                      is_full_share = FALSE,
                                      denominator = NULL,
                                      numerator = NULL,
                                      n_patients = NULL,
                                      kish = NULL) {
  # The effect a figure takes is a finite number of at least 1: Kish's
  # effective number never exceeds the denominator, the patients never
  # exceed the numerator of the measures that count them, and the engines
  # never return less. What comes back otherwise is a caller handing in
  # what its own row contradicts - and neither no value nor a value without
  # bound divides a figure into an effective value its flags could read.
  take <- function(effect, df, own_df, source) {
    if (!is.finite(effect) || effect < 1) {
      rlang::abort("The design effect a figure takes must be at least 1.",
                   .internal = TRUE)
    }
    list(effect = effect, df = df, own_df = own_df, source = source)
  }
  if (counts_patients_once) {
    # The share's patients are its clusters, each a 0 or a 1: it carries no
    # degrees of freedom, and §13.1.2 keeps its flag on the effective
    # denominator alone - no own degrees of freedom, had one come with it,
    # reach the flag here.
    return(take(1, NA_real_, NA_real_, "patients_once"))
  }
  own_df <- if (!is.null(own)) own$df else NA_real_
  own_ok <- !is.null(own) && !is_zero && !is_full_share &&
    !is.na(own$effect) && !is.na(own$df)
  if (own_ok && !.df_below8(own$df)) {
    return(take(own$effect, own$df, own_df, "own"))
  }
  # A reference storing no number for the row is a row without a reference:
  # an NA design effect widens nothing, and the effective value it leaves
  # the figure with is no value to flag on.
  if (has_reference && !is.null(network) && !is.na(network)) {
    return(take(network, NA_real_, own_df, "network"))
  }
  fallback <- if (counts_days) {
    if (is.null(kish)) {
      rlang::abort("`kish` is required for a row that counts days.",
                   .internal = TRUE)
    }
    if (is.null(denominator)) {
      rlang::abort("`denominator` is required for a row that counts days.",
                   .internal = TRUE)
    }
    denominator / kish
  } else if (effective_count_patients) {
    if (is.null(numerator) || is.null(n_patients)) {
      rlang::abort(
        "`numerator` and `n_patients` are required for the measures whose effective count is their number of patients.",
        .internal = TRUE)
    }
    numerator / max(n_patients, 1L)
  } else {
    1
  }
  if (own_ok) {
    if (is.null(n_patients)) {
      rlang::abort("`n_patients` is required beside a figure's own design effect.",
                   .internal = TRUE)
    }
    if (n_patients >= 2 && own$effect > fallback) {
      return(take(own$effect, own$df, own_df, "own"))
    }
  }
  take(fallback, NA_real_, own_df, "fallback")
}

#' The flags that tell how much an interval carries
#'
#' The sparse-data flag marks a figure whose effective count, effective
#' count of days or effective denominator falls below the threshold - below
#' 16 independent events a count's relative standard error exceeds 25% - and
#' marks a figure that has no interval - a pooled 0, a pooled share of 100%, a
#' pooled figure from fewer than 5 departments, and a share whose days exceed
#' its denominator - sparse whenever it passes that `no_interval`, except the
#' mean days per exposed patient, which always print without an interval and
#' instead take their flag from the effective number of the exposed patients
#' (a `no_interval` they leave to their caller and do not pass here, except for
#' a pooled mean of few departments, which is always sparse), so a mean
#' over 16 effective exposed patients or more is not sparse. The
#' degrees-of-freedom flag marks a figure whose own design effect, or a pooled
#' interval, rests below 8 degrees of freedom. The few-patients flag marks a
#' department's figure to which fewer than 9 patients contribute a positive
#' denominator of the row, whatever design effect it takes; a share whose
#' denominator counts the patients once carries the flag on its effective
#' denominator alone, which already falls below 16 with fewer than 16 patients.
#'
#' @param effective_value Numeric scalar or `NULL`. The count, days or
#'   denominator divided by the design effect the figure's interval takes;
#'   an `NA` given marks the figure sparse, as nothing then shows the count
#'   up to the threshold.
#' @param df Numeric scalar or `NULL`. The degrees of freedom the flag
#'   tests: a department figure's own design effect's, or, for a pooled
#'   figure, the pooled interval's.
#' @param n_patients Integer or `NULL`. The department's patients
#'   contributing a positive denominator of the row.
#' @param counts_patients_once Logical. Whether the figure's denominator
#'   counts each patient once, in which case its few-patients flag rests on
#'   the effective denominator alone.
#' @param no_interval Logical. Whether the figure has no interval.
#' @param threshold Numeric scalar. The sparse-data threshold, configurable,
#'   16 by default.
#'
#' @returns A named list of logicals: `sparse_data`, `df_low`,
#'   `few_patients`.
#'
#' @noRd
.figure_flags <- function(effective_value = NULL,
                          df = NULL,
                          n_patients = NULL,
                          counts_patients_once = FALSE,
                          no_interval = FALSE,
                          threshold = 16) {
  check_number_decimal(threshold, min = .Machine$double.eps)
  if (!is.null(n_patients)) {
    check_number_whole(n_patients, min = 0)
  }
  # An effective value given but missing marks the figure too: a design
  # effect that left the value without one left the figure without a
  # demonstrated non-sparse count.
  sparse_data <- isTRUE(no_interval) ||
    (!is.null(effective_value) &&
       (is.na(effective_value) || effective_value < threshold))
  df_low <- !is.null(df) && .df_below8(df)
  # A share whose denominator counts each patient once - the exposed patients'
  # share, the surgery share - carries its precision in the flag on its
  # effective denominator, not in a count of few patients, so it is never
  # `few_patients`; its store passes `counts_patients_once`, and a row of it
  # over no patient stores FALSE too, not the few-patients default.
  few_patients <- !is.null(n_patients) && !counts_patients_once &&
    .few_patients(n_patients)
  list(sparse_data = sparse_data, df_low = df_low, few_patients = few_patients)
}

#' Whether a department's figure rests on few patients
#'
#' 8 contributing patients or fewer leave fewer than 8 degrees of freedom
#' (§13.1.2).
#'
#' @param n Numeric vector, `NA` where the number is unknown.
#'
#' @returns A logical vector.
#'
#' @noRd
.few_patients <- function(n) n < 9

#' The sparse-data threshold a dataset's flags test against
#'
#' A dataset its pipeline calculated carries the threshold in its metadata;
#' a builder called on an import that never went through `calculate_*_data()`
#' carries none and takes the same default [`.figure_flags()`] gives its
#' `threshold` argument.
#'
#' @noRd
.dataset_threshold <- function(x) {
  threshold <- x$metadata$sparse_threshold
  if (is.null(threshold)) 16 else threshold
}

#' Cut a lower limit at its measure's minimum
#'
#' No lower limit prints below its measure's minimum - 0, but 1 for the
#' operations per patient operated on and the mean days per exposed patient,
#' and 100 for the infectious agents per 100 confirmed infections - since the
#' true value never lies below it; the cut keeps every interval's coverage.
#' An open limit stays `NA` here: it prints as the minimum by the report's
#' rule for open limits.
#'
#' @param x Numeric vector. Lower limits, `NA` for open.
#' @param minimum Numeric scalar. The measure's minimum, from
#'   [.measure_minimum()].
#'
#' @returns A numeric vector.
#'
#' @noRd
.cut_ci_lower <- function(x, minimum) {
  check_number_decimal(minimum, min = -Inf)
  base::pmax(as.numeric(x), minimum)
}

#' Cut an upper limit at the most that its measure can take
#'
#' The counterpart of [.cut_ci_lower()] for a measure whose forms set such a
#' value, as the infectious agents per 100 confirmed infections, of which a form
#' holds one per slot. The true value never lies above it, so the cut keeps
#' every interval's coverage. An open limit stays `NA`.
#'
#' @param x Numeric vector. Upper limits, `NA` for open.
#' @param maximum Numeric scalar. The most that the measure can take, `Inf` where
#'   none is known.
#'
#' @returns A numeric vector.
#'
#' @noRd
.cut_ci_upper <- function(x, maximum) {
  check_number_decimal(maximum, min = 0)
  base::pmin(as.numeric(x), maximum)
}

#' The minimum of a measure
#'
#' Measures in which every unit of the denominator holds at least 1 of the
#' numerator: the operations per patient operated on and the mean days per
#' exposed patient at 1, the infectious agents per 100 confirmed infections
#' at 100. Everything that can be 0 is `"rate"` at 0.
#'
#' @param measure One of `"rate"`, `"operations_per_patient"`,
#'   `"mean_days_exposed"` or `"agents_per_infection"`.
#'
#' @returns A numeric scalar.
#'
#' @noRd
.measure_minimum <- function(measure) {
  switch(rlang::arg_match(measure,
                          c("rate", "operations_per_patient",
                            "mean_days_exposed", "agents_per_infection")),
         rate = 0,
         operations_per_patient = 1,
         mean_days_exposed = 1,
         agents_per_infection = 100)
}

#' The figure, interval, effective value and flags of one wired table row
#'
#' One row's figure from the cluster vectors that make it up: the design
#' effect of [.department_design_effect()] over the clusters - the
#' department's patients for its own figure, the departments for a pooled
#' one -, the exact interval of the row's `family` on the counts and the
#' exposure each divided by that effect, and the flags of
#' [.figure_flags()]. The count and the rate stand on every cluster of a known
#' denominator, the events of one at 0 included, as the row's own count does;
#' only the design effect and the contributing clusters leave those at 0 out
#' (§13.1.4). A row with a
#' missing numerator leaves the figure unknown, and the row stores that as no
#' figure, flagged, rather than guessing over the rest. The `"binomial"`
#' family, the shares of days, takes the exact Clopper-Pearson interval of
#' [.clopper_pearson_ci()], whose bounds stand inside the whole without a
#' cap; `"poisson"`, the day counts per measure, takes the exact gamma
#' interval of [.gamma_rate_ci()], which can pass it. A pooled figure that
#' carries no interval - a 0, a share that reaches or passes its whole, a
#' pool of fewer than [reference_interval_minimum_departments] departments, a
#' figure whose sums overflow or whose
#' working variance leaves no design effect estimable - stores no limits and
#' is always flagged; a department's own 0 or full share keeps an interval
#' over its fallback or network effect, while a department's share that
#' passes its whole stores no limits as a pooled one does, since no printed
#' interval may exclude its own figure.
#'
#' @param y Numeric vector >= 0, `NA` allowed: a missing numerator leaves
#'   the row without a figure. Each cluster's numerator of the row.
#' @param w Numeric vector >= 0, `NA` allowed: a cluster whose denominator
#'   is missing enters no figure. Each cluster's
#'   denominator of the row, same length as `y`.
#' @param multiplier Numeric scalar. Scaling factor of the rate.
#' @param role `"own"` for a department's figure, `"reference"` for a pooled
#'   one.
#' @param cluster Vector, same length as `y`, or `NULL`. Each cluster's key.
#'   A cluster without one holds the stays recorded under no department, which
#'   stand as no department of their own (§13.10.4): its events and its
#'   denominator count in the figure, and it is none of the clusters the
#'   design effect rests on, nor one that contributes.
#' @param network `NULL`, or what [.table_network()] gives for a department's
#'   row: the reference's design effect for it, `NA` where it stores none, or
#'   the estimation under which the row also takes the column `design_effect`
#'   of [.network_design_effect()], its clusters then being the patients.
#' @param counts_days Logical. Whether the row counts days over
#'   patient-days, as in [.department_design_effect()], whose fallback for
#'   such a row is Kish's effective number of the clusters' denominators.
#' @param over_days Logical. Whether the row's denominator counts days, as it
#'   does beside a count of events too.
#' @param effective_count_patients,counts_patients_once Logical. The other two
#'   kinds of rows [.department_design_effect()] tells apart: a department's
#'   share that counts its patients once has them as its contributing
#'   patients, whatever clusters are given.
#' @param totals Numeric vector of length 2 or `NULL`. The row's events and
#'   its denominator where they are not the clusters' sums, as for a patient
#'   with stays in 2 departments, who counts once in the row and in each
#'   department's cluster.
#' @param family `"binomial"` for a share of days, `"poisson"` for a
#'   measure that counts days per denominator, as §13.1.4 gives them.
#' @param basis `"count"` or `"denominator"`, required. The quantity §13.1.2
#'   gives the row's sparse flag to test: its effective count of days or
#'   events for a count, density, or share of days, and its effective
#'   denominator for an "any other share".
#'
#' @returns A one-row tibble, the role's row of [.wired_figure_row()].
#'
#' @noRd
.wired_rate_figure <- function(y, w,
                               multiplier = 1,
                               role = c("own", "reference"),
                               cluster = NULL,
                               network = NULL,
                               counts_days = FALSE,
                               over_days = counts_days,
                               effective_count_patients = FALSE,
                               counts_patients_once = FALSE,
                               family = c("poisson", "binomial"),
                               basis,
                               threshold = 16,
                               totals = NULL) {
  role <- rlang::arg_match(role)
  family <- rlang::arg_match(family)
  basis <- rlang::arg_match(basis, c("count", "denominator"))
  check_number_decimal(multiplier, min = .Machine$double.eps)
  check_number_decimal(threshold, min = .Machine$double.eps)
  if (length(y) != length(w)) {
    rlang::abort(gettextf("%s and %s must have the same length.", "`y`", "`w`"))
  }
  if (is.list(network))
    # The network's effect of the row, beside the figure of its patients.
    return(dplyr::bind_cols(
      .wired_rate_figure(
        y, w, multiplier = multiplier, role = role, cluster = cluster,
        counts_days = counts_days,
        effective_count_patients = effective_count_patients,
        counts_patients_once = counts_patients_once, family = family,
        basis = basis, threshold = threshold, totals = totals),
      .network_design_effect(
        y, w, cluster, network, family = family, over_days = over_days)))
  # A cluster of unknown denominator enters nothing. The count and the rate
  # stand on every other cluster's events, those of a cluster at a denominator
  # of 0 among them; the clusters of a positive denominator are the design
  # effect's alone (§13.1.4).
  known <- !is.na(w)
  keyed <- if (is.null(cluster)) rep(TRUE, length(w)) else !is.na(cluster)
  entered <- known & keyed & w > 0
  if (is.null(totals)) totals <- c(sum(y[known]), sum(w[known]))
  Y <- as.numeric(totals[[1L]])
  S <- as.numeric(totals[[2L]])
  n_contrib <- if (role == "own" && counts_patients_once) S else sum(entered)
  if (!is.finite(Y) || !is.finite(S) || S <= 0)
    # No cluster holds a denominator, a numerator is unknown, or the inputs
    # fit in doubles and their sums do not: nothing is left to estimate a
    # figure from, and the row says so rather than guessing over the rest.
    return(.wired_figure_row(role, n_contrib = n_contrib,
                             no_interval = TRUE, threshold = threshold,
                             counts_patients_once = counts_patients_once))

  de <- if (any(entered))
    .design_effect(y[entered], w[entered], family = family)
  else
    .degenerate_effect("few_clusters")
  ok <- identical(de$status, "ok")
  is_full <- family == "binomial" && Y == S
  exceeds <- family == "binomial" && Y > S
  if (role == "own") {
    dd <- .department_design_effect(
      own = if (ok && !is_full && !exceeds)
        list(effect = de$effect, df = de$df) else NULL,
      network = network,
      counts_days = counts_days,
      effective_count_patients = effective_count_patients,
      counts_patients_once = counts_patients_once,
      is_zero = Y == 0,
      is_full_share = is_full || exceeds,
      denominator = S,
      numerator = Y,
      n_patients = n_contrib,
      kish = if (counts_days) .kish_effective_number(w[entered]))
    effect <- dd$effect
    # The degrees of freedom of the figure's own design effect, whichever
    # effect its interval takes: they raise the flag beside it (§13.1.2).
    df <- dd$own_df
    # A department's own 0 and full share keep an interval over the fallback;
    # only a share that passes its whole loses one, as no printed interval
    # may exclude its own figure.
    no_interval <- exceeds
  } else {
    # A pooled figure takes the design effect of the departments as clusters,
    # and the department-choice engine has nothing to fall back to here.
    effect <- if (ok) de$effect else 1
    df <- de$df
    no_interval <- !ok || is_full || exceeds ||
      n_contrib < reference_interval_minimum_departments
  }

  if (no_interval) {
    lower <- NA_real_
    upper <- NA_real_
  } else if (family == "binomial") {
    # The exact Clopper-Pearson interval on an effective number of days: its
    # bounds stand inside the whole by construction, so no clip is needed,
    # and a 0 or a full share rests on the fallback's effective days.
    ci <- .clopper_pearson_ci(Y / effect, S / effect, scale = multiplier)
    lower <- ci$lower
    upper <- ci$upper
  } else {
    ci <- .gamma_rate_ci(Y / effect, S / effect, multiplier = multiplier)
    lower <- ci$lower
    upper <- ci$upper
  }
  # The flag quantity of §13.1.2, on the basis each row's Flag column names.
  # A count, density, or share of days flags on its effective count: the count
  # the row makes divided by the effect its interval takes, so a 0 stays a 0
  # and is flagged. An "any other share" flags on its effective denominator,
  # which is what measures a proportion's precision; a 0 share keeps its
  # denominator's effect, so the flag rides the denominator and not the 0.
  effective <- if (basis == "count") Y / effect else S / effect
  .wired_figure_row(
    role, pooled = Y / S * multiplier, lower = lower, upper = upper,
    effective = effective, df = df, n_contrib = n_contrib,
    no_interval = no_interval, threshold = threshold,
    counts_patients_once = counts_patients_once,
    is_share = family == "binomial" && basis == "denominator")
}

#' The stored row of one wired figure
#'
#' A department's row stores the figure whole: its limits, the effective value
#' its sparse flag tests, the degrees of freedom of its own design effect, and
#' its contributing patients. A reference's row stores what a reader of the
#' published edition may hold (§13.1.4, item 2): with fewer contributing
#' departments than [reference_interval_minimum_departments], and with more
#' at any finer precision, the interval or the numbers behind it give single
#' departments' counts back, so its limits stand at 1 decimal or, for a share
#' flagged sparse, in whole percents, rounded outwards
#' ([.stored_lower_limit()], [.stored_upper_limit()]), neither the
#' effective value nor the degrees of freedom are stored, and
#' `few_departments` tells a row the minimum leaves without an interval from
#' one whose uncertainty the data cannot give. The flags are taken before
#' anything is dropped or rounded.
#'
#' @param role `"own"` for a department's figure, `"reference"` for a pooled
#'   one.
#' @param pooled,lower,upper Numeric scalars. The figure and its limits, `NA`
#'   where there is none.
#' @param effective,df Numeric scalars. The effective value and the degrees of
#'   freedom the flags test.
#' @param n_contrib Integer scalar. The contributing clusters: a department's
#'   patients, a reference's departments.
#' @param no_interval Logical scalar.
#' @param threshold Numeric scalar. The sparse-data threshold.
#' @param counts_patients_once Logical scalar, as in [.figure_flags()].
#' @param without_interval_by_rule Logical scalar. Whether the measure prints
#'   no interval whatever its data: its flags then rest on its numbers alone,
#'   not on the interval it lacks, except in a reference's row of few
#'   departments, whose flags are raised for the interval it lacks.
#' @param is_share Logical scalar. Whether the figure is a share in percent
#'   whose flag tests its effective denominator, no share of patient-days:
#'   where it is flagged sparse, a reference stores its limits in whole
#'   percents.
#'
#' @returns A one-row tibble.
#'
#' @noRd
.wired_figure_row <- function(role, pooled = NA_real_, lower = NA_real_,
                              upper = NA_real_, effective = NA_real_,
                              df = NA_real_, n_contrib, no_interval,
                              threshold = 16, counts_patients_once = FALSE,
                              without_interval_by_rule = FALSE,
                              is_share = FALSE) {
  own <- identical(role, "own")
  # From few departments, a reference's flags speak of nothing but their number
  # (§13.1.2): raised by the numbers of a measure without an interval by rule,
  # they would tell how its values spread over the departments.
  without_interval_by_rule <- without_interval_by_rule &&
    (own || n_contrib >= reference_interval_minimum_departments)
  flags <- .figure_flags(
    effective_value = effective,
    # The flag on few degrees of freedom speaks of an interval, so a pooled
    # row the data or the minimum leaves without one does not carry it.
    df = if (own || !no_interval || without_interval_by_rule) df,
    n_patients = if (own) n_contrib else NULL,
    counts_patients_once = counts_patients_once,
    no_interval = no_interval && !without_interval_by_rule,
    threshold = threshold)
  tibble::new_tibble(c(
    list(pooled = pooled,
         ci_lower = if (own) lower else
           .stored_lower_limit(lower, whole = is_share && flags$sparse_data),
         ci_upper = if (own) upper else
           .stored_upper_limit(upper, whole = is_share && flags$sparse_data)),
    if (own) list(effective_value = as.numeric(effective), ci_df = df),
    list(no_interval = no_interval,
         few_departments = !own && .few_departments(pooled, n_contrib),
         sparse_data = flags$sparse_data,
         df_low = flags$df_low,
         few_patients = flags$few_patients,
         n_contributing_patients =
           if (own) as.integer(n_contrib) else NA_integer_)),
    nrow = 1L)
}

#' The least number of contributing departments a reference's interval needs
#'
#' From fewer, a pooled interval gives single departments' counts back to a
#' reader who is one of the departments (§13.1.4, item 2).
#'
#' @noRd
reference_interval_minimum_departments <- 5L

#' Whether a reference's row stands without an interval for its few departments
#'
#' @param pooled Numeric vector. The rows' figures; a row without one carries
#'   no note on its interval.
#' @param n_departments Numeric vector. The departments that contribute to
#'   each row (§13.1.4, item 2).
#'
#' @returns A logical vector.
#'
#' @noRd
.few_departments <- function(pooled, n_departments) {
  !is.na(pooled) & n_departments < reference_interval_minimum_departments
}

#' The precision at which a reference stores the departments' quartiles, and a
#' figure that has to hide what its row leaves out
#'
#' The 1 decimal the reports print: at a finer one, a quartile, which is one
#' department's own rate or lies between two, gives that department's counts
#' (§13.1.4, item 1).
#'
#' @noRd
.stored_reference_value <- function(x) round(x, 1)

#' The precision at which a reference stores an interval's limits
#'
#' The 1 decimal the reports print, since at a finer one the limits single out
#' how a row's counts split over the departments (§13.1.4, items 1 and 2). They
#' are rounded outwards, the lower one down and the upper one up, so that no
#' interval is narrower than calculated or leaves its own figure out. The inner
#' rounding keeps a product a binary fraction leaves a hair beside a tenth from
#' being moved to the next one. A share whose row is flagged sparse has whole
#' percents, since in so small a row 1 decimal still singles many splits out.
#'
#' @param x Numeric vector.
#' @param whole Logical scalar. Whether the limits stand in whole percents.
#'
#' @returns A numeric vector.
#'
#' @noRd
.stored_lower_limit <- function(x, whole = FALSE) {
  steps <- if (whole) 1 else 10
  floor(round(x * steps, 6)) / steps
}
.stored_upper_limit <- function(x, whole = FALSE) {
  steps <- if (whole) 1 else 10
  ceiling(round(x * steps, 6)) / steps
}

#' The precision at which a reference stores a design effect
#'
#' Up to the next 1 decimal, so that the interval a department takes it for is
#' never too narrow: in full precision, an effect singles out how a small
#' row's counts split over its patients in most cases (§13.1.4, item 4). The
#' inner rounding keeps a product a binary fraction leaves a hair above a
#' tenth from being raised to the next one; an effect of 1 stays 1.
#'
#' @param x Numeric vector >= 1.
#'
#' @returns A numeric vector.
#'
#' @noRd
.stored_design_effect <- function(x) ceiling(round(x * 10, 6)) / 10

#' The least number of events of a row whose design effect a reference stores
#'
#' @noRd
design_effect_minimum_events <- 12L

#' Whether a row has the events that a stored design effect needs
#'
#' At least 12 of them, in at least 5 departments (§13.1.4, item 4). That an
#' effect stands tells every reader so, whatever its value: of 5 events in at
#' least 5 departments, each has exactly 1.
#'
#' @param events Numeric vector. The row's events in each department, without
#'   those that belong to none: a patient's with stays in several departments,
#'   but for an SSI, which belongs to the department of its procedure.
#'
#' @returns A logical scalar.
#'
#' @noRd
.effect_has_events <- function(events)
  sum(events > 0) >= reference_interval_minimum_departments &&
    sum(events) >= design_effect_minimum_events

#' Whether 1 department has more than half of a row's events
#'
#' An effect of such a row tells this department that the others are at least 4,
#' and so, where they have 4 events, that each has 1. The reference stores it
#' only where it tells their number anyway ([.settle_network_effects()]).
#'
#' @inheritParams .effect_has_events
#'
#' @returns A logical scalar.
#'
#' @noRd
.effect_is_uneven <- function(events) max(events) > sum(events) / 2

#' The zero-row shape of [.wired_rate_figure()]'s columns
#'
#' A table built on data holding nothing has no row to wire; this is the
#' column set its figures would have carried, so the empty table still has
#' the columns the wired table has.
#'
#' @param key Character scalar. Name of the leading key column.
#' @param role `"own"` or `"reference"`, whose columns differ.
#'
#' @returns A zero-row tibble.
#'
#' @noRd
.wired_figure_columns <- function(key, role) {
  dplyr::bind_cols(
    tibble::tibble(!!key := character()),
    .wired_figure_row(role, n_contrib = 0L, no_interval = TRUE)[0L, ])
}

#' The shape of a row that stores quartiles without bounds
#'
#' One row of the open-sided quartile storage: the `q1` to `q3` values `NA`
#' where the table carries them, the six limits `NA` with all six sides
#' open, no zero-note, and the entering-department counts unknown.
#'
#' @param with_values Logical scalar. Whether the `q1` to `q3` value columns
#'  stand before the limits.
#'
#' @returns A one-row tibble.
#'
#' @noRd
.open_quartile_storage <- function(with_values = FALSE) {
  columns <- stats::setNames(
    rep(list(NA_real_), 6L),
    c("q1_ci_lower", "q1_ci_upper", "q2_ci_lower", "q2_ci_upper",
      "q3_ci_lower", "q3_ci_upper"))
  open <- stats::setNames(rep(list(TRUE), 6L), unlist(lapply(
    c("q1", "q2", "q3"), \(q) paste0(q, "_ci_", c("lower", "upper"), "_open"))))
  if (with_values)
    columns <- c(stats::setNames(rep(list(NA_real_), 3L), c("q1", "q2", "q3")),
                 columns)
  tibble::tibble(!!!columns, !!!open,
                 q1_zero_note = FALSE,
                 zero_departments = NA_integer_,
                 entering_departments = NA_integer_)
}
