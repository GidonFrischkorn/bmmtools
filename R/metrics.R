# Metrics take plain numeric vectors and return a scalar or a small named list, never a fit, so the
# score layer tests without brms. summary.bmmtools_recovery() is the entry point; recovery_ccc()
# is exported for vectors that are not a recovery object.

# pairwise deletion before any metric counts its sample size, so `n` is the pairs actually used
complete_pairs <- function(x, y, arg_x = "estimate", arg_y = "truth") {
  if (length(x) != length(y)) {
    cli::cli_abort(
      "{.arg {arg_x}} and {.arg {arg_y}} must be the same length, \\
       not {length(x)} and {length(y)}."
    )
  }
  keep <- !is.na(x) & !is.na(y)
  list(x = x[keep], y = y[keep], n = sum(keep))
}

# fewer than three pairs, or no spread on either side; callers return NA, not 0, because 0 reads
# as "no recovery" when the answer is "not estimable from this design"
correlation_undefined <- function(x, y) {
  length(x) < 3L ||
    !stats::var(x) > 0 ||
    !stats::var(y) > 0
}

metric_bias <- function(estimate, truth) {
  p <- complete_pairs(estimate, truth)
  if (p$n == 0L) {
    return(NA_real_)
  }
  mean(p$x - p$y)
}

metric_rmse <- function(estimate, truth) {
  p <- complete_pairs(estimate, truth)
  if (p$n == 0L) {
    return(NA_real_)
  }
  sqrt(mean((p$x - p$y)^2))
}

metric_mae <- function(estimate, truth) {
  p <- complete_pairs(estimate, truth)
  if (p$n == 0L) {
    return(NA_real_)
  }
  mean(abs(p$x - p$y))
}

# the interval is closed: a bound exactly equal to truth counts as covered
metric_coverage <- function(truth, ci_low, ci_high) {
  if (length(truth) != length(ci_low) || length(truth) != length(ci_high)) {
    cli::cli_abort(
      "{.arg truth}, {.arg ci_low} and {.arg ci_high} must be the same \\
       length, not {length(truth)}, {length(ci_low)} and {length(ci_high)}."
    )
  }
  keep <- !is.na(truth) & !is.na(ci_low) & !is.na(ci_high)
  if (!any(keep)) {
    return(NA_real_)
  }
  mean(truth[keep] >= ci_low[keep] & truth[keep] <= ci_high[keep])
}

# what the number means depends on the truth beside it, so it is one column: at a true value of
# zero it is the false-positive rate, at a true effect it is power, and on a zero-effect
# parameter next to one that carries an effect it is the rate at which the effect leaks
metric_detected <- function(ci_low, ci_high) {
  keep <- !is.na(ci_low) & !is.na(ci_high)
  if (!any(keep)) {
    return(NA_real_)
  }
  mean(ci_low[keep] > 0 | ci_high[keep] < 0)
}

# NA when the truth is zero: zero has no sign, and a "recovered sign" against it would be a coin
# flip reported as a score. Replications with a zero truth are left out, not counted as failures,
# so a term whose truth changes across conditions still reports the ones it can.
metric_sign_recovery <- function(estimate, truth) {
  keep <- !is.na(estimate) & !is.na(truth) & truth != 0
  if (!any(keep)) {
    return(NA_real_)
  }
  mean(sign(estimate[keep]) == sign(truth[keep]))
}

metric_ci_width <- function(ci_low, ci_high) {
  p <- complete_pairs(ci_high, ci_low, "ci_high", "ci_low")
  if (p$n == 0L) {
    return(NA_real_)
  }
  mean(p$x - p$y)
}

# the Fisher-z interval is computed in base R, not by `stats::cor.test()`, so nothing at runtime
# depends on the shape of its return object
metric_r <- function(estimate, truth, ci_level = 0.95) {
  p <- complete_pairs(estimate, truth)
  out <- list(r = NA_real_, r_low = NA_real_, r_high = NA_real_, n = p$n)
  if (correlation_undefined(p$x, p$y)) {
    return(out)
  }

  out$r <- stats::cor(p$x, p$y, method = "pearson")

  # Fisher's z: the interval needs n > 3, so a 3-pair correlation gets a
  # point estimate and no interval rather than a division by zero.
  if (p$n > 3L && abs(out$r) < 1) {
    z <- atanh(out$r)
    se <- 1 / sqrt(p$n - 3)
    crit <- stats::qnorm(1 - (1 - ci_level) / 2)
    out$r_low <- tanh(z - crit * se)
    out$r_high <- tanh(z + crit * se)
  }
  out
}

# squared correlation of one replication's subject estimates with their generating values; with
# no change between sessions it is the test-retest correlation a second session would show
# (Katahira et al., 2024, Eq. 7); NA under the rule of metric_r()
metric_reliability_true <- function(estimate, truth) {
  metric_r(estimate, truth)$r^2
}

# what real data can report, on the link scale: the EAP form for posterior means, the separation
# form for unshrunk point estimates (Adams, 2005, Eqs. 9--11 and 4--6). The EAP form on unshrunk
# estimates overstates: 0.66 where the truth is 0.50.
metric_reliability_model <- function(estimate, sd, estimator = "bayes") {
  p <- complete_pairs(estimate, sd, "estimate", "sd")
  if (p$n < 3L || !stats::var(p$x) > 0) {
    return(NA_real_)
  }
  spread <- stats::var(p$x)
  error <- mean(p$y^2)
  # any label other than "ml" is read as a posterior mean
  if (identical(estimator, "ml")) {
    # not clamped at 0: a negative value says the standard errors exceed the spread
    1 - error / spread
  } else {
    # the denominator is the population variance, by the law of total variance
    spread / (spread + error)
  }
}

# `sqrt(p (1 - p) / n)` (Morris et al., 2019, Table 6)
metric_rate_mcse <- function(p, n) {
  if (is.na(p) || n == 0L) {
    return(NA_real_)
  }
  sqrt(p * (1 - p) / n)
}

# reported beside metric_r() because a model can order subjects perfectly while a monotone link
# makes the Pearson correlation less than one
metric_rank_r <- function(estimate, truth) {
  p <- complete_pairs(estimate, truth)
  if (correlation_undefined(p$x, p$y)) {
    return(NA_real_)
  }
  stats::cor(p$x, p$y, method = "spearman")
}

# variance of `atanh(ccc)` for random bivariate normal pairs: Lin (1989, p. 259, Eq. 2) as
# corrected in Lin (2000, Biometrics 56, p. 325, item 3). `u` is the location shift relative to
# the geometric mean of the standard deviations.
ccc_z_variance <- function(ccc, r, u, n) {
  # Z has no finite variance, or the formula divides by zero
  if (anyNA(c(ccc, r, u, n)) || n <= 3 || abs(ccc) >= 1 || r == 0) {
    return(NA_real_)
  }
  one_minus <- 1 - ccc^2
  precision_term <- (1 - r^2) * ccc^2 / (one_minus * r^2)
  # the correction: the constant of this term is 2, not 4, and the 2 of the next is in the
  # denominator
  location_term <- 2 * ccc^3 * (1 - ccc) * u^2 / (r * one_minus^2)
  quartic_term <- ccc^4 * u^4 / (2 * r^2 * one_minus^2)
  # n - 2 replaces n, as Lin (1989, p. 268) recommends for less bias
  out <- (precision_term + location_term - quartic_term) / (n - 2)
  # not positive only for inconsistent input: `ccc`, `r` and `u` of one data set are tied together
  if (!is.finite(out) || out <= 0) NA_real_ else out
}

# population moments (divide by `n`), Lin's original definition (Lin, 1989, p. 258); `truth` is
# the reference throughout. A calibrated posterior mean has a scale shift of `r` and a calibration
# slope of 1, not a scale shift of 1: shrinkage is not scale bias.
metric_ccc <- function(estimate, truth) {
  p <- complete_pairs(estimate, truth)
  y <- p$x # estimate
  x <- p$y # truth
  n <- p$n

  out <- list(
    ccc = NA_real_, ccc_low = NA_real_, ccc_high = NA_real_,
    accuracy = NA_real_, scale_shift = NA_real_, location_shift = NA_real_,
    calibration_slope = NA_real_, calibration_intercept = NA_real_,
    r = NA_real_, var_z = NA_real_, truth_sd = NA_real_, n = n
  )
  if (n == 0L) {
    return(out)
  }
  mean_x <- mean(x)
  var_x <- sum((x - mean_x)^2) / n
  out$truth_sd <- sqrt(var_x)
  if (correlation_undefined(y, x)) {
    return(out)
  }

  mean_y <- mean(y)
  var_y <- sum((y - mean_y)^2) / n
  cov_xy <- sum((x - mean_x) * (y - mean_y)) / n
  sd_x <- sqrt(var_x)
  sd_y <- sqrt(var_y)

  out$ccc <- 2 * cov_xy / (var_x + var_y + (mean_x - mean_y)^2)
  out$r <- cov_xy / (sd_x * sd_y)
  out$scale_shift <- sd_y / sd_x
  out$location_shift <- (mean_y - mean_x) / sqrt(sd_x * sd_y)
  # Lin's decomposition: ccc = r * accuracy
  shifts <- out$scale_shift + 1 / out$scale_shift + out$location_shift^2
  out$accuracy <- 2 / shifts
  # r divided by the scale shift: the slope of truth regressed on the estimate
  out$calibration_slope <- cov_xy / var_y
  out$calibration_intercept <- mean_x - out$calibration_slope * mean_y

  out$var_z <- ccc_z_variance(out$ccc, out$r, out$location_shift, n)
  if (!is.na(out$var_z)) {
    crit <- stats::qnorm(0.975)
    z <- atanh(out$ccc)
    out$ccc_low <- tanh(z - crit * sqrt(out$var_z))
    out$ccc_high <- tanh(z + crit * sqrt(out$var_z))
  }
  out
}

#' Concordance between recovered and generating values
#'
#' Lin's concordance correlation coefficient with its 95% interval and
#' decomposition, for any pair of vectors: subject estimates against
#' their generating values, or recovered correlations and effects
#' against the ones that were simulated. `summary()` of a recovery
#' object reports the same columns per parameter.
#'
#' The coefficient is `1 - E[(estimate - truth)^2] / (sd_e^2 + sd_t^2 +
#' (mean_e - mean_t)^2)`, a rescaled mean squared deviation, and factors
#' into Pearson's `r` (precision) times `ccc_accuracy` (Lin, 1989, p. 258).
#' Accuracy depends on the scale shift `v = sd_e / sd_t` and the location
#' shift `u = (mean_e - mean_t) / sqrt(sd_e sd_t)`; all moments divide by
#' `n`.
#'
#' **Reading the scale shift.** Estimates from a hierarchical model are
#' shrunk towards the population mean, and a well-calibrated posterior
#' mean has `ccc_scale_shift` equal to `r`, not 1. `calibration_slope`
#' (r divided by `v`, the slope of truth regressed on the estimate) is 1 in that
#' case, above 1 when estimates are shrunk too much and below 1 when they
#' are shrunk too little. Because accuracy treats `v` and `1/v` alike,
#' `ccc` rewards too little shrinkage: read it together with the RMSE and
#' the calibration slope, and prefer `r` when only the rank order of
#' subjects matters.
#'
#' **The calibration line.** `calibration_intercept` is the intercept of
#' the same regression, `mean_t - calibration_slope * mean_e`: the truth
#' the line predicts at an estimate of 0. It is read on the scale of the
#' input, so it depends on where 0 lies on that scale, and with the slope
#' it gives the whole line. It is not calibration-in-the-large
#' (`mean_t - mean_e`, the slope fixed at 1), which is minus the bias; the
#' two are related by `calibration_intercept = (mean_t - mean_e) -
#' (calibration_slope - 1) * mean_e`, so at a slope of 1 they agree.
#'
#' **The interval** uses Lin's Z transformation, `atanh(ccc)`, with the
#' asymptotic variance for random bivariate normal pairs, and is `NA`
#' with three or fewer pairs, at `ccc = +/-1` and when the Pearson
#' correlation is 0. When the
#' generating values are fixed by design rather than drawn, it is an
#' approximation. It is always a 95% interval.
#'
#' @param estimate,truth Numeric vectors of the same length. Incomplete
#'   pairs are dropped.
#'
#' @return A one-row tibble with `ccc`, `ccc_low`, `ccc_high`,
#'   `ccc_accuracy`, `ccc_scale_shift`, `ccc_location_shift`,
#'   `calibration_slope`, `calibration_intercept` and `n`, the number of
#'   complete pairs. The coefficient and its components are `NA` with
#'   fewer than three pairs or when either vector has no spread.
#'
#' @references Lin, L. I.-K. (1989). A concordance correlation
#'   coefficient to evaluate reproducibility. *Biometrics, 45*(1),
#'   255--268. \doi{10.2307/2532051}
#'
#'   Lin, L. I.-K. (2000). A note on the concordance correlation
#'   coefficient. *Biometrics, 56*(1), 324--325.
#'   \url{https://www.jstor.org/stable/2677159}
#'
#' @examples
#' truth <- c(0.2, 0.5, 0.9, 1.4, 1.8, 2.3)
#' # shrunk towards the mean and shifted up
#' estimate <- 0.7 * truth + 0.5
#' recovery_ccc(estimate, truth)
#'
#' @export
recovery_ccc <- function(estimate, truth) {
  if (!is.numeric(estimate)) {
    cli::cli_abort(
      "{.arg estimate} must be numeric, not {.obj_type_friendly {estimate}}."
    )
  }
  if (!is.numeric(truth)) {
    cli::cli_abort(
      "{.arg truth} must be numeric, not {.obj_type_friendly {truth}}."
    )
  }
  if (length(estimate) != length(truth)) {
    cli::cli_abort(
      "{.arg estimate} and {.arg truth} must be the same length, \\
       not {length(estimate)} and {length(truth)}."
    )
  }
  out <- metric_ccc(estimate, truth)
  tibble::tibble(
    ccc = out$ccc,
    ccc_low = out$ccc_low,
    ccc_high = out$ccc_high,
    ccc_accuracy = out$accuracy,
    ccc_scale_shift = out$scale_shift,
    ccc_location_shift = out$location_shift,
    calibration_slope = out$calibration_slope,
    calibration_intercept = out$calibration_intercept,
    n = as.integer(out$n)
  )
}
