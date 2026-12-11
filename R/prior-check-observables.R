# Prior-predictive draws of the observables bmm simulates jointly.

# bmm documents `pp_observables()` and `pp_simulate()` as an unstable
# developer interface, so a build is asked what it exports, not its version.
observable_spec <- function(model) {
  tryCatch(bmm::pp_observables(model), error = function(e) NULL)
}

draws_observables <- function(model) {
  bmm_exports("pp_observables") && bmm_exports("pp_simulate") &&
    !is.null(observable_spec(model))
}

# One call into bmm per prior set; a seam a test replaces.
joint_observables <- function(fit, model, ndraws) {
  prep <- brms::prepare_predictions(fit, ndraws = ndraws)
  bmm::pp_simulate(model, prep)
}

# The thresholds of the two rates, in one place: the stage key hashes them,
# so a change reruns the stored prior-predictive stage. The RT limit is the
# share of the mean below which a summary's SD says the decision process
# adds almost nothing to the response time; it grows with the trial count
# between `floor` and `ceiling` and is applied from `min_n` trials.
observable_rules <- function() {
  list(
    rt_sd_small_rate = list(
      floor = 0.05, ceiling = 0.08, scale = 200, min_n = 30
    ),
    angle_uniform_rate = list(alpha = 0.05)
  )
}

observable_reasons <- function(statistics) {
  rules <- observable_rules()
  reasons <- c(
    rt_sd_small_rate = paste0(
      "rt_sd_small_rate: share of (draw, row) cells whose response time SD ",
      "is below ", 100 * rules$rt_sd_small_rate$floor, " % of the mean ",
      "(more with many trials), where hierarchical fits can stop converging."
    ),
    angle_uniform_rate = paste0(
      "angle_uniform_rate: share of (draw, row) cells whose circular ",
      "variance reaches the ", 100 * rules$angle_uniform_rate$alpha,
      " % quantile of uniform responses, so that the angles cannot be told ",
      "from guessing."
    )
  )
  out <- unname(reasons[intersect(names(reasons), statistics)])
  if (length(out) > 0L) out
}

# The RT summaries of a boundary: names of the mean and the variance, and
# the number of trials behind them.
rt_summaries <- function() {
  list(
    rt = list(
      mean = "mean_rt", var = "var_rt",
      n = function(o) o$n_trials
    ),
    rt_upper = list(
      mean = "mean_rt_upper", var = "var_rt_upper",
      n = function(o) o$n_upper
    ),
    rt_lower = list(
      mean = "mean_rt_lower", var = "var_rt_lower",
      n = function(o) o$n_trials - o$n_upper
    )
  )
}

# Cells that cannot be judged (undefined, non-positive mean, too few
# trials) are left out; with none left the rate is NA, not NaN.
rt_sd_small_rate <- function(mean_rt, var_rt, n, rule) {
  usable <- (mean_rt > 0 & var_rt >= 0 & n >= rule$min_n) %in% TRUE
  if (!any(usable)) {
    return(NA_real_)
  }
  grown <- rule$floor * sqrt(n[usable] / rule$scale)
  limit <- pmin(rule$ceiling, pmax(rule$floor, grown))
  mean(sqrt(var_rt[usable]) / mean_rt[usable] < limit)
}

# Circular variance is 1 - R; under uniform angles n * R^2 is asymptotically
# exponential with mean 1, so the alpha quantile of 1 - R is
# 1 - sqrt(-log(alpha) / n).
angle_uniform_rate <- function(var_angle, n, rule) {
  usable <- !is.na(var_angle) & !is.na(n)
  if (!any(usable)) {
    return(NA_real_)
  }
  mean(var_angle[usable] >= 1 - sqrt(-log(rule$alpha) / n[usable]))
}

observable_rows <- function(observables, model) {
  spec <- observable_spec(model)
  y <- names(spec$observed)[spec$observed == "Y"]
  quantiled <- setdiff(intersect(names(spec$checks), names(observables)), y)
  quantiles <- lapply(quantiled, function(name) {
    tibble::tibble(
      response = name,
      statistic = c("q50", "q90", "q95"),
      value = unname(stats::quantile(
        observables[[name]], c(0.5, 0.9, 0.95),
        na.rm = TRUE
      ))
    )
  })
  rules <- observable_rules()
  rt <- lapply(names(rt_summaries()), function(response) {
    s <- rt_summaries()[[response]]
    n <- s$n(observables)
    missing <- is.null(observables[[s$mean]]) ||
      is.null(observables[[s$var]]) || is.null(n)
    if (missing) {
      return(NULL)
    }
    tibble::tibble(
      response = response,
      statistic = "rt_sd_small_rate",
      value = rt_sd_small_rate(
        observables[[s$mean]], observables[[s$var]], n, rules$rt_sd_small_rate
      )
    )
  })
  has_angle <- !is.null(observables$var_angle) &&
    !is.null(observables$n_trials)
  angle <- if (has_angle) {
    tibble::tibble(
      response = "var_angle",
      statistic = "angle_uniform_rate",
      value = angle_uniform_rate(
        observables$var_angle, observables$n_trials, rules$angle_uniform_rate
      )
    )
  }
  dplyr::bind_rows(c(quantiles, rt, list(angle)))
}
