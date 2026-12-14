# The posterior-side checks of one fit. Each number is computed by the
# package that owns it: Pareto k by loo, power-scaling sensitivity by
# priorsense, posterior predictive p-values by bmm::ppp(). bmmtools reduces
# their output to rows and keeps the record, as sbc() does for SBC. This is
# deliberate: a Pareto k recomputed from posterior's pareto_khat() differs
# from loo's, so users would see two numbers for one diagnostic.

#' Pareto k of PSIS-LOO for one fit
#'
#' `r lifecycle::badge("experimental")`
#'
#' Runs PSIS leave-one-out cross-validation on a fit with `brms::loo()` and
#' reduces the result to one row: loo's estimates and how many observations
#' have a Pareto k above loo's threshold.
#'
#' @param fit A `brmsfit`, and so also a `bmmfit`.
#' @param ... Passed to methods.
#'
#' @return A one-row tibble with `elpd`, `se_elpd`, `p_loo` and `looic`
#'   (loo's estimates, named as in the apabayes `loo` contract), `n_obs`
#'   (the number of observations), `ndraws` (the number of posterior
#'   draws), `k_threshold`, `n_k_high` (the observations whose Pareto k
#'   exceeds `k_threshold`), `share_k_high` (`n_k_high / n_obs`) and `max_k`.
#'
#' @details
#' The threshold is loo's own for the number of draws `S`,
#' `min(1 - 1 / log10(S), 0.7)`: 0.7 from about 2150 draws on and lower
#' with fewer (0.667 at 1000). Above it the importance-sampling estimate of that
#' observation's contribution is unreliable, which is what loo warns about.
#'
#' A model whose rows are subjects, one row of summary statistics per
#' subject, leaves out a subject and its random effect with each row, so
#' most of its k exceed the threshold however well it fits.
#'
#' brms computes the log likelihood from the model's family when it is
#' asked for, so a fit made with one version of bmm and read with another
#' can fail here.
#'
#' @seealso [check_prior_sensitivity()], [check_pp()], and
#'   [run_validation()], whose `posterior_checks` stage runs all three.
#'
#' @examples
#' \dontrun{
#' fit <- bmm::bmm(bmm::bmf(kappa ~ 1, thetat ~ 1), data, model)
#' check_loo(fit)
#' }
#'
#' @export
check_loo <- function(fit, ...) {
  UseMethod("check_loo")
}

#' @rdname check_loo
#' @export
check_loo.default <- function(fit, ...) {
  cli::cli_abort(
    "{.arg fit} must be a {.cls brmsfit}, not {.obj_type_friendly {fit}}."
  )
}

#' @rdname check_loo
#' @export
check_loo.brmsfit <- function(fit, ...) {
  rlang::check_installed(c("brms", "loo"), "to run PSIS-LOO on a fit.")
  rlang::check_dots_empty()
  loo_row(with_check_name(brms::loo(fit), "PSIS-LOO"))
}

# The reduction of a loo object to its row; a numerical unit, tested on a
# loo::loo() of a constructed matrix
loo_row <- function(loo) {
  estimates <- loo$estimates
  k <- loo::pareto_k_values(loo)
  ndraws <- attr(loo, "dims")[[1L]]
  # loo's own bar for S draws, against which it prints its warnings
  threshold <- min(1 - 1 / log10(ndraws), 0.7)
  n_high <- sum(k > threshold)
  tibble::tibble(
    elpd = estimates["elpd_loo", "Estimate"],
    se_elpd = estimates["elpd_loo", "SE"],
    p_loo = estimates["p_loo", "Estimate"],
    looic = estimates["looic", "Estimate"],
    n_obs = length(k),
    ndraws = as.integer(ndraws),
    k_threshold = threshold,
    n_k_high = as.integer(n_high),
    share_k_high = n_high / length(k),
    max_k = max(k)
  )
}

# An error raised deep inside loo, priorsense or bmm (most often brms
# computing the log likelihood from a family's functions that another bmm
# build no longer has) names a function the user never called
with_check_name <- function(expr, check, call = rlang::caller_env()) {
  tryCatch(expr, error = function(e) {
    # nolint next: object_usage_linter. Used in the cli message below.
    message <- conditionMessage(e)
    cli::cli_abort("{check} failed on {.arg fit}: {message}", call = call)
  })
}

#' Power-scaling prior sensitivity of one fit
#'
#' `r lifecycle::badge("experimental")`
#'
#' Measures how much the posterior of each parameter moves when the prior
#' or the likelihood is power-scaled, with
#' `priorsense::powerscale_sensitivity()`, and returns priorsense's
#' diagnosis per parameter.
#'
#' @inheritParams check_loo
#' @param variables The draws variables to check. `NULL`, the default,
#'   takes the population, SD and correlation parameters of a bmm fit
#'   whose draws vary; parameters fixed to a constant are left out. Named
#'   variables are kept even when constant, with `NA` sensitivities.
#'
#' @return A tibble with one row per variable: `term`, `prior_sensitivity`
#'   and `likelihood_sensitivity` (priorsense's cumulative Jensen-Shannon
#'   distance gradients) and `diagnosis`, priorsense's text (`"-"` when it
#'   flags nothing). The attribute `threshold` is priorsense's bar for its
#'   diagnosis.
#'
#' @details
#' priorsense diagnoses a potential prior-likelihood conflict when both
#' sensitivities reach its threshold, and a potentially strong prior with
#' a weak likelihood when only the prior sensitivity does. The threshold is
#' priorsense's default, recorded here and not chosen: in small designs
#' the sensitivities of a correctly specified model sit near it, so a
#' flag is something to look at, not a failure.
#'
#' Power-scaling needs the log prior density of every draw, which brms
#' stores as `lprior` when the priors are proper, and the log likelihood,
#' which brms computes from the model's family.
#'
#' The table has the shape of the apabayes `diagnostics` contract: `term`
#' and columns after it.
#'
#' @seealso [check_loo()], [check_pp()].
#'
#' @examples
#' \dontrun{
#' check_prior_sensitivity(fit)
#' check_prior_sensitivity(fit, variables = "b_kappa_Intercept")
#' }
#'
#' @export
check_prior_sensitivity <- function(fit, ...) {
  UseMethod("check_prior_sensitivity")
}

#' @rdname check_prior_sensitivity
#' @export
check_prior_sensitivity.default <- function(fit, ...) {
  cli::cli_abort(
    "{.arg fit} must be a {.cls brmsfit}, not {.obj_type_friendly {fit}}."
  )
}

#' @rdname check_prior_sensitivity
#' @export
check_prior_sensitivity.brmsfit <- function(fit, variables = NULL, ...) {
  rlang::check_installed(
    c("brms", "priorsense"), "to measure the prior sensitivity of a fit."
  )
  rlang::check_dots_empty()
  draws <- posterior::as_draws_array(fit)
  if (!"lprior" %in% posterior::variables(draws)) {
    cli::cli_abort(c(
      "{.arg fit} has no {.code lprior} draws, so its prior cannot be \\
       power-scaled.",
      i = "brms stores them for proper priors."
    ))
  }
  if (!is.null(variables)) {
    variables <- posterior::variables(select_draw_variables(draws, variables))
  } else if (is.null(fit$bmm$model)) {
    cli::cli_abort(c(
      "{.arg fit} is not a bmm fit, so its parameters are not known.",
      i = "Name the variables to check in {.arg variables}."
    ))
  } else {
    # the variables sbc() ranks at the population, SD and correlation
    # levels, in their broad form so that a fit with predictors is covered,
    # and only those whose draws vary: priorsense returns NaN for a constant
    groups <- fit_groups(fit)
    patterns <- unlist(lapply(
      if (length(groups) > 0L) groups else list(NULL),
      function(group) {
        sbc_variables(
          fit$bmm$model, group, c("population", "sd", "cor"),
          broad = TRUE, named = names(fit$bmm$user_formula)
        )
      }
    ))
    available <- posterior::variables(draws)
    matched <- unlist(lapply(patterns, grep, x = available, value = TRUE))
    chosen <- available[available %in% matched]
    spread <- vapply(chosen, function(v) {
      stats::sd(as.vector(posterior::extract_variable(draws, v)))
    }, double(1))
    variables <- chosen[is.finite(spread) & spread > 0]
  }
  if (length(variables) == 0L) {
    return(sensitivity_rows(data.frame(
      variable = character(), prior = double(), likelihood = double(),
      diagnosis = character()
    )))
  }
  sensitivity_rows(with_check_name(
    priorsense::powerscale_sensitivity(fit, variable = variables),
    "Power-scaling"
  ))
}

# priorsense's summary as the bmmtools table; a numerical unit, tested on a
# summary of a constructed draws_df
sensitivity_rows <- function(summary) {
  as_value <- function(x) {
    x <- as.double(x)
    x[is.nan(x)] <- NA_real_
    x
  }
  out <- tibble::tibble(
    term = as.character(summary$variable),
    prior_sensitivity = as_value(summary$prior),
    likelihood_sensitivity = as_value(summary$likelihood),
    diagnosis = as.character(summary$diagnosis)
  )
  attr(out, "threshold") <- priorsense_threshold()
  out
}

# priorsense's default bar for its diagnosis: an argument of the method it
# registers for its data, not an attribute of the summary it returns
priorsense_threshold <- function() {
  if (!requireNamespace("priorsense", quietly = TRUE)) {
    return(NA_real_)
  }
  method <- utils::getS3method(
    "powerscale_sensitivity", "priorsense_data",
    optional = TRUE, envir = asNamespace("priorsense")
  )
  value <- if (is.function(method)) formals(method)$sensitivity_threshold
  if (is.numeric(value) && length(value) == 1L) as.double(value) else NA_real_
}

#' Posterior predictive p-values of one fit
#'
#' `r lifecycle::badge("experimental")`
#'
#' Names the observables of a bmm fit that a posterior predictive check
#' compares and, for a model bmm computes them for, returns
#' `bmm::ppp()`'s discrepancy statistics and their posterior predictive
#' p-values.
#'
#' @inheritParams check_loo
#' @param ndraws The number of posterior draws `bmm::ppp()` uses; `NULL`,
#'   the default, uses all of them.
#' @param seed `NULL` or a number: the posterior predictive draws, and the
#'   subset of posterior draws when `ndraws` is set, are sampled under it,
#'   without changing the session's random state.
#'
#' @return A tibble with one row per observable and statistic:
#'   `observable`, `statistic`, `observed`, `replicated`, `ppp`, `ndraws`
#'   and `source`. For a model `bmm::ppp()` covers, the rows of its `T1`
#'   (the mean structure) and `T2` (the covariance structure across
#'   participants) with `source` `"bmm::ppp"`. For any other model one row
#'   per observable with `statistic`, the values and `source` `NA`: the
#'   observable is named, no number is claimed. The attribute `note` holds
#'   what `bmm::ppp()` said: why it gave no numbers, or a message such as
#'   participants it left out; `NA` when it said nothing. A `brmsfit` that
#'   is not a bmm fit is not passed to `bmm::ppp()`, which covers bmm fits
#'   only, and the note says so.
#'
#' @details
#' The observables are those bmm's `pp_check_vars()` lists for the model,
#' or the response variable when it lists none. Which models
#' `bmm::ppp()` covers is asked of bmm by calling it, so a model bmm adds
#' is picked up without a change here. Any other error from `bmm::ppp()`
#' is raised, so a covered model whose check fails is not reported as
#' uncovered. The graphical check, `pp_check()`,
#' carries no number and is not called.
#'
#' @seealso [check_loo()], [check_prior_sensitivity()].
#'
#' @examples
#' \dontrun{
#' check_pp(fit)
#' check_pp(fit, ndraws = 500, seed = 1)
#' }
#'
#' @export
check_pp <- function(fit, ...) {
  UseMethod("check_pp")
}

#' @rdname check_pp
#' @export
check_pp.default <- function(fit, ...) {
  cli::cli_abort(
    "{.arg fit} must be a {.cls brmsfit}, not {.obj_type_friendly {fit}}."
  )
}

#' @rdname check_pp
#' @export
check_pp.brmsfit <- function(fit, ndraws = NULL, seed = NULL, ...) {
  rlang::check_installed(
    c("brms", "bmm"), "to check the posterior predictions of a fit."
  )
  rlang::check_dots_empty()
  if (!is.null(ndraws)) ndraws <- check_count(ndraws, "ndraws")
  if (!is.null(seed) && (!is.numeric(seed) || length(seed) != 1L)) {
    cli::cli_abort("{.arg seed} must be a single number or {.code NULL}.")
  }

  # the response is the first variable left of `~`, before any
  # `| trials()` or other addition term
  lhs <- fit$formula$formula
  lhs <- if (rlang::is_formula(lhs, lhs = TRUE)) all.vars(rlang::f_lhs(lhs))
  response <- if (length(lhs) > 0L) lhs[[1L]] else NA_character_
  declared <- if (inherits(fit, "bmmfit")) {
    suppressMessages(bmm::pp_check_vars(fit))$resp_var
  }
  observables <- if (length(declared) > 0L) declared else response

  said <- new.env(parent = emptyenv())
  said$notes <- character()
  args <- c(list(fit), if (!is.null(ndraws)) list(ndraws = ndraws))
  # bmm registers ppp() for its own fits only
  table <- if (!inherits(fit, "bmmfit")) {
    said$notes <- "bmm::ppp() covers bmm fits only."
    NULL
  } else {
    withCallingHandlers(
      tryCatch(
        with_seed_if(seed, rlang::exec(bmm::ppp, !!!args)),
        error = function(e) e
      ),
      message = function(m) {
        said$notes <- c(said$notes, trimws(conditionMessage(m)))
        invokeRestart("muffleMessage")
      }
    )
  }
  if (inherits(table, "error")) {
    # bmm refuses a model it does not cover with a plain error whose text
    # is the only mark; any other error is a failed check, not a refusal
    refusal <- conditionMessage(table)
    if (!grepl("ppp() is available for", refusal, fixed = TRUE)) {
      with_check_name(rlang::cnd_signal(table), "bmm::ppp()")
    }
    said$notes <- c(said$notes, trimws(refusal))
    table <- NULL
  }
  rows <- if (!is.null(table)) {
    tibble::tibble(
      observable = rep(response, nrow(table)),
      statistic = as.character(table$statistic),
      observed = as.double(table$observed),
      replicated = as.double(table$replicated),
      ppp = as.double(table$ppp),
      ndraws = as.integer(table$ndraws),
      source = rep("bmm::ppp", nrow(table))
    )
  }
  unchecked <- setdiff(observables, rows$observable)
  out <- dplyr::bind_rows(rows, tibble::tibble(
    observable = unchecked,
    statistic = NA_character_, observed = NA_real_, replicated = NA_real_,
    ppp = NA_real_, ndraws = NA_integer_, source = NA_character_
  ))
  attr(out, "note") <- if (length(said$notes) > 0L) {
    paste(said$notes, collapse = " ")
  } else {
    NA_character_
  }
  out
}
