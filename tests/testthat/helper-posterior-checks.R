# The posterior checks of the validation mock and of the committed fixture.
#
# check_loo(), check_prior_sensitivity() and check_pp() are generics, so the
# validation mock's fits (class `valfit`, helper-validation.R) get methods
# here that return rows of the real shape without loo, priorsense or bmm.
# The fixture variants below keep the real fit and break one thing a real
# fit can lack: its family's log likelihood, or its `lprior` draws.

# One row as check_loo() returns it, for a fit of `n_obs` observations at
# 1000 draws; one observation has a high k
mock_loo_row <- function(n_obs) {
  threshold <- min(1 - 1 / log10(1000), 0.7)
  tibble::tibble(
    elpd = -n_obs, se_elpd = 1, p_loo = 2, looic = 2 * n_obs,
    n_obs = as.integer(n_obs), ndraws = 1000L, k_threshold = threshold,
    n_k_high = 1L, share_k_high = 1 / n_obs, max_k = 0.8
  )
}

check_loo_valfit <- function(fit, ...) {
  mock_loo_row(10L * length(fit$ids))
}

# the first parameter is flagged, the others are not
check_prior_sensitivity_valfit <- function(fit, ...) {
  n <- length(fit$parameters)
  out <- tibble::tibble(
    term = paste0("b_", fit$parameters, "_Intercept"),
    prior_sensitivity = c(0.06, rep(0.01, n - 1L)),
    likelihood_sensitivity = rep(0.1, n),
    diagnosis = c("potential prior-likelihood conflict", rep("-", n - 1L))
  )
  attr(out, "threshold") <- 0.05
  out
}

# a model bmm::ppp() does not cover: the response is named, no number
check_pp_valfit <- function(fit, ...) {
  out <- tibble::tibble(
    observable = "y", statistic = NA_character_, observed = NA_real_,
    replicated = NA_real_, ppp = NA_real_, ndraws = NA_integer_,
    source = NA_character_
  )
  attr(out, "note") <- "ppp() is not available for this model."
  out
}

register_posterior_check_mocks <- function() {
  ns <- asNamespace("bmmtools")
  registerS3method("check_loo", "valfit", check_loo_valfit, envir = ns)
  registerS3method(
    "check_prior_sensitivity", "valfit", check_prior_sensitivity_valfit,
    envir = ns
  )
  registerS3method("check_pp", "valfit", check_pp_valfit, envir = ns)
}
register_posterior_check_mocks()

# Make check_loo() fail on the validation mock's fits of `n_subjects`
# subjects until the calling test ends
local_failing_loo <- function(n_subjects, envir = parent.frame()) {
  failing <- function(fit, ...) {
    if (length(fit$ids) == n_subjects) {
      stop("could not find function \".mock_density\"")
    }
    check_loo_valfit(fit)
  }
  registerS3method(
    "check_loo", "valfit", failing,
    envir = asNamespace("bmmtools")
  )
  withr::defer(register_posterior_check_mocks(), envir = envir)
}

# The fixture with a log likelihood that cannot be computed, as when the
# family's functions are missing from the bmm that reads the fit
fixture_failing_log_lik <- function() {
  fit <- mixture2p_fit()
  class(fit) <- c("loglikfail", class(fit))
  registerS3method(
    "log_lik", "loglikfail",
    function(object, ...) stop("could not find function \".mock_density\""),
    envir = asNamespace("rstantools")
  )
  fit
}

# The fixture without `lprior` among its draws, as a fit under flat priors
fixture_without_lprior <- function() {
  fit <- mixture2p_fit()
  sim <- fit$fit@sim
  sim$fnames_oi[sim$fnames_oi == "lprior"] <- "lprior_removed"
  sim$samples <- lapply(sim$samples, function(chain) {
    names(chain)[names(chain) == "lprior"] <- "lprior_removed"
    chain
  })
  fit$fit@sim <- sim
  fit
}
