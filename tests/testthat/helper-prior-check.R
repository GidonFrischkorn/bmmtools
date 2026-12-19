# Helpers for the prior-check tests (spec 4).
#
# The mock *backend* cannot stand in here: bmm::bmm(backend = "mock")
# returns a bmmfit whose $fit is the scalar mock_fit, so
# brms::posterior_predict() fails on it (measured 2026-09-08). The
# prediction step is therefore reached through the internal generic
# prior_predict_draws(), for which this file registers a method, in the
# same way helper-generate.R registers extract_estimates.mockfit.

#' A mock fitter whose fits carry prior-predictive draws
#'
#' @param yrep The matrix `prior_predict_draws()` will subset.
#' @param fail_on A function of the call number; `TRUE` makes that call
#'   error, so the failure path can be tested.
#' @return A list with `fitter` to inject and `calls`, an environment
#'   holding `n`, the call log, and the `ndraws` last asked for.
#' @noRd
prior_mock_fitter <- function(yrep = NULL, fail_on = NULL) {
  calls <- new.env(parent = emptyenv())
  calls$n <- 0L
  calls$log <- list()
  calls$ndraws <- NA_integer_
  if (is.null(yrep)) {
    yrep <- matrix(seq_len(40) / 10, nrow = 8L, ncol = 5L)
  }
  fitter <- function(formula, data, model, prior = NULL, ...) {
    calls$n <- calls$n + 1L
    dots <- list(...)
    calls$log[[calls$n]] <- list(
      prior = prior,
      sample_prior = dots$sample_prior,
      seed = dots$seed,
      chains = dots$chains
    )
    if (!is.null(fail_on) && isTRUE(fail_on(calls$n))) {
      stop("mock sampler failure")
    }
    structure(
      list(yrep = yrep, calls = calls, call_number = calls$n),
      class = c("mockpriorfit", "mockfit")
    )
  }
  list(fitter = fitter, calls = calls)
}

#' Prior-predictive draws for a mock fit: the first `ndraws` rows
#' @noRd
mock_prior_draws <- function(fit, ndraws, seed = NULL, ...) {
  fit$calls$ndraws <- ndraws
  fit$yrep[seq_len(min(ndraws, nrow(fit$yrep))), , drop = FALSE]
}

registerS3method(
  "prior_predict_draws", "mockpriorfit", mock_prior_draws,
  envir = asNamespace("bmmtools")
)

#' A stand-in brmsprior
#'
#' `prior_sets()` must recognise a `brmsprior` before it recognises a
#' list, because a brmsprior is a data frame and a data frame is a list.
#' Building one by hand keeps the class tests free of brms.
#'
#' @noRd
fake_prior <- function(prior = "normal(0, 1)") {
  structure(
    data.frame(prior = prior, class = "b", stringsAsFactors = FALSE),
    class = c("brmsprior", "data.frame")
  )
}

#' Run prior_check() against the mock fitter with the fake model
#' @noRd
mock_prior_check <- function(mock, ...) {
  prior_check(
    fake_model(),
    fake_bmmformula(a = a ~ 1),
    fake_data(),
    .fitter = mock$fitter,
    ...
  )
}

#' A matrix whose statistics can be written down
#'
#' Twelve values 0 to 9 and two at 10: with `range = c(0, 10)` the floor
#' rate is 1/12, the ceiling rate 2/12, and the type-7 quantiles are
#' 5.5, 9.9 and 10.
#'
#' @noRd
known_yrep <- function() {
  matrix(c(0:9, 10, 10), nrow = 4L, ncol = 3L)
}

# A fit class that reaches prior_predict_draws.default(): brms's two
# generics it calls on a fit are given a method for the class.
if (requireNamespace("brms", quietly = TRUE)) {
  registerS3method(
    "ndraws", "mockjointfit", function(x, ...) nrow(x$yrep),
    envir = asNamespace("brms")
  )
  registerS3method(
    "posterior_predict", "mockjointfit",
    function(object, ndraws = NULL, ...) object$yrep,
    envir = asNamespace("brms")
  )
}

#' A fitter whose fits take the joint-observables path of the default method
#' @noRd
joint_mock_fitter <- function(yrep) {
  function(formula, data, model, prior = NULL, ...) {
    structure(list(yrep = yrep), class = c("mockjointfit", "mockfit"))
  }
}

#' bmm's declaration for a class: what `bmm::pp_observables()` returns
#'
#' `observed` maps each observable to its standata slot and `checks` lists
#' the observables bmm compares with data; only their names are read.
#' @noRd
observable_declaration <- function(observed, checks) {
  list(
    observed = observed,
    checks = stats::setNames(rep(list(list()), length(checks)), checks)
  )
}

#' Run prior_check() with bmm's joint simulator replaced by `sims`
#'
#' `sims` is what `bmm::pp_simulate()` returns, one matrix per observable;
#' with `fail` it errors instead. `posterior` is what the plain draw gives.
#' @noRd
joint_prior_check <- function(sims, declaration, ..., fail = NULL,
                              posterior = sims[[1L]], n_draws = nrow(posterior),
                              env = parent.frame()) {
  testthat::local_mocked_bindings(
    draws_observables = function(model) TRUE,
    observable_spec = function(model) declaration,
    joint_observables = function(fit, model, ndraws) {
      if (!is.null(fail)) stop(fail)
      sims
    },
    .env = env
  )
  prior_check(
    fake_model(), fake_bmmformula(a = a ~ 1), fake_data(),
    n_draws = n_draws, range = c(0, 1),
    .fitter = joint_mock_fitter(posterior), ...
  )
}
