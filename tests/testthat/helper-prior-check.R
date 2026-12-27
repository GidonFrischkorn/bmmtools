# bmm::bmm(backend = "mock") returns a bmmfit whose $fit is the scalar mock_fit,
# so brms::posterior_predict() fails on it. The prediction step is reached
# through the internal generic prior_predict_draws(), for which this file
# registers a method.

# A mock fitter whose fits carry the prior-predictive draws `yrep`. `fail_on` is
# a function of the call number; TRUE makes that call error. `calls` holds the
# count, the log and `ndraws`.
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

# Prior-predictive draws for a mock fit: the first `ndraws` rows
mock_prior_draws <- function(fit, ndraws, seed = NULL, ...) {
  fit$calls$ndraws <- ndraws
  fit$yrep[seq_len(min(ndraws, nrow(fit$yrep))), , drop = FALSE]
}

registerS3method(
  "prior_predict_draws", "mockpriorfit", mock_prior_draws,
  envir = asNamespace("bmmtools")
)

# A stand-in brmsprior, built by hand so the class tests need no brms:
# `prior_sets()` must recognise a brmsprior before a list, as a brmsprior is a
# data frame and so a list
fake_prior <- function(prior = "normal(0, 1)") {
  structure(
    data.frame(prior = prior, class = "b", stringsAsFactors = FALSE),
    class = c("brmsprior", "data.frame")
  )
}

# Run prior_check() against the mock fitter with the fake model
mock_prior_check <- function(mock, ...) {
  prior_check(
    fake_model(),
    fake_bmmformula(a = a ~ 1),
    fake_data(),
    .fitter = mock$fitter,
    ...
  )
}

# Twelve values, 0 to 9 and two at 10: with `range = c(0, 10)` the floor rate is
# 1/12, the ceiling rate 2/12, and the type-7 quantiles are 5.5, 9.9 and 10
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

# A fitter whose fits take the joint-observables path of the default method
joint_mock_fitter <- function(yrep) {
  function(formula, data, model, prior = NULL, ...) {
    structure(list(yrep = yrep), class = c("mockjointfit", "mockfit"))
  }
}

# bmm's declaration for a class, as `bmm::pp_observables()` returns it:
# `observed` maps each observable to its standata slot, `checks` lists those bmm
# compares with data (only the names are read)
observable_declaration <- function(observed, checks) {
  list(
    observed = observed,
    checks = stats::setNames(rep(list(list()), length(checks)), checks)
  )
}

# Run prior_check() with bmm's joint simulator replaced by `sims`, what
# `bmm::pp_simulate()` returns (one matrix per observable); with `fail` it
# errors. `posterior` is the plain draw's.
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
