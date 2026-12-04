# Mock fitters that draw from R's random number generator, for the seed
# tests. bmm 1.4.1 draws a fit's initial values from R's generator inside the
# fit: `new_initfun()` returns a closure that cmdstanr calls once per chain.
# These wrappers draw in the same place, inside the call, so a fit is
# reproducible from its seed only if the call runs under it.

# wraps a mock so that every call draws once; the draw is stored as `draw`
# on the fit, logged in `draws$values` and added to the estimates below
rng_mock_fitter <- function(inner = mock_fitter()) {
  draws <- new.env(parent = emptyenv())
  draws$values <- numeric()
  inner_fitter <- inner$fitter
  fitter <- function(formula, data, model, prior = NULL, ...) {
    draw <- stats::runif(1L)
    draws$values <- c(draws$values, draw)
    fit <- inner_fitter(formula, data, model, prior, ...)
    fit$draw <- draw
    class(fit) <- c("rngmockfit", class(fit))
    fit
  }
  # SBC serialises the backend, and with it this closure; parented to the
  # namespace, as sbc_mock_fitter() is, the walk stops there
  environment(fitter) <- rlang::env(
    asNamespace("bmmtools"),
    draws = draws, inner_fitter = inner_fitter
  )
  list(fitter = fitter, calls = inner$calls, draws = draws)
}

extract_estimates_rngmockfit <- function(fit, ...) {
  out <- extract_estimates_mockfit(fit, ...)
  out$estimate <- out$estimate + fit$draw
  out
}

registerS3method(
  "extract_estimates", "rngmockfit", extract_estimates_rngmockfit,
  envir = asNamespace("bmmtools")
)

rng_bench_fitter <- function() {
  draws <- new.env(parent = emptyenv())
  draws$values <- numeric()
  fitter <- function(data, ...) {
    draw <- stats::runif(1L)
    draws$values <- c(draws$values, draw)
    structure(
      list(label = "rng", rows = nrow(data), leapfrog = 1000, draw = draw),
      class = "mock_bench_fit"
    )
  }
  list(fitter = fitter, draws = draws)
}
