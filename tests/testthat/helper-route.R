# Helpers for the tests of generating through bmm's `simulate_data()`.
#
# Real models for these tests come from `route_cases()`
# (helper-route-cases.R); the stand-in below serves the tests that need to
# see what the engine hands bmm, or to make bmm misbehave.

skip_if_no_simulate_data <- function() {
  testthat::skip_if_not_installed("bmm")
  testthat::skip_if_not(
    bmm_exports("simulate_data"),
    "the installed bmm does not export simulate_data()"
  )
}

# Answers `bmm_exports()` for `simulate_data` as given and leaves every other
# name to the installed bmm, so that the model reader still sees the bmm it
# has.
local_simulate_data_export <- function(exported, env = parent.frame()) {
  asks <- bmm_exports
  testthat::local_mocked_bindings(
    bmm_exports = function(name, package = "bmm") {
      if (identical(name, "simulate_data")) exported else asks(name, package)
    },
    .env = env
  )
}

# A stand-in for bmm's function as strict as bmm is where the route depends
# on it: `pars` must be a named list, a design must hold the columns the
# model reads, and the result is the design with a response column added
# (`y`, or replaced when the design has one). It records what it was given.
fake_simulate_data <- function(reads = character(), drop = integer(),
                               adds = "y") {
  seen <- new.env(parent = emptyenv())
  seen$calls <- list()
  fn <- function(model, pars, design = NULL, scale = c("link", "native"),
                 ...) {
    scale <- match.arg(scale)
    if (!is.list(pars) || is.null(names(pars))) {
      stop("`pars` must be a named list of parameter values")
    }
    n_trials <- list(...)$n_trials
    seen$calls[[length(seen$calls) + 1L]] <- list(
      pars = pars, scale = scale, design = design, n_trials = n_trials
    )
    if (is.null(design)) {
      design <- data.frame(row.names = seq_len(n_trials))
    }
    absent <- setdiff(reads, names(design))
    if (length(absent) > 0L) {
      stop("The design lacks the column(s) '", absent[[1L]], "'")
    }
    for (name in adds) design[[name]] <- seq_len(nrow(design)) + 0.5
    if (length(drop) > 0L) {
      design <- design[-drop, , drop = FALSE]
      attr(design, "dropped_rows") <- drop
    }
    attr(design, "simulate_pars") <- data.frame()
    design
  }
  list(fn = fn, seen = seen)
}
