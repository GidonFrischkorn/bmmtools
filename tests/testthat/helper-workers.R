# Helpers for the tests of `workers` (recovery_grid(), run_validation()).
#
# A worker of a plan bmmtools starts itself (multisession) loads the
# *installed* bmmtools, not the copy load_all() loaded, and sees none of
# the test helpers. So these tests run on a cluster of workers that each
# load the package under test the way the session did, helpers included,
# and set it as the plan for `workers = "plan"`. A mock's call counter
# lives in the worker that called it: assertions read files and run
# records instead.

#' Whether the package under test was loaded by load_all()
#' @noRd
workers_dev_package <- function() {
  requireNamespace("pkgload", quietly = TRUE) &&
    pkgload::is_dev_package("bmmtools")
}

#' Load the package under test into a worker, helpers included
#'
#' Its environment is set to the global one before it is sent, so that
#' unserialising it in a fresh worker loads no namespace. On an installed
#' build the session's test environment is a copy of the namespace, which
#' serialises as the namespace itself: a mock that finds a helper there
#' finds it in the worker only if the helper is on the worker's search
#' path. The global environment will not do, since a cluster future
#' clears it before each task.
#' @noRd
workers_load_package <- function(dev, pkg, tests, kind) {
  if (dev) {
    suppressMessages(pkgload::load_all(pkg, helpers = TRUE, quiet = TRUE))
  } else {
    suppressMessages(library(bmmtools))
    suppressMessages(library(testthat))
    helpers <- new.env(parent = asNamespace("bmmtools"))
    testthat::source_test_helpers(tests, env = helpers)
    attached <- attach(NULL, name = "bmmtools:test-helpers")
    list2env(as.list(helpers, all.names = TRUE), envir = attached)
  }
  if (!is.null(kind)) RNGkind(kind)
  Sys.getpid()
}

#' A cluster of `n` workers that load the package under test, as the plan
#'
#' Each worker loads the package as this session did; `kind` sets
#' `RNGkind()` in every worker. The plan the caller had is restored and the
#' cluster stopped when `envir` ends.
#'
#' @return The worker pids, invisibly.
#' @noRd
local_test_plan <- function(n = 2L, kind = NULL, envir = parent.frame()) {
  skip_on_cran()
  skip_if_not_installed("future")
  skip_if_not_installed("parallelly")
  withr::local_options(
    parallelly.maxWorkers.localhost = c(2, 2), .local_envir = envir
  )
  # a machine large enough for the workers: inside a sandbox parallelly
  # counts one core, and every run would warn of oversubscription
  local_machine_cores(64L, envir)
  cl <- parallelly::makeClusterPSOCK(
    n,
    rscript = file.path(R.home("bin"), "Rscript")
  )
  withr::defer(parallel::stopCluster(cl), envir = envir)
  loader <- workers_load_package
  environment(loader) <- globalenv()
  pids <- unlist(parallel::clusterCall(
    cl, loader, workers_dev_package(),
    normalizePath(testthat::test_path("..", "..")),
    normalizePath(testthat::test_path()), kind
  ))
  old <- future::plan(future::cluster, workers = cl)
  # registered after stopCluster(), so it runs first
  withr::defer(future::plan(old), envir = envir)
  invisible(pids)
}

#' Pretend the machine has `n` cores until `envir` ends
#' @noRd
local_machine_cores <- function(n, envir = parent.frame()) {
  testthat::local_mocked_bindings(
    available_cores = function() as.integer(n),
    .package = "bmmtools", .env = envir
  )
}

#' The grid the worker tests run: three rows, two replications
#' @noRd
workers_grid <- function() {
  data.frame(n_subjects = c(3L, 4L, 3L), n_trials = c(10L, 20L, 15L))
}

#' One recovery_grid() call on workers_grid(), messages dropped
#' @noRd
workers_run <- function(dir, mock, cells = NULL, workers = NULL, seed = 100,
                        ...) {
  suppressMessages(recovery_grid(
    bmm::mixture2p(resp_error = "y"),
    grid = workers_grid(),
    pars = c(kappa = log(8), thetat = stats::qlogis(0.75)),
    dir = dir,
    reps = 2L,
    sds = c(kappa = 0.3, thetat = 0.4),
    seed = seed,
    chains = 2, iter = 400,
    cells = cells,
    workers = workers,
    ...,
    .fitter = mock$fitter
  ))
}

#' Every file of one kind in `dir`, read back, named by file
#' @noRd
workers_files <- function(dir, pattern, drop = character()) {
  files <- sort(list.files(dir, pattern))
  stats::setNames(lapply(file.path(dir, files), function(path) {
    x <- readRDS(path)
    if (is.list(x) && !is.data.frame(x)) x[setdiff(names(x), drop)] else x
  }), files)
}

#' The sidecars without the fit's wall time, which no two runs share
#' @noRd
workers_sidecars <- function(dir) {
  workers_files(dir, "-est\\.rds$", drop = "fit_seconds")
}

#' The fit files of a grid directory
#' @noRd
workers_fits <- function(dir) {
  workers_files(dir, "^cell-[0-9]+-rep-[0-9]+\\.rds$")
}

#' The key files of a grid directory, line by line
#' @noRd
workers_keys <- function(dir) {
  files <- sort(list.files(dir, "^cell-.*\\.key$"))
  stats::setNames(lapply(file.path(dir, files), readLines), files)
}
