# Helpers for the tests of `workers` (recovery_grid(), run_validation()).
#
# A worker of a plan bmmtools starts itself (multisession) loads the
# *installed* bmmtools, not the copy load_all() loaded, and sees none of
# the test helpers. So these tests run on a cluster of workers that each
# load the package under test the way the session did, helpers included,
# and set it as the plan for `workers = "plan"`. A mock's call counter
# lives in the worker that called it: assertions read files and run
# records instead.

# Whether the package under test was loaded by load_all(); pkgload is in
# Suggests, and without it the package under test is the installed one
workers_dev_package <- function() {
  requireNamespace("pkgload", quietly = TRUE) &&
    pkgload::is_dev_package("bmmtools")
}

# Loads the package under test into a worker, helpers included. Sent with
# the global environment, so that a fresh worker loads no namespace to read
# it. On an installed build a mock finds a helper in the worker only on its
# search path; a cluster future clears the global environment before a task.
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

# A cluster of `n` workers that load the package under test as this session
# did, with `RNGkind(kind)`, as the plan until `envir` ends; the worker pids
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

# Pretends the machine has `n` cores until `envir` ends
local_machine_cores <- function(n, envir = parent.frame()) {
  testthat::local_mocked_bindings(
    available_cores = function() as.integer(n),
    .package = "bmmtools", .env = envir
  )
}

# The grid the worker tests run: three rows, two replications
workers_grid <- function() {
  data.frame(n_subjects = c(3L, 4L, 3L), n_trials = c(10L, 20L, 15L))
}

# One recovery_grid() call on workers_grid(), messages dropped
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

# Every file of one kind in `dir`, read back, named by file
workers_files <- function(dir, pattern, drop = character()) {
  files <- sort(list.files(dir, pattern))
  stats::setNames(lapply(file.path(dir, files), function(path) {
    x <- readRDS(path)
    if (is.list(x) && !is.data.frame(x)) x[setdiff(names(x), drop)] else x
  }), files)
}

# The sidecars without the fit's wall time, which no two runs share
workers_sidecars <- function(dir) {
  workers_files(dir, "-est\\.rds$", drop = "fit_seconds")
}

# The fit files of a grid directory
workers_fits <- function(dir) {
  workers_files(dir, "^cell-[0-9]+-rep-[0-9]+\\.rds$")
}

# The key files of a grid directory, line by line
workers_keys <- function(dir) {
  files <- sort(list.files(dir, "^cell-.*\\.key$"))
  stats::setNames(lapply(file.path(dir, files), readLines), files)
}

# The run records of a grid directory, one row per call, read from its files
workers_records <- function(dir) {
  files <- sort(list.files(file.path(dir, "run-info"), full.names = TRUE))
  dplyr::bind_rows(lapply(files, readRDS))
}

# The input hash each stage of a validation directory stored, by stage
stored_stage_hashes <- function(dir, stages) {
  vapply(stages, function(stage) {
    path <- file.path(dir, gsub("_", "-", stage, fixed = TRUE), "status.rds")
    if (!file.exists(path)) {
      return(NA_character_)
    }
    readRDS(path)$input_hash %||% NA_character_
  }, character(1))
}
