# Tests for recovery_grid(workers = ): the cells of one call fitted on
# the workers of a future plan.
#
# The contract: a cell fitted on a worker writes the files, the
# estimates and the keys the same cell writes in a sequential run, under
# any backend and whatever generator kind the worker starts with;
# `workers` enters no key and no stored object but the run record. No
# test starts more than two workers. Assertions read files and run
# records, never a mock's counter, which lives in the worker that called
# it.

# The fitter of rng_mock_fitter(grid_mock_fitter()): one draw from R's
# generator inside every fit, so a cell fitted under another stream or
# another kind gives other estimates
workers_mock <- function() rng_mock_fitter(grid_mock_fitter())

# Expects two grid directories to hold the same cells
expect_same_cells <- function(dir, reference) {
  expect_identical(
    workers_files(dir, "-sim\\.rds$"), workers_files(reference, "-sim\\.rds$")
  )
  expect_identical(workers_sidecars(dir), workers_sidecars(reference))
  expect_identical(workers_fits(dir), workers_fits(reference))
  expect_length(workers_fits(dir), 6L)
}

# identity ---------------------------------------------------------------------

test_that("cells fitted on workers are the cells of a sequential run", {
  skip_if_no_bmm_model("mixture2p")
  local_test_plan(2L)
  sequential <- withr::local_tempdir()
  parallel <- withr::local_tempdir()

  out <- workers_run(sequential, workers_mock())
  par <- workers_run(parallel, workers_mock(), workers = "plan")

  expect_same_cells(parallel, sequential)
  # the fitter's draw reaches the estimates, so the comparison can fail
  expect_gt(length(unique(out$estimate)), 1L)
  collected <- suppressMessages(collect_grid(parallel))
  reference <- suppressMessages(collect_grid(sequential))
  expect_identical(collected$estimate, reference$estimate)
  expect_identical(collected$covered, reference$covered)
  expect_identical(par$estimate, out$estimate)
  expect_true(all(attr(par, "cells")$status == "ok"))
  # the cells table is in cell order, whatever order the workers finished
  expect_identical(
    attr(par, "cells")[c("condition", "replication", "seed", "file")],
    attr(out, "cells")[c("condition", "replication", "seed", "file")] |>
      dplyr::mutate(file = sub(sequential, parallel, file, fixed = TRUE))
  )

  # the keys and the grid record do not depend on `workers`
  expect_identical(workers_keys(parallel), workers_keys(sequential))
  expect_length(workers_keys(parallel), 6L)
  record <- function(dir) {
    x <- readRDS(file.path(dir, "grid.rds"))
    x[setdiff(names(x), "created")]
  }
  expect_identical(record(parallel), record(sequential))
})

test_that("workers that start under another generator kind fit the same", {
  skip_if_no_bmm_model("mixture2p")
  local_test_plan(2L, kind = "L'Ecuyer-CMRG")
  sequential <- withr::local_tempdir()
  parallel <- withr::local_tempdir()
  workers_run(sequential, workers_mock())
  workers_run(parallel, workers_mock(), workers = "plan")
  expect_same_cells(parallel, sequential)
})

test_that("a caller with another generator kind gets its own cells back", {
  skip_if_no_bmm_model("mixture2p")
  local_test_plan(2L)
  withr::local_seed(1, .rng_kind = "L'Ecuyer-CMRG")
  sequential <- withr::local_tempdir()
  parallel <- withr::local_tempdir()
  workers_run(sequential, workers_mock())
  workers_run(parallel, workers_mock(), workers = "plan")
  expect_same_cells(parallel, sequential)
  expect_identical(RNGkind()[[1L]], "L'Ecuyer-CMRG")
})

test_that("fixed subjects and a chosen member are drawn as in sequence", {
  skip_if_no_bmm_model("sdt_yn")
  skip_if(
    is.null(bmm::sdt_yn("y", "s", "n")$alternative_parameters),
    "installed bmm has no alternative parameters"
  )
  local_test_plan(2L)
  run <- function(dir, workers = NULL) {
    suppressMessages(recovery_grid(
      bmm::sdt_yn(response = "hits", stimulus = "stim", n_trials = "n"),
      grid = workers_grid(), reps = 2L,
      pars = c(d = 1, bias = 0.1), sds = c(d = 0.2, bias = 0.2),
      subjects = "fixed", dir = dir, seed = 4, workers = workers,
      .fitter = workers_mock()$fitter
    ))
  }
  sequential <- withr::local_tempdir()
  parallel <- withr::local_tempdir()
  out <- run(sequential)
  par <- run(parallel, workers = "plan")
  expect_same_cells(parallel, sequential)
  expect_setequal(par$term, c("d", "bias"))
  expect_identical(par$estimate, out$estimate)
})

# the run record ---------------------------------------------------------------

test_that("the run record names the backend and its workers", {
  skip_if_no_bmm_model("mixture2p")
  local_test_plan(2L)
  sequential <- withr::local_tempdir()
  parallel <- withr::local_tempdir()

  seq_record <- attr(workers_run(sequential, workers_mock()), "run_info")
  expect_identical(seq_record$backend, "sequential")
  expect_identical(seq_record$workers, 1L)

  one <- attr(
    workers_run(withr::local_tempdir(), workers_mock(), workers = 1),
    "run_info"
  )
  expect_identical(one$backend, "sequential")
  expect_identical(one$workers, 1L)

  record <- attr(
    workers_run(parallel, workers_mock(), workers = "plan"), "run_info"
  )
  expect_identical(nrow(record), 1L)
  expect_identical(record$call, "all")
  expect_identical(record$n_cells, 6L)
  expect_identical(record$n_failed, 0L)
  expect_identical(record$backend, "cluster")
  expect_identical(record$workers, 2L)
  expect_match(record$process_mark, "^BMMTOOLS[0-9]+_[0-9]+$")
  expect_match(seq_record$process_mark, "^BMMTOOLS[0-9]+_[0-9]+$")

  # a rerun with every cell stored starts no worker
  again <- attr(
    workers_run(parallel, workers_mock(), workers = "plan"), "run_info"
  )
  expect_identical(nrow(again), 2L)
  expect_identical(again$n_reused[[2L]], 6L)
  expect_identical(again$workers[[2L]], 0L)
  expect_identical(again$backend[[2L]], "cluster")
})

# slices and the setup call ----------------------------------------------------

test_that("slices with workers write the cells of a sequential run", {
  skip_if_no_bmm_model("mixture2p")
  local_test_plan(2L)
  sequential <- withr::local_tempdir()
  sliced <- withr::local_tempdir()
  workers_run(sequential, workers_mock())
  workers_run(sliced, workers_mock(), cells = integer(0))
  slices <- grid_tasks(workers_grid(), 2L, 2L)
  for (k in 2:1) {
    withr::with_seed(1000 + k, workers_run(
      sliced, workers_mock(),
      cells = slices[[k]], workers = "plan"
    ))
  }
  expect_same_cells(sliced, sequential)
})

test_that("the setup call takes `workers` and starts none", {
  skip_if_no_bmm_model("mixture2p")
  skip_if_not_installed("future")
  plain <- withr::local_tempdir()
  given <- withr::local_tempdir()
  mock <- grid_mock_fitter()
  workers_run(plain, grid_mock_fitter(), cells = integer(0))
  out <- workers_run(given, mock, cells = integer(0), workers = 2)
  expect_s3_class(out, "tbl_df")
  # the preflight, in this process, and no cell
  expect_identical(mock$calls$n, 1L)
  expect_identical(
    workers_files(given, "-sim\\.rds$"), workers_files(plain, "-sim\\.rds$")
  )
  expect_length(list.files(given, "-est\\.rds$"), 0L)
  record <- workers_records(given)
  expect_identical(record$call, "setup")
  expect_identical(record$workers, 0L)
})

# refusals ---------------------------------------------------------------------

test_that("a `workers` that is no count and not \"plan\" is refused", {
  skip_if_no_bmm_model("mixture2p")
  for (bad in list(0, -1, 1.5, "x", NA, c(2, 3), Inf, 1e10)) {
    dir <- file.path(withr::local_tempdir(), "grid")
    expect_error(
      workers_run(dir, grid_mock_fitter(), workers = bad),
      "must be `NULL`, a whole number from 1 to",
      fixed = TRUE,
      info = format(bad)
    )
    expect_false(dir.exists(dir))
  }
})

test_that("`workers` needs a single number as `seed`", {
  skip_if_no_bmm_model("mixture2p")
  for (seed in list(NULL, NA, c(1, 2), "1")) {
    dir <- file.path(withr::local_tempdir(), "grid")
    expect_error(
      workers_run(dir, grid_mock_fitter(), workers = 2, seed = seed),
      "`workers` needs a single number as `seed`",
      fixed = TRUE
    )
    expect_false(dir.exists(dir))
  }
  # one worker is this process, and needs no seed
  dir <- withr::local_tempdir()
  out <- workers_run(dir, grid_mock_fitter(), workers = 1, seed = NULL)
  expect_true(all(attr(out, "cells")$status == "ok"))
})

test_that("a grid of components refuses `workers`", {
  skip_if_no_bmm_model("mixture2p")
  dir <- file.path(withr::local_tempdir(), "grid")
  components <- list(recovery_component(
    bmm::mixture2p(resp_error = "y"), c(kappa = 2, thetat = 0),
    n_trials = 2, name = "a"
  ))
  expect_error(
    suppressMessages(recovery_grid(
      components,
      grid = data.frame(n_subjects = 3L, n_trials_a = 10L),
      dir = dir, seed = 1, workers = 2
    )),
    "`workers` is not supported for a grid of components.",
    fixed = TRUE
  )
  expect_false(dir.exists(dir))
})

test_that("every cell is fitted once, by one task", {
  skip_if_no_bmm_model("mixture2p")
  local_test_plan(2L)
  dir <- withr::local_tempdir()
  # the hook every fit calls, here only to log the cell's seed to a file of
  # its own; the preflight passes no seed
  log <- withr::local_tempdir()
  fail_on <- function(n, data, dots) {
    if (!is.null(dots$seed)) {
      writeLines(
        as.character(dots$seed),
        tempfile(paste0(Sys.getpid(), "-"), tmpdir = log)
      )
    }
    FALSE
  }
  environment(fail_on) <- rlang::env(baseenv(), log = log)
  out <- workers_run(
    dir, rng_mock_fitter(grid_mock_fitter(fail_on = fail_on)),
    workers = "plan"
  )
  fitted <- as.numeric(unlist(
    lapply(list.files(log, full.names = TRUE), readLines)
  ))
  expect_length(fitted, 6L)
  expect_setequal(fitted, attr(out, "cells")$seed)
})

# failures ---------------------------------------------------------------------

test_that("a cell that fails on a worker fails alone, and a rerun fits it", {
  skip_if_no_bmm_model("mixture2p")
  local_test_plan(2L)
  dir <- withr::local_tempdir()
  # cell 3 is row 3, replication 1; the preflight passes no seed
  fail_on <- function(n, data, dots) identical(dots$seed, bad)
  environment(fail_on) <- rlang::env(baseenv(), bad = cell_seed(100, 3L, 1L))
  failing <- rng_mock_fitter(grid_mock_fitter(fail_on = fail_on))

  expect_warning(
    out <- workers_run(dir, failing, workers = "plan"),
    "row-3 rep 1"
  )
  cells <- attr(out, "cells")
  expect_identical(cells$status, c("ok", "ok", "error", "ok", "ok", "ok"))
  expect_identical(attr(out, "run_info")$n_failed, 1L)
  expect_false(file.exists(file.path(dir, "cell-3-rep-1-est.rds")))

  again <- workers_run(dir, workers_mock(), workers = "plan")
  expect_true(all(attr(again, "cells")$status == "ok"))
  record <- attr(again, "run_info")
  expect_identical(record$n_reused[[2L]], 5L)
  expect_identical(record$n_failed[[2L]], 0L)
})

test_that("a worker on another bmmtools refuses its cells", {
  skip_if_no_bmm_model("mixture2p")
  local_test_plan(2L)
  real <- package_version_string
  local_mocked_bindings(package_version_string = function(pkg) {
    if (identical(pkg, "bmmtools")) "0.0.1" else real(pkg)
  })
  dir <- withr::local_tempdir()
  warnings <- character()
  expect_error(
    withCallingHandlers(
      workers_run(dir, workers_mock(), workers = "plan"),
      warning = function(w) {
        warnings <<- c(warnings, conditionMessage(w))
        invokeRestart("muffleWarning")
      }
    ),
    "No cell produced a fit"
  )
  # every cell failed, and the first message names both versions
  expect_length(warnings, 1L)
  expect_match(warnings, "6 cells failed to fit", fixed = TRUE)
  expect_match(warnings, "A worker runs bmmtools", fixed = TRUE)
  expect_match(warnings, "this session runs 0.0.1", fixed = TRUE)
  expect_identical(workers_records(dir)$n_failed, 6L)
  expect_length(list.files(dir, "-est\\.rds$"), 0L)
  expect_length(workers_fits(dir), 0L)
})

# the session's options --------------------------------------------------------

test_that("a backend set in the session only keys and fits the cells", {
  skip_if_no_bmm_model("mixture2p")
  local_test_plan(2L)
  # a backend no worker resolves on its own, set where no worker sees it
  withr::local_options(brms.backend = "session_backend")
  # every fit writes its own file: appends from two processes interleave
  seen <- withr::local_tempdir()
  inner <- workers_mock()
  fitter <- function(formula, data, model, prior = NULL, ...) {
    writeLines(
      getOption("brms.backend", "none"),
      tempfile(paste0(Sys.getpid(), "-"), tmpdir = seen)
    )
    inner$fitter(formula, data, model, prior, ...)
  }
  environment(fitter) <- rlang::env(baseenv(), seen = seen, inner = inner)
  sequential <- withr::local_tempdir()
  parallel <- withr::local_tempdir()
  workers_run(sequential, workers_mock())
  out <- workers_run(parallel, list(fitter = fitter), workers = "plan")
  expect_true(all(attr(out, "cells")$status == "ok"))
  backends <- unlist(lapply(list.files(seen, full.names = TRUE), readLines))
  expect_identical(unique(backends), "session_backend")
  expect_identical(workers_keys(parallel), workers_keys(sequential))
  # resumed without workers, every cell is read
  again <- attr(workers_run(parallel, workers_mock()), "run_info")
  expect_identical(again$n_reused[[2L]], 6L)
})

test_that("a worker that keys a cell otherwise than the session refuses it", {
  skip_if_no_bmm_model("mixture2p")
  local_test_plan(2L)
  # a toolchain only this session reports, as a worker on another CmdStan
  real <- backend_version_string
  local_mocked_bindings(backend_version_string = function(backend) {
    paste(real(backend), "patched")
  })
  dir <- withr::local_tempdir()
  warnings <- character()
  expect_error(
    withCallingHandlers(
      workers_run(dir, workers_mock(), workers = "plan"),
      warning = function(w) {
        warnings <<- c(warnings, conditionMessage(w))
        invokeRestart("muffleWarning")
      }
    ),
    "No cell produced a fit"
  )
  expect_length(warnings, 1L)
  expect_match(warnings, "6 cells failed to fit", fixed = TRUE)
  expect_match(
    warnings, "differs from the session's in toolchain (toolchain is",
    fixed = TRUE
  )
  expect_match(warnings, "patched in the session", fixed = TRUE)
  expect_length(list.files(dir, "-est\\.rds$"), 0L)
  expect_length(workers_fits(dir), 0L)
})

# the caller's plan and random stream ------------------------------------------

test_that("cells stored from other values stop on workers, or are redone", {
  skip_if_no_bmm_model("mixture2p")
  local_test_plan(2L)
  run <- function(dir, kappa, ...) {
    suppressMessages(recovery_grid(
      bmm::mixture2p(resp_error = "y"),
      grid = workers_grid(),
      pars = c(kappa = log(kappa), thetat = stats::qlogis(0.75)),
      dir = dir, reps = 2L, sds = c(kappa = 0.3, thetat = 0.4),
      seed = 100, chains = 2, iter = 400, ...,
      .fitter = workers_mock()$fitter
    ))
  }
  reference <- withr::local_tempdir()
  parallel <- withr::local_tempdir()
  run(reference, kappa = 5)
  run(parallel, kappa = 8)

  expect_error(
    run(parallel, kappa = 5, workers = "plan"),
    class = "bmmtools_stale_cells"
  )
  out <- run(parallel, kappa = 5, workers = "plan", refit = "on_change")

  expect_same_cells(parallel, reference)
  truth <- out$true_value[out$level == "population" & out$term == "kappa"]
  expect_equal(unique(truth), 5)
  # all six cells went to the workers: none of the first run's was read
  expect_identical(utils::tail(workers_records(parallel)$workers, 1L), 2L)
})

test_that("the caller's plan is back after workers, and after an error", {
  skip_if_no_bmm_model("mixture2p")
  skip_on_cran()
  skip_if_not_installed("future")
  withr::local_options(parallelly.maxWorkers.localhost = c(2, 2))
  local_machine_cores(64L)
  old <- future::plan(future::sequential)
  withr::defer(future::plan(old))
  before <- future::plan()

  # on load_all() the workers run the installed bmmtools, so the cells
  # may be refused; the plan is restored either way
  try(
    suppressWarnings(workers_run(
      withr::local_tempdir(), grid_mock_fitter(),
      workers = 2
    )),
    silent = TRUE
  )
  expect_identical(future::plan(), before)

  local_mocked_bindings(open_run_record = function(...) stop("record failed"))
  expect_error(
    workers_run(withr::local_tempdir(), grid_mock_fitter(), workers = 2),
    "record failed"
  )
  expect_identical(future::plan(), before)
})

test_that("a run with workers draws nothing from the caller's stream", {
  skip_if_no_bmm_model("mixture2p")
  local_test_plan(2L)
  withr::local_seed(42)
  before <- .Random.seed
  workers_run(withr::local_tempdir(), workers_mock(),
    workers = "plan",
    preflight = FALSE
  )
  expect_identical(.Random.seed, before)
  workers_run(withr::local_tempdir(), workers_mock(), preflight = FALSE)
  expect_identical(.Random.seed, before)

  # a plan that evaluates in this session
  old <- future::plan(future::sequential)
  withr::defer(future::plan(old))
  workers_run(withr::local_tempdir(), workers_mock(),
    workers = "plan",
    preflight = FALSE
  )
  expect_identical(.Random.seed, before)
})

test_that("a task that creates the worker's stream leaves none behind", {
  skip_if_no_bmm_model("mixture2p")
  cl <- local_test_plan(2L)
  # rstan creates `.Random.seed` when it loads, which a task does when it
  # keys a cell before any seed applies; on the workers this toolchain
  # lookup draws on every call, and so creates the stream where none was.
  # A cluster worker starts each task without a stream and has none after
  # it whatever the task did, so the trace is future's warning.
  patch <- function() {
    real <- get("backend_version_string", envir = asNamespace("bmmtools"))
    drawing <- function(backend) {
      stats::runif(1L)
      real(backend)
    }
    utils::assignInNamespace("backend_version_string", drawing, "bmmtools")
    NULL
  }
  environment(patch) <- globalenv()
  parallel::clusterCall(cl, patch)
  sequential <- withr::local_tempdir()
  parallel <- withr::local_tempdir()
  workers_run(sequential, workers_mock())

  # future warns of a task that changed the stream, as "UNRELIABLE VALUE"
  expect_no_warning(workers_run(parallel, workers_mock(), workers = "plan"))
  expect_same_cells(parallel, sequential)
})

# oversubscription -------------------------------------------------------------

test_that("more cores asked for than the machine has is a warning", {
  skip_if_no_bmm_model("mixture2p")
  local_test_plan(2L)
  local_machine_cores(4L)
  dir <- withr::local_tempdir()
  # two chains (chains = 2 in every run here) on two cores, two threads each
  w <- expect_warning(
    workers_run(dir, workers_mock(), workers = "plan", cores = 2, threads = 2),
    class = "bmmtools_warning_oversubscribed"
  )
  expect_match(
    conditionMessage(w),
    "2 workers \u00d7 4 cores per cell is 8 cores; this machine has 4.",
    fixed = TRUE
  )
  expect_match(conditionMessage(w), "Lower `workers` or `cores`.", fixed = TRUE)
  expect_no_match(conditionMessage(w), "\\", fixed = TRUE)
  # the run went on
  expect_length(workers_fits(dir), 6L)

  # without threads the same run fits: 2 workers x 2 cores
  expect_no_warning(
    workers_run(withr::local_tempdir(), workers_mock(),
      workers = "plan", cores = 2
    ),
    class = "bmmtools_warning_oversubscribed"
  )
  # cores beyond the chains are not used
  expect_no_warning(
    workers_run(withr::local_tempdir(), workers_mock(),
      workers = "plan", cores = 8
    ),
    class = "bmmtools_warning_oversubscribed"
  )
  # a rerun that fits nothing starts no worker and does not warn
  expect_no_warning(
    workers_run(dir, workers_mock(), workers = "plan", cores = 2, threads = 2),
    class = "bmmtools_warning_oversubscribed"
  )
  # nor does a sequential run
  expect_no_warning(
    workers_run(withr::local_tempdir(), workers_mock(),
      cores = 2, threads = 4
    ),
    class = "bmmtools_warning_oversubscribed"
  )
})

# the count path: workers bmmtools starts --------------------------------------

test_that("workers started by bmmtools fit the cells of a sequential run", {
  # a multisession worker loads the installed bmmtools; under load_all()
  # that is not the code under test, so this runs on an installed build
  skip_if(workers_dev_package(), "the workers would run the installed build")
  skip_if_no_bmm_model("mixture2p")
  skip_on_cran()
  skip_if_not_installed("future")
  withr::local_options(parallelly.maxWorkers.localhost = c(2, 2))
  local_machine_cores(64L)
  # a worker bmmtools starts has never seen the test helpers: the first
  # fit in a worker sources them (and so registers the mock's methods)
  loader <- workers_load_package
  environment(loader) <- globalenv()
  fitter <- function(formula, data, model, prior = NULL, ...) {
    if (Sys.getpid() != parent &&
          !"bmmtools:test-helpers" %in% search()) {
      loader(FALSE, NULL, tests, NULL)
    }
    inner$fitter(formula, data, model, prior, ...)
  }
  environment(fitter) <- rlang::env(
    baseenv(),
    parent = Sys.getpid(), loader = loader, inner = workers_mock(),
    tests = normalizePath(testthat::test_path())
  )
  mock <- list(fitter = fitter)
  sequential <- withr::local_tempdir()
  parallel <- withr::local_tempdir()
  workers_run(sequential, workers_mock())
  out <- workers_run(parallel, mock, workers = 2)
  expect_true(all(attr(out, "cells")$status == "ok"))
  expect_same_cells(parallel, sequential)
  record <- attr(out, "run_info")
  expect_identical(record$backend, "multisession")
  expect_identical(record$workers, 2L)
})
