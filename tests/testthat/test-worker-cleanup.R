# Tests for the process mark: every fitting call of recovery_grid()
# marks the processes it starts, stops them when it ends with an error or
# an interrupt, and records the mark so that grid_processes() finds what
# a killed run left behind.
#
# The interrupt tests run a grid in a separate R process whose one cell
# starts two stand-in "chains" (processx processes that outlive the R
# process that started them), on a cluster worker of a plan the child set
# itself (`workers = "plan"`), and then signal that R process.
# Every process they start is stopped when the test ends.

# the mark ---------------------------------------------------------------------

test_that("a fit sees the mark, the record keeps it, and it is gone after", {
  skip_if_not_installed("bmm")
  seen <- new.env(parent = emptyenv())
  inner <- grid_mock_fitter()
  fitter <- function(formula, data, model, prior = NULL, ...) {
    env <- names(Sys.getenv())
    seen$marks <- c(seen$marks, grep("^BMMTOOLS[0-9]+_[0-9]+$", env,
      value = TRUE
    ))
    inner$fitter(formula, data, model, prior, ...)
  }
  dir <- withr::local_tempdir()
  out <- workers_run(dir, list(fitter = fitter))
  record <- attr(out, "run_info")
  expect_match(record$process_mark, "^BMMTOOLS[0-9]+_[0-9]+$")
  expect_match(record$process_mark, paste0("^BMMTOOLS", Sys.getpid(), "_"))
  # the preflight and every cell, all under the one mark
  expect_length(seen$marks, 7L)
  expect_identical(unique(seen$marks), record$process_mark)
  expect_false(nzchar(Sys.getenv(record$process_mark)))
  expect_false(any(grepl("^BMMTOOLS", names(Sys.getenv()))))
})

test_that("the mark is set and removed again after an error", {
  skip_if_not_installed("bmm")
  dir <- withr::local_tempdir()
  local_mocked_bindings(open_run_record = function(...) stop("record failed"))
  local_mocked_bindings(stop_marked_processes = function(mark) {
    invisible(integer())
  })
  expect_error(workers_run(dir, grid_mock_fitter()), "record failed")
  expect_false(any(grepl("^BMMTOOLS", names(Sys.getenv()))))
})

test_that("the cleanup runs on an error before the cells are done only", {
  skip_if_not_installed("bmm")
  stopped <- character()
  local_mocked_bindings(stop_marked_processes = function(mark) {
    stopped <<- c(stopped, mark)
    invisible(integer())
  })
  workers_run(withr::local_tempdir(), grid_mock_fitter())
  expect_length(stopped, 0L)

  local_mocked_bindings(close_run_record = function(...) stop("close failed"))
  expect_error(
    workers_run(withr::local_tempdir(), grid_mock_fitter()),
    "close failed"
  )
  expect_length(stopped, 1L)
  expect_match(stopped, "^BMMTOOLS[0-9]+_[0-9]+$")
})

test_that("without ps the cleanup says it was skipped and why", {
  local_mocked_bindings(ps_available = function() FALSE)
  expect_message(
    stop_marked_processes("BMMTOOLS1_1"),
    "not stopped: the ps package is not installed"
  )
  dir <- withr::local_tempdir()
  expect_error(grid_processes(dir), "ps")
})

test_that("a call inside another call reuses its mark", {
  outer <- local_process_mark()
  expect_true(outer$owner)
  inner <- local({
    m <- local_process_mark()
    expect_false(m$owner)
    m
  })
  expect_identical(inner$mark, outer$mark)
  # the inner call ended and left the outer mark set
  expect_true(nzchar(Sys.getenv(outer$mark)))
})

# grid_processes() -------------------------------------------------------------

test_that("grid_processes() checks its arguments and lists nothing for none", {
  skip_if_not_installed("ps")
  expect_error(grid_processes(file.path(tempdir(), "none")), "existing")
  expect_error(grid_processes(withr::local_tempdir(), kill = NA), "kill")
  out <- grid_processes(withr::local_tempdir())
  expect_s3_class(out, "tbl_df")
  expect_identical(nrow(out), 0L)
  expect_named(out, c("pid", "ppid", "name", "process_mark", "record"))
})

test_that("grid_processes() finds a marked process and stops it", {
  skip_on_cran()
  skip_if_not_installed("ps")
  skip_if_not_installed("processx")
  dir <- withr::local_tempdir()
  # a mark from a few seconds ago, as a run that was killed leaves it
  mark <- sprintf(
    "BMMTOOLS%d_%d", Sys.getpid(), as.integer(as.numeric(Sys.time())) - 5L
  )
  dir.create(file.path(dir, "run-info"))
  saveRDS(
    tibble::tibble(call = "all", process_mark = mark),
    file.path(dir, "run-info", "record.rds")
  )
  # a validation's record, with a mark whose processes are gone
  saveRDS(
    tibble::tibble(when = "start", process_mark = "BMMTOOLS1_1"),
    file.path(dir, "run-info.rds")
  )
  env <- c("current", stats::setNames("YES", mark))
  child <- processx::process$new(
    file.path(R.home("bin"), "Rscript"), c("-e", "Sys.sleep(60)"),
    env = env
  )
  withr::defer(child$kill())

  found <- NULL
  for (i in 1:50) {
    found <- grid_processes(dir)
    if (child$get_pid() %in% found$pid) break
    Sys.sleep(0.2)
  }
  expect_true(child$get_pid() %in% found$pid)
  row <- found[found$pid == child$get_pid(), ]
  expect_identical(row$process_mark, mark)
  expect_identical(row$record, file.path("run-info", "record.rds"))
  expect_identical(row$ppid, Sys.getpid())

  expect_invisible(grid_processes(dir, kill = TRUE))
  for (i in 1:50) {
    if (!child$is_alive()) break
    Sys.sleep(0.2)
  }
  expect_false(child$is_alive())
  expect_identical(nrow(grid_processes(dir)), 0L)
})

# a signalled run --------------------------------------------------------------

#' The R script of a grid whose one cell starts two sleeping "chains"
#'
#' It loads the package under test as this session did, sets a cluster of
#' one worker as the plan, and runs `recovery_grid(workers = "plan")`.
#' The cell's fit writes the worker's pid and the chains' pids to
#' `pidfile`, then sleeps.
#' @noRd
cleanup_script <- function() {
  '
  args <- commandArgs(TRUE)
  dev <- args[[1]] == "TRUE"; pkg <- args[[2]]; dir <- args[[3]]
  pidfile <- args[[4]]
  load_pkg <- function(dev, pkg) {
    if (dev) {
      suppressMessages(pkgload::load_all(pkg, helpers = FALSE, quiet = TRUE))
    } else {
      suppressMessages(library(bmmtools))
    }
    Sys.getpid()
  }
  load_pkg(dev, pkg)
  options(parallelly.maxWorkers.localhost = c(2, 2))
  cl <- parallelly::makeClusterPSOCK(
    1, rscript = file.path(R.home("bin"), "Rscript")
  )
  parallel::clusterCall(cl, load_pkg, dev, pkg)
  future::plan(future::cluster, workers = cl)
  fitter <- function(formula, data, model, prior = NULL, ...) {
    rscript <- file.path(R.home("bin"), "Rscript")
    # without processx cleanup, so that nothing but the mark stops them
    # when their R process ends
    chains <- lapply(1:2, function(i) {
      processx::process$new(rscript, c("-e", "Sys.sleep(60)"), cleanup = FALSE)
    })
    pids <- c(Sys.getpid(), vapply(chains, function(p) p$get_pid(), 1))
    writeLines(as.character(pids), paste0(pidfile, ".tmp"))
    file.rename(paste0(pidfile, ".tmp"), pidfile)
    Sys.sleep(60)
    stop("not reached")
  }
  environment(fitter) <- list2env(list(pidfile = pidfile), parent = baseenv())
  bmmtools::recovery_grid(
    bmm::mixture2p(resp_error = "y"),
    grid = data.frame(n_subjects = 3L, n_trials = 10L),
    pars = c(kappa = log(8), thetat = 0), sds = c(kappa = 0.3, thetat = 0.4),
    dir = dir, seed = 1, preflight = FALSE, workers = "plan",
    .fitter = fitter
  )
  '
}

#' Start the script, wait until the cell's chains run, and return them
#'
#' Every process it starts is stopped when `envir` ends.
#' @return A list with the R process `parent`, the cluster `worker`'s pid,
#'   the `chains`' pids, and the grid `dir`.
#' @noRd
start_signalled_grid <- function(envir = parent.frame()) {
  skip_on_cran()
  skip_if_not_installed("bmm")
  skip_if_not_installed("future")
  skip_if_not_installed("parallelly")
  skip_if_not_installed("processx")
  skip_if_not_installed("ps")
  scratch <- withr::local_tempdir(.local_envir = envir)
  script <- file.path(scratch, "grid.R")
  writeLines(cleanup_script(), script)
  dir <- file.path(scratch, "grid")
  pidfile <- file.path(scratch, "pids")
  parent <- processx::process$new(
    file.path(R.home("bin"), "Rscript"),
    c(
      script, as.character(workers_dev_package()),
      normalizePath(testthat::test_path("..", "..")), dir, pidfile
    ),
    stdout = file.path(scratch, "out.log"), stderr = "2>&1",
    env = c(
      "current",
      R_LIBS = paste(.libPaths(), collapse = .Platform$path.sep)
    )
  )
  withr::defer(
    {
      parent$kill_tree()
      if (file.exists(pidfile)) {
        for (pid in as.integer(readLines(pidfile))) {
          tryCatch(ps::ps_kill(ps::ps_handle(pid)), error = function(e) NULL)
        }
      }
    },
    envir = envir
  )
  for (i in 1:300) {
    if (file.exists(pidfile) || !parent$is_alive()) break
    Sys.sleep(0.2)
  }
  if (!file.exists(pidfile)) {
    fail(paste(
      "The grid never started its chains:",
      paste(readLines(file.path(scratch, "out.log")), collapse = "\n")
    ))
  }
  pids <- as.integer(readLines(pidfile))
  list(parent = parent, worker = pids[[1L]], chains = pids[-1L], dir = dir)
}

#' Whether a process is running
#' @noRd
pid_running <- function(pid) {
  tryCatch(ps::ps_is_running(ps::ps_handle(pid)), error = function(e) FALSE)
}

#' Wait up to `seconds` until none of `pids` runs; whether none does
#' @noRd
wait_gone <- function(pids, seconds = 10) {
  for (i in seq_len(seconds * 5)) {
    if (!any(vapply(pids, pid_running, logical(1)))) {
      return(TRUE)
    }
    Sys.sleep(0.2)
  }
  !any(vapply(pids, pid_running, logical(1)))
}

test_that("an interrupt stops the chains a cell on a worker started", {
  run <- start_signalled_grid()
  expect_true(all(vapply(run$chains, pid_running, logical(1))))
  run$parent$signal(ps::signals()$SIGINT)
  expect_true(wait_gone(run$chains, 10))
})

test_that("after SIGTERM, grid_processes() finds the chains and stops them", {
  run <- start_signalled_grid()
  run$parent$signal(ps::signals()$SIGTERM)
  for (i in 1:50) {
    if (!run$parent$is_alive()) break
    Sys.sleep(0.2)
  }
  expect_false(run$parent$is_alive())
  # nothing ran on the way out: the chains are still there
  expect_true(all(vapply(run$chains, pid_running, logical(1))))

  found <- grid_processes(run$dir)
  expect_setequal(found$pid, run$chains)
  record <- read_run_records(run$dir)
  expect_identical(unique(found$process_mark), record$process_mark)
  expect_true(is.na(record$ended))

  grid_processes(run$dir, kill = TRUE)
  expect_true(wait_gone(run$chains, 10))
  expect_identical(nrow(grid_processes(run$dir)), 0L)
})
