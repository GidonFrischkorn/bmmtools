# A stored cell simulation is read only when it is the one the call would
# simulate. A second call in the same `dir` with other true values or
# another design stops by default, before anything in `dir` is written, and
# with `refit = "on_change"` simulates and fits the cells that differ again.
# run_validation() passes its own `refit` on to its recovery stage.

stale_model <- function() bmm::mixture2p(resp_error = "y")

stale_pars <- function(kappa = 8) {
  c(kappa = log(kappa), thetat = stats::qlogis(0.75))
}

stale_run <- function(dir, mock, kappa = 8, n_subjects = 5L, reps = 2L,
                      grid = NULL, ...) {
  grid <- grid %||% data.frame(n_subjects = n_subjects, n_trials = 10L)
  recovery_grid(
    stale_model(),
    grid = grid, pars = stale_pars(kappa),
    sds = c(kappa = 0.3, thetat = 0.5),
    dir = dir, reps = reps, seed = 3, preflight = FALSE,
    ..., .fitter = mock$fitter
  )
}

#' Every file in `dir` with its bytes, to show that nothing was written
#' @noRd
dir_snapshot <- function(dir) {
  files <- sort(list.files(dir, recursive = TRUE, all.files = TRUE))
  stats::setNames(lapply(file.path(dir, files), function(f) {
    readBin(f, "raw", file.size(f))
  }), files)
}

#' The rows of a recovery result without the attributes that record how
#' the call ran (timings, run records)
#' @noRd
result_rows <- function(x) {
  attrs <- attributes(x)
  attributes(x) <- attrs[c("names", "row.names", "class")]
  x
}

population_truth <- function(out, term = "kappa") {
  unique(out$true_value[out$level == "population" & out$term == term])
}

# the three measured cases ---------------------------------------------------

test_that("other true values in the same dir stop before anything is written", {
  skip_if_not_installed("bmm")
  dir <- withr::local_tempdir()
  mock <- grid_mock_fitter()
  suppressMessages(stale_run(dir, mock, kappa = 8))
  fits <- mock$calls$n
  before <- dir_snapshot(dir)

  err <- expect_error(
    suppressMessages(stale_run(dir, mock, kappa = 5)),
    class = "bmmtools_stale_cells"
  )
  expect_identical(mock$calls$n, fits)
  expect_identical(dir_snapshot(dir), before)
  # the cells and the field that differs are named
  expect_match(
    conditionMessage(err), "2 stored cells were simulated from other values",
    fixed = TRUE
  )
  expect_match(conditionMessage(err), "row-1 rep 1", fixed = TRUE)
  expect_match(conditionMessage(err), "row-1 rep 2", fixed = TRUE)
  expect_match(conditionMessage(err), "pars", fixed = TRUE)
  expect_identical(err$stale$condition, c("row-1", "row-1"))
  expect_identical(err$stale$replication, 1:2)
  expect_identical(err$stale$fields, list("pars", "pars"))
})

test_that("another n_subjects in the same dir stops and keeps the record", {
  skip_if_not_installed("bmm")
  dir <- withr::local_tempdir()
  mock <- grid_mock_fitter()
  suppressMessages(stale_run(dir, mock, n_subjects = 5L))
  fits <- mock$calls$n
  before <- dir_snapshot(dir)

  messages <- character()
  err <- expect_error(
    withCallingHandlers(
      stale_run(dir, mock, n_subjects = 7L),
      message = function(m) {
        messages <<- c(messages, conditionMessage(m))
        invokeRestart("muffleMessage")
      }
    ),
    class = "bmmtools_stale_cells"
  )
  expect_identical(mock$calls$n, fits)
  # grid.rds is not rewritten: the check comes before the record
  expect_identical(dir_snapshot(dir), before)
  expect_false(any(grepl("Rewriting", messages)))
  expect_identical(err$stale$fields, list("n_subjects", "n_subjects"))
})

test_that("run_validation() reruns the recovery cells of a changed plan", {
  skip_validation_run()
  for (refit in c("on_change", "always")) {
    dir <- withr::local_tempdir()
    mock_validation(
      small_validation_plan(pars = stale_pars(8)), dir,
      validation_mock_fitter()
    )
    mock <- validation_mock_fitter()
    second <- mock_validation(
      small_validation_plan(pars = stale_pars(5)), dir, mock,
      refit = refit
    )
    status <- stats::setNames(second$stages$status, second$stages$stage)
    expect_identical(status[["recovery"]], "ok")
    # every recovery cell of the plan (2 designs x 2 replications) is
    # fitted; the first cell's fit is new, so the preflight runs as well
    cells <- attr(second$recovery, "cells")
    expect_identical(nrow(cells), 4L)
    grid_fits <- Filter(function(entry) {
      !identical(entry$sample_prior, "only") && length(entry$ids) %in% 5:6
    }, mock$calls$log)
    preflight <- vapply(grid_fits, function(entry) {
      identical(entry$chains, 1) && identical(entry$iter, 200)
    }, logical(1))
    expect_identical(sum(preflight), 1L, info = refit)
    fitted <- sum(!preflight)
    expect_identical(fitted, 4L, info = refit)
    expect_equal(population_truth(second$recovery), 5, info = refit)
  }
})

test_that("run_validation(refit = 'never') reads the stage, marked stale", {
  skip_validation_run()
  dir <- withr::local_tempdir()
  mock_validation(
    small_validation_plan(pars = stale_pars(8)), dir, validation_mock_fitter()
  )
  mock <- validation_mock_fitter()
  read <- mock_validation(
    small_validation_plan(pars = stale_pars(5)), dir, mock,
    refit = "never"
  )
  expect_identical(mock$calls$n, 0L)
  status <- stats::setNames(read$stages$status, read$stages$stage)
  expect_identical(status[["recovery"]], "stale")
  expect_equal(population_truth(read$recovery), 8)
})

# the refit request -------------------------------------------------------

test_that("refit = 'on_change' simulates and fits the stale cells again", {
  skip_if_not_installed("bmm")
  # a fitter whose subject estimates follow the data's truth, so that an
  # old fit read back would show in the estimates
  generator <- truth_generator
  environment(generator) <- asNamespace("bmmtools")
  run <- function(dir, mock, kappa, ...) {
    stale_run(dir, mock,
      kappa = kappa, grid = data.frame(
        n_subjects = c(5L, 6L), n_trials = c(10L, 20L)
      ),
      generator = generator, levels = c("population", "subject"), ...
    )
  }
  dir <- withr::local_tempdir()
  suppressMessages(run(dir, validation_mock_fitter(), kappa = 8))

  mock <- validation_mock_fitter()
  messages <- character()
  out <- withCallingHandlers(
    run(dir, mock, kappa = 5, refit = "on_change"),
    message = function(m) {
      messages <<- c(messages, conditionMessage(m))
      invokeRestart("muffleMessage")
    }
  )
  # one message per stale cell, naming the field
  stale <- grep("stored simulation", messages, value = TRUE)
  expect_length(stale, 4L)
  expect_true(all(grepl("pars", stale, fixed = TRUE)))
  expect_identical(mock$calls$n, 4L)
  expect_equal(population_truth(out), 5)

  # the result is the one a fresh directory gives: new truth, new estimates
  fresh <- suppressMessages(
    run(withr::local_tempdir(), validation_mock_fitter(), kappa = 5)
  )
  expect_identical(result_rows(out), result_rows(fresh))
  subject <- out$level == "subject"
  expect_gt(length(unique(out$estimate[subject])), 1L)

  # and the stored files are the new cell's: a third call fits nothing
  again <- validation_mock_fitter()
  third <- suppressMessages(run(dir, again, kappa = 5))
  expect_identical(again$calls$n, 0L)
  expect_identical(result_rows(third), result_rows(fresh))
})

test_that("refit = 'on_change' replaces the old fit even when the data match", {
  skip_if_not_installed("bmm")
  # the built-in generator, once by the adapter and once given as the
  # user's: the label the simulation records differs, the data do not
  dir <- withr::local_tempdir()
  suppressMessages(stale_run(dir, grid_mock_fitter()))
  old <- readRDS(file.path(dir, "cell-1-rep-1-sim.rds"))
  mock <- grid_mock_fitter()
  out <- suppressMessages(stale_run(dir, mock,
    generator = generator_for(stale_model()), refit = "on_change"
  ))
  new <- readRDS(file.path(dir, "cell-1-rep-1-sim.rds"))
  expect_identical(new$generator, "user")
  expect_identical(new$data, old$data)
  # nothing of the old cell survives: both cells are fitted again
  expect_identical(mock$calls$n, 2L)
  expect_identical(attr(out, "run_info")$n_reused[[2L]], 0L)
})

test_that("only the stale cells are redone, the matching ones are read", {
  skip_if_not_installed("bmm")
  dir <- withr::local_tempdir()
  grid <- data.frame(n_subjects = c(5L, 6L), n_trials = 10L)
  suppressMessages(stale_run(dir, grid_mock_fitter(), grid = grid))
  # row 2 changes its kappa through a grid column; row 1 does not
  grid$kappa <- c(log(8), log(5))
  mock <- grid_mock_fitter()
  messages <- character()
  out <- withCallingHandlers(
    stale_run(dir, mock, grid = grid, refit = "on_change"),
    message = function(m) {
      messages <<- c(messages, conditionMessage(m))
      invokeRestart("muffleMessage")
    }
  )
  stale <- grep("stored simulation", messages, value = TRUE)
  expect_length(stale, 2L)
  expect_true(all(grepl("row-2", stale, fixed = TRUE)))
  expect_identical(mock$calls$n, 2L)
  kappa <- out[out$level == "population" & out$term == "kappa", ]
  expect_equal(kappa$true_value[kappa$condition == "row-1"], rep(8, 2))
  expect_equal(kappa$true_value[kappa$condition == "row-2"], rep(5, 2))
})

test_that("refit checks its value", {
  skip_if_not_installed("bmm")
  dir <- withr::local_tempdir()
  expect_error(
    stale_run(dir, grid_mock_fitter(), refit = "always"),
    "must be one of"
  )
  expect_length(list.files(dir), 0L)
})

# what is compared ------------------------------------------------------------

test_that("each recorded input that differs is named", {
  skip_if_not_installed("bmm")
  dir <- withr::local_tempdir()
  suppressMessages(stale_run(dir, grid_mock_fitter(), reps = 1L))
  stale_fields <- function(...) {
    err <- expect_error(
      suppressMessages(stale_run(dir, grid_mock_fitter(), reps = 1L, ...)),
      class = "bmmtools_stale_cells"
    )
    err$stale$fields[[1L]]
  }
  # the call's own values, not the arguments: a grid column is a change
  # of `pars`
  expect_identical(
    stale_fields(grid = data.frame(n_subjects = 5L, n_trials = 10L, kappa = 1)),
    "pars"
  )
  expect_identical(stale_fields(n_subjects = 7L), "n_subjects")
  expect_identical(
    stale_fields(grid = data.frame(n_subjects = 5L, n_trials = 12L)),
    "n_trials"
  )
  err <- expect_error(
    suppressMessages(recovery_grid(
      stale_model(),
      grid = data.frame(n_subjects = 5L, n_trials = 10L),
      pars = stale_pars(8), sds = c(kappa = 0.1, thetat = 0.5),
      cors = matrix(c(1, 0.5, 0.5, 1), 2, dimnames = rep(list(c(
        "kappa", "thetat"
      )), 2)),
      dir = dir, seed = 4, preflight = FALSE,
      .fitter = grid_mock_fitter()$fitter
    )),
    class = "bmmtools_stale_cells"
  )
  expect_setequal(err$stale$fields[[1L]], c("sds", "cors", "seed"))
  expect_identical(
    stale_fields(generator = generator_for(stale_model())), "generator"
  )
  expect_contains(
    stale_fields(covariates = list(G = c(mean = 0, sd = 1))), "covariates"
  )
})

test_that("values equal up to rounding are the same, a real change is not", {
  skip_if_not_installed("bmm")
  # pars read back from a file or computed another way differ in the last
  # bits; that is no change of the design, and the data stay the stored ones
  dir <- withr::local_tempdir()
  suppressMessages(stale_run(dir, grid_mock_fitter(), reps = 1L))
  mock <- grid_mock_fitter()
  pars <- stale_pars(8) * (1 + 4 * .Machine$double.eps)
  expect_false(identical(pars, stale_pars(8)))
  run <- function(pars) {
    recovery_grid(
      stale_model(),
      grid = data.frame(n_subjects = 5L, n_trials = 10L), pars = pars,
      sds = c(kappa = 0.3, thetat = 0.5), dir = dir, seed = 3,
      preflight = FALSE, .fitter = mock$fitter
    )
  }
  out <- suppressMessages(run(pars))
  expect_identical(mock$calls$n, 0L)
  expect_equal(population_truth(out), 8)
  # a change in the sixth digit is a change
  expect_error(
    suppressMessages(run(stale_pars(8) * (1 + 1e-6))),
    class = "bmmtools_stale_cells"
  )
})

test_that("a function of the truth is compared by what it gives", {
  skip_if_not_installed("bmm")
  dir <- withr::local_tempdir()
  run <- function(mock, mean) {
    recovery_grid(
      stale_model(),
      grid = data.frame(n_subjects = 5L, n_trials = 10L),
      pars = function(row) {
        c(kappa = stats::rnorm(1, mean, 0.1), thetat = stats::qlogis(0.75))
      },
      sds = c(kappa = 0.3, thetat = 0.5), dir = dir, reps = 2L, seed = 3,
      preflight = FALSE, .fitter = mock$fitter
    )
  }
  suppressMessages(run(grid_mock_fitter(), 2))
  mock <- grid_mock_fitter()
  suppressMessages(run(mock, 2))
  expect_identical(mock$calls$n, 0L)
  expect_error(
    suppressMessages(run(mock, 1)),
    class = "bmmtools_stale_cells"
  )
})

test_that("a simulation that lacks a field is read, not refused", {
  skip_if_not_installed("bmm")
  # an earlier bmmtools wrote fewer fields; a missing one is no mismatch
  dir <- withr::local_tempdir()
  suppressMessages(stale_run(dir, grid_mock_fitter()))
  for (file in list.files(dir, "-sim\\.rds$", full.names = TRUE)) {
    sim <- readRDS(file)
    sim[c("generator", "formula", "trial_design", "covariates", "coding")] <-
      NULL
    saveRDS(sim, file)
  }
  mock <- grid_mock_fitter()
  expect_no_error(suppressMessages(stale_run(dir, mock)))
  expect_identical(mock$calls$n, 0L)
})

test_that("under fixed subjects a stale first replication redoes its row", {
  skip_if_not_installed("bmm")
  dir <- withr::local_tempdir()
  suppressMessages(stale_run(dir, grid_mock_fitter(), subjects = "fixed"))

  # the later replication follows the first: same values, no error
  mock <- grid_mock_fitter()
  suppressMessages(stale_run(dir, mock, subjects = "fixed"))
  expect_identical(mock$calls$n, 0L)

  # a later replication records the first one's values, so only the first
  # differs from the call; the later one is stale through it
  err <- expect_error(
    suppressMessages(stale_run(dir, mock, kappa = 5, subjects = "fixed")),
    class = "bmmtools_stale_cells"
  )
  expect_identical(err$stale$replication, 1:2)
  expect_identical(err$stale$fields[[1L]], "pars")
  expect_true("subjects" %in% err$stale$fields[[2L]])

  suppressMessages(
    stale_run(dir, mock, kappa = 5, subjects = "fixed", refit = "on_change")
  )
  first <- readRDS(file.path(dir, "cell-1-rep-1-sim.rds"))
  later <- readRDS(file.path(dir, "cell-1-rep-2-sim.rds"))
  expect_equal(first$pars[["kappa"]], log(5))
  expect_equal(later$pars[["kappa"]], log(5))
  expect_identical(later$truth$subjects, first$truth$subjects)
})

test_that("a later replication with other subjects than the first is stale", {
  skip_if_not_installed("bmm")
  # the later replication's subjects must be the first one's: one that
  # holds other subjects was drawn from another first replication
  dir <- withr::local_tempdir()
  suppressMessages(stale_run(dir, grid_mock_fitter(), subjects = "fixed"))
  later_file <- file.path(dir, "cell-1-rep-2-sim.rds")
  later <- readRDS(later_file)
  later$truth$subjects$true_value <- later$truth$subjects$true_value + 1
  saveRDS(later, later_file)
  err <- expect_error(
    suppressMessages(stale_run(dir, grid_mock_fitter(), subjects = "fixed")),
    class = "bmmtools_stale_cells"
  )
  expect_identical(err$stale$replication, 2L)
  expect_identical(err$stale$fields, list("subjects"))
})

# what keeps working ----------------------------------------------------------

test_that("an identical second call fits nothing and returns the same rows", {
  skip_if_not_installed("bmm")
  dir <- withr::local_tempdir()
  first <- suppressMessages(stale_run(dir, grid_mock_fitter()))
  mock <- grid_mock_fitter()
  second <- suppressMessages(stale_run(dir, mock))
  expect_identical(mock$calls$n, 0L)
  expect_identical(result_rows(second), result_rows(first))
})

test_that("more replications fit only the new cells", {
  skip_if_not_installed("bmm")
  dir <- withr::local_tempdir()
  suppressMessages(stale_run(dir, grid_mock_fitter(), reps = 2L))
  mock <- grid_mock_fitter()
  out <- suppressMessages(stale_run(dir, mock, reps = 3L))
  expect_identical(mock$calls$n, 1L)
  expect_identical(attr(out, "cells")$replication, 1:3)
})

test_that("an interrupted run resumes and fits only what is left", {
  skip_if_not_installed("bmm")
  dir <- withr::local_tempdir()
  grid <- data.frame(n_subjects = c(5L, 6L), n_trials = 10L)
  stopping <- grid_mock_fitter()
  fitter <- stopping$fitter
  stopping$fitter <- function(...) {
    if (stopping$calls$n == 2L) rlang::interrupt()
    fitter(...)
  }
  tryCatch(
    suppressMessages(stale_run(dir, stopping, grid = grid)),
    interrupt = function(e) NULL
  )
  expect_length(list.files(dir, "-est\\.rds$"), 2L)
  mock <- grid_mock_fitter()
  out <- suppressMessages(stale_run(dir, mock, grid = grid))
  expect_identical(mock$calls$n, 2L)
  expect_identical(nrow(attr(out, "cells")), 4L)
})

test_that("a setup call and its slices run; a slice of a changed call stops", {
  skip_if_not_installed("bmm")
  dir <- withr::local_tempdir()
  grid <- data.frame(n_subjects = c(5L, 6L), n_trials = 10L)
  suppressMessages(stale_run(dir, grid_mock_fitter(),
    grid = grid, cells = integer(0)
  ))
  mock <- grid_mock_fitter()
  for (task in grid_tasks(grid, reps = 2L, n = 2L)) {
    suppressMessages(stale_run(dir, mock, grid = grid, cells = task))
  }
  expect_identical(mock$calls$n, 4L)

  # a slice never simulates again, even when asked: that is the setup
  # call's job, as cells are shared between slices
  for (refit in c("stop", "on_change")) {
    expect_error(
      suppressMessages(stale_run(dir, mock,
        grid = grid, kappa = 5, cells = 1:2, refit = refit
      )),
      class = "bmmtools_stale_cells"
    )
  }
  expect_identical(mock$calls$n, 4L)

  # the setup call with the refit request redoes the cells; the slices fit
  suppressMessages(stale_run(dir, mock,
    grid = grid, kappa = 5, cells = integer(0), refit = "on_change"
  ))
  for (task in grid_tasks(grid, reps = 2L, n = 2L)) {
    suppressMessages(stale_run(dir, mock, grid = grid, kappa = 5, cells = task))
  }
  expect_identical(mock$calls$n, 8L)
  collected <- suppressMessages(collect_grid(dir))
  expect_equal(population_truth(collected), 5)
})

test_that("smoke runs are checked in their own directory", {
  skip_if_not_installed("bmm")
  dir <- withr::local_tempdir()
  suppressMessages(stale_run(dir, grid_mock_fitter(), smoke = TRUE))
  mock <- grid_mock_fitter()
  suppressMessages(stale_run(dir, mock, smoke = TRUE))
  expect_identical(mock$calls$n, 0L)
  # the full run beside it is not the smoke run's
  suppressMessages(stale_run(dir, mock, kappa = 5))
  expect_identical(mock$calls$n, 2L)
  expect_error(
    suppressMessages(stale_run(dir, mock, kappa = 5, smoke = TRUE)),
    class = "bmmtools_stale_cells"
  )
})

# switching subjects, unseeded truths, other inputs -------------------------

test_that("fixed subjects then redraw in the same dir redoes the later cells", {
  skip_if_not_installed("bmm")
  dir <- withr::local_tempdir()
  suppressMessages(stale_run(dir, grid_mock_fitter(), subjects = "fixed"))
  mock <- grid_mock_fitter()
  err <- expect_error(
    suppressMessages(stale_run(dir, mock, subjects = "redraw")),
    class = "bmmtools_stale_cells"
  )
  expect_identical(mock$calls$n, 0L)
  # the first replication draws its own subjects under both
  expect_identical(err$stale$replication, 2L)
  expect_identical(err$stale$fields, list("subjects"))

  out <- suppressMessages(
    stale_run(dir, mock, subjects = "redraw", refit = "on_change")
  )
  expect_identical(mock$calls$n, 1L)
  fresh <- suppressMessages(stale_run(
    withr::local_tempdir(), grid_mock_fitter(),
    subjects = "redraw"
  ))
  expect_identical(result_rows(out), result_rows(fresh))
  first <- readRDS(file.path(dir, "cell-1-rep-1-sim.rds"))
  later <- readRDS(file.path(dir, "cell-1-rep-2-sim.rds"))
  expect_false(identical(later$truth$subjects, first$truth$subjects))
})

test_that("a folder without a record of its subjects is not refused", {
  skip_if_not_installed("bmm")
  # nothing says which subjects the stored cells were drawn under, so a
  # call that matches them in every recorded field reads them
  dir <- withr::local_tempdir()
  suppressMessages(stale_run(dir, grid_mock_fitter(), subjects = "fixed"))
  unlink(file.path(dir, "grid.rds"))
  mock <- grid_mock_fitter()
  expect_no_error(suppressMessages(stale_run(dir, mock, subjects = "fixed")))
  expect_identical(mock$calls$n, 0L)
})

test_that("a call with fewer reps does not hide the later cells' subjects", {
  skip_if_not_installed("bmm")
  dir <- withr::local_tempdir()
  suppressMessages(
    stale_run(dir, grid_mock_fitter(), reps = 3L, subjects = "fixed")
  )
  # reads replication 1 only, which is drawn the same way under both
  mock <- grid_mock_fitter()
  suppressMessages(stale_run(dir, mock, reps = 1L, subjects = "redraw"))
  expect_identical(mock$calls$n, 0L)

  err <- expect_error(
    suppressMessages(stale_run(dir, mock, reps = 3L, subjects = "redraw")),
    class = "bmmtools_stale_cells"
  )
  expect_identical(mock$calls$n, 0L)
  expect_identical(err$stale$replication, c(2L, 3L))
  expect_identical(err$stale$fields, list("subjects", "subjects"))

  out <- suppressMessages(stale_run(
    dir, mock,
    reps = 3L, subjects = "redraw", refit = "on_change"
  ))
  expect_identical(mock$calls$n, 2L)
  fresh <- suppressMessages(stale_run(
    withr::local_tempdir(), grid_mock_fitter(),
    reps = 3L, subjects = "redraw"
  ))
  expect_identical(result_rows(out), result_rows(fresh))
})

test_that("a refit over fewer reps leaves the later cells stale", {
  skip_if_not_installed("bmm")
  dir <- withr::local_tempdir()
  suppressMessages(
    stale_run(dir, grid_mock_fitter(), reps = 3L, subjects = "fixed")
  )
  mock <- grid_mock_fitter()
  suppressMessages(stale_run(
    dir, mock,
    reps = 2L, subjects = "redraw", refit = "on_change"
  ))
  expect_identical(mock$calls$n, 1L)

  err <- expect_error(
    suppressMessages(stale_run(dir, mock, reps = 3L, subjects = "redraw")),
    class = "bmmtools_stale_cells"
  )
  expect_identical(mock$calls$n, 1L)
  expect_identical(err$stale$replication, 3L)
  expect_identical(err$stale$fields, list("subjects"))
})

test_that("redraw then fixed in the same dir stops on the later cells", {
  skip_if_not_installed("bmm")
  dir <- withr::local_tempdir()
  suppressMessages(stale_run(dir, grid_mock_fitter(), subjects = "redraw"))
  mock <- grid_mock_fitter()
  err <- expect_error(
    suppressMessages(stale_run(dir, mock, subjects = "fixed")),
    class = "bmmtools_stale_cells"
  )
  expect_identical(mock$calls$n, 0L)
  expect_identical(err$stale$replication, 2L)
  expect_identical(err$stale$fields, list("subjects"))

  out <- suppressMessages(
    stale_run(dir, mock, subjects = "fixed", refit = "on_change")
  )
  expect_identical(mock$calls$n, 1L)
  fresh <- suppressMessages(stale_run(
    withr::local_tempdir(), grid_mock_fitter(),
    subjects = "fixed"
  ))
  expect_identical(result_rows(out), result_rows(fresh))
})

test_that("cells that do not say how their subjects were drawn are read", {
  skip_if_not_installed("bmm")
  # as an earlier bmmtools wrote them: the simulation alone
  dir <- withr::local_tempdir()
  suppressMessages(
    stale_run(dir, grid_mock_fitter(), reps = 3L, subjects = "fixed")
  )
  for (path in list.files(dir, "-sim[.]rds$", full.names = TRUE)) {
    sim <- readRDS(path)
    attributes(sim) <- list(names = names(sim))
    saveRDS(sim, path)
  }
  mock <- grid_mock_fitter()
  expect_no_error(suppressMessages(
    stale_run(dir, mock, reps = 3L, subjects = "fixed")
  ))
  expect_identical(mock$calls$n, 0L)

  unlink(file.path(dir, "grid.rds"))
  expect_no_error(suppressMessages(
    stale_run(dir, mock, reps = 3L, subjects = "fixed")
  ))
  expect_identical(mock$calls$n, 0L)
})

unseeded_run <- function(dir, mock, sds = c(kappa = 0.3), mean = 2, ...) {
  recovery_grid(
    stale_model(),
    grid = data.frame(n_subjects = 5L, n_trials = 10L),
    pars = function(row) {
      c(kappa = stats::rnorm(1, mean, 0.01), thetat = 1)
    },
    sds = sds, dir = dir, reps = 2L, preflight = FALSE,
    ..., .fitter = mock$fitter
  )
}

test_that("without a seed, the truth that is not a function is compared", {
  skip_if_not_installed("bmm")
  dir <- withr::local_tempdir()
  suppressMessages(unseeded_run(dir, grid_mock_fitter()))
  mock <- grid_mock_fitter()
  err <- expect_error(
    suppressMessages(unseeded_run(dir, mock, sds = c(kappa = 0.9))),
    class = "bmmtools_stale_cells"
  )
  expect_identical(mock$calls$n, 0L)
  expect_identical(err$stale$fields, list("sds", "sds"))

  out <- suppressMessages(
    unseeded_run(dir, mock, sds = c(kappa = 0.9), refit = "on_change")
  )
  expect_identical(mock$calls$n, 2L)
  expect_identical(nrow(attr(out, "cells")), 2L)
  stored <- readRDS(file.path(dir, "cell-1-rep-1-sim.rds"))
  expect_equal(stored$sds[["kappa"]], 0.9)

  # the function itself is not compared without a seed: a call that
  # changes it reads the stored cells
  same <- grid_mock_fitter()
  suppressMessages(
    unseeded_run(dir, same, sds = c(kappa = 0.9), mean = 1)
  )
  expect_identical(same$calls$n, 0L)
})

test_that("the comparison leaves the caller's random stream alone", {
  skip_if_not_installed("bmm")
  dir <- withr::local_tempdir()
  suppressMessages(unseeded_run(dir, grid_mock_fitter()))
  withr::local_seed(11)
  before <- .Random.seed
  mock <- grid_mock_fitter()
  suppressMessages(unseeded_run(dir, mock))
  expect_identical(mock$calls$n, 0L)
  expect_identical(.Random.seed, before)
  # seeded, a function of the truth is evaluated under the cell seed only
  seeded <- withr::local_tempdir()
  suppressMessages(unseeded_run(seeded, grid_mock_fitter(), seed = 4))
  before <- .Random.seed
  suppressMessages(unseeded_run(seeded, grid_mock_fitter(), seed = 4))
  expect_identical(.Random.seed, before)
})

test_that("a bad truth on a dir with stored cells names the same call", {
  skip_if_not_installed("bmm")
  bad <- function(row) c(kappa = "8", thetat = "1")
  run <- function(dir) {
    recovery_grid(
      stale_model(),
      grid = data.frame(n_subjects = 5L, n_trials = 10L), pars = bad,
      sds = c(kappa = 0.3, thetat = 0.5), dir = dir, seed = 3,
      preflight = FALSE, .fitter = grid_mock_fitter()$fitter
    )
  }
  fresh_err <- expect_error(suppressMessages(run(withr::local_tempdir())))
  dir <- withr::local_tempdir()
  suppressMessages(stale_run(dir, grid_mock_fitter(), reps = 1L))
  stored_err <- expect_error(suppressMessages(run(dir)))
  expect_identical(
    rlang::call_name(stored_err$call), rlang::call_name(fresh_err$call)
  )
  expect_identical(conditionMessage(stored_err), conditionMessage(fresh_err))
})

test_that("another model in the same dir stops before any fit", {
  skip_if_not_installed("bmm")
  dir <- withr::local_tempdir()
  suppressMessages(stale_run(dir, grid_mock_fitter(), reps = 1L))
  mock <- grid_mock_fitter()
  err <- expect_error(
    suppressMessages(recovery_grid(
      bmm::mixture2p(resp_error = "dev"),
      grid = data.frame(n_subjects = 5L, n_trials = 10L),
      pars = stale_pars(8), sds = c(kappa = 0.3, thetat = 0.5),
      dir = dir, seed = 3, preflight = FALSE, .fitter = mock$fitter
    )),
    class = "bmmtools_stale_cells"
  )
  expect_identical(mock$calls$n, 0L)
  expect_identical(err$stale$fields, list("model"))
})

test_that("other tasks or another coding in the same dir stop before a fit", {
  skip_if_not_installed("bmm")
  dir <- withr::local_tempdir()
  run <- function(mock, ...) {
    stale_run(dir, mock, reps = 1L, grid = data.frame(
      n_subjects = 5L, n_trials = 12L
    ), ...)
  }
  suppressMessages(run(grid_mock_fitter(), tasks = c("a", "b")))
  mock <- grid_mock_fitter()
  err <- expect_error(
    suppressMessages(run(mock, tasks = c("a", "b", "c"))),
    class = "bmmtools_stale_cells"
  )
  expect_contains(err$stale$fields[[1L]], "tasks")
  err <- expect_error(
    suppressMessages(run(mock, tasks = c("a", "b"), coding = "contrast")),
    class = "bmmtools_stale_cells"
  )
  expect_contains(err$stale$fields[[1L]], "coding")
  expect_identical(mock$calls$n, 0L)
  # the stored cells are still the first call's: read, nothing fitted
  again <- suppressMessages(run(mock, tasks = c("a", "b")))
  expect_identical(mock$calls$n, 0L)
  expect_setequal(
    unique(again$term[again$level == "population"]),
    c("kappa_taska", "kappa_taskb", "thetat_taska", "thetat_taskb")
  )
})
