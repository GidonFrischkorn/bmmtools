# run_validation(), card_numbers(), verdict_table(), compare_validations()
# (Milestone 26, spec 26 § Functions). Every stage runs through the
# `.fitter` mock of helper-validation.R; nothing is compiled. The mock's
# draws are sequences, so its SBC diagnostics always fail: a run against
# it is "complete, not validated" unless a test edits the result.

#' Which stage a mock call belongs to, by its design point
#'
#' small_validation_plan() gives the prior check 3 subjects, the
#' calibration 4, and the grid 5 and 6.
#' @noRd
call_stage <- function(calls) {
  vapply(calls$log, function(entry) {
    n <- length(entry$ids)
    switch(as.character(n),
      "3" = "prior_predictive",
      "4" = "sbc",
      "recovery"
    )
  }, character(1))
}

stage_status_of <- function(result) {
  stats::setNames(result$stages$status, result$stages$stage)
}

# a full run --------------------------------------------------------------

test_that("a run gives every stage a status and keeps every result", {
  skip_validation_run()
  dir <- withr::local_tempdir()
  mock <- validation_mock_fitter()
  result <- mock_validation(small_validation_plan(), dir, mock)

  expect_s3_class(result, "bmmtools_validation")
  status <- stage_status_of(result)
  ran <- c(
    "run_record", "prior_predictive", "sbc", "recovery", "computation",
    "identifiability", "individual_differences",
    # the posterior checks need loo and priorsense, even on mock fits
    if (rlang::is_installed(c("loo", "priorsense"))) "posterior_checks"
  )
  expect_identical(unname(status[ran]), rep("ok", length(ran)))
  # the small plan's grid has no design at 50 subjects
  expect_identical(status[["data_requirements"]], "not applicable")
  expect_identical(status[["agreement"]], "not applicable")
  expect_identical(status[["model_recovery"]], "not built")
  expect_identical(
    result$stages$message[result$stages$stage == "data_requirements"],
    "the grid has no design with 50 subjects"
  )

  # each stage's object is the stage function's, unchanged
  expect_s3_class(result$prior_predictive, "bmmtools_prior_check")
  expect_s3_class(result$sbc, "SBC_results")
  expect_s3_class(result$recovery, "bmmtools_recovery")
  expect_null(result$data_requirements)
  expect_null(result$agreement)
  expect_identical(result$run_record$bmm_version, result$run_info$bmm_version[[1L]])
})

test_that("each stage fits what the plan says, once", {
  skip_validation_run()
  mock <- validation_mock_fitter()
  mock_validation(small_validation_plan(), withr::local_tempdir(), mock)

  stage <- call_stage(mock$calls)
  kind <- mock_calls_by_kind(mock$calls)
  # two prior sets: bmm's defaults and the calibration's own prior
  expect_identical(sum(stage == "prior_predictive" & kind == "prior"), 2L)
  expect_identical(sum(stage == "prior_predictive" & kind == "fit"), 0L)
  # one prior fit and one fit per simulation
  expect_identical(sum(stage == "sbc" & kind == "prior"), 1L)
  expect_identical(sum(stage == "sbc" & kind == "fit"), 5L)
  # 2 designs x 2 replications, the preflight, one prior fit for prior_sd
  expect_identical(sum(stage == "recovery" & kind == "fit"), 5L)
  expect_identical(sum(stage == "recovery" & kind == "prior"), 1L)

  priors <- lapply(mock$calls$log[stage == "prior_predictive"], `[[`, "prior")
  expect_null(priors[[1L]])
  expect_s3_class(priors[[2L]], "brmsprior")
  expect_identical(
    priors[[2L]]$prior,
    c("normal(2, 0.5)", "normal(0, 0.3)", "normal(0, 0.5)")
  )
})

test_that("the plan's samplers reach their stages and the call's win", {
  skip_validation_run()
  mock <- validation_mock_fitter()
  plan <- small_validation_plan()
  result <- mock_validation(plan, withr::local_tempdir(), mock,
    iter = 123L, cores = 2L
  )
  stage <- call_stage(mock$calls)
  kind <- mock_calls_by_kind(mock$calls)
  cells <- mock$calls$log[stage == "recovery" & kind == "fit"]
  # the preflight runs one chain of 200 iterations by design
  cells <- Filter(function(entry) !isTRUE(entry$chains == 1), cells)
  expect_length(cells, 4L)
  expect_true(all(vapply(cells, `[[`, 0, "iter") == 123))
  expect_true(all(vapply(cells, `[[`, 0, "chains") == 4))
  prior_check_fits <- mock$calls$log[stage == "prior_predictive"]
  expect_true(all(vapply(prior_check_fits, `[[`, 0, "chains") == 2))
  expect_true(all(vapply(prior_check_fits, `[[`, 0, "iter") == 123))
  # sbc() refuses `cores` in its dots; the runner keeps it out
  expect_identical(stage_status_of(result)[["sbc"]], "ok")
})

test_that("every stage writes its status, and the run its record", {
  skip_validation_run()
  dir <- withr::local_tempdir()
  result <- mock_validation(small_validation_plan(), dir, validation_mock_fitter())

  expect_true(file.exists(file.path(dir, "plan.rds")))
  expect_true(file.exists(file.path(dir, "result.rds")))
  for (stage in validation_stage_names()) {
    paths <- validation_stage_paths(dir, stage)
    expect_true(file.exists(paths$status), label = stage)
    status <- readRDS(paths$status)
    expect_identical(status$status, stage_status_of(result)[[stage]])
    expect_identical(
      file.exists(paths$result), identical(status$status, "ok"),
      label = stage
    )
  }
  info <- readRDS(file.path(dir, "run-info.rds"))
  expect_identical(info$when, c("start", "end"))
  expect_true(info$seconds[[2L]] >= 0)
  expect_identical(result$run_info$when, c("start", "end"))
  stored <- readRDS(file.path(dir, "result.rds"))
  expect_identical(stored$headline, result$headline)
  expect_identical(readRDS(file.path(dir, "plan.rds"))$hash, result$plan$hash)
})

# resuming ----------------------------------------------------------------

test_that("a second run reads every stage and fits nothing", {
  skip_validation_run()
  dir <- withr::local_tempdir()
  plan <- small_validation_plan()
  first <- mock_validation(plan, dir, validation_mock_fitter())
  mock <- validation_mock_fitter()
  second <- mock_validation(plan, dir, mock)

  expect_identical(mock$calls$n, 0L)
  ran <- second$stages$stage[second$stages$status == "ok"]
  expect_true(all(second$stages$resumed[second$stages$stage %in% setdiff(ran, "run_record")]))
  expect_false(second$stages$resumed[second$stages$stage == "run_record"])
  expect_identical(
    second$numbers[second$numbers$metric != "seconds", ],
    first$numbers[first$numbers$metric != "seconds", ]
  )
})

test_that("a changed plan reruns only the stages whose inputs changed", {
  skip_validation_run()
  dir <- withr::local_tempdir()
  mock_validation(small_validation_plan(), dir, validation_mock_fitter())
  mock <- validation_mock_fitter()
  expect_message(
    second <- run_validation(
      small_validation_plan(reps = 3L), dir,
      .fitter = mock$fitter
    ) |>
      withCallingHandlers(
        bmmtools_sbc_diagnostics = function(w) invokeRestart("muffleWarning")
      ),
    "The plan differs"
  ) |>
    suppressMessages() # the per-stage progress messages after the one tested

  resumed <- stats::setNames(second$stages$resumed, second$stages$stage)
  expect_true(resumed[["prior_predictive"]])
  expect_true(resumed[["sbc"]])
  expect_false(resumed[["recovery"]])
  # the views read the grid, so they follow it
  expect_false(resumed[["computation"]])
  # the grid keeps its cells: only the third replication of each design
  expect_identical(mock$calls$n, 2L)
  expect_identical(unique(attr(second$recovery, "cells")$replication), 1:3)
})

test_that("a changed criterion reruns nothing and changes the verdict", {
  skip_validation_run()
  dir <- withr::local_tempdir()
  mock_validation(small_validation_plan(), dir, validation_mock_fitter())
  mock <- validation_mock_fitter()
  strict <- mock_validation(
    small_validation_plan(criteria = list(contraction_min = 0.9)), dir, mock
  )
  expect_identical(mock$calls$n, 0L)
  verdicts <- strict$verdicts
  row <- grepl("^contraction above 0.9", verdicts$criterion)
  expect_identical(verdicts$pass[row], FALSE)
})

test_that("the call's arguments are inputs: a new iter reruns the fits", {
  skip_validation_run()
  dir <- withr::local_tempdir()
  plan <- small_validation_plan()
  mock_validation(plan, dir, validation_mock_fitter())
  mock <- validation_mock_fitter()
  again <- mock_validation(plan, dir, mock, iter = 300L)
  expect_false(any(again$stages$resumed[again$stages$stage %in% c("sbc", "recovery")]))
  expect_gt(mock$calls$n, 0L)
})

test_that("cores, refresh and silent are not inputs of a stage", {
  skip_validation_run()
  plan <- small_validation_plan()
  stages <- validation_stage_table()$stage
  hashes <- function(dots) {
    vapply(stages, function(stage) {
      stage_input_hash(plan, stage, dots)
    }, character(1))
  }
  none <- hashes(list())
  for (dots in list(
    list(cores = 1), list(cores = 4), list(refresh = 0), list(silent = 2),
    list(cores = 4, refresh = 0, silent = 2)
  )) {
    expect_identical(hashes(dots), none)
  }
  # what can change a fit's draws stays an input
  expect_identical(
    hashes(list(iter = 500, cores = 4)), hashes(list(iter = 500))
  )
  for (dots in list(list(threads = 2), list(iter = 500))) {
    expect_true(all(hashes(dots) != none))
  }
})

test_that("a second run that changes only cores reads every stage", {
  skip_validation_run()
  dir <- withr::local_tempdir()
  plan <- small_validation_plan()
  mock_validation(plan, dir, validation_mock_fitter(), cores = 1)
  stages <- plan$stages$stage
  before <- stored_stage_hashes(dir, stages)
  mock <- validation_mock_fitter()
  again <- mock_validation(plan, dir, mock, cores = 4)
  expect_identical(mock$calls$n, 0L)
  read <- again$stages$status == "ok" & again$stages$stage != "run_record"
  expect_true(all(again$stages$resumed[read]))
  expect_identical(stored_stage_hashes(dir, stages), before)
})

test_that("a new bmm version reruns every stage", {
  skip_validation_run()
  dir <- withr::local_tempdir()
  plan <- small_validation_plan()
  mock_validation(plan, dir, validation_mock_fitter())
  real <- package_version_string
  local_mocked_bindings(package_version_string = function(pkg) {
    if (identical(pkg, "bmm")) "99.0.0" else real(pkg)
  })
  mock <- validation_mock_fitter()
  again <- mock_validation(plan, dir, mock)
  ran <- again$stages$status == "ok" & again$stages$stage != "run_record"
  expect_false(any(again$stages$resumed[ran]))
  # the fit caches key on the version too, so the grid's cells refit
  expect_gt(sum(call_stage(mock$calls) == "recovery"), 0L)
})

test_that("an error after the stages is reported and the result written", {
  skip_validation_run()
  dir <- withr::local_tempdir()
  local_mocked_bindings(card_numbers = function(result) stop("boom"))
  run <- collect_warnings(
    mock_validation(small_validation_plan(), dir, validation_mock_fitter())
  )
  expect_true(any(grepl("could not be computed", run$warnings)))
  expect_identical(run$value$headline$state, "incomplete")
  expect_match(run$value$headline$text, "boom")
  expect_true(file.exists(file.path(dir, "result.rds")))
  expect_identical(stage_status_of(run$value)[["recovery"]], "ok")
})

test_that("a late error after the stages keeps what was computed before it", {
  skip_validation_run()
  dir <- withr::local_tempdir()
  local_mocked_bindings(validation_headline = function(result) stop("boom"))
  run <- collect_warnings(
    mock_validation(small_validation_plan(), dir, validation_mock_fitter())
  )
  expect_true(any(grepl("could not be computed", run$warnings)))
  stored <- readRDS(file.path(dir, "result.rds"))
  # the grid's numbers of trials are 10 and 20; the second is the default
  expect_identical(stored$reference_trials, 20L)
  for (field in c("numbers", "guidance", "verdicts")) {
    expect_true(nrow(stored[[field]]) > 0L, info = field)
  }
  expect_identical(stored$headline$state, "incomplete")
  expect_match(stored$headline$text, "boom")
})

# stored text carries no local path ---------------------------------------

test_that("text a run stores holds no local path and still says what failed", {
  skip_validation_run()
  bytes_hold <- function(result, needle) {
    bytes <- serialize(result, NULL, ascii = TRUE)
    length(grepRaw(needle, bytes, fixed = TRUE)) > 0L
  }
  # one case per place a message is stored; they differ in the mock's
  # behaviour and in where the message is read back
  cases <- list(
    error = list(
      fitter = function(msg) {
        validation_mock_fitter(
          fail_on = function(data, dots, prior) TRUE, fail_message = msg
        )
      },
      read = function(result) result$stages$message,
      live = TRUE,
      says = "could not compile model.stan"
    ),
    warning = list(
      fitter = function(msg) validation_mock_fitter(warn_message = msg),
      read = function(result) unlist(result$stages$warnings),
      says = "could not compile model.stan"
    ),
    derived_numbers = list(
      fitter = function(msg) validation_mock_fitter(),
      mocks_numbers = TRUE,
      live = TRUE,
      read = function(result) result$headline$text,
      says = "could not compile model.stan"
    )
  )
  for (name in names(cases)) {
    case <- cases[[name]]
    dir <- file.path(withr::local_tempdir(), "run")
    msg <- paste0("could not compile ", dir, "/model.stan")
    run_case <- function() {
      collect_warnings(
        mock_validation(small_validation_plan(), dir, case$fitter(msg))
      )
    }
    run <- if (isTRUE(case$mocks_numbers)) {
      testthat::with_mocked_bindings(
        run_case(),
        card_numbers = function(result) stop(msg)
      )
    } else {
      run_case()
    }
    result <- run$value
    for (path in c(dir, normalizePath(dir), tempdir(), path.expand("~"))) {
      expect_false(
        bytes_hold(list(result$stages, result$headline), path),
        info = paste(name, path)
      )
    }
    expect_true(any(grepl(case$says, case$read(result), fixed = TRUE)),
      info = name
    )
    # the warning the user sees while the run goes on keeps the full path
    if (!is.null(case$live)) {
      expect_true(any(grepl(dir, run$warnings, fixed = TRUE)), info = name)
    }
  }
})

test_that("a failed posterior check leaves no local path in its note", {
  skip_validation_run()
  skip_if_not_installed("loo")
  skip_if_not_installed("priorsense")
  dir <- file.path(withr::local_tempdir(), "run")
  msg <- paste0("could not read ", dir, "/fit.rds")
  local_mocked_bindings(check_loo = function(fit) stop(msg))
  result <- mock_validation(
    small_validation_plan(), dir, validation_mock_fitter()
  )
  notes <- result$posterior_checks$loo$note
  expect_true(any(grepl("could not read fit.rds", notes, fixed = TRUE)))
  expect_false(any(grepl(dir, notes, fixed = TRUE)))
  expect_false(any(grepl(tempdir(), notes, fixed = TRUE)))
})

# failures ----------------------------------------------------------------

test_that("a stage that fails is recorded and the others still run", {
  skip_validation_run()
  dir <- withr::local_tempdir()
  # every prior-only fit at the prior check's design point fails
  fails <- function(data, dots, prior) {
    identical(dots$sample_prior, "only") && length(unique(data$id)) == 3L
  }
  mock <- validation_mock_fitter(fail_on = fails)
  run <- collect_warnings(mock_validation(small_validation_plan(), dir, mock))
  failed <- grep("^Stage prior_predictive failed", run$warnings, value = TRUE)
  expect_length(failed, 1L)
  # the stage's own condition follows on the next line
  expect_match(failed, "the other stages go on.\nx .*mock sampler failure")
  result <- run$value
  status <- stage_status_of(result)
  expect_identical(status[["prior_predictive"]], "failed")
  expect_identical(
    unname(status[c("sbc", "recovery", "computation", "identifiability")]),
    rep("ok", 4L)
  )
  expect_match(
    result$stages$message[result$stages$stage == "prior_predictive"],
    "mock sampler failure"
  )
  expect_null(result$prior_predictive)
  expect_identical(result$headline$state, "incomplete")
  expect_match(result$headline$text, "incomplete \\(stages Prior predictive\\)")
  row <- result$verdicts[result$verdicts$stage == "prior_predictive", ]
  expect_true(is.na(row$pass))
  expect_match(row$note, "mock sampler failure")

  # fixed, a rerun runs the failed stage alone
  again <- validation_mock_fitter()
  fixed <- mock_validation(small_validation_plan(), dir, again)
  expect_identical(stage_status_of(fixed)[["prior_predictive"]], "ok")
  expect_identical(unique(call_stage(again$calls)), "prior_predictive")
  expect_true(fixed$stages$resumed[fixed$stages$stage == "sbc"])

  # a stage that fails on a rerun leaves no older result behind
  collect_warnings(mock_validation(
    small_validation_plan(), dir, validation_mock_fitter(fail_on = fails),
    refit = "always"
  ))
  paths <- validation_stage_paths(dir, "prior_predictive")
  expect_false(file.exists(paths$result))
  expect_identical(readRDS(paths$status)$status, "failed")
})

test_that("an SBC result without bmmtools' record or band is not judged", {
  skip_validation_run()
  result <- mock_validation(
    small_validation_plan(), withr::local_tempdir(), validation_mock_fitter()
  )
  attr(result$sbc, "bmmtools_sbc") <- NULL
  rows <- verdict_sbc(result, result$plan$criteria)
  expect_true(is.na(rows$pass[[2L]]))
  band <- sbc_ecdf_band(list())
  expect_false(is.data.frame(band))
  expect_true(nzchar(attr(band, "reason")))
  result$sbc <- list()
  rows <- verdict_sbc(result, result$plan$criteria)
  expect_match(rows$note[[1L]], "^not judged: no ECDF band: ")
})

test_that("a prior in ... is refused before anything runs", {
  # a prior given here reached the recovery fits only, and collided with
  # the prior the prior check and the calibration pass themselves
  skip_if_not_installed("bmm")
  mock <- validation_mock_fitter()
  # an abbreviation reaches bmm::bmm()'s `prior` by partial matching; a
  # plan that runs recovery only is refused too
  plans <- list(
    all = small_validation_plan(),
    recovery = small_validation_plan(stages = "recovery")
  )
  for (plan in plans) {
    for (name in c("prior", "pri")) {
      dir <- file.path(withr::local_tempdir(), "run")
      dots <- stats::setNames(list("normal(0, 1)"), name)
      error <- expect_error(
        rlang::exec(
          run_validation, plan, dir, !!!dots,
          .fitter = mock$fitter
        ),
        "sbc$prior",
        fixed = TRUE
      )
      expect_match(conditionMessage(error), name, fixed = TRUE)
      # refused before the directory is made
      expect_false(dir.exists(dir))
    }
  }
  expect_identical(mock$calls$n, 0L)
})

test_that("a plan edited to carry a prior in a sampler list is refused", {
  # a plan read back from an older write_plan(), or edited by hand, never
  # went through validation_plan()'s check
  skip_if_not_installed("bmm")
  mock <- validation_mock_fitter()
  edits <- list(
    `plan$sampler` = function(plan) {
      plan$sampler$prior <- "normal(0, 1)"
      plan
    },
    `plan$sbc$sampler` = function(plan) {
      plan$sbc$sampler$prior <- "normal(0, 1)"
      plan
    },
    `plan$prior_check$sampler` = function(plan) {
      plan$prior_check$sampler$pri <- "normal(0, 1)"
      plan
    }
  )
  for (arg in names(edits)) {
    plan <- edits[[arg]](small_validation_plan())
    dir <- file.path(withr::local_tempdir(), "run")
    error <- expect_error(
      run_validation(plan, dir, .fitter = mock$fitter),
      "sbc$prior",
      fixed = TRUE
    )
    expect_match(conditionMessage(error), paste0("`", arg, "`"), fixed = TRUE)
    expect_false(dir.exists(dir))
  }
  expect_identical(mock$calls$n, 0L)
})

test_that("a name that contains prior but does not abbreviate it is taken", {
  # `sample_prior` is a brms argument, not `prior`: a refusal that matched
  # any name containing "prior" would refuse it
  skip_validation_run()
  plan <- validation_plan(
    bmm::mixture2p(resp_error = "y"),
    seed = 1, sampler = list(sample_prior = "no")
  )
  expect_identical(plan$sampler$sample_prior, "no")
  mock <- validation_mock_fitter()
  result <- collect_warnings(mock_validation(
    small_validation_plan(stages = "recovery"), withr::local_tempdir(),
    mock,
    sample_prior = "no"
  ))$value
  expect_s3_class(result, "bmmtools_validation")
  expect_true(mock$calls$n > 0L)
})

test_that("a run directory keyed with the reasons reruns two stages once", {
  # before the reasons left the stage keys, they were hashed with the
  # fields; a directory written then has those keys in its status files
  skip_validation_run()
  mock <- validation_mock_fitter()
  dir <- withr::local_tempdir()
  plan <- small_validation_plan()
  mock_validation(plan, dir, mock)
  old_key <- function(stage) {
    local_mocked_bindings(without_plan_reasons = function(fields) fields)
    stage_input_hash(plan, stage, list(), mock$fitter)
  }
  changed <- c("prior_predictive", "sbc")
  for (stage in changed) {
    paths <- validation_stage_paths(dir, stage)
    status <- read_stage_status(paths)
    # the stored key is the one this version computes, and the old one
    # differs from it
    expect_identical(
      status$input_hash, stage_input_hash(plan, stage, list(), mock$fitter)
    )
    expect_false(identical(status$input_hash, old_key(stage)))
    status$input_hash <- old_key(stage)
    write_stage_status(paths, status)
  }
  never <- mock_validation(plan, dir, mock, refit = "never")
  status <- stats::setNames(never$stages$status, never$stages$stage)
  expect_identical(unname(status[changed]), c("stale", "stale"))
  expect_identical(status[["recovery"]], "ok")
  expect_true(never$stages$resumed[never$stages$stage == "recovery"])

  again <- mock_validation(plan, dir, mock, refit = "on_change")
  ran <- again$stages$status == "ok" & !again$stages$resumed &
    again$stages$stage != "run_record"
  expect_setequal(again$stages$stage[ran], changed)
})

test_that("the SBC criterion counts failed checks and says so", {
  skip_validation_run()
  result <- mock_validation(
    small_validation_plan(), withr::local_tempdir(), validation_mock_fitter()
  )
  meta <- attr(result$sbc, "bmmtools_sbc")
  # one fit failing on Rhat and on rank ESS: two checks, one fit
  meta$diagnostics[c("n_high_rhat", "n_low_ess_to_rank", "n_missing")] <-
    list(1L, 1L, 0L)
  attr(result$sbc, "bmmtools_sbc") <- meta
  # without a tolerance the row counts checks
  criteria <- plan_criteria(result$plan)
  criteria$sbc_flagged_fits_max <- 0
  row <- verdict_sbc(result, criteria)[2L, ]
  expect_identical(row$value, 2)
  expect_false(row$pass)
  expect_match(row$criterion, "counts failed checks, not fits", fixed = TRUE)
  expect_no_match(row$criterion, "no fit with", fixed = TRUE)
})

test_that("a stage that reads a failed stage is skipped, not failed", {
  skip_validation_run()
  # the grid's simulation cannot be generated: that stops recovery_grid()
  plan <- small_validation_plan(generator = function(pars, n_trials, model) {
    stop("no data for you")
  })
  # the prior check and SBC simulate with the same generator
  run <- collect_warnings(
    mock_validation(plan, withr::local_tempdir(), validation_mock_fitter())
  )
  failed <- grep("^Stage .* failed", run$warnings, value = TRUE)
  expect_identical(
    sub("^Stage ([a-z_]+) failed.*$", "\\1", failed),
    c("prior_predictive", "sbc", "recovery")
  )
  result <- run$value
  status <- stage_status_of(result)
  expect_identical(status[["recovery"]], "failed")
  for (stage in c("computation", "identifiability", "individual_differences")) {
    expect_identical(status[[stage]], "skipped")
    expect_identical(
      result$stages$message[result$stages$stage == stage],
      "needs the recovery stage, which produced no result"
    )
  }
})

test_that("cells that fail lower the convergence rate and fail computation", {
  skip_validation_run()
  # both replications of the second design (6 subjects) fail to fit
  fails <- function(data, dots, prior) {
    is.null(dots$sample_prior) && length(unique(data$id)) == 6L
  }
  run <- collect_warnings(mock_validation(
    small_validation_plan(), withr::local_tempdir(),
    validation_mock_fitter(fail_on = fails)
  ))
  # the grid names its failed cells; no stage fails
  expect_true(any(grepl("cell", run$warnings)))
  expect_false(any(grepl("^Stage", run$warnings)))
  result <- run$value
  expect_identical(stage_status_of(result)[["recovery"]], "ok")
  computation <- result$computation
  expect_identical(computation$pass_rate[computation$condition == "all"], 0.5)
  expect_identical(computation$n_cells[computation$condition == "6 x 20"], 2L)
  expect_identical(computation$n_ok[computation$condition == "6 x 20"], 0L)
  # the verdict reads the designs from the reference (20 trials) upward:
  # 6 x 20 alone, whose two cells both failed
  row <- result$verdicts[result$verdicts$stage == "computation", ]
  expect_identical(row$value, 0)
  expect_false(row$pass)
  expect_identical(row$note, "0 of 2 fits at 20 trials and above pass")
  expect_identical(result$headline$state, "not validated")
  expect_match(result$headline$text, "Computation")
})

test_that("a rerun retries the failed cells and reads the rest", {
  skip_validation_run()
  dir <- withr::local_tempdir()
  fails <- function(data, dots, prior) {
    is.null(dots$sample_prior) && length(unique(data$id)) == 6L
  }
  collect_warnings(mock_validation(
    small_validation_plan(), dir, validation_mock_fitter(fail_on = fails)
  ))
  mock <- validation_mock_fitter()
  fixed <- mock_validation(small_validation_plan(), dir, mock)
  resumed <- stats::setNames(fixed$stages$resumed, fixed$stages$stage)
  expect_false(resumed[["recovery"]])
  expect_true(resumed[["sbc"]])
  # the two failed cells of the second design, nothing else
  expect_identical(mock$calls$n, 2L)
  expect_identical(fixed$computation$pass_rate[fixed$computation$condition == "all"], 1)
  # a complete grid is read on the next run
  again <- validation_mock_fitter()
  mock_validation(small_validation_plan(), dir, again)
  expect_identical(again$calls$n, 0L)
})

test_that("an unreadable stored result is run again, not trusted", {
  skip_validation_run()
  dir <- withr::local_tempdir()
  mock_validation(small_validation_plan(), dir, validation_mock_fitter())
  writeLines("not an rds file", validation_stage_paths(dir, "computation")$result)
  result <- mock_validation(small_validation_plan(), dir, validation_mock_fitter())
  expect_identical(stage_status_of(result)[["computation"]], "ok")
  expect_false(result$stages$resumed[result$stages$stage == "computation"])
  expect_s3_class(result$computation, "tbl_df")
})

# refit -------------------------------------------------------------------

test_that("refit = 'never' reads what is stored and skips the rest", {
  skip_validation_run()
  empty <- withr::local_tempdir()
  mock <- validation_mock_fitter()
  none <- mock_validation(small_validation_plan(), empty, mock, refit = "never")
  expect_identical(mock$calls$n, 0L)
  status <- stage_status_of(none)
  expect_identical(status[["run_record"]], "ok")
  expect_identical(
    unname(status[c("prior_predictive", "sbc", "recovery", "computation")]),
    rep("skipped", 4L)
  )
  expect_identical(none$headline$state, "incomplete")

  dir <- withr::local_tempdir()
  first <- mock_validation(small_validation_plan(), dir, validation_mock_fitter())
  same <- mock_validation(small_validation_plan(), dir, mock, refit = "never")
  expect_identical(stage_status_of(same)[["recovery"]], "ok")
  # a different plan is read as it is stored, with no refit, and marked
  # stale: it is not the new plan's result
  read <- mock_validation(small_validation_plan(reps = 5L), dir, mock,
    refit = "never"
  )
  expect_identical(mock$calls$n, 0L)
  status <- stage_status_of(read)
  expect_identical(status[["recovery"]], "stale")
  expect_identical(status[["prior_predictive"]], "ok")
  # the views read the stale grid, so their key differs too
  expect_identical(status[["computation"]], "stale")
  expect_match(
    read$stages$message[read$stages$stage == "recovery"], "other inputs"
  )
  expect_identical(max(attr(read$recovery, "cells")$replication), 2L)
  expect_identical(read$headline$state, "incomplete")
  # the stored plan is the one the results were made from
  expect_identical(readRDS(file.path(dir, "plan.rds"))$hash, first$plan$hash)
})

test_that("refit = 'always' reruns every stage and refits the prior fits", {
  skip_validation_run()
  dir <- withr::local_tempdir()
  plan <- small_validation_plan()
  mock_validation(plan, dir, validation_mock_fitter())
  mock <- validation_mock_fitter()
  again <- mock_validation(plan, dir, mock, refit = "always")
  expect_false(any(again$stages$resumed))
  stage <- call_stage(mock$calls)
  kind <- mock_calls_by_kind(mock$calls)
  expect_identical(sum(stage == "prior_predictive" & kind == "prior"), 2L)
  expect_identical(sum(stage == "sbc" & kind == "prior"), 1L)
  # the grid's cells are kept by their cache keys
  expect_identical(sum(stage == "recovery" & kind == "fit"), 0L)
})

# applicability and agreement --------------------------------------------

test_that("one subject-varying parameter runs no correlations", {
  skip_validation_run()
  result <- mock_validation(
    small_validation_plan(sds = c(kappa = 0.3)), withr::local_tempdir(),
    validation_mock_fitter()
  )
  status <- stage_status_of(result)
  expect_identical(status[["individual_differences"]], "not applicable")
  expect_null(attr(result$recovery, "correlations"))
  expect_null(result$individual_differences)
})

test_that("excluded stages leave the card incomplete", {
  skip_validation_run()
  mock <- validation_mock_fitter()
  result <- mock_validation(
    small_validation_plan(stages = "prior_predictive"),
    withr::local_tempdir(), mock
  )
  status <- stage_status_of(result)
  expect_identical(status[["prior_predictive"]], "ok")
  expect_identical(status[["sbc"]], "excluded")
  expect_identical(unique(call_stage(mock$calls)), "prior_predictive")
  expect_identical(result$headline$state, "incomplete")
  expect_match(result$headline$text, "Implementation \\(SBC\\)")
})

reference_table <- function() {
  tibble::tibble(
    term = c("kappa", "thetat"), estimate = c(0.1, -0.1),
    package = "mixtur", version = "1.2.3", call = "mixtur::fit_mixtur()",
    data_hash = "abc", date = "2026-10-24", source = "mixtur"
  )
}

test_that("agreement compares the largest design's first fit", {
  skip_validation_run()
  result <- mock_validation(
    small_validation_plan(reference = reference_table()),
    withr::local_tempdir(), validation_mock_fitter()
  )
  expect_identical(stage_status_of(result)[["agreement"]], "ok")
  expect_s3_class(result$agreement, "bmmtools_cross_check")
  expect_setequal(result$agreement$term, c("kappa", "thetat"))
  row <- result$verdicts[result$verdicts$stage == "agreement", ]
  expect_false(row$required)
  expect_true(is.na(row$pass))
  # the mock's estimates are 0 on the link scale
  expect_equal(row$value, 0.1)
  numbers <- result$numbers[
    result$numbers$stage == "agreement" & result$numbers$metric != "seconds",
  ]
  expect_setequal(unique(numbers$metric), c("estimate", "reference", "bias", "covered"))
})

test_that("agreement fails, alone, when the fit file is gone", {
  skip_validation_run()
  dir <- withr::local_tempdir()
  plan <- small_validation_plan(reference = reference_table())
  # run the grid, then delete its fits before agreement reads one
  mock_validation(
    validation_plan(
      plan$model,
      grid = plan$grid, reps = plan$reps, sbc = plan$sbc,
      prior_check = plan$prior_check, seed = plan$seed,
      stages = "recovery"
    ),
    dir, validation_mock_fitter()
  )
  cells <- list.files(
    file.path(dir, "recovery", "cells"), "^cell-[0-9]+-rep-[0-9]+\\.rds$",
    full.names = TRUE
  )
  expect_length(cells, 4L)
  unlink(cells)
  run <- collect_warnings(mock_validation(plan, dir, validation_mock_fitter()))
  expect_true(any(grepl("^Stage agreement failed", run$warnings)))
  result <- run$value
  expect_identical(stage_status_of(result)[["agreement"]], "failed")
  expect_match(
    result$stages$message[result$stages$stage == "agreement"], "is gone"
  )
  expect_identical(stage_status_of(result)[["recovery"]], "ok")
})

test_that("the ezdm entry runs through the grid with its correlation", {
  skip_validation_run()
  plan <- validation_plan(
    "ezdm",
    grid = data.frame(n_subjects = 5L, n_trials = 10L), reps = 2L,
    stages = c("recovery", "computation", "individual_differences"),
    seed = 3
  )
  mock <- validation_mock_fitter()
  result <- mock_validation(plan, withr::local_tempdir(), mock)
  status <- stage_status_of(result)
  expect_identical(status[["recovery"]], "ok")
  expect_identical(status[["individual_differences"]], "ok")
  expect_setequal(
    unique(result$recovery$term[result$recovery$level == "population"]),
    c("drift", "bound", "ndt")
  )
  truth <- result$individual_differences
  expect_equal(
    truth$true_value[truth$term == "bound__drift"], 0.4
  )
})

# card_numbers -------------------------------------------------------------

test_that("card_numbers is one long tibble over every stage that ran", {
  skip_validation_run()
  result <- mock_validation(
    small_validation_plan(), withr::local_tempdir(), validation_mock_fitter()
  )
  numbers <- card_numbers(result)
  expect_identical(
    names(numbers),
    c("stage", "condition", "level", "term", "metric", "value", "mcse")
  )
  expect_identical(numbers, result$numbers)
  expect_setequal(
    unique(numbers$stage),
    c(
      "run_record", "prior_predictive", "sbc", "recovery", "computation",
      "identifiability", "individual_differences",
      if (rlang::is_installed(c("loo", "priorsense"))) "posterior_checks"
    )
  )
  keys <- paste(
    numbers$stage, numbers$condition, numbers$level,
    numbers$term, numbers$metric
  )
  expect_false(anyDuplicated(keys) > 0L)
  # designs are labelled by their size, not by the grid's row number
  expect_setequal(
    unique(numbers$condition[
      numbers$stage == "recovery" & numbers$metric != "seconds"
    ]),
    c("5 x 10", "6 x 20", "from 20 trials", "all")
  )
  contraction <- numbers$value[
    numbers$stage == "identifiability" & numbers$metric == "contraction" &
      numbers$level == "population"
  ]
  expect_equal(unique(contraction), 0.75)
  rate <- numbers[numbers$stage == "computation" & numbers$condition == "all" &
    numbers$metric == "pass_rate", ]
  expect_identical(rate$value, 1)
  # four cells all converged: the rate (4 + 1) / (4 + 2) gives the error
  expect_equal(rate$mcse, sqrt(5 / 6 * 1 / 6 / 4))
  bias <- numbers[numbers$stage == "recovery" & numbers$metric == "bias", ]
  expect_false(anyNA(bias$mcse))
  floor <- numbers[numbers$stage == "prior_predictive" &
    numbers$metric == "floor_rate", ]
  expect_identical(floor$condition, c("default", "sbc"))
  q50 <- numbers[numbers$stage == "prior_predictive" & numbers$metric == "q50", ]
  expect_true(all(is.na(q50$mcse)))
  expect_error(card_numbers(list()), "validation result")
})

test_that("the MCSE helpers follow their closed forms", {
  expect_equal(rate_mcse(0.9, 10), sqrt(10 / 12 * 2 / 12 / 10))
  expect_gt(rate_mcse(1, 10), 0)
  expect_gt(rate_mcse(0, 10), 0)
  expect_true(is.na(rate_mcse(1.5, 10)))
  expect_true(is.na(rate_mcse(NA_real_, 10)))
  # an RMSE of 0.5 around a bias of 0.3 over 5 rows
  expect_equal(bias_mcse(0.3, 0.5, 5), sqrt((0.25 - 0.09) / 4))
  expect_true(is.na(bias_mcse(0.3, 0.5, 1)))
})

# verdicts and the headline -----------------------------------------------

# A mock result that is validated when nothing else fails: its SBC passes
# and the plan's two replications are judged
passing_result <- function(dir) {
  plan <- small_validation_plan(criteria = list(reps_min = 2))
  with_passing_sbc(mock_validation(plan, dir, validation_mock_fitter()))
}

test_that("a run in which every criterion holds is validated at its plan", {
  skip_validation_run()
  result <- passing_result(withr::local_tempdir())
  required <- result$verdicts$required & result$verdicts$status == "ok"
  expect_true(all(result$verdicts$pass[required]))
  headline <- validation_headline(result)
  expect_identical(headline$state, "validated")
  expect_identical(
    headline$text,
    sprintf("validated at plan 0.1.0 (hash %s)", substr(result$plan$hash, 1, 8))
  )
  # a stage that is not applicable (data requirements, without 50
  # subjects in the grid) does not count against it
  expect_false("data_requirements" %in% headline$stages)
})

test_that("the mock's SBC diagnostics leave it complete, not validated", {
  skip_validation_run()
  result <- mock_validation(
    small_validation_plan(), withr::local_tempdir(), validation_mock_fitter()
  )
  expect_identical(result$headline$state, "not validated")
  expect_identical(result$headline$stages, "sbc")
  expect_identical(
    result$headline$text, "complete, not validated (stages Implementation (SBC))"
  )
  # every one of the 5 mock fits fails its Rhat check, and 0.05 of 5 fits
  # allows none
  sbc <- result$verdicts[result$verdicts$stage == "sbc", ]
  expect_identical(nrow(sbc), 2L)
  expect_identical(sbc$value[[2L]], 1)
  expect_false(sbc$pass[[2L]])
  expect_identical(
    sbc$note[[2L]], "5 of 5 fits flagged; the plan allows up to 0.05 (0 of 5)"
  )
})

test_that("each criterion fails on a result that misses it", {
  skip_validation_run()
  result <- passing_result(withr::local_tempdir())

  high <- result
  pc <- high$prior_predictive
  pc$value[pc$prior == "sbc" & pc$statistic == "ceiling_rate"] <- 0.2
  high$prior_predictive <- pc
  row <- verdict_table(high)[verdict_table(high)$stage == "prior_predictive", ]
  expect_identical(row$value, 0.2)
  expect_false(row$pass)
  expect_match(row$criterion, "under the calibration's prior at most 0.1")

  low <- result
  rec <- low$recovery
  out <- rec$level == "population" & rec$term == "kappa" &
    rec$condition == "row-2"
  # coverage is computed from the interval: move it off the truth
  rec$ci_low[out] <- rec$true_value[out] + 1
  rec$ci_high[out] <- rec$true_value[out] + 2
  low$recovery <- rec
  row <- verdict_table(low)[verdict_table(low)$stage == "recovery", ][1L, ]
  # 2 of the 4 kappa intervals (2 designs x 2 replications) cover
  expect_identical(row$value, 0.5)
  expect_false(row$pass)
  expect_identical(row$note, "kappa: 2 of 4 covered, p = 0.014")

  flat <- result
  flat$identifiability$contraction <- -0.1
  rows <- verdict_table(flat)[verdict_table(flat)$stage == "identifiability", ]
  expect_identical(rows$pass, c(FALSE, TRUE))
  # identifiability is reported by default, and gates when the plan says so
  expect_identical(validation_headline(flat)$state, "validated")
  flat$plan$gating <- c(identifiability = TRUE)
  expect_identical(validation_headline(flat)$state, "not validated")
})

test_that("a criterion that cannot be evaluated is named, not failed", {
  skip_validation_run()
  result <- passing_result(withr::local_tempdir())
  pc <- result$prior_predictive
  pc$value[pc$statistic %in% c("floor_rate", "ceiling_rate")] <- NA_real_
  result$prior_predictive <- pc
  # the prior check is reported by default; here it gates
  result$plan$gating <- c(prior_predictive = TRUE)
  result$verdicts <- verdict_table(result)
  row <- result$verdicts[result$verdicts$stage == "prior_predictive", ]
  expect_true(is.na(row$pass))
  expect_match(row$note, "no floor or ceiling")
  headline <- validation_headline(result)
  # D80: "validated" needs every required criterion met, so one that
  # could not be evaluated withholds it
  expect_identical(headline$state, "not judged")
  expect_identical(headline$stages, "prior_predictive")
  expect_identical(headline$text, "complete, not judged (stages Prior predictive)")
})

test_that("coverage is pooled across designs and judged by a binomial test", {
  criteria <- default_validation_criteria()
  expect_identical(criteria$coverage_alpha, 0.05)
  rows <- tibble::tibble(
    term = rep(c("a", "b"), each = 3L), condition = rep(c("x", "y", "z"), 2L),
    coverage = c(0.8, 0.9, 1, 1, 1, 1), n_replications = 10L
  )
  # a: 27 of 30, pbinom(27, 30, 0.95) = 0.188 > 0.05 / 2; the per-cell
  # bar of 0.881 would have failed design x
  out <- coverage_verdict("text", rows, "condition", criteria, "none")
  expect_true(out$pass)
  expect_identical(out$value, 0.9)
  expect_true(is.na(out$note))

  rows$coverage[1:3] <- c(0.6, 0.7, 0.8)
  out <- coverage_verdict("text", rows, "condition", criteria, "none")
  expect_false(out$pass)
  expect_identical(out$value, 0.7)
  expect_identical(out$note, "a: 21 of 30 covered, p = 1.07e-05")

  # the correction is over parameters: 25 of 30 (p = 0.0156) fails one
  # parameter at 0.05 and passes among four at 0.05 / 4 = 0.0125
  one <- tibble::tibble(
    term = "a", condition = c("x", "y", "z"),
    coverage = c(0.8, 0.8, 0.9), n_replications = 10L
  )
  passes <- function(rows) {
    coverage_verdict("text", rows, "condition", criteria, "none")$pass
  }
  expect_false(passes(one))
  four <- dplyr::bind_rows(one, tibble::tibble(
    term = rep(c("b", "c", "d"), each = 3L), condition = "x", coverage = 1,
    n_replications = 10L
  ))
  expect_true(passes(four))
  criteria$coverage_alpha <- 0.2
  expect_false(passes(four))

  # a design without coverage leaves the pool
  gap <- one
  gap$coverage[[1L]] <- NA
  out <- coverage_verdict("text", gap, "condition", criteria, "none")
  expect_identical(out$value, 0.85)
  empty <- coverage_verdict("text", rows[0, ], "condition", criteria, "none")
  expect_true(is.na(empty$pass))
  expect_identical(empty$note, "none")
})

test_that("the coverage criterion is stated as the pooled test", {
  criteria <- default_validation_criteria()
  text <- stage_criterion_text("recovery", NULL, criteria)
  expect_identical(
    text,
    paste(
      "95% interval coverage of every population parameter, pooled across",
      "designs, not below 0.95 by a one-sided binomial test at 0.05 divided",
      "by the number of parameters"
    )
  )
  expect_match(
    stage_criterion_text("individual_differences", NULL, criteria),
    "every generating correlation, pooled across designs"
  )
})

# compare_validations ------------------------------------------------------

test_that("a run compared with itself moved nowhere", {
  skip_validation_run()
  dir <- withr::local_tempdir()
  result <- mock_validation(small_validation_plan(), dir, validation_mock_fitter())
  changes <- compare_validations(result, result)
  expect_identical(
    names(changes),
    c(
      "stage", "condition", "level", "term", "metric", "old", "new", "diff",
      "mcse_old", "mcse_new", "moved"
    )
  )
  expect_false(any(changes$moved, na.rm = TRUE))
  expect_identical(nrow(changes), nrow(result$numbers))
  expect_identical(attr(changes, "old_bmm"), attr(changes, "new_bmm"))
  # a path and a directory are read as the result
  from_dir <- compare_validations(dir, file.path(dir, "result.rds"))
  expect_identical(from_dir$moved, changes$moved)
})

test_that("moved uses the MCSE where both runs have one, else a tolerance", {
  numbers <- tibble::tibble(
    stage = "recovery", condition = "20 x 30", level = "population",
    term = c("kappa", "kappa", "kappa", "kappa"),
    metric = c("coverage", "rmse", "seconds", "bias"),
    value = c(0.9, 0.2, 10, 0.05), mcse = c(0.095, NA, NA, 0.01)
  )
  later <- numbers
  later$value <- c(0.8, 0.21, 99, 0.2)
  changes <- compare_validations(numbers, later)
  moved <- stats::setNames(changes$moved, changes$metric)
  # 0.1 < 2 * sqrt(2) * 0.095
  expect_false(moved[["coverage"]])
  # no MCSE and the default tolerance of 0: any change moves
  expect_true(moved[["rmse"]])
  # timings never move
  expect_false(moved[["seconds"]])
  # 0.15 > 2 * sqrt(2) * 0.01
  expect_true(moved[["bias"]])
  expect_equal(changes$diff, later$value - numbers$value)

  added <- dplyr::bind_rows(later, tibble::tibble(
    stage = "sbc", condition = NA, level = NA, term = NA,
    metric = "n_fits", value = 100, mcse = NA
  ))
  changes <- compare_validations(numbers, added)
  expect_true(is.na(changes$moved[changes$metric == "n_fits"]))
  expect_identical(attr(changes, "n_compared"), 4L)
  expect_error(compare_validations(numbers[1:3], later), "lacks the column")
  expect_error(compare_validations(1, later), "validation result")
})

test_that("previous makes the changes of a run", {
  skip_validation_run()
  dir <- withr::local_tempdir()
  plan <- small_validation_plan()
  mock_validation(plan, dir, validation_mock_fitter())
  later <- mock_validation(plan, dir, validation_mock_fitter(),
    previous = file.path(dir, "result.rds")
  )
  expect_false(is.null(later$changes))
  expect_false(any(later$changes$moved, na.rm = TRUE))
  expect_identical(attr(later$changes, "new_bmm"), as.character(utils::packageVersion("bmm")))
  first <- mock_validation(plan, withr::local_tempdir(), validation_mock_fitter())
  expect_null(first$changes)
})

# arguments and printing --------------------------------------------------

test_that("run_validation checks its arguments", {
  skip_validation_run()
  plan <- small_validation_plan()
  dir <- withr::local_tempdir()
  expect_error(run_validation(list(), dir), "must be a validation plan")
  expect_error(run_validation(plan, c("a", "b")), "single path")
  expect_error(run_validation(plan, dir, .fitter = 1), "must be a function")
  expect_error(
    run_validation(plan, dir, NULL, "on_change", NULL, 3),
    "must be named"
  )
  expect_error(
    run_validation(plan, dir, previous = file.path(dir, "none.rds")),
    "does not exist"
  )
  other <- withr::local_tempfile(fileext = ".rds")
  saveRDS(list(), other)
  expect_error(run_validation(plan, dir, previous = other), "not a validation result")
})

# workers ------------------------------------------------------------------

test_that("workers is checked before anything is written", {
  skip_validation_run()
  plan <- small_validation_plan()
  for (bad in list(0, -1, 1.5, "x", NA, 1e10)) {
    dir <- file.path(withr::local_tempdir(), "run")
    expect_error(
      run_validation(plan, dir, workers = bad),
      "`workers` must be `NULL`, a whole number from 1 to",
      fixed = TRUE
    )
    expect_false(dir.exists(dir))
  }
  # a count is no longer refused: the call goes on to its next check
  expect_error(
    run_validation(plan, withr::local_tempdir(), workers = 2, .fitter = 1),
    "must be a function"
  )
  # every seed a worker's fit is derived from must be a single number
  unseeded <- plan
  unseeded$seeds[["sbc"]] <- NA_real_
  dir <- file.path(withr::local_tempdir(), "run")
  expect_error(
    run_validation(unseeded, dir, workers = 2),
    "`workers` needs a single number as `seed`.",
    fixed = TRUE
  )
  expect_false(dir.exists(dir))
})

# What a validation run produced, minus what no two runs share
validation_outputs <- function(result, dir) {
  hashes <- stored_stage_hashes(dir, result$stages$stage)
  recovery <- as.data.frame(result$recovery)
  recovery <- recovery[!grepl("elapsed|seconds", names(recovery))]
  list(
    hashes = hashes,
    status = result$stages$status,
    ranks = result$sbc$stats,
    recovery = recovery,
    # a stage's time and a fit's time are no two runs' alike
    numbers = result$numbers[
      !grepl("seconds", result$numbers$metric), ,
      drop = FALSE
    ],
    verdicts = result$verdicts,
    headline = result$headline
  )
}

test_that("a run on workers is the run without them, stage for stage", {
  skip_validation_run()
  skip_on_cran()
  skip_if_not_installed("future")
  skip_if_not_installed("parallelly")
  plan <- small_validation_plan()
  sequential_dir <- withr::local_tempdir()
  sequential <- mock_validation(
    plan, sequential_dir, validation_mock_fitter()
  )
  local_test_plan(2L)
  dir <- withr::local_tempdir()
  parallel <- mock_validation(
    plan, dir, validation_mock_fitter(),
    workers = "plan"
  )
  expect_true(all(parallel$stages$status %in% c(
    "ok", "not built", "not applicable", "excluded"
  )))
  expect_false(anyNA(validation_outputs(parallel, dir)$hashes[
    parallel$stages$status == "ok" & parallel$stages$stage != "run_record"
  ]))
  expect_identical(
    validation_outputs(parallel, dir),
    validation_outputs(sequential, sequential_dir)
  )
  # the SBC ranks and the recovery estimates are not constant
  expect_gt(length(unique(parallel$sbc$stats$rank)), 1L)
  expect_gt(length(unique(parallel$recovery$estimate)), 1L)
  # the recovery cells ran on the workers the run set
  grid <- attr(parallel$recovery, "run_info")
  expect_identical(grid$backend, "cluster")
  expect_identical(grid$workers, 2L)

  # the run record: as asked at the start, as used at the end
  info <- parallel$run_info
  expect_identical(info$backend, c("cluster", "cluster"))
  expect_identical(info$workers, c(2L, 2L))
  expect_match(info$process_mark, "^BMMTOOLS[0-9]+_[0-9]+$")
  expect_identical(info$process_mark[[1L]], info$process_mark[[2L]])
  expect_identical(grid$process_mark, info$process_mark[[1L]])
  expect_identical(readRDS(file.path(dir, "run-info.rds")), info)
  seq_info <- sequential$run_info
  expect_identical(seq_info$backend, c("sequential", "sequential"))
  expect_identical(seq_info$workers, c(1L, 1L))

  # a rerun reads every stage and uses no worker
  again <- mock_validation(
    plan, dir, validation_mock_fitter(),
    workers = "plan"
  )
  read <- again$stages$status == "ok" & again$stages$stage != "run_record"
  expect_true(all(again$stages$resumed[read]))
  expect_identical(again$run_info$workers, c(2L, 0L))
  expect_identical(
    validation_outputs(again, dir)$hashes,
    validation_outputs(parallel, dir)$hashes
  )
})

test_that("a validation whose stages are all read starts no worker", {
  skip_validation_run()
  skip_on_cran()
  skip_if_not_installed("future")
  plan <- small_validation_plan()
  dir <- withr::local_tempdir()
  mock_validation(plan, dir, validation_mock_fitter())
  old <- future::plan()
  again <- mock_validation(plan, dir, validation_mock_fitter(), workers = 2)
  read <- again$stages$status == "ok" & again$stages$stage != "run_record"
  expect_true(all(again$stages$resumed[read]))
  expect_identical(again$run_info$backend, c("multisession", "multisession"))
  expect_identical(again$run_info$workers, c(2L, 0L))
  expect_identical(future::plan(), old)
})

test_that("print shows the headline and every stage", {
  skip_validation_run()
  result <- mock_validation(
    small_validation_plan(), withr::local_tempdir(), validation_mock_fitter()
  )
  lines <- format(result)
  expect_match(lines[[1L]], "mixture2p: complete, not validated")
  expect_match(lines[[2L]], "^Plan 0.1.0 \\(hash [0-9a-f]{8}\\), bmm ")
  expect_length(lines, 2L + 11L)
  expect_true(any(
    grepl("data_requirements +not applicable .*50 subjects", lines)
  ))
  expect_true(any(grepl("model_recovery +not built .*not run \\(#6\\)", lines)))
  expect_output(print(result), "<bmmtools validation>")
})

# data requirements (D83, amended 2026-10-25) -------------------------------

test_that("data requirements reads off r_low at 0.70, 0.80 and 0.90", {
  skip_validation_run()
  dir <- withr::local_tempdir()
  # thetat is measured more precisely: its r_low is 0.96 at 10 trials
  result <- mock_validation(
    readoff_validation_plan(), dir,
    validation_mock_fitter(subject_noise = c(kappa = 1.34, thetat = 0.5))
  )
  expect_identical(stage_status_of(result)[["data_requirements"]], "ok")

  x <- result$data_requirements
  expect_setequal(unique(x$term), c("kappa", "thetat"))
  expect_identical(unique(x$n_subjects), 8L)
  smallest_of <- function(term) {
    at <- x$term == term
    stats::setNames(as.double(x$smallest[at]), x$threshold[at])
  }
  expect_identical(smallest_of("kappa"), c("0.7" = 10, "0.8" = 20, "0.9" = 40))
  expect_identical(smallest_of("thetat"), c("0.7" = 10, "0.8" = 10, "0.9" = 10))
  expect_identical(
    x$status[x$term == "kappa"],
    c("met at the grid's smallest design", "met", "met")
  )

  numbers <- result$numbers[
    result$numbers$stage == "data_requirements" &
      result$numbers$metric != "seconds",
  ]
  expect_setequal(
    unique(numbers$metric),
    c("n_trials_at_r_low_0.7", "n_trials_at_r_low_0.8", "n_trials_at_r_low_0.9")
  )
  expect_identical(unique(numbers$condition), "8 subjects")
  expect_identical(unique(numbers$level), "subject")
  expect_true(all(is.na(numbers$mcse)))
  # the answer is the largest read-off over the subject-varying terms
  all_terms <- numbers[numbers$term == "all", ]
  expect_identical(
    stats::setNames(all_terms$value, all_terms$metric),
    c(
      n_trials_at_r_low_0.7 = 10, n_trials_at_r_low_0.8 = 20,
      n_trials_at_r_low_0.9 = 40
    )[all_terms$metric]
  )

  verdicts <- result$verdicts[result$verdicts$stage == "data_requirements", ]
  expect_identical(nrow(verdicts), 2L)
  expect_match(verdicts$criterion[[1L]], "r_low >= 0.8", fixed = TRUE)
  expect_match(verdicts$criterion[[1L]], "8 subjects", fixed = TRUE)
  expect_identical(verdicts$value[[1L]], 20)
  expect_true(verdicts$pass[[1L]])
  expect_match(verdicts$criterion[[2L]], "pooled", fixed = TRUE)
  expect_true(verdicts$pass[[2L]])
  expect_false("data_requirements" %in% result$headline$stages)
})

test_that("data requirements fails a parameter that never reaches the bar", {
  skip_validation_run()
  dir <- withr::local_tempdir()
  # the mock's r_low peaks at 0.93
  result <- mock_validation(
    readoff_validation_plan(
      criteria = list(read_off_r_low = 0.95),
      gating = c(data_requirements = TRUE)
    ), dir,
    validation_mock_fitter()
  )
  x <- result$data_requirements
  expect_setequal(x$threshold, c(0.7, 0.9, 0.95))
  expect_identical(
    unique(x$status[x$threshold == 0.95]), "not reached in this grid"
  )
  verdicts <- result$verdicts[result$verdicts$stage == "data_requirements", ]
  expect_match(verdicts$criterion[[1L]], "r_low >= 0.95", fixed = TRUE)
  expect_identical(verdicts$value[[1L]], NA_real_)
  expect_false(verdicts$pass[[1L]])
  expect_match(verdicts$note[[1L]], "kappa: not reached in this grid")
  expect_match(verdicts$note[[1L]], "thetat: not reached in this grid")
  expect_identical(result$headline$state, "not validated")
  expect_true("data_requirements" %in% result$headline$stages)
  numbers <- result$numbers[
    result$numbers$stage == "data_requirements" &
      result$numbers$term %in% "all",
  ]
  expect_identical(
    numbers$value[numbers$metric == "n_trials_at_r_low_0.95"], NA_real_
  )
  expect_identical(numbers$value[numbers$metric == "n_trials_at_r_low_0.9"], 40)
})

test_that("data requirements judges coverage by the pooled test", {
  skip_validation_run()
  dir <- withr::local_tempdir()
  result <- mock_validation(
    readoff_validation_plan(gating = c(data_requirements = TRUE)), dir,
    validation_mock_fitter(population_miss = TRUE)
  )
  verdicts <- result$verdicts[result$verdicts$stage == "data_requirements", ]
  # the read-off is on r_low alone; the coverage leg fails on its own
  expect_true(verdicts$pass[[1L]])
  expect_identical(verdicts$value[[1L]], 20)
  expect_false(verdicts$pass[[2L]])
  expect_match(verdicts$note[[2L]], "kappa: 0 of 8 covered")
  recovery <- result$verdicts[result$verdicts$stage == "recovery", ]
  expect_identical(verdicts$value[[2L]], recovery$value[[1L]])
  expect_true("data_requirements" %in% result$headline$stages)
})

test_that("a new read-off bar reruns data requirements and reads the grid", {
  skip_validation_run()
  dir <- withr::local_tempdir()
  mock <- validation_mock_fitter()
  mock_validation(readoff_validation_plan(), dir, mock)
  n <- mock$calls$n
  again <- mock_validation(
    readoff_validation_plan(criteria = list(read_off_r_low = 0.7)), dir, mock
  )
  expect_identical(mock$calls$n, n)
  resumed <- stats::setNames(again$stages$resumed, again$stages$stage)
  expect_true(resumed[["recovery"]])
  expect_false(resumed[["data_requirements"]])
  verdicts <- again$verdicts[again$verdicts$stage == "data_requirements", ]
  expect_identical(verdicts$value[[1L]], 10)
})

test_that("data requirements lists a parameter it could not score", {
  skip_validation_run()
  dir <- withr::local_tempdir()
  result <- mock_validation(
    readoff_validation_plan(), dir,
    validation_mock_fitter(flat_terms = "thetat")
  )
  x <- result$data_requirements
  expect_setequal(unique(x$term), c("kappa", "thetat"))
  expect_identical(
    unique(x$status[x$term == "thetat"]),
    "not scored: no person-level correlation"
  )
  expect_identical(unique(x$n_subjects), 8L)
  verdicts <- result$verdicts[result$verdicts$stage == "data_requirements", ]
  # every subject-varying parameter, or the read-off is not judged
  expect_identical(verdicts$pass[[1L]], NA)
  expect_identical(verdicts$value[[1L]], NA_real_)
  expect_match(verdicts$note[[1L]], "thetat: not scored")
  # not judged withholds "validated"; the mock's SBC already fails it,
  # so the headline names the failed stages
  expect_false(identical(result$headline$state, "validated"))
})

test_that("a read-off that reaches its bar in one run only has moved", {
  row <- function(value, metric = "n_trials_at_r_low_0.8") {
    tibble::tibble(
      stage = "data_requirements", condition = "50 subjects",
      level = "subject", term = "all", metric = metric, value = value,
      mcse = NA_real_
    )
  }
  lost <- compare_validations(row(40), row(NA_real_))
  expect_true(lost$moved)
  expect_identical(attr(lost, "n_compared"), 1L)
  expect_true(compare_validations(row(NA_real_), row(40))$moved)
  expect_false(compare_validations(row(NA_real_), row(NA_real_))$moved)
  # a number of one run only is still not a move
  added <- compare_validations(row(40), row(40, "n_trials_at_r_low_0.95"))
  expect_identical(added$moved, c(NA, NA))
  expect_identical(attr(lost, "mcse_multiplier"), 2)
})

test_that("verdicts of a plan stored before a criterion existed", {
  skip_validation_run()
  result <- mock_validation(
    readoff_validation_plan(), withr::local_tempdir(),
    validation_mock_fitter()
  )
  old <- result
  old$plan$criteria[c("coverage_alpha", "read_off_r_low")] <- NULL
  verdicts <- verdict_table(old)
  expect_identical(verdicts, result$verdicts)
})

# posterior checks ----------------------------------------------------------

test_that("only the posterior checks key on loo and priorsense", {
  skip_if_not_installed("bmm")
  plan <- small_validation_plan()
  stages <- validation_stage_table()$stage
  others <- setdiff(stages, "posterior_checks")
  keys <- function(plan) {
    vapply(stages, function(s) stage_input_hash(plan, s, list()), character(1))
  }
  base <- keys(plan)
  # a plan whose posterior checks are not built, as every plan made before
  # the stage existed: the other stages' keys do not read the stage table,
  # the plan's hash does
  old <- plan
  at <- old$stages$stage == "posterior_checks"
  old$stages$status[at] <- "not built"
  old$stages$reason[at] <- "not run"
  expect_identical(keys(old)[others], base[others])
  expect_false(identical(plan_hash(old), plan$hash))

  real <- package_version_string
  for (pkg in c("loo", "priorsense")) {
    moved <- with_mocked_bindings(
      keys(plan),
      package_version_string = function(p) {
        if (identical(p, pkg)) "99.0.0" else real(p)
      }
    )
    expect_false(
      identical(moved[["posterior_checks"]], base[["posterior_checks"]]),
      label = pkg
    )
    expect_identical(moved[others], base[others], label = pkg)
  }
  # its seed is an input of its own key only
  seeded <- plan
  seeded$seeds[["posterior_checks"]] <- 99
  reseeded <- keys(seeded)
  expect_false(identical(
    reseeded[["posterior_checks"]], base[["posterior_checks"]]
  ))
  expect_identical(reseeded[others], base[others])
})

test_that("the posterior checks run on one stored fit per design", {
  skip_validation_run()
  skip_if_not_installed("loo")
  skip_if_not_installed("priorsense")
  result <- mock_validation(
    small_validation_plan(), withr::local_tempdir(), validation_mock_fitter()
  )
  expect_identical(stage_status_of(result)[["posterior_checks"]], "ok")
  x <- result$posterior_checks
  expect_named(x, c("loo", "sensitivity", "pp"))
  # the first replication of each design, the smaller design first
  expect_identical(x$loo$condition, c("5 x 10", "6 x 20"))
  expect_identical(x$loo$replication, c(1L, 1L))
  expect_identical(x$loo$n_subjects, c(5L, 6L))
  # check_loo_valfit(): ten observations per subject
  expect_identical(x$loo$n_obs, c(50L, 60L))
  expect_true(all(is.na(x$loo$note)))
  expect_identical(
    names(x$loo),
    c(
      "condition", "replication", "n_subjects", "elpd", "se_elpd", "p_loo",
      "looic", "n_obs", "ndraws", "k_threshold", "n_k_high", "share_k_high",
      "max_k", "note"
    )
  )
  # kappa and thetat at each design
  expect_identical(nrow(x$sensitivity), 4L)
  expect_identical(
    names(x$sensitivity),
    c(
      "condition", "replication", "term", "prior_sensitivity",
      "likelihood_sensitivity", "diagnosis", "note"
    )
  )
  expect_identical(x$pp$observable, c("y", "y"))
  expect_identical(
    unique(x$pp$note), "ppp() is not available for this model."
  )
  expect_named(attr(x, "software"), c("loo", "priorsense", "bmm"))
})

test_that("a check that fails on one fit leaves a note, not a failed stage", {
  skip_validation_run()
  skip_if_not_installed("loo")
  skip_if_not_installed("priorsense")
  local_failing_loo(6L)
  result <- mock_validation(
    small_validation_plan(), withr::local_tempdir(), validation_mock_fitter()
  )
  expect_identical(stage_status_of(result)[["posterior_checks"]], "ok")
  loo <- result$posterior_checks$loo
  failed <- loo$condition == "6 x 20"
  expect_match(loo$note[failed], "could not find function")
  expect_true(is.na(loo$share_k_high[failed]))
  expect_true(is.na(loo$note[!failed]))
  expect_true(all(is.na(result$posterior_checks$sensitivity$note)))
  numbers <- result$numbers[result$numbers$stage == "posterior_checks", ]
  # the failed fit gives no loo number; its sensitivity rows still do
  expect_false(any(
    numbers$condition == "6 x 20" & numbers$metric == "share_k_high"
  ))
  expect_true(any(
    numbers$condition == "6 x 20" & numbers$metric == "prior_sensitivity"
  ))
})

test_that("a new loo reruns the posterior checks, not the grid", {
  skip_validation_run()
  skip_if_not_installed("loo")
  skip_if_not_installed("priorsense")
  dir <- withr::local_tempdir()
  plan <- small_validation_plan()
  first <- mock_validation(plan, dir, validation_mock_fitter())
  # with every stored fit gone, the rerun stage has nothing to read
  unlink(attr(first$recovery, "cells")$file)
  real <- package_version_string
  local_mocked_bindings(package_version_string = function(pkg) {
    if (identical(pkg, "loo")) "99.0.0" else real(pkg)
  })
  mock <- validation_mock_fitter()
  run <- collect_warnings(mock_validation(plan, dir, mock))
  again <- run$value
  expect_identical(mock$calls$n, 0L)
  resumed <- stats::setNames(again$stages$resumed, again$stages$stage)
  expect_true(resumed[["recovery"]])
  expect_identical(stage_status_of(again)[["posterior_checks"]], "failed")
  expect_identical(
    again$stages$message[again$stages$stage == "posterior_checks"],
    "No fitted cell of the recovery grid could be read."
  )
  expect_true(any(grepl("posterior_checks", run$warnings)))
  # not required, so the headline is the one the other stages give
  expect_identical(again$headline$state, first$headline$state)
})

test_that("the posterior checks fail as a stage without loo or priorsense", {
  skip_validation_run()
  plan <- small_validation_plan()
  # stands in for a library without priorsense; other packages pass
  local_mocked_bindings(
    check_installed = function(pkg, reason = NULL, ...) {
      if ("priorsense" %in% pkg) {
        cli::cli_abort("The package \"priorsense\" is required {reason}")
      }
      invisible(NULL)
    },
    .package = "rlang"
  )
  run <- collect_warnings(
    mock_validation(plan, withr::local_tempdir(), validation_mock_fitter())
  )
  result <- run$value
  expect_identical(stage_status_of(result)[["posterior_checks"]], "failed")
  expect_match(
    result$stages$message[result$stages$stage == "posterior_checks"],
    "\"priorsense\" is required to run the posterior checks of a validation",
    fixed = TRUE
  )
  expect_identical(stage_status_of(result)[["recovery"]], "ok")
  expect_null(result$posterior_checks)
})

#' A posterior-checks result of two replications per design, built by hand
#' @noRd
two_replication_checks <- function() {
  list(
    loo = tibble::tibble(
      condition = c("5 x 10", "5 x 10", "6 x 20", "6 x 20"),
      replication = c(1L, 2L, 1L, 2L), n_subjects = c(5L, 5L, 6L, 6L),
      elpd = -1, se_elpd = 1, p_loo = 1, looic = 2,
      n_obs = c(50L, 50L, 60L, 60L), ndraws = 1000L, k_threshold = 0.667,
      n_k_high = c(5L, 15L, 0L, NA), share_k_high = c(0.1, 0.3, 0, NA),
      max_k = c(0.9, 0.75, 0.5, NA),
      note = c(NA, NA, NA, "could not find function")
    ),
    sensitivity = structure(
      tibble::tibble(
        condition = c("5 x 10", "5 x 10", "6 x 20", "6 x 20"),
        replication = c(1L, 2L, 1L, 2L),
        term = "b_kappa_Intercept",
        prior_sensitivity = c(0.06, 0.07, 0.01, 0.03),
        likelihood_sensitivity = c(0.2, 0.01, 0.1, 0.1),
        # both replications of 5 x 10 flag the same parameter
        diagnosis = c(
          "potential prior-likelihood conflict",
          "potential strong prior / weak likelihood", "-", "-"
        ),
        note = NA_character_
      ),
      threshold = 0.05
    ),
    pp = tibble::tibble(
      condition = c("5 x 10", "5 x 10", "5 x 10", "5 x 10", "6 x 20"),
      replication = c(1L, 1L, 2L, 2L, 1L),
      observable = "n",
      statistic = c("T1", "T2", "T1", "T2", NA),
      observed = 1, replicated = 1,
      ppp = c(0.4, 0.6, 0.2, NA, NA),
      ndraws = 100L, source = "bmm::ppp", note = NA_character_
    )
  )
}

test_that("the posterior checks' numbers and verdicts take the worst fit", {
  skip_validation_run()
  result <- mock_validation(
    small_validation_plan(), withr::local_tempdir(), validation_mock_fitter()
  )
  result$posterior_checks <- two_replication_checks()
  numbers <- card_numbers(result)
  numbers <- numbers[numbers$stage == "posterior_checks", ]
  value <- function(condition, term, metric) {
    at <- numbers$condition == condition & numbers$metric == metric &
      (if (is.na(term)) is.na(numbers$term) else numbers$term %in% term)
    numbers$value[at]
  }
  # 5 x 10: replication 2 has the larger share, 0.3, and brings its max k
  expect_identical(value("5 x 10", NA, "share_k_high"), 0.3)
  expect_identical(value("5 x 10", NA, "max_k"), 0.75)
  expect_identical(value("5 x 10", NA, "n_k_high"), 15)
  # 6 x 20: the failed replication adds nothing
  expect_identical(value("6 x 20", NA, "share_k_high"), 0)
  # the largest sensitivity of each kind over the replications
  expect_identical(
    value("5 x 10", "b_kappa_Intercept", "prior_sensitivity"), 0.07
  )
  expect_identical(
    value("5 x 10", "b_kappa_Intercept", "likelihood_sensitivity"), 0.2
  )
  # the smallest p-value, and none where no replication has one
  expect_identical(value("5 x 10", "n:T1", "ppp"), 0.2)
  expect_identical(value("5 x 10", "n:T2", "ppp"), 0.6)
  expect_false(any(numbers$condition == "6 x 20" & numbers$metric == "ppp"))
  expect_true(all(is.na(numbers$mcse)))

  verdicts <- verdict_table(result)
  rows <- verdicts[verdicts$stage == "posterior_checks", ]
  expect_identical(rows$pass, rep(NA, 3L))
  expect_false(any(rows$gates))
  # the largest share, one flagged parameter-design though two of its rows
  # are flagged, the smallest p-value
  expect_identical(rows$value, c(0.3, 1, 0.2))
  expect_identical(
    rows$criterion,
    c(
      paste(
        "reported, not judged: largest share of observations with Pareto k",
        "above loo's threshold"
      ),
      paste(
        "reported, not judged: number of parameters priorsense flags,",
        "counted once per design (prior sensitivity at least its threshold",
        "of 0.05)"
      ),
      paste(
        "reported, not judged: smallest posterior predictive p-value from",
        "bmm::ppp()"
      )
    )
  )
})

test_that("posterior checks gate the headline only when the plan says so", {
  skip_validation_run()
  result <- passing_result(withr::local_tempdir())
  expect_identical(validation_headline(result)$state, "validated")
  gated <- result
  gated$plan$gating <- c(posterior_checks = TRUE)
  gated$verdicts <- verdict_table(gated)
  headline <- validation_headline(gated)
  expect_identical(headline$state, "not judged")
  expect_identical(headline$stages, "posterior_checks")
})

test_that("a stage that did not run states the three posterior checks", {
  text <- stage_criterion_text(
    "posterior_checks", NULL, default_validation_criteria()
  )
  expect_match(text, "^reported, not judged: largest share of observations")
  expect_match(text, "priorsense flags", fixed = TRUE)
  expect_match(text, "bmm::ppp()", fixed = TRUE)
})

test_that("failed SBC fits do not make uniform ranks leave the ECDF band", {
  skip_if_not_installed("SBC")
  withr::local_seed(101)
  n_sims <- 200L
  max_rank <- 199L
  # each variable's ranks are a permutation of 0..max_rank less the ranks of
  # the failed simulations, within n_failed / N of the uniform ECDF, so no
  # variable can sit outside a 95% band
  stats_for <- function(n_failed) {
    kept <- seq_len(n_sims - n_failed)
    do.call(rbind, lapply(paste0("v", 1:8), function(v) {
      data.frame(
        sim_id = kept, variable = v,
        rank = sample(0:max_rank)[kept], max_rank = max_rank
      )
    }))
  }
  for (n_failed in c(0L, 1L, 3L)) {
    results <- structure(
      list(stats = stats_for(n_failed)),
      class = "SBC_results", bmmtools_sbc = list(n_sims = n_sims)
    )
    stored <- structure(
      list(
        plan = list(criteria = list()),
        stages = tibble::tibble(
          stage = "sbc", title = "SBC", required = TRUE, status = "ok",
          message = NA_character_
        ),
        sbc = results
      ),
      class = "bmmtools_validation"
    )
    band_row <- verdict_table(stored)[1L, ]
    expect_match(band_row$criterion, "ECDF band", info = n_failed)
    expect_identical(band_row$value, 0, info = paste(n_failed, "failed"))
    expect_true(band_row$pass, info = paste(n_failed, "failed"))
  }
})
