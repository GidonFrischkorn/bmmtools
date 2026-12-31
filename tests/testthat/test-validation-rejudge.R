# rejudge_validation(): a stored result judged again by the installed
# bmmtools, from its stored stages, without a fit.

derived_fields <- c(
  "reference_trials", "numbers", "guidance", "verdicts", "headline"
)

# what the run stored and re-judging must leave as it is: the plan, the
# run record and every stage's result; the stage table has tests of its own
kept_fields <- function(result) {
  setdiff(
    names(result), c(derived_fields, "judged_by", "run_headline", "stages")
  )
}

# A result as a bmmtools without these stages stores it: the plan names each
# of them "not built", with the issue that will build it, and the run has
# nothing for them
without_stages <- function(result, stages) {
  not_built <- function(rows) {
    at <- rows$stage %in% stages
    rows$status[at] <- "not built"
    rows$issue[at] <- 99L
    rows$reason[at] <- "not run yet"
    rows
  }
  result$plan$stages <- not_built(result$plan$stages)
  result$stages <- not_built(result$stages)
  at <- result$stages$stage %in% stages
  result$stages$message[at] <- "not run yet"
  result$stages$seconds[at] <- NA
  result[stages] <- NULL
  result
}

stored_card <- function(model) {
  path <- test_path("..", "..", "vignettes", "articles", "assets", "cards")
  path <- file.path(path, paste0(model, ".rds"))
  skip_if_not(file.exists(path), "the stored cards are not in this checkout")
  readRDS(path)
}

test_that("rejudge_validation() checks its argument", {
  expect_error(rejudge_validation(NULL), "not `NULL`")
  expect_error(rejudge_validation(1), "validation result")
  expect_error(
    rejudge_validation(file.path(tempdir(), "no-such-result.rds")),
    "does not exist"
  )
})

test_that("re-judging restores what a run reads off its stages", {
  skip_validation_run()
  dir <- withr::local_tempdir()
  mock <- validation_mock_fitter()
  fresh <- mock_validation(small_validation_plan(), dir, mock)
  # a run records no judge of its own
  expect_false("judged_by" %in% names(fresh))
  fits <- mock$calls$n

  stripped <- fresh
  for (field in derived_fields) stripped[[field]] <- NULL
  out <- rejudge_validation(stripped)
  expect_identical(mock$calls$n, fits)
  for (field in names(fresh)) {
    expect_identical(out[[field]], fresh[[field]], info = field)
  }
  # stripped of its headline, the input has none to keep
  expect_setequal(names(out), c(names(fresh), "judged_by"))
  expect_identical(
    out$judged_by, as.character(utils::packageVersion("bmmtools"))
  )
})

test_that("re-judging keeps the headline the run was given, once", {
  skip_validation_run()
  dir <- withr::local_tempdir()
  fresh <- mock_validation(
    small_validation_plan(), dir, validation_mock_fitter()
  )
  expect_false("run_headline" %in% names(fresh))
  headline <- function(text) {
    list(state = "not validated", stages = "sbc", text = text)
  }

  # judged for the first time: the headline it came with
  given <- fresh
  given$headline <- headline("the run's")
  once <- rejudge_validation(given)
  # judged for a second time, under a headline unlike both others
  between <- once
  between$headline <- headline("the first judgement's")
  # judged and saved without the run's headline, which is then not known
  unknown <- fresh
  unknown$judged_by <- "0.3.0"

  cases <- list(
    first = list(input = given, kept = headline("the run's")),
    second = list(input = between, kept = headline("the run's")),
    unknown = list(input = unknown, kept = NULL)
  )
  for (case in names(cases)) {
    out <- rejudge_validation(cases[[case]]$input)
    expect_identical(out[["run_headline"]], cases[[case]]$kept, info = case)
    expect_identical(out$headline, fresh$headline, info = case)
  }
})

test_that("a stored criterion or an installed default judges again, no fit", {
  skip_validation_run()
  dir <- withr::local_tempdir()
  mock <- validation_mock_fitter()
  fresh <- mock_validation(small_validation_plan(), dir, mock)
  fits <- mock$calls$n
  bias_row <- function(result) {
    result$verdicts[result$verdicts$stage == "recovery", ][3L, ]
  }
  expect_true(bias_row(fresh)$pass)

  by_plan <- fresh
  by_plan$plan$criteria$bias_z_max <- 0.1
  by_plan <- rejudge_validation(by_plan)

  local_mocked_bindings(unstored_criteria_defaults = function() {
    list(
      sbc_flagged_fits_max = 0.05, sbc_diagnostics_source = "sbc",
      bias_z_max = 0.1, subject_coverage_min = 0.90, reps_min = 10
    )
  })
  by_default <- rejudge_validation(fresh)

  expect_identical(mock$calls$n, fits)
  # the mock's kappa z is (0 - log(8)) / 5 at every design, beyond 0.1
  for (case in list(by_plan = by_plan, by_default = by_default)) {
    row <- bias_row(case)
    expect_false(row$pass)
    expect_equal(row$value, log(8) / 5)
    expect_identical(case$headline$state, "not validated")
  }
})

test_that("the object, its result.rds and its directory re-judge alike", {
  skip_validation_run()
  dir <- withr::local_tempdir()
  fresh <- mock_validation(
    small_validation_plan(), dir, validation_mock_fitter()
  )
  inputs <- list(
    object = fresh,
    file = file.path(dir, "result.rds"),
    directory = dir
  )
  outs <- lapply(inputs, rejudge_validation)
  for (form in c("file", "directory")) {
    expect_identical(outs[[form]], outs$object, info = form)
  }

  # nothing in the run directory is read again
  unlink(dir, recursive = TRUE)
  expect_false(dir.exists(dir))
  expect_identical(rejudge_validation(fresh), outs$object)
})

test_that("a failure while re-judging is an error, not a headline", {
  skip_validation_run()
  dir <- withr::local_tempdir()
  fresh <- mock_validation(
    small_validation_plan(), dir, validation_mock_fitter()
  )
  broken <- fresh
  # a reference design the grid does not have: the grid holds 10 and 20
  broken$plan$reference_trials <- 999L
  error <- expect_error(rejudge_validation(broken), "could not be judged again")
  # the whole printed condition, every cause in its chain included
  text <- paste(format(error, backtrace = FALSE), collapse = "\n")
  cause <- error
  while (!is.null(cause$parent)) {
    cause <- cause$parent
    text <- paste(text, conditionMessage(cause), sep = "\n")
  }
  expect_no_match(text, "incomplete")
  expect_match(text, "`result`", fixed = TRUE)
  expect_match(text, "999", fixed = TRUE)
  expect_match(text, "unchanged", fixed = TRUE)
  # no function a user cannot call is named
  named <- regmatches(text, gregexpr("`[A-Za-z_.][A-Za-z0-9_.]*\\(\\)`", text))
  named <- gsub("[`()]", "", named[[1L]])
  internal <- setdiff(
    ls(asNamespace("bmmtools"), all.names = TRUE),
    c(getNamespaceExports("bmmtools"), "rejudge_validation")
  )
  expect_identical(intersect(named, internal), character())
})

test_that("re-judging keeps `changes` and replaces a stale reference design", {
  skip_validation_run()
  dir <- withr::local_tempdir()
  plan <- small_validation_plan()
  mock_validation(plan, dir, validation_mock_fitter())
  later <- mock_validation(
    plan, dir, validation_mock_fitter(),
    previous = file.path(dir, "result.rds")
  )
  expect_false(is.null(later$changes))
  expect_identical(rejudge_validation(later)$changes, later$changes)

  # the grid's numbers of trials are 10 and 20, and the plan sets none, so
  # the reference design is 20; a stored 10 is not the plan's
  stale <- later
  stale$reference_trials <- 10L
  expect_identical(rejudge_validation(stale)$reference_trials, 20L)
})

test_that("the stored cards re-judge to the reading's verdicts", {
  # values by the independent computation of the reading: coverage counts
  # of the SD intervals, the largest mean z from 100 trials upward, the
  # smallest mean subject coverage, and the fits that pass Rhat and
  # divergences from 100 trials upward
  cases <- tibble::tribble(
    ~model, ~state, ~stages, ~sd_covered, ~z, ~z_term, ~subject, ~subject_term,
    "ezdm", "validated", character(), 53L, 0.223, "drift", 0.9307, "bound",
    "mixture2p", "not validated", "sbc", 56L, 0.140, "thetat", 0.9313, "kappa"
  )
  for (i in seq_len(nrow(cases))) {
    case <- cases[i, ]
    stored <- stored_card(case$model)
    out <- rejudge_validation(stored)
    info <- case$model

    for (field in kept_fields(stored)) {
      expect_identical(out[[field]], stored[[field]], info = paste(info, field))
    }
    expect_identical(out$headline$state, case$state, info = info)
    expect_identical(out$headline$stages, case$stages[[1L]], info = info)

    recovery <- out$verdicts[out$verdicts$stage == "recovery", ]
    expect_equal(recovery$value[[2L]], case$sd_covered / 60, info = info)
    numbers <- out$numbers
    z <- numbers[
      numbers$stage == "recovery" & numbers$level == "population" &
        numbers$metric == "z_mean" & numbers$condition == "from 100 trials",
    ]
    expect_identical(z$term[which.max(abs(z$value))], case$z_term, info = info)
    expect_equal(round(recovery$value[[3L]], 3L), case$z, info = info)
    subject <- numbers[
      numbers$stage == "recovery" & numbers$level == "subject" &
        numbers$metric == "coverage" & numbers$condition == "all",
    ]
    expect_identical(
      subject$term[which.min(subject$value)], case$subject_term,
      info = info
    )
    expect_equal(round(recovery$value[[4L]], 4L), case$subject, info = info)
    computation <- out$verdicts[out$verdicts$stage == "computation", ]
    expect_identical(computation$value, 1, info = info)
    expect_match(computation$note, "^40 of 40 fits", info = info)

    # the full guidance, with nothing left to say about an older result
    expect_no_message(guidance <- card_guidance(out))
    expect_identical(guidance, out$guidance, info = info)
    expect_identical(out$reference_trials, 100L, info = info)
  }
})

test_that("a re-judged stored card labels ezdm's bound at 50 x 30 limited", {
  out <- rejudge_validation(stored_card("ezdm"))
  guidance <- out$guidance
  at <- guidance$metric == "r_median" & guidance$condition == "50 x 30" &
    guidance$term == "bound"
  # the median of the ten per-fit r, by an independent script: 0.79985
  expect_equal(guidance$value[at], 0.79985, tolerance = 1e-4)
  expect_identical(guidance$label[at], "limited")
})

test_that("a stage newer than the run is not run, and only its row moves", {
  # bmmtools 0.3.0 made both cards; it had no posterior checks, and no
  # bmmtools has model recovery
  why <- "the run by bmmtools 0.3.0 had no such stage"
  for (model in c("ezdm", "mixture2p")) {
    stored <- stored_card(model)
    at <- stored$stages$stage == "posterior_checks"
    expect_identical(stored$stages$status[at], "not built", info = model)
    out <- rejudge_validation(stored)

    expected <- stored$stages
    expected$status[at] <- "not run"
    expected$issue[at] <- NA_integer_
    expected$reason[at] <- why
    expected$message[at] <- why
    expect_identical(out$stages, expected, info = model)
    other <- out$stages$stage == "model_recovery"
    expect_identical(out$stages$status[other], "not built", info = model)

    row <- out$verdicts[out$verdicts$stage == "posterior_checks", ]
    expect_identical(row$status, "not run", info = model)
    expect_identical(row$pass, NA, info = model)
    expect_identical(row$note, why, info = model)
    expect_match(
      format(out), paste0("posterior_checks +not run +", why, "$"),
      all = FALSE, info = model
    )

    # judged a second time it is the same result
    expect_identical(rejudge_validation(out), out, info = model)
    # nothing moved, and a stage without a result has no number to compare
    changes <- compare_validations(stored, out)
    expect_false(any(changes$moved, na.rm = TRUE), info = model)
    expect_false("posterior_checks" %in% changes$stage, info = model)
  }
})

test_that("a run without a recorded version still says why it had no stage", {
  skip_validation_run()
  fresh <- mock_validation(
    small_validation_plan(), withr::local_tempdir(), validation_mock_fitter()
  )
  old <- without_stages(fresh, "posterior_checks")
  unknown <- "the run by the bmmtools that made this result had no such stage"
  missing <- absent <- named <- old
  missing$run_info$bmmtools_version <- NA_character_
  absent$run_info$bmmtools_version <- NULL
  named$run_info$bmmtools_version <- "0.2.0"
  cases <- list(
    missing = list(result = missing, why = unknown),
    absent = list(result = absent, why = unknown),
    named = list(
      result = named, why = "the run by bmmtools 0.2.0 had no such stage"
    )
  )
  for (case in names(cases)) {
    stages <- rejudge_validation(cases[[case]]$result)$stages
    row <- stages[stages$stage == "posterior_checks", ]
    expect_identical(row$status, "not run", info = case)
    expect_identical(row$reason, cases[[case]]$why, info = case)
    expect_identical(row$message, cases[[case]]$why, info = case)
  }
})

test_that("a stage the run did not have leaves the headline to the others", {
  skip_validation_run()
  # with its SBC made to pass and two replications judged, every criterion of
  # the mock run holds; without that its SBC fails
  plan <- small_validation_plan(criteria = list(reps_min = 2))
  failing <- mock_validation(
    plan, withr::local_tempdir(), validation_mock_fitter()
  )
  results <- list(
    validated = with_passing_sbc(failing), `not validated` = failing
  )
  # a required stage whose verdicts gate by default, and one that is not
  # required and that the plan lets gate
  gating <- list(
    computation = NULL, posterior_checks = c(posterior_checks = TRUE)
  )
  for (stage in names(gating)) {
    for (state in names(results)) {
      info <- paste(stage, state)
      old <- without_stages(results[[state]], stage)
      old$plan$gating <- gating[[stage]]
      out <- rejudge_validation(old)
      row <- out$verdicts[out$verdicts$stage == stage, ]
      expect_identical(row$status, "not run", info = info)
      expect_true(row$gates, info = info)
      expect_identical(out$headline$state, state, info = info)
      expect_false(stage %in% out$headline$stages, info = info)
    }
  }
})

test_that("a run goes on from a re-judged result in its directory", {
  skip_validation_run()
  skip_if_not_installed("loo")
  skip_if_not_installed("priorsense")
  dir <- withr::local_tempdir()
  mock <- validation_mock_fitter()
  plan <- small_validation_plan()
  old_plan <- plan
  at <- old_plan$stages$stage == "posterior_checks"
  old_plan$stages$status[at] <- "not built"
  old_plan$stages$reason[at] <- "not run yet"
  old <- mock_validation(old_plan, dir, mock)
  fits <- mock$calls$n
  judged <- rejudge_validation(old)
  expect_identical(judged$stages$status[at], "not run")

  # the old plan still leaves the stage out, whatever result.rds says; a plan
  # made again runs it on the stored fits
  cases <- list(
    old = list(plan = old_plan, status = "not built"),
    new = list(plan = plan, status = "ok")
  )
  for (case in names(cases)) {
    # every run writes its own result.rds, so each case starts from this one
    saveRDS(judged, file.path(dir, "result.rds"))
    again <- mock_validation(cases[[case]]$plan, dir, mock, previous = dir)
    expect_identical(mock$calls$n, fits, info = case)
    status <- again$stages$status
    expect_identical(status[at], cases[[case]]$status, info = case)
    expect_identical(status[!at], old$stages$status[!at], info = case)
    ran <- old$stages$status == "ok" & old$stages$stage != "run_record"
    expect_true(all(again$stages$resumed[ran]), info = case)
    expect_identical(again$headline$state, old$headline$state, info = case)
    expect_false(any(again$changes$moved, na.rm = TRUE), info = case)
  }
})
