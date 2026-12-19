# rejudge_validation(): a stored result judged again by the installed
# bmmtools, from its stored stages, without a fit.

derived_fields <- c(
  "reference_trials", "numbers", "guidance", "verdicts", "headline"
)

# what the run stored and re-judging must leave as it is: the plan, the
# run record, the stage table and every stage's result
kept_fields <- function(result) {
  setdiff(names(result), c(derived_fields, "judged_by"))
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
  expect_setequal(names(out), c(names(fresh), "judged_by"))
  expect_identical(
    out$judged_by, as.character(utils::packageVersion("bmmtools"))
  )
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
