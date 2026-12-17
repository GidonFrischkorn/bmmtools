# #63, item 1: a per-fit SBC tolerance, criteria$sbc_flagged_fits_max.
# Nothing here fits: the plans are stand-ins and the SBC results are
# constructed.

# the SBC tolerance: validation and keys ---------------------------------

test_that("sbc_flagged_fits_max is a single share between 0 and 1", {
  for (bad in list("a", NA_real_, c(0.1, 0.2))) {
    expect_error(
      validation_plan(gating_model(),
        criteria = list(sbc_flagged_fits_max = bad), seed = 1
      ),
      "single number"
    )
  }
  for (bad in c(-0.01, 1.5)) {
    expect_error(
      validation_plan(gating_model(),
        criteria = list(sbc_flagged_fits_max = bad), seed = 1
      ),
      "between 0 and 1"
    )
  }
  expect_no_error(validation_plan(gating_model(),
    criteria = list(sbc_flagged_fits_max = 1), seed = 1
  ))
  # the stored defaults leave it out: a plan stores it only when it differs
  expect_null(default_validation_criteria()$sbc_flagged_fits_max)
})

test_that("the recovery criteria refuse values outside their range", {
  cases <- list(
    list(criteria = list(bias_z_max = -0.1), error = "at least 0, not -0.1"),
    list(criteria = list(bias_z_max = 0), error = NULL),
    list(criteria = list(reps_min = 0), error = "whole number of at least 1"),
    list(criteria = list(reps_min = 1.5), error = "whole number .* not 1.5"),
    list(criteria = list(reps_min = 1), error = NULL),
    list(
      criteria = list(subject_coverage_min = -0.1),
      error = "between 0 and 1, not -0.1"
    ),
    list(
      criteria = list(subject_coverage_min = 1.1),
      error = "between 0 and 1, not 1.1"
    ),
    list(criteria = list(subject_coverage_min = 0), error = NULL),
    list(criteria = list(subject_coverage_min = 1), error = NULL)
  )
  for (case in cases) {
    label <- paste0(names(case$criteria), " = ", case$criteria[[1L]])
    call <- function() {
      validation_plan(gating_model(), criteria = case$criteria, seed = 1)
    }
    if (is.null(case$error)) {
      outcome <- tryCatch(
        {
          call()
          "accepted"
        },
        error = conditionMessage
      )
      expect_identical(outcome, "accepted", info = label)
    } else {
      expect_error(call(), case$error, info = label)
    }
  }
})

test_that("the tolerance moves the plan's hash and no stage's key", {
  plan <- validation_plan(gating_model(), seed = 1)
  # absent means 0.05, and a plan that gives 0.05 is the plan that gives
  # nothing
  expect_null(plan$criteria$sbc_flagged_fits_max)
  expect_identical(plan_criteria(plan)$sbc_flagged_fits_max, 0.05)
  default <- validation_plan(gating_model(),
    criteria = list(sbc_flagged_fits_max = 0.05), seed = 1
  )
  expect_null(default$criteria$sbc_flagged_fits_max)
  expect_identical(default$hash, plan$hash)
  strict <- validation_plan(gating_model(),
    criteria = list(sbc_flagged_fits_max = 0), seed = 1
  )
  expect_identical(strict$criteria$sbc_flagged_fits_max, 0)
  expect_false(identical(strict$hash, plan$hash))
  # not SBC's key (it is a criterion, not a setting of the calibration),
  # and not the data requirements key, which reads its own two criteria
  expect_identical(all_stage_keys(strict), all_stage_keys(plan))
  # the control: a criterion the read-off reads moves its key, only it
  bar <- validation_plan(gating_model(),
    criteria = list(read_off_r_low = 0.7), seed = 1
  )
  moved <- all_stage_keys(bar) != all_stage_keys(plan)
  expect_identical(names(moved)[moved], "data_requirements")
})

# the SBC tolerance: the verdict -----------------------------------------

#' A stored SBC result with these per-fit diagnostics, and bmmtools'
#' record of them under the bars 1.05 and 0.5
#' @noRd
sbc_with_fits <- function(max_rhat, min_ess_to_rank) {
  fits <- data.frame(max_rhat = max_rhat, min_ess_to_rank = min_ess_to_rank)
  sbc <- list(default_diagnostics = fits)
  attr(sbc, "bmmtools_sbc") <- list(diagnostics = list(
    n_fits = nrow(fits), rhat_max = 1.05, ess_to_rank_min = 0.5,
    n_high_rhat = sum(fits$max_rhat > 1.05, na.rm = TRUE),
    n_low_ess_to_rank = sum(fits$min_ess_to_rank < 0.5, na.rm = TRUE),
    n_missing = sum(is.na(fits$max_rhat) | is.na(fits$min_ess_to_rank))
  ))
  list(sbc = sbc)
}

#' The fits row of the SBC verdict under a tolerance
#' @noRd
fits_row <- function(result, tolerated) {
  criteria <- default_validation_criteria()
  criteria$sbc_flagged_fits_max <- tolerated
  verdict_sbc(result, criteria)[2L, ]
}

test_that("the tolerance passes iff the share of flagged fits is within it", {
  # 20 fits: fit 1 fails Rhat and rank ESS (two checks, one fit), fit 2
  # has no Rhat; the other 18 pass. Flagged: 2 of 20, a share of 0.10;
  # counted by checks it would be 3 (0.15)
  rhat <- c(1.2, NA, rep(1.01, 18L))
  ess <- c(0.3, 0.9, rep(0.9, 18L))
  result <- sbc_with_fits(rhat, ess)
  at <- fits_row(result, 0.10)
  expect_identical(at$value, 2 / 20)
  expect_true(at$pass) # the boundary: 2 / 20 == 0.10 passes
  expect_identical(
    at$note, "2 of 20 fits flagged; the plan allows up to 0.1 (2 of 20)"
  )
  expect_match(at$criterion, "a fit that fails two checks counts once")
  expect_false(fits_row(result, 0.05)$pass) # allows 1 of 20
  expect_false(fits_row(result, 0.099)$pass)
  expect_true(fits_row(result, 0.15)$pass)
  # a share whose product with n is not exact in floating point: 0.29 *
  # 100 is 28.999..., which still allows 29 fits
  many <- sbc_with_fits(c(rep(1.2, 29L), rep(1, 71L)), rep(0.9, 100L))
  expect_true(fits_row(many, 0.29)$pass)
  expect_false(fits_row(many, 0.28)$pass)
  # every fit flagged passes only at 1
  all_bad <- sbc_with_fits(rep(1.2, 4L), rep(0.9, 4L))
  expect_true(fits_row(all_bad, 1)$pass)
  expect_false(fits_row(all_bad, 0.75)$pass)
})

test_that("a tolerance of 0 judges as before: any failed check fails", {
  result <- sbc_with_fits(c(1.2, NA, rep(1.01, 18L)), rep(0.9, 20L))
  criteria <- default_validation_criteria()
  criteria$sbc_flagged_fits_max <- 0
  row <- verdict_sbc(result, criteria)[2L, ]
  # the row of 0.3.x: the number of failed checks, no fit tolerated
  expect_identical(row$value, 2)
  expect_false(row$pass)
  expect_match(row$criterion, "counts failed checks, not fits", fixed = TRUE)
  expect_true(is.na(row$note))
  clean <- sbc_with_fits(rep(1.01, 5L), rep(0.9, 5L))
  expect_true(verdict_sbc(clean, criteria)$pass[[2L]])
  # criteria without it are judged at the default 0.05: 2 of the 20 fits
  # are flagged (Rhat 1.2, a missing Rhat), and 0.05 of 20 allows 1
  before <- criteria[setdiff(names(criteria), "sbc_flagged_fits_max")]
  row <- verdict_sbc(result, before)[2L, ]
  expect_identical(row$value, 0.1)
  expect_false(row$pass)
  expect_identical(
    row$note, "2 of 20 fits flagged; the plan allows up to 0.05 (1 of 20)"
  )
  # 1 of 20, the most the default allows, passes
  one <- sbc_with_fits(c(1.2, rep(1.01, 19L)), rep(0.9, 20L))
  expect_true(verdict_sbc(one, before)$pass[[2L]])
})

test_that("without per-fit diagnostics a tolerance is not judged", {
  result <- sbc_with_fits(c(1.2, 1.01), c(0.9, 0.9))
  result$sbc$default_diagnostics <- NULL
  row <- fits_row(result, 0.5)
  expect_true(is.na(row$pass))
  expect_identical(row$note, "not judged: no per-fit SBC diagnostics")
})

# the source of the per-fit checks: validation and keys -------------------

test_that("sbc_diagnostics_source is \"sbc\" or \"chains\"", {
  for (bad in list("x", NA_character_, 1, c("sbc", "chains"), NULL)) {
    expect_error(
      validation_plan(gating_model(),
        criteria = list(sbc_diagnostics_source = bad), seed = 1
      ),
      "\"sbc\" or \"chains\"",
      fixed = TRUE, info = deparse(bad)
    )
  }
  # a string other than the two is named
  expect_error(
    validation_plan(gating_model(),
      criteria = list(sbc_diagnostics_source = "pooled"), seed = 1
    ),
    "\"pooled\"",
    fixed = TRUE
  )
  expect_error(
    validation_plan(gating_model(),
      criteria = list(sbc_diagnostic_source = "chains"), seed = 1
    ),
    "has no criterion"
  )
  expect_null(default_validation_criteria()$sbc_diagnostics_source)
})

test_that("the source moves the plan's hash under chains and no stage's key", {
  plan <- validation_plan(gating_model(), seed = 1)
  expect_null(plan$criteria$sbc_diagnostics_source)
  # the default given is the plan that gives nothing
  sbc <- validation_plan(gating_model(),
    criteria = list(sbc_diagnostics_source = "sbc"), seed = 1
  )
  expect_null(sbc$criteria$sbc_diagnostics_source)
  expect_identical(sbc$hash, plan$hash)
  expect_identical(all_stage_keys(sbc), all_stage_keys(plan))
  chains <- validation_plan(gating_model(),
    criteria = list(sbc_diagnostics_source = "chains"), seed = 1
  )
  expect_identical(chains$criteria$sbc_diagnostics_source, "chains")
  expect_false(identical(chains$hash, plan$hash))
  # no stage reruns, SBC's included: the per-chain values are recorded
  # whatever the source, and the data requirements read the other criteria
  expect_identical(all_stage_keys(chains), all_stage_keys(plan))
  both <- validation_plan(gating_model(),
    criteria = list(
      sbc_diagnostics_source = "chains", sbc_flagged_fits_max = 0.05
    ),
    seed = 1
  )
  expect_identical(all_stage_keys(both), all_stage_keys(plan))
})

# the source of the per-fit checks: the verdict ---------------------------

# A stored SBC result of 20 fits whose SBC table flags none and whose
# per-chain table flags three: fit 1 past both bars, fit 2 past the Rhat
# bar, fit 3 past the rank ESS bar. Four failed checks, three fits.
sbc_two_sources <- function() {
  result <- sbc_with_fits(rep(1.01, 20L), rep(0.9, 20L))
  attr(result$sbc, "bmmtools_sbc")$chains <- tibble::tibble(
    sim_id = 1:20,
    max_rhat = c(1.2, 1.1, rep(1.01, 18L)),
    min_ess_bulk = 400,
    min_ess_tail = c(60, 180, 40, rep(180, 17L)),
    min_ess_to_rank = c(60, 180, 40, rep(180, 17L)) / 200
  )
  result
}

# The SBC checks row under a source and a tolerance
checks_row <- function(result, source, tolerated) {
  criteria <- default_validation_criteria()
  criteria$sbc_flagged_fits_max <- tolerated
  criteria$sbc_diagnostics_source <- source
  verdict_sbc(result, criteria)[2L, ]
}

test_that("the source is the only thing that changes the checks row", {
  result <- sbc_two_sources()
  cases <- tibble::tribble(
    ~source, ~tolerated, ~value, ~pass, ~note,
    "sbc", 0, 0, TRUE, NA,
    "chains", 0, 4, FALSE, NA,
    "sbc", 0.1, 0, TRUE,
    "0 of 20 fits flagged; the plan allows up to 0.1 (2 of 20)",
    "chains", 0.1, 3 / 20, FALSE,
    "3 of 20 fits flagged; the plan allows up to 0.1 (2 of 20)"
  )
  for (i in seq_len(nrow(cases))) {
    case <- cases[i, ]
    label <- paste(case$source, case$tolerated)
    row <- checks_row(result, case$source, case$tolerated)
    expect_identical(row$value, case$value, info = label)
    expect_identical(row$pass, case$pass, info = label)
    expect_identical(row$note, case$note, info = label)
  }
})

test_that("chains on a calibration stored without them is not judged", {
  result <- sbc_with_fits(c(1.2, rep(1.01, 9L)), rep(0.9, 10L))
  for (tolerated in c(0, 0.1)) {
    row <- checks_row(result, "chains", tolerated)
    expect_true(is.na(row$pass), info = tolerated)
    expect_true(is.na(row$value), info = tolerated)
    expect_identical(
      row$note,
      paste(
        "not judged: the stored calibration has no per-chain diagnostics;",
        "rerun its stage"
      ),
      info = tolerated
    )
  }
})

test_that("chains without bmmtools' record is not judged for that cause", {
  no_record <- sbc_with_fits(c(1.2, rep(1.01, 9L)), rep(0.9, 10L))
  attr(no_record$sbc, "bmmtools_sbc") <- NULL
  no_bars <- sbc_with_fits(c(1.2, rep(1.01, 9L)), rep(0.9, 10L))
  attr(no_bars$sbc, "bmmtools_sbc")$diagnostics$rhat_max <- NULL
  cases <- tibble::tribble(
    ~tolerated, ~note,
    0, "not judged: no SBC diagnostics",
    0.1, "not judged: no per-fit SBC diagnostics"
  )
  for (result in list(no_record = no_record, no_bars = no_bars)) {
    for (i in seq_len(nrow(cases))) {
      row <- checks_row(result, "chains", cases$tolerated[[i]])
      expect_true(is.na(row$pass), info = cases$tolerated[[i]])
      expect_identical(row$note, cases$note[[i]], info = cases$tolerated[[i]])
    }
  }
})

test_that("both rows of the checks say whose Rhat and ESS they read", {
  result <- sbc_two_sources()
  phrases <- c(
    sbc = "SBC's Rhat and ESS of each fit's draws taken as one chain",
    chains = "Rhat and ESS over each fit's chains"
  )
  for (source in names(phrases)) {
    for (tolerated in c(0, 0.1)) {
      row <- checks_row(result, source, tolerated)
      expect_match(
        row$criterion, phrases[[source]],
        fixed = TRUE, info = paste(source, tolerated)
      )
    }
  }
  # a plan that never set the source reads SBC's, and says so
  criteria <- default_validation_criteria()
  expect_match(
    verdict_sbc(result, criteria)$criterion[[2L]], phrases[["sbc"]],
    fixed = TRUE
  )
})

test_that("the card's numbers gain the per-chain counts under chains only", {
  result_under <- function(source) {
    structure(
      list(
        plan = list(criteria = list(sbc_diagnostics_source = source)),
        sbc = sbc_two_sources()$sbc,
        stages = tibble::tibble(stage = "sbc", seconds = NA_real_)
      ),
      class = "bmmtools_validation"
    )
  }
  counts <- c("n_fits", "n_high_rhat", "n_low_ess_to_rank", "n_missing")
  per_chain <- c(
    "n_high_rhat_chains", "n_low_ess_to_rank_chains", "n_missing_chains"
  )

  sbc <- card_numbers(result_under(NULL))
  expect_identical(sbc$metric, counts)
  expect_identical(sbc$value, c(20, 0, 0, 0))

  chains <- card_numbers(result_under("chains"))
  expect_identical(chains$metric, c(counts, per_chain))
  expect_identical(chains$value, c(20, 0, 0, 0, 2, 2, 0))

  # a calibration stored without them has the rows, without values
  stored <- result_under("chains")
  attr(stored$sbc, "bmmtools_sbc")$chains <- NULL
  missing <- card_numbers(stored)
  expect_identical(missing$metric, c(counts, per_chain))
  expect_true(all(is.na(missing$value[missing$metric %in% per_chain])))
})
