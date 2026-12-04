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
  # absent means 0: the stored defaults leave it out
  expect_null(default_validation_criteria()$sbc_flagged_fits_max)
})

test_that("the tolerance moves the plan's hash and no stage's key", {
  plan <- validation_plan(gating_model(), seed = 1)
  # absent means 0, and a plan that gives 0 is the plan that gives nothing
  expect_null(plan$criteria$sbc_flagged_fits_max)
  zero <- validation_plan(gating_model(),
    criteria = list(sbc_flagged_fits_max = 0), seed = 1
  )
  expect_null(zero$criteria$sbc_flagged_fits_max)
  expect_identical(zero$hash, plan$hash)
  tolerant <- validation_plan(gating_model(),
    criteria = list(sbc_flagged_fits_max = 0.05), seed = 1
  )
  expect_identical(tolerant$criteria$sbc_flagged_fits_max, 0.05)
  expect_false(identical(tolerant$hash, plan$hash))
  # not SBC's key (it is a criterion, not a setting of the calibration),
  # and not the data requirements key, which reads the other criteria
  expect_identical(all_stage_keys(tolerant), all_stage_keys(plan))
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

test_that("the default 0 judges as before: any failed check fails", {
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
  # a plan stored before the criterion existed is judged by the default
  before <- criteria[setdiff(names(criteria), "sbc_flagged_fits_max")]
  expect_identical(verdict_sbc(result, before)[2L, ], row)
})

test_that("without per-fit diagnostics a tolerance is not judged", {
  result <- sbc_with_fits(c(1.2, 1.01), c(0.9, 0.9))
  result$sbc$default_diagnostics <- NULL
  row <- fits_row(result, 0.5)
  expect_true(is.na(row$pass))
  expect_identical(row$note, "not judged: no per-fit SBC diagnostics")
})
