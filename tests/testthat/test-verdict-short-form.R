# The short form of a verdict: `label`, `needed` and `shown` beside the sentence
# of the criterion, as a card's tables print them.

# The read-off plan with these criteria, run against the mock: four designs at
# 10, 20 and 40 trials, so the reference design is 20 trials
short_form_run <- function(criteria) {
  mock_validation(
    readoff_validation_plan(criteria = criteria),
    withr::local_tempdir(), validation_mock_fitter()
  )
}

test_that("every judged criterion has a short form with the plan's bars", {
  skip_validation_run()
  result <- short_form_run(list(
    prior_bound_rate_max = 0.2, sbc_flagged_fits_max = 0.125,
    coverage_level = 0.9, convergence_rate_min = 0.8, bias_z_max = 0.7,
    subject_coverage_min = 0.85, reps_min = 2, contraction_min = 0.1,
    z_mean_max = 1.5, read_off_r_low = 0.7
  ))
  contained <- "Intervals that contain the true value:"
  coverage <- "not reliably below 90%"
  # the largest design of the plan is 8 subjects by 40 trials
  expected <- tibble::tribble(
    ~stage, ~label, ~needed,
    "prior_predictive", "Simulated data at the floor or ceiling of the scale",
    "at most 20%",
    "sbc", "Parameters outside the expected range", "none",
    "sbc", "Fits with a failed convergence check", "at most 12.5%",
    "recovery", paste(contained, "population means"), coverage,
    "recovery", paste(contained, "between-subject SDs"), coverage,
    "recovery", "Largest average error, in posterior SDs (20 trials and more)",
    "at most 0.7",
    "recovery", paste(contained, "individual subjects"), "at least 85%",
    "recovery", "Simulated data sets per design", "at least 2",
    "computation",
    "Fits within the Rhat and divergence limits (20 trials and more)",
    "at least 80%",
    "identifiability",
    "How much the data narrow the prior (largest design, 8 \u00d7 40)",
    "above 0.1",
    "identifiability",
    "Largest average error, in posterior SDs (largest design, 8 \u00d7 40)",
    "at most 1.5",
    "individual_differences", paste(contained, "correlations"), coverage,
    "data_requirements",
    paste(
      "Trials per person from which the lower limit of r is at least 0.7 (8",
      "subjects)"
    ),
    "reached in the grid",
    "data_requirements", paste(contained, "population means"), coverage
  )
  verdicts <- verdict_table(result)
  judged <- verdicts[verdicts$stage %in% expected$stage, ]
  expect_identical(judged[names(expected)], expected)

  # a value is shown in the unit of its bar
  shares <- grepl("%", judged$needed, fixed = TRUE)
  expect_identical(grepl("^[0-9.]+%$", judged$shown), shares)
  shown <- as.numeric(sub("%", "", judged$shown[shares], fixed = TRUE)) / 100
  expect_equal(shown, judged$value[shares], tolerance = 0.005)
  expect_match(judged$shown[[2L]], "^[0-9]+ of 4$")

  # a stage that reports without judging says so in place of a bar
  reported <- verdicts[verdicts$stage == "posterior_checks", ]
  expect_identical(unique(reported$needed), "reported, not judged")
  expect_false(anyNA(reported$label))
})

test_that("a value beside its bar is not rounded to the other side of it", {
  skip_validation_run()
  result <- short_form_run(list())
  # four of the six fits at the reference design and above pass
  cells <- attr(result$recovery, "cells")
  above <- which(cells$n_trials >= 20)
  expect_length(above, 6L)
  cells$max_rhat[above] <- c(1, 1, 1, 1, 2, 2)
  attr(result$recovery, "cells") <- cells
  # the largest average error of the mock's population parameters
  bias <- function(verdicts) {
    rows <- verdicts[verdicts$stage == "recovery", ]
    rows[grepl("z-score", rows$criterion), ]
  }
  error <- bias(verdict_table(result))$value
  expect_equal(error, 0.4158883, tolerance = 1e-6)

  cases <- list(
    # 2 / 3 misses 0.667, to which it rounds, and meets 0.6666
    list("convergence_rate_min", 0.667, FALSE, "66.67%", "at least 66.7%"),
    list("convergence_rate_min", 0.6666, TRUE, "66.7%", "at least 66.66%"),
    list("bias_z_max", 0.4159, TRUE, "0.41589", "at most 0.4159"),
    list("bias_z_max", 0.4158, FALSE, "0.416", "at most 0.4158")
  )
  for (case in cases) {
    judged <- result
    judged$plan$criteria[[case[[1L]]]] <- case[[2L]]
    verdicts <- verdict_table(judged)
    row <- if (case[[1L]] == "bias_z_max") {
      bias(verdicts)
    } else {
      verdicts[verdicts$stage == "computation", ]
    }
    expect_identical(
      list(row$pass, row$shown, row$needed), case[3:5],
      info = paste(case[[1L]], case[[2L]])
    )
  }
})

test_that("a read-off no design reaches is not a number", {
  skip_validation_run()
  verdicts <- verdict_table(short_form_run(list(read_off_r_low = 0.95)))
  row <- verdicts[verdicts$stage == "data_requirements", ][1L, ]
  expect_identical(row$value, NA_real_)
  expect_false(row$pass)
  expect_identical(row$shown, "not reached")
})
