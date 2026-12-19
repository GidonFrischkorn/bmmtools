# What sbc() and a validation record about the generator they used, and
# sbc() over a model bmm's simulate_data() simulates. Needs the SBC package,
# and no sampler: the fitter is a mock.

# Prior draws under the model's own free parameters: the link-scale values of
# `pars` with a little spread, and positive group SDs.
route_prior_draws <- function(model, pars, group = "id", n_draws = 60L) {
  free <- model_parameters(model, names(pars))$free
  k <- seq_len(n_draws)
  values <- do.call(cbind, c(
    lapply(free, function(p) pars[[p]] + 0.01 * k),
    lapply(free, function(p) 0.2 + 0.002 * k)
  ))
  colnames(values) <- c(
    paste0("b_", free, "_Intercept"),
    paste0("sd_", group, "__", free, "_Intercept")
  )
  posterior::as_draws_matrix(values)
}

route_sbc <- function(model, data, mock, group = "id", ...) {
  suppressMessages(withCallingHandlers(
    sbc(
      model, recovery_formula(model, group = group), data,
      n_sims = 4L, thin_ranks = 1, cores_per_fit = 1,
      level = "population", seed = 1, .fitter = mock$fitter, ...
    ),
    bmmtools_sbc_diagnostics = function(w) invokeRestart("muffleWarning")
  ))
}

test_that("sbc() simulates over the layout of data through bmm", {
  skip_if_no_simulate_data()
  skip_if_not_installed("SBC")
  skip_on_cran()
  responses <- c(psychometric_function = "y", "mpt+trial_rows" = "resp")
  for (key in names(responses)) {
    case <- route_cases()[[key]]
    model <- route_case_model(case)
    data <- simulate_recovery(
      model, case$pars,
      n_subjects = 3, n_trials = case$n, trial_design = case$design, seed = 2
    )$data
    mock <- sbc_mock_fitter(draws = route_prior_draws(model, case$pars))
    results <- route_sbc(model, data, mock)

    # one prior fit, then one fit per data set
    expect_identical(mock$calls$n, 5L, info = key)
    for (call in sbc_dataset_calls(mock$calls)) {
      expect_setequal(call$columns, names(data))
      expect_identical(call$n_rows, nrow(data), info = key)
      response <- responses[[key]]
      # the responses are drawn again, not handed back
      expect_false(
        identical(as.character(call$data[[response]]),
          as.character(data[[response]])
        ),
        info = key
      )
    }
    expect_identical(
      attr(results, "bmmtools_sbc")$generator_source, "bmm::simulate_data",
      info = key
    )
  }
})

test_that("sbc() names the adapter, and no source for a user's generator", {
  skip_if_not_installed("SBC")
  skip_if_no_bmm_model("mixture2p")
  skip_on_cran()
  model <- bmm::mixture2p("y")
  data <- data.frame(id = rep(1:3, each = 4), y = 0)
  results <- route_sbc(model, data, sbc_mock_fitter())
  expect_identical(
    attr(results, "bmmtools_sbc")$generator_source, "adapter:mixture2p"
  )

  own <- function(draws, data) {
    data$y <- 0.1
    data
  }
  results <- route_sbc(model, data, sbc_mock_fitter(), generator = own)
  expect_false("generator_source" %in% names(attr(results, "bmmtools_sbc")))
})

test_that("sbc() refuses an id column that is not the grouping column", {
  skip_if_no_simulate_data()
  skip_if_not_installed("SBC")
  skip_on_cran()
  case <- route_cases()[["psychometric_function"]]
  model <- route_case_model(case)
  data <- data.frame(
    subject = rep(1:3, each = case$n), id = 1,
    intensity = case$design$intensity, y = 0L
  )
  mock <- sbc_mock_fitter(
    draws = route_prior_draws(model, case$pars, group = "subject"),
    group = "subject"
  )
  expect_error(
    route_sbc(model, data, mock, group = "subject"),
    "besides its grouping column"
  )
  expect_identical(mock$calls$n, 0L)
})

test_that("a validation result names the generator its plan used", {
  skip_validation_run()
  skip_if_no_bmm_model("mixture2p")
  result <- mock_validation(
    small_validation_plan(), withr::local_tempdir(), validation_mock_fitter()
  )
  expect_identical(result$generator, "adapter:mixture2p")

  # parented to the namespace, as the plan is saved with the result
  own <- truth_generator
  environment(own) <- asNamespace("bmmtools")
  result <- mock_validation(
    small_validation_plan(generator = own), withr::local_tempdir(),
    validation_mock_fitter()
  )
  expect_identical(result$generator, "user")
})
