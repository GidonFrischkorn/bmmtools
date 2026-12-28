# prior_check() for models whose observables bmm simulates jointly. The
# joint simulator is replaced by the list bmm's method returns for the
# class (one matrix per declared observable, design slots included); the
# last test reaches real brms and bmm through a stored prior-only fit.

stat_rows <- function(result, statistic, response = NULL) {
  x <- tibble::as_tibble(unclass(result))
  x <- x[x$statistic == statistic & x$prior == "default", ]
  if (!is.null(response)) x <- x[x$response == response, ]
  x
}

rate_value <- function(result, statistic, response) {
  stat_rows(result, statistic, response)$value
}

mat <- function(values) matrix(values, nrow = 1L)

ezcdm_declaration <- function() {
  observable_declaration(
    c(
      mean_angle = "Y", var_angle = "vreal1", mean_rt = "vreal2",
      var_rt = "vreal3", n_trials = "trials"
    ),
    c("mean_angle", "var_angle", "mean_rt", "var_rt")
  )
}

ezcdm_sims <- function(...) {
  given <- list(...)
  base <- list(
    mean_angle = matrix(c(0.1, -0.2, 0.3, 0.0, 0.2, -0.1), 2L),
    var_angle = matrix(c(0.9, 0.5, 0.9, 0.5, 0.9, 0.5), 2L),
    mean_rt = matrix(1, 2L, 3L),
    var_rt = matrix(c(0.049, 0.1, 0.049, 0.1, 0.049, 0.1)^2, 2L),
    n_trials = matrix(50, 2L, 3L)
  )
  base[names(given)] <- given
  base
}

test_that("a build without the joint simulator does not draw jointly", {
  local_mocked_bindings(bmm_exports = function(name, package = "bmm") FALSE)
  expect_false(draws_observables(fake_model()))
})

test_that("a model without joint observables keeps its rows and its draws", {
  skip_if_not_installed("brms")
  yrep <- matrix(seq_len(12) / 10, 4L, 3L)
  local_mocked_bindings(
    draws_observables = function(model) FALSE,
    joint_observables = function(fit, model, ndraws) stop("not drawn")
  )
  result <- prior_check(
    fake_model(), fake_bmmformula(a = a ~ 1), fake_data(),
    range = c(0, 1),
    n_draws = 4L, .fitter = joint_mock_fitter(yrep)
  )
  expect_identical(attr(result, "draws")$default, yrep)
  expect_null(attr(result, "observables"))
  expect_null(attr(result, "observable_reason"))
  expect_identical(
    unique(as.character(result$statistic)),
    c("floor_rate", "ceiling_rate", "q50", "q90", "q95")
  )
})

test_that("the joint draw reports every observable and keeps the response", {
  skip_if_not_installed("brms")
  sims <- ezcdm_sims()
  expect_no_message(
    result <- joint_prior_check(sims, ezcdm_declaration()),
    class = "bmmtools_message_pp_simulate_failed"
  )

  expect_identical(attr(result, "draws")$default, sims$mean_angle)
  expect_null(attr(attr(result, "draws")$default, "observables"))
  expect_identical(attr(result, "observables")$default, sims)

  for (name in c("var_angle", "mean_rt", "var_rt")) {
    expect_equal(
      stat_rows(result, "q90", name)$value,
      unname(stats::quantile(sims[[name]], 0.9)),
      info = name
    )
  }
  expect_length(stat_rows(result, "q50", "n_trials")$value, 0L)
  expect_equal(rate_value(result, "rt_sd_small_rate", "rt"), 0.5)
  expect_equal(rate_value(result, "angle_uniform_rate", "var_angle"), 0.5)
  expect_length(attr(result, "observable_reason"), 2L)
})

test_that("a summary without an observables formal gets a plain matrix", {
  skip_if_not_installed("brms")
  sims <- ezcdm_sims()
  seen <- NULL
  joint_prior_check(sims, ezcdm_declaration(), summary = function(yrep, data) {
    seen <<- yrep
    tibble::tibble(statistic = "q50", value = 0)
  })
  expect_true(is.matrix(seen))
  expect_identical(dim(seen), dim(sims$mean_angle))
  expect_null(attr(seen, "observables"))
})

test_that("a summary with an observables formal receives them", {
  skip_if_not_installed("brms")
  sims <- ezcdm_sims()
  seen <- NULL
  joint_prior_check(
    sims, ezcdm_declaration(),
    summary = function(yrep, data, observables) {
      seen <<- observables
      tibble::tibble(statistic = "q50", value = 0)
    }
  )
  expect_identical(seen, sims)
})

test_that("a failed joint draw falls back to the plain draw and says so once", {
  skip_if_not_installed("brms")
  sims <- ezcdm_sims()
  told <- 0L
  result <- withCallingHandlers(
    joint_prior_check(
      sims, ezcdm_declaration(),
      prior = list(a = NULL, b = NULL),
      fail = "no joint draw", posterior = sims$mean_angle
    ),
    bmmtools_message_pp_simulate_failed = function(m) {
      told <<- told + 1L
      invokeRestart("muffleMessage")
    }
  )
  expect_identical(told, 1L)
  expect_identical(attr(result, "draws")$a, sims$mean_angle)
  expect_null(attr(result, "observables"))
  expect_identical(
    unique(as.character(result$statistic)),
    c("floor_rate", "ceiling_rate", "q50", "q90", "q95")
  )
})

rt_cases <- data.frame(
  case = c(
    "strictly below the limit counts, at it and above do not",
    "non-positive mean and undefined cells are left out",
    "limit grows with trials: 0.05 * sqrt(2) at 400",
    "limit stops at 0.08",
    "the limit applies from 30 trials",
    "below 30 trials no cell is judged"
  ),
  n = c(50, 50, 400, 1000, 30, 29),
  mean = I(list(
    c(1, 1, 1, 1), c(1, -0.1, NA, 1), c(1, 1), c(1, 1), c(1, 1), 1
  )),
  sd = I(list(
    c(0.049, 0.05, 0.051, 0.5), c(0.04, 0.01, 0.1, 0.06), c(0.07, 0.072),
    c(0.079, 0.081), c(0.049, 0.051), 0.01
  )),
  expected = c(0.25, 0.5, 0.5, 0.5, 0.5, NA)
)

test_that("rt_sd_small_rate follows the limit on SD over mean", {
  skip_if_not_installed("brms")
  for (i in seq_len(nrow(rt_cases))) {
    sd <- rt_cases$sd[[i]]
    sims <- ezcdm_sims(
      mean_angle = mat(seq_along(sd) / 10),
      var_angle = mat(rep(0.5, length(sd))),
      mean_rt = mat(rt_cases$mean[[i]]),
      var_rt = mat(sd^2),
      n_trials = mat(rep(rt_cases$n[[i]], length(sd)))
    )
    result <- joint_prior_check(sims, ezcdm_declaration())
    expect_equal(
      rate_value(result, "rt_sd_small_rate", "rt"), rt_cases$expected[[i]],
      info = rt_cases$case[[i]]
    )
  }
})

test_that("angle_uniform_rate counts a circular variance at the threshold", {
  skip_if_not_installed("brms")
  at <- 1 - sqrt(-log(0.05) / 50)
  sims <- ezcdm_sims(
    mean_angle = mat(c(0, 0)), var_angle = mat(c(at, 0.70)),
    mean_rt = mat(c(1, 1)), var_rt = mat(c(1, 1)), n_trials = mat(c(50, 50))
  )
  result <- joint_prior_check(sims, ezcdm_declaration())
  expect_equal(rate_value(result, "angle_uniform_rate", "var_angle"), 0.5)
})

test_that("the angle threshold matches the 5 % quantile of uniform angles", {
  skip_if_not_installed("brms")
  # 5 % quantiles of 1 - R for n uniform angles, simulated with 1e5 and
  # 2e5 replicates; the tolerance is the asymptotic bias plus Monte Carlo error
  simulated <- data.frame(
    n = c(20, 50), q = c(0.6157, 0.7554), tol = c(0.004, 0.0015)
  )
  for (i in seq_len(nrow(simulated))) {
    q <- simulated$q[[i]]
    tol <- simulated$tol[[i]]
    n <- simulated$n[[i]]
    sims <- ezcdm_sims(
      mean_angle = mat(c(0, 0)), var_angle = mat(c(q - tol, q + tol)),
      mean_rt = mat(c(1, 1)), var_rt = mat(c(1, 1)), n_trials = mat(c(n, n))
    )
    result <- joint_prior_check(sims, ezcdm_declaration())
    expect_equal(
      rate_value(result, "angle_uniform_rate", "var_angle"), 0.5,
      info = paste("n =", n)
    )
  }
})

test_that("a four-parameter shape gets one RT rate per boundary", {
  skip_if_not_installed("brms")
  declaration <- observable_declaration(
    c(
      mean_rt_upper = "Y", mean_rt_lower = "vreal1", var_rt_upper = "vreal2",
      var_rt_lower = "vreal3", n_upper = "vint1", n_trials = "vint2",
      rt_used_upper = "vint3", rt_used_lower = "vint4"
    ),
    c(
      "mean_rt_upper", "mean_rt_lower", "var_rt_upper", "var_rt_lower",
      "mean_pc"
    )
  )
  cells <- function(x) matrix(x, 2L, 2L)
  sims <- list(
    mean_rt_upper = cells(1), mean_rt_lower = cells(1),
    var_rt_upper = cells(0.04^2), var_rt_lower = cells(0.06^2),
    n_upper = cells(30L), n_trials = cells(60L)
  )
  result <- joint_prior_check(sims, declaration)

  expect_equal(rate_value(result, "rt_sd_small_rate", "rt_upper"), 1)
  expect_equal(rate_value(result, "rt_sd_small_rate", "rt_lower"), 0)
  expect_length(rate_value(result, "rt_sd_small_rate", "rt"), 0L)
  expect_length(rate_value(result, "angle_uniform_rate", "var_angle"), 0L)
  quantiled <- unique(as.character(
    tibble::as_tibble(unclass(result))$response[
      tibble::as_tibble(unclass(result))$statistic == "q50"
    ]
  ))
  expect_setequal(
    quantiled, c("response", "mean_rt_lower", "var_rt_upper", "var_rt_lower")
  )
})

test_that("a response-time and choice shape gets quantiles and no rates", {
  skip_if_not_installed("brms")
  declaration <- observable_declaration(
    c(rt = "Y", response = "dec"), c("rt", "response", "signed_rt")
  )
  sims <- list(
    rt = matrix(c(0.5, 0.7, 0.9, 1.1), 2L),
    response = matrix(c(0, 1, 1, 1), 2L)
  )
  result <- joint_prior_check(sims, declaration)
  # the response observable and the label of the response column coincide
  expect_equal(sort(stat_rows(result, "q50", "response")$value), c(0.8, 1))
  rates <- c("rt_sd_small_rate", "angle_uniform_rate")
  expect_false(any(rates %in% result$statistic))
})

test_that("a rate with no usable cell is NA, not NaN", {
  skip_if_not_installed("brms")
  sims <- ezcdm_sims(
    mean_angle = mat(c(0, 0)), var_angle = mat(c(NA_real_, NA_real_)),
    mean_rt = mat(c(NA_real_, 1)), var_rt = mat(c(1, NA_real_)),
    n_trials = mat(c(50, 50))
  )
  result <- joint_prior_check(sims, ezcdm_declaration())
  for (statistic in c("rt_sd_small_rate", "angle_uniform_rate")) {
    value <- stat_rows(result, statistic)$value
    expect_identical(value, NA_real_, info = statistic)
  }
})

# The prior-predictive stage key. The constant is the hash of the
# prior_predictive stage of this plan, with the two version strings
# mocked, computed on a checkout of the commit before the joint draw was
# added (Rscript: load_all() of that tree, then stage_input_hash()).
pinned_plan_key <- function(...) {
  local_mocked_bindings(
    package_version_string = function(pkg) "1.0.0",
    backend_version_string = function(backend) "backend",
    ...
  )
  stage_input_hash(small_validation_plan(), "prior_predictive", list())
}

test_that("a model without joint observables keeps its stage key", {
  skip_if_not_installed("bmm")
  skip_if_not(
    identical(as.character(utils::packageVersion("bmm")), "1.4.2"),
    "the stored key was computed under bmm 1.4.2"
  )
  expect_identical(
    pinned_plan_key(),
    "0ef53dea920e381a42eb161ff66fa571"
  )
})

test_that("a model bmm does not draw jointly keeps its key under the real check", {
  skip_if_not_installed("bmm")
  plan <- small_validation_plan()
  key <- function(...) {
    local_mocked_bindings(
      package_version_string = function(pkg) "1.0.0",
      backend_version_string = function(backend) "backend",
      ...
    )
    stage_input_hash(plan, "prior_predictive", list())
  }
  expect_false(draws_observables(plan$model))
  expect_identical(key(), key(draws_observables = function(model) FALSE))
})

test_that("the observables component enters the key only where it applies", {
  skip_if_not_installed("bmm")
  plan <- small_validation_plan()
  defined <- observable_rules()
  key <- function(joint, rules = defined, stage = "prior_predictive") {
    local_mocked_bindings(
      draws_observables = function(model) joint,
      observable_rules = function() rules,
      package_version_string = function(pkg) "1.0.0",
      backend_version_string = function(backend) "backend"
    )
    stage_input_hash(plan, stage, list())
  }
  stricter <- defined
  stricter$angle_uniform_rate$alpha <- 0.01

  without <- key(FALSE)
  expect_identical(key(FALSE, stricter), without)
  expect_false(identical(key(TRUE), without))
  expect_false(identical(key(TRUE, stricter), key(TRUE)))
  for (stage in setdiff(validation_stage_table()$stage, "prior_predictive")) {
    expect_identical(
      key(TRUE, stage = stage), key(FALSE, stage = stage),
      info = stage
    )
  }
})

test_that("the new rates carry an error and the verdict does not read them", {
  skip_if_no_bmm_model("mixture2p")
  plan <- small_validation_plan()
  rows <- tibble::tibble(
    prior = "default", response = c("a", "a", "rt", "var_angle"),
    statistic = c(
      "floor_rate", "q50", "rt_sd_small_rate", "angle_uniform_rate"
    ),
    value = c(0.25, 1, 0.5, 0.5)
  )
  # 8 draws; a rate p is read as (8 p + 1) / 10, a half stays a half
  expected <- sqrt(0.5 * 0.5 / 8)
  numbers <- numbers_prior_predictive(rows, plan)
  expect_equal(numbers$mcse[numbers$metric == "rt_sd_small_rate"], expected)
  expect_equal(numbers$mcse[numbers$metric == "angle_uniform_rate"], expected)
  expect_true(is.na(numbers$mcse[numbers$metric == "q50"]))

  judged <- function(x) {
    x <- structure(x, class = c("bmmtools_prior_check", class(x)))
    verdict_prior_predictive(
      list(prior_predictive = x),
      list(prior_bound_rate_max = 0.5)
    )
  }
  expect_identical(judged(rows), judged(rows[1:2, ]))
})

test_that("the joint draw on a real prior-only fit is reproducible", {
  skip_if_no_bmm_model("ezdm")
  skip_if_not_installed("brms")
  fit <- readRDS(test_path("fixtures", "ezdm3-prior-fit.rds"))
  model <- bmm::ezdm(
    mean_rt = "mean_rt", var_rt = "var_rt", n_upper = "n_upper",
    n_trials = "n_trials"
  )
  held <- brms::ndraws(fit)
  yrep <- prior_predict_draws(fit, ndraws = held, seed = 1, model = model)

  expect_equal(dim(yrep), c(held, nrow(fit$data)))
  expect_setequal(
    names(attr(yrep, "observables")),
    c("mean_rt", "var_rt", "n_upper", "n_trials")
  )
  expect_identical(
    prior_predict_draws(fit, ndraws = held, seed = 1, model = model),
    yrep
  )
  capped <- prior_predict_draws(
    fit, ndraws = held + 5L, seed = 1, model = model
  )
  expect_equal(nrow(capped), held)

  result <- prior_check(
    model,
    bmm::bmf(drift ~ 1, bound ~ 1, ndt ~ 1),
    fit$data,
    n_draws = held, seed = 1,
    .fitter = function(...) fit
  )
  expect_true("rt_sd_small_rate" %in% result$statistic)
})
