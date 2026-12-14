# check_loo(), check_prior_sensitivity() and check_pp(). The numbers come
# from loo, priorsense and bmm::ppp(); the tests check what bmmtools does
# with them: the reduction to rows, the choice of variables, the messages.

# check_loo() ------------------------------------------------------------------

test_that("the loo row counts Pareto k above loo's threshold for the draws", {
  skip_if_not_installed("loo")
  withr::local_seed(11)
  # loo's bar for S draws, min(1 - 1 / log10(S), 0.7), written out here
  cases <- list(
    list(draws = 1000, threshold = min(1 - 1 / log10(1000), 0.7)),
    list(draws = 2000, threshold = min(1 - 1 / log10(2000), 0.7)),
    list(draws = 4000, threshold = 0.7)
  )
  for (case in cases) {
    n_obs <- 40L
    ll <- matrix(
      stats::rnorm(case$draws * n_obs, -1, 0.3),
      nrow = case$draws
    )
    # heavy left tails in five observations give large importance ratios,
    # so some k exceed the threshold and the count is exercised
    heavy <- seq_len(5L)
    ll[, heavy] <- ll[, heavy] -
      5 * abs(stats::rcauchy(case$draws * length(heavy)))
    fit <- suppressWarnings(loo::loo(ll, r_eff = 1))
    k <- loo::pareto_k_values(fit)
    row <- loo_row(fit)
    label <- paste(case$draws, "draws")
    expect_equal(row$k_threshold, case$threshold, label = label)
    expect_identical(row$ndraws, as.integer(case$draws), label = label)
    expect_identical(row$n_obs, n_obs, label = label)
    expect_identical(row$n_k_high, sum(k > case$threshold), label = label)
    expect_gt(row$n_k_high, 0L, label = label)
    expect_equal(
      row$share_k_high, sum(k > case$threshold) / n_obs,
      label = label
    )
    expect_identical(row$max_k, max(k), label = label)
    estimates <- fit$estimates
    expect_identical(row$elpd, estimates["elpd_loo", "Estimate"], label = label)
    expect_identical(row$se_elpd, estimates["elpd_loo", "SE"], label = label)
    expect_identical(row$p_loo, estimates["p_loo", "Estimate"], label = label)
    expect_identical(row$looic, estimates["looic", "Estimate"], label = label)
  }
})

test_that("check_loo returns one row for a real fit", {
  skip_if_not_installed("brms")
  skip_if_not_installed("loo")
  row <- check_loo(mixture2p_fit())
  expect_identical(
    names(row),
    c(
      "elpd", "se_elpd", "p_loo", "looic", "n_obs", "ndraws", "k_threshold",
      "n_k_high", "share_k_high", "max_k"
    )
  )
  expect_identical(nrow(row), 1L)
  # the fixture: 240 rows, 2 chains of 500 draws after warmup
  expect_identical(row$n_obs, 240L)
  expect_identical(row$ndraws, 1000L)
  # loo's bar at 1000 draws is one minus a third
  expect_equal(row$k_threshold, 0.667, tolerance = 1e-3)
})

# check_prior_sensitivity() ----------------------------------------------------

test_that("the sensitivity rows are priorsense's summary, renamed", {
  skip_if_not_installed("priorsense")
  withr::local_seed(12)
  n <- 400L
  draws <- posterior::draws_df(
    mu = stats::rnorm(n),
    const = rep(1, n),
    lprior = stats::dnorm(stats::rnorm(n), log = TRUE)
  )
  for (i in seq_len(5L)) {
    draws[[sprintf("log_lik[%d]", i)]] <- stats::rnorm(n)
  }
  summary <- priorsense::powerscale_sensitivity(
    draws,
    variable = c("mu", "const")
  )
  rows <- sensitivity_rows(summary)
  expect_identical(
    names(rows),
    c("term", "prior_sensitivity", "likelihood_sensitivity", "diagnosis")
  )
  expect_identical(rows$term, c("mu", "const"))
  expect_identical(rows$prior_sensitivity[[1L]], summary$prior[[1L]])
  expect_identical(rows$likelihood_sensitivity[[1L]], summary$likelihood[[1L]])
  expect_identical(rows$diagnosis, as.character(summary$diagnosis))
  # a constant has no sensitivity: priorsense's NaN becomes NA
  expect_true(is.nan(summary$prior[[2L]]))
  expect_identical(rows$prior_sensitivity[[2L]], NA_real_)
  # priorsense's default sensitivity_threshold, which it documents as 0.05
  expect_identical(attr(rows, "threshold"), 0.05)
})

test_that("check_prior_sensitivity takes the varying population and SD terms", {
  skip_if_not_installed("brms")
  skip_if_not_installed("priorsense")
  skip_if_no_bmm_model("mixture2p")
  rows <- check_prior_sensitivity(mixture2p_fit())
  # the fixture's free parameters are kappa and thetat with uncorrelated
  # random intercepts; mu1, mu2 and kappa2 are constants of the model, the
  # Intercept_* and r_* draws are not population, SD or correlation terms
  expect_setequal(
    rows$term,
    c(
      "b_kappa_Intercept", "b_thetat_Intercept", "sd_id__kappa_Intercept",
      "sd_id__thetat_Intercept"
    )
  )
  expect_false(anyNA(rows$prior_sensitivity))
  expect_false(anyNA(rows$likelihood_sensitivity))
  expect_true(all(rows$diagnosis %in% c(
    "-", "potential prior-likelihood conflict",
    "potential strong prior / weak likelihood"
  )))

  named <- check_prior_sensitivity(
    mixture2p_fit(),
    variables = c("b_mu1_Intercept", "b_kappa_Intercept")
  )
  expect_identical(named$term, c("b_mu1_Intercept", "b_kappa_Intercept"))
  expect_identical(named$prior_sensitivity[[1L]], NA_real_)
  expect_error(
    check_prior_sensitivity(mixture2p_fit(), variables = "b_nothing"),
    "not in the fit"
  )
})

test_that("the sensitivity table satisfies the apabayes diagnostics contract", {
  skip_if_not_installed("brms")
  skip_if_not_installed("priorsense")
  skip_if_not_installed("apabayes")
  skip_if_no_bmm_model("mixture2p")
  rows <- check_prior_sensitivity(mixture2p_fit())
  # resolved at call time for the reason test-estimates.R gives: apabayes is
  # not a declared dependency
  apabayes_tidy <- getExportedValue("apabayes", "apabayes_tidy")
  expect_no_error(apabayes_tidy(rows, type = "diagnostics"))
})

# check_pp() -------------------------------------------------------------------

test_that("check_pp names the response of a model ppp() does not cover", {
  skip_if_not_installed("brms")
  skip_if_no_bmm_model("mixture2p")
  rows <- check_pp(mixture2p_fit())
  expect_identical(
    names(rows),
    c(
      "observable", "statistic", "observed", "replicated", "ppp", "ndraws",
      "source"
    )
  )
  expect_identical(rows$observable, "y")
  expect_identical(rows$ppp, NA_real_)
  expect_identical(rows$source, NA_character_)
  # why there is no number, in bmm's words
  expect_match(attr(rows, "note"), "mixture2p")
})

test_that("check_pp names the response of a brmsfit that is not a bmm fit", {
  skip_if_not_installed("brms")
  skip_if_no_bmm_model("mixture2p")
  fit <- mixture2p_fit()
  class(fit) <- setdiff(class(fit), "bmmfit")
  rows <- check_pp(fit)
  expect_identical(rows$observable, "y")
  expect_identical(rows$ppp, NA_real_)
  expect_identical(rows$source, NA_character_)
  expect_identical(attr(rows, "note"), "bmm::ppp() covers bmm fits only.")
})

test_that("check_pp names every observable bmm declares for a model", {
  skip_if_not_installed("brms")
  skip_if_no_bmm_model("ezdm")
  fit <- structure(
    list(
      bmm = list(model = bmm::ezdm(
        mean_rt = "mean_rt", var_rt = "var_rt", n_upper = "n_upper",
        n_trials = "n_trials"
      )),
      formula = list(formula = mean_rt ~ 1)
    ),
    class = c("bmmfit", "brmsfit")
  )
  declared <- bmm::pp_check_vars(fit)$resp_var
  expect_gt(length(declared), 1L)
  rows <- check_pp(fit)
  expect_identical(rows$observable, declared)
  expect_true(all(is.na(rows$ppp)))
  expect_true(all(is.na(rows$source)))
})

test_that("check_pp returns bmm::ppp()'s rows for a model it covers", {
  skip_if_not_installed("brms")
  skip_if_no_bmm_model("mixture2p")
  # bmm::ppp() is a generic; a method for this class stands in for a count
  # model's, drawing its values at random so that the seed shows
  ppp_mock <- function(fit, ndraws = NULL, ...) {
    message("Participant 3 has no rows and is left out.")
    structure(
      data.frame(
        statistic = c("T1", "T2"),
        observed = stats::runif(2L),
        replicated = stats::runif(2L),
        ppp = stats::runif(2L),
        ndraws = rep(as.integer(ndraws), 2L)
      ),
      class = c("bmm_ppp", "data.frame")
    )
  }
  registerS3method("ppp", "ppmockfit", ppp_mock, envir = asNamespace("bmm"))
  fit <- structure(
    list(
      bmm = list(model = bmm::mixture2p(resp_error = "y")),
      formula = list(formula = y ~ 1)
    ),
    class = c("ppmockfit", "bmmfit", "brmsfit")
  )
  withr::local_seed(99)
  before <- .Random.seed
  rows <- check_pp(fit, ndraws = 100, seed = 1)
  expect_identical(.Random.seed, before)
  expect_identical(rows$observable, c("y", "y"))
  expect_identical(rows$statistic, c("T1", "T2"))
  expect_identical(rows$source, c("bmm::ppp", "bmm::ppp"))
  expect_identical(rows$ndraws, c(100L, 100L))
  expect_match(attr(rows, "note"), "Participant 3 has no rows")
  expect_identical(check_pp(fit, ndraws = 100, seed = 1), rows)
  expect_false(identical(check_pp(fit, ndraws = 100, seed = 2)$ppp, rows$ppp))
  expect_error(check_pp(fit, ndraws = 0), "ndraws")
  expect_error(check_pp(fit, seed = "a"), "seed")
})

test_that("an error from bmm::ppp() other than its refusal fails the check", {
  skip_if_not_installed("brms")
  skip_if_no_bmm_model("mixture2p")
  ppp_fails <- function(fit, ...) stop("the draws are missing")
  registerS3method("ppp", "ppfailfit", ppp_fails, envir = asNamespace("bmm"))
  fit <- structure(
    list(
      bmm = list(model = bmm::mixture2p(resp_error = "y")),
      formula = list(formula = y ~ 1)
    ),
    class = c("ppfailfit", "bmmfit", "brmsfit")
  )
  expect_error(
    check_pp(fit), "bmm::ppp() failed on `fit`: the draws are missing",
    fixed = TRUE
  )
})

test_that("check_pp reaches bmm::ppp() on a real count-model fit", {
  fixture <- test_path("fixtures", "mpt-fit.rds")
  skip_if_not(file.exists(fixture), "the mpt fixture is not built")
  skip_if_not_installed("brms")
  skip_if_no_bmm_model("mpt")
  fit <- readRDS(fixture)
  rows <- check_pp(fit, ndraws = 100, seed = 1)
  expect_setequal(rows$statistic, c("T1", "T2"))
  expect_true(all(rows$source == "bmm::ppp"))
  expect_true(all(rows$ndraws == 100L))
  expect_true(all(rows$ppp >= 0 & rows$ppp <= 1))
  expect_length(unique(rows$observable), 1L)
  expect_false(anyNA(rows$observable))
  expect_identical(check_pp(fit, ndraws = 100, seed = 1), rows)
})

# arguments and messages -------------------------------------------------------

test_that("each check refuses what is not a brmsfit", {
  checks <- list(
    check_loo = check_loo,
    check_prior_sensitivity = check_prior_sensitivity,
    check_pp = check_pp
  )
  for (name in names(checks)) {
    expect_error(checks[[name]](list(a = 1)), "`fit` must be a <brmsfit>",
      label = name
    )
  }
})

test_that("a fit without lprior draws cannot be power-scaled, and says so", {
  skip_if_not_installed("brms")
  skip_if_not_installed("priorsense")
  fit <- fixture_without_lprior()
  expect_false("lprior" %in% posterior::variables(fit))
  expect_error(
    check_prior_sensitivity(fit),
    "has no `lprior` draws, so its prior cannot be power-scaled"
  )
  expect_error(check_prior_sensitivity(fit), "proper priors")
})

test_that("an error inside a check names the check that failed", {
  skip_if_not_installed("brms")
  skip_if_not_installed("loo")
  skip_if_not_installed("priorsense")
  skip_if_no_bmm_model("mixture2p")
  fit <- fixture_failing_log_lik()
  cause <- "could not find function \".mock_density\""
  expect_error(
    check_loo(fit), paste("PSIS-LOO failed on `fit`:", cause),
    fixed = TRUE
  )
  expect_error(
    check_prior_sensitivity(fit),
    paste("Power-scaling failed on `fit`:", cause),
    fixed = TRUE
  )
})
