# Build the saved fixtures the score-layer tests read.
#
# This script is NOT run by the test suite. It compiles Stan and takes
# minutes; the suite reads its output and compiles nothing. Run it by
# hand, from the package root, when the fixture needs rebuilding:
#
#   Rscript tests/testthat/fixtures/make-fixtures.R
#
# A `set.seed()` here is deliberate and is not a violation of the
# "no set.seed() in package code" rule: this is a generator for a
# committed artefact, and the artefact has to be reproducible.

library(bmm)
library(brms)

set.seed(2026)

fixture_dir <- "tests/testthat/fixtures"
stopifnot(dir.exists(fixture_dir))

# Deliberately tiny. The fixture exists to exercise extract_estimates()'s
# handling of the *structure* of a bmm fit (population terms, subject terms,
# fixed constants with NA diagnostics), not to be a good fit.
n_subjects <- 8L
n_trials <- 30L

# Generating values on the natural scale, then the link scale, because
# a truth tibble records truth on the link scale under bmm's parameter names.
kappa_pop <- 8
thetat_pop <- 0.75
kappa_sd <- 0.3 # on the log scale
thetat_sd <- 0.5 # on the logit scale

subject_kappa_link <- log(kappa_pop) + stats::rnorm(n_subjects, 0, kappa_sd)
subject_thetat_link <- stats::qlogis(thetat_pop) +
  stats::rnorm(n_subjects, 0, thetat_sd)

sim <- do.call(rbind, lapply(seq_len(n_subjects), function(i) {
  data.frame(
    id = factor(i, levels = seq_len(n_subjects)),
    y = bmm::rmixture2p(
      n = n_trials,
      mu = 0,
      kappa = exp(subject_kappa_link[i]),
      p_mem = stats::plogis(subject_thetat_link[i])
    )
  )
}))

model <- bmm::mixture2p(resp_error = "y")
formula <- bmm::bmf(
  kappa ~ 1 + (1 | id),
  thetat ~ 1 + (1 | id)
)

fit <- bmm::bmm(
  formula = formula,
  data = sim,
  model = model,
  # short on purpose: enough draws for summarise_draws() to return
  # finite rhat and ESS, few enough to keep the saved object small
  chains = 2,
  iter = 1000,
  warmup = 500,
  refresh = 0,
  backend = "cmdstanr",
  cores = 2
)

# The truth that goes with the fit, on the link scale under bmm's
# parameter names, as recover() expects it.
truth_population <- tibble::tibble(
  term = c("kappa", "thetat"),
  true_value = c(log(kappa_pop), stats::qlogis(thetat_pop))
)

truth_subjects <- tibble::tibble(
  id = rep(as.character(seq_len(n_subjects)), times = 2L),
  term = rep(c("kappa", "thetat"), each = n_subjects),
  true_value = c(subject_kappa_link, subject_thetat_link)
)

saveRDS(fit, file.path(fixture_dir, "mixture2p-fit.rds"), compress = "xz")
saveRDS(
  list(population = truth_population, subjects = truth_subjects),
  file.path(fixture_dir, "mixture2p-truth.rds"),
  compress = "xz"
)

size_mb <- file.size(file.path(fixture_dir, "mixture2p-fit.rds")) / 1024^2
cat(sprintf("mixture2p-fit.rds: %.3f MB\n", size_mb))
if (size_mb > 1) {
  cat(
    "Fixture exceeds the 1 MB target. Thin it with",
    "posterior::thin_draws() before committing.\n"
  )
}
cat("variables:\n")
print(posterior::variables(posterior::as_draws_array(fit)))

# mixture2p-cor-draws.rds
#
# A separate block with its own seed, so that rebuilding it does not touch
# the random stream of the fixture above and the fixture above does not
# have to be rebuilt to get it. To run it on its own, start R in the
# package root, read this file with readLines(), find this marker line
# with grep(), and eval(parse()) the lines from the marker to the end.
#
# It saves the draws, not the fit: the "sd" and "cor" levels read only
# the draws, `fit$ranef` and the link table, and a draws array is much
# smaller than a brmsfit.

library(bmm)

set.seed(20260914)

fixture_dir <- "tests/testthat/fixtures"
stopifnot(dir.exists(fixture_dir))

cor_n_subjects <- 20L
cor_n_trials <- 50L
cor_pop <- c(kappa = log(8), thetat = stats::qlogis(0.75))
cor_sd <- c(kappa = 0.3, thetat = 0.5)
cor_rho <- 0.5

cor_z <- matrix(stats::rnorm(cor_n_subjects * 2L), nrow = cor_n_subjects)
cor_x <- cor_z %*% chol(matrix(c(1, cor_rho, cor_rho, 1), 2L))
cor_kappa <- cor_pop[["kappa"]] + cor_sd[["kappa"]] * cor_x[, 1L]
cor_thetat <- cor_pop[["thetat"]] + cor_sd[["thetat"]] * cor_x[, 2L]

cor_data <- do.call(rbind, lapply(seq_len(cor_n_subjects), function(i) {
  data.frame(
    id = factor(i, levels = seq_len(cor_n_subjects)),
    y = bmm::rmixture2p(
      n = cor_n_trials,
      mu = 0,
      kappa = exp(cor_kappa[i]),
      p_mem = stats::plogis(cor_thetat[i])
    )
  )
}))

cor_backend <- if (
  requireNamespace("cmdstanr", quietly = TRUE) &&
    !inherits(try(cmdstanr::cmdstan_version(), silent = TRUE), "try-error")
) {
  "cmdstanr"
} else {
  "rstan"
}

cor_fit <- bmm::bmm(
  formula = bmm::bmf(
    kappa ~ 1 + (1 | p | id),
    thetat ~ 1 + (1 | p | id)
  ),
  data = cor_data,
  model = bmm::mixture2p(resp_error = "y"),
  chains = 2,
  iter = 500,
  warmup = 250,
  refresh = 0,
  backend = cor_backend,
  cores = 2,
  seed = 20260914
)

# Only the population, SD and correlation draws are kept: the 40 subject
# deviations would make the file 0.162 MB instead of 0.019 MB, and the tests of
# the "sd" and "cor" levels do not read them.
cor_draws <- posterior::as_draws_array(cor_fit)
cor_keep <- grep("^(b|sd|cor)_", posterior::variables(cor_draws), value = TRUE)
cor_draws <- posterior::subset_draws(cor_draws, variable = cor_keep)

cor_file <- file.path(fixture_dir, "mixture2p-cor-draws.rds")
saveRDS(
  list(
    draws = cor_draws,
    ranef = cor_fit$ranef,
    links = cor_fit$bmm$model$links
  ),
  cor_file,
  compress = "xz"
)

cat(sprintf("backend: %s\n", cor_backend))
cor_size_mb <- file.size(cor_file) / 1024^2
cat(sprintf("mixture2p-cor-draws.rds: %.3f MB\n", cor_size_mb))
cat("variables:\n")
print(posterior::variables(cor_draws))

# mixture2p-effect-fit.rds
#
# The fit under coding = "contrast". The other contrast tests run against the
# mock fitter, so this fixture is where the draw names the extractor assumes
# (b_<par>_<task_col>1, r_id__<par>[i,<task_col>1], sd_id__<par>_<task_col>1)
# meet real brms draws.
#
# A separate block with its own seed, so rebuilding it does not touch the
# random stream of the fixtures above, and generated through
# simulate_recovery()/recovery_formula() themselves (unlike the fixtures
# above, which are hand-rolled) because what is under test here is the
# extractor's reading of real draws, not the generation math, which
# test-contrasts.R covers with hand and Monte-Carlo checks.

devtools::load_all()
library(bmmtools)
library(bayestestR)

set.seed(20260917)

effect_fixture_dir <- "tests/testthat/fixtures"
stopifnot(dir.exists(effect_fixture_dir))

effect_n_subjects <- 10L
effect_n_trials <- 20L

effect_sim <- simulate_recovery(
  bmm::mixture2p(resp_error = "y"),
  pars = c(
    kappa_task1 = log(8), kappa_task2 = log(5),
    thetat_task1 = stats::qlogis(0.75), thetat_task2 = stats::qlogis(0.6)
  ),
  sds = c(kappa = 0.25, thetat = 0.35),
  n_subjects = effect_n_subjects, n_trials = effect_n_trials,
  tasks = c("1", "2"), task_col = "task",
  coding = "contrast", contrasts = bayestestR::contr.equalprior,
  seed = 20260917
)

effect_formula <- recovery_formula(
  effect_sim$model,
  task_col = "task", coding = "contrast"
)

effect_fit <- bmm::bmm(
  formula = effect_formula,
  data = effect_sim$data,
  model = effect_sim$model,
  chains = 2,
  iter = 400,
  warmup = 200,
  refresh = 0,
  backend = "cmdstanr",
  cores = 2,
  seed = 20260917
)

saveRDS(
  effect_fit,
  file.path(effect_fixture_dir, "mixture2p-effect-fit.rds"),
  compress = "xz"
)
saveRDS(
  effect_sim,
  file.path(effect_fixture_dir, "mixture2p-effect-sim.rds"),
  compress = "xz"
)

effect_fit_path <- file.path(effect_fixture_dir, "mixture2p-effect-fit.rds")
effect_size_mb <- file.size(effect_fit_path) / 1024^2
cat(sprintf("mixture2p-effect-fit.rds: %.3f MB\n", effect_size_mb))
if (effect_size_mb > 1) {
  cat(
    "Fixture exceeds the 1 MB target. Thin it with",
    "posterior::thin_draws() before committing.\n"
  )
}
cat("variables:\n")
print(posterior::variables(posterior::as_draws_array(effect_fit)))

# ezdm3-prior-fit.rds
#
# A prior-only fit of the three-parameter EZ diffusion model with twenty
# draws, for the one test that meets real brms and bmm in the joint
# prior-predictive draw (prior_predict_draws() through bmm::pp_simulate()).
# One chain, no group-level terms and six rows keep the file small; the draws
# are the prior's, so no data value enters them. A separate block with its
# own seed, so the fixtures above need no rebuild.

library(bmm)

set.seed(20261211)

ezdm_fixture_dir <- "tests/testthat/fixtures"
stopifnot(dir.exists(ezdm_fixture_dir))

ezdm_data <- as.data.frame(bmm::rezdm(
  6L, 50L,
  drift = 1.5, bound = 1.2, ndt = 0.3
)[c("mean_rt", "var_rt", "n_upper", "n_trials")])

ezdm_backend <- if (
  requireNamespace("cmdstanr", quietly = TRUE) &&
    !inherits(try(cmdstanr::cmdstan_version(), silent = TRUE), "try-error")
) {
  "cmdstanr"
} else {
  "rstan"
}

ezdm_fit <- bmm::bmm(
  formula = bmm::bmf(drift ~ 1, bound ~ 1, ndt ~ 1),
  data = ezdm_data,
  model = bmm::ezdm(
    mean_rt = "mean_rt", var_rt = "var_rt", n_upper = "n_upper",
    n_trials = "n_trials"
  ),
  sample_prior = "only",
  chains = 1,
  iter = 40,
  warmup = 20,
  refresh = 0,
  backend = ezdm_backend,
  seed = 20261211
)

ezdm_fit_path <- file.path(ezdm_fixture_dir, "ezdm3-prior-fit.rds")
saveRDS(ezdm_fit, ezdm_fit_path, compress = "xz")
cat(sprintf("backend: %s\n", ezdm_backend))
cat(sprintf("ezdm3-prior-fit.rds: %d bytes\n", file.size(ezdm_fit_path)))

# mpt-fit.rds
#
# A small fit of the two-high-threshold MPT model of recognition memory, for
# the test where check_pp() reaches bmm::ppp() on a real count-model fit: no
# other fixture is a model ppp() covers. Twenty participants with random
# intercepts, so ppp() can tell the participants apart and computes T2 as
# well as T1. Two short chains keep the file small. A separate block with its
# own seed, so the fixtures above need no rebuild.

library(bmm)

set.seed(20261214)

mpt_fixture_dir <- "tests/testthat/fixtures"
stopifnot(dir.exists(mpt_fixture_dir))

mpt_tree_target <- bmm::mpt_tree(
  "target",
  old ~ D + (1 - D) * g,
  new ~ (1 - D) * (1 - g)
)
mpt_tree_lure <- bmm::mpt_tree(
  "lure",
  old ~ (1 - D) * g,
  new ~ D + (1 - D) * (1 - g)
)
mpt_model <- bmm::mpt(
  trees = list(mpt_tree_target, mpt_tree_lure),
  tree_id = "item_type"
)

mpt_n_subjects <- 20L
mpt_n_trials <- 50L
mpt_d <- stats::plogis(
  stats::qlogis(0.7) + stats::rnorm(mpt_n_subjects, 0, 0.5)
)
mpt_g <- stats::plogis(stats::rnorm(mpt_n_subjects, 0, 0.5))

mpt_data <- data.frame(
  id = rep(seq_len(mpt_n_subjects), each = 2L),
  item_type = rep(c("target", "lure"), mpt_n_subjects)
)
mpt_counts <- do.call(rbind, lapply(seq_len(nrow(mpt_data)), function(i) {
  s <- mpt_data$id[[i]]
  bmm::rmpt(
    n = 1, size = mpt_n_trials, pars = c(D = mpt_d[[s]], g = mpt_g[[s]]),
    mpt_model = mpt_model, tree = mpt_data$item_type[[i]], unpack = TRUE
  )
}))
mpt_data <- cbind(mpt_data, mpt_counts)

mpt_backend <- if (
  requireNamespace("cmdstanr", quietly = TRUE) &&
    !inherits(try(cmdstanr::cmdstan_version(), silent = TRUE), "try-error")
) {
  "cmdstanr"
} else {
  "rstan"
}

mpt_fit <- bmm::bmm(
  formula = bmm::bmf(D ~ 1 + (1 | id), g ~ 1 + (1 | id)),
  data = mpt_data,
  model = mpt_model,
  chains = 2,
  iter = 1000,
  warmup = 500,
  refresh = 0,
  backend = mpt_backend,
  cores = 2,
  seed = 20261214
)

mpt_fit_path <- file.path(mpt_fixture_dir, "mpt-fit.rds")
saveRDS(mpt_fit, mpt_fit_path, compress = "xz")
cat(sprintf("backend: %s\n", mpt_backend))
cat(sprintf("mpt-fit.rds: %.3f MB\n", file.size(mpt_fit_path) / 1024^2))
print(bmm::ppp(mpt_fit, ndraws = 100))
