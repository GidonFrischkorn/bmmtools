# Hand-built draws objects: estimates_from_draws() takes draws rather than a
# fit so that structures the fixture lacks (two grouping factors, a chain
# with a missing draw, no group-level effects) are tested without Stan.

# Each element of `values` is a single number (a constant, as a parameter
# bmm fixes looks in the draws) or a vector of length n_iter * n_chain.
fake_draws <- function(values, n_iter = 40L, n_chain = 2L) {
  n <- n_iter * n_chain
  cols <- lapply(values, function(v) {
    if (length(v) == 1L) {
      return(rep(as.double(v), n))
    }
    stopifnot(length(v) == n)
    as.double(v)
  })
  arr <- array(
    unlist(cols, use.names = FALSE),
    dim = c(n_iter, n_chain, length(cols)),
    dimnames = list(iteration = NULL, chain = NULL, variable = names(cols))
  )
  posterior::as_draws_array(arr)
}

# Built once by `fixtures/make-fixtures.R`; the suite reads it and
# compiles nothing.
mixture2p_fit <- function() {
  readRDS(test_path("fixtures", "mixture2p-fit.rds"))
}

# the generating values that go with the fixture
mixture2p_truth <- function() {
  readRDS(test_path("fixtures", "mixture2p-truth.rds"))
}

# A real fit under `coding = "contrast"`, `bayestestR::contr.equalprior(2)`:
# 10 subjects x 2 tasks x 20 trials, 2 chains x 400. Built by the third
# block of `fixtures/make-fixtures.R`.
mixture2p_effect_fit <- function() {
  readRDS(test_path("fixtures", "mixture2p-effect-fit.rds"))
}

# The `simulate_recovery()` object the effect fixture was fitted from: its
# `truth` is what the fixture's estimates are scored against, its
# `data$task` carries the contrast matrix the sidecar round-trip reads back.
mixture2p_effect_sim <- function() {
  readRDS(test_path("fixtures", "mixture2p-effect-sim.rds"))
}

# `list(draws, ranef, links)`: the `b_`, `sd_` and `cor_` draws of a fit
# with `(1 | p | id)`, its `ranef` table and its link table. Built by the
# second block of `fixtures/make-fixtures.R`.
mixture2p_cor_draws <- function() {
  readRDS(test_path("fixtures", "mixture2p-cor-draws.rds"))
}

# Subject-draws array, iteration x chain x id x term, the shape
# `extract_subject_draws()` returns. Each subject has its own mean per term
# and the draws scatter around it, so per-draw and posterior-mean
# correlations differ.
fake_subject_draws <- function(n_subjects = 6L,
                               terms = c("kappa", "thetat"),
                               n_iter = 40L,
                               n_chain = 2L,
                               noise = 0.5,
                               seed = 1) {
  withr::local_seed(seed)
  ids <- as.character(seq_len(n_subjects))
  means <- matrix(
    stats::rnorm(n_subjects * length(terms)),
    nrow = n_subjects, dimnames = list(ids, terms)
  )
  out <- array(
    NA_real_,
    dim = c(n_iter, n_chain, n_subjects, length(terms)),
    dimnames = list(
      iteration = as.character(seq_len(n_iter)),
      chain = as.character(seq_len(n_chain)),
      id = ids,
      term = terms
    )
  )
  for (t in terms) {
    for (i in ids) {
      out[, , i, t] <- means[i, t] + noise * stats::rnorm(n_iter * n_chain)
    }
  }
  structure(out, group = "id")
}

# A `ranef` table in brms's shape, one row per coefficient. Only the columns
# the extraction reads are filled; `resp` and `dpar` are left out unless
# given, because a non-brms source need not have them.
fake_ranef <- function(nlpar = c("kappa", "thetat"),
                       group = "id",
                       coef = "Intercept",
                       cor = TRUE,
                       id = 1,
                       ...) {
  n <- length(nlpar)
  data.frame(
    id = rep_len(id, n),
    group = rep_len(group, n),
    coef = rep_len(coef, n),
    nlpar = nlpar,
    cor = rep_len(cor, n),
    ...,
    stringsAsFactors = FALSE
  )
}
