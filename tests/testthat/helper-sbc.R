# bmm's mock backend returns a bmmfit whose $fit is the bare mock_fit number, so
# nothing that reads draws runs on it. The prior draws are reached through the
# internal generic prior_parameter_draws(), for which this file registers a
# method.

# A `bmmodel`-shaped object that needs no bmm: `model_parameters()` reads the
# slots, not `bmm::parameter_info()`, so the free set is names of `links` less
# `fixed_parameters`
sbc_model <- function(free = c("kappa", "thetat"), fixed = NULL) {
  names <- c(free, names(fixed))
  links <- as.list(stats::setNames(rep("identity", length(names)), names))
  stub_bmmodel(names, links = links, fixed = as.list(fixed))
}

# The brms draw names the mock fit carries by default
sbc_mock_variables <- function() {
  c("b_kappa_Intercept", "b_thetat_Intercept", "sd_id__kappa_Intercept")
}

# A mock fit carrying prior draws under brms's variable names. The values are a
# deterministic function of row and column, so a test can find any draw again
# after subsetting.
sbc_mock_fit <- function(variables = sbc_mock_variables(), n_draws = 50L) {
  values <- vapply(
    seq_along(variables),
    function(k) seq_len(n_draws) + 100 * k,
    numeric(n_draws)
  )
  dimnames(values) <- list(NULL, variables)
  structure(
    list(prior_draws = posterior::as_draws_matrix(values)),
    class = c("sbcmockfit", "mockfit")
  )
}

# Goes through `subsample_prior_draws()`, as the default method does, so the
# coverage check and the draw-count error are the real ones: a stub ignoring
# `variables` would hide a mismatch
mock_parameter_draws <- function(fit, n_sims, variables, seed = NULL,
                                 everything = FALSE, ...) {
  subsample_prior_draws(
    fit$prior_draws, check_count(n_sims, "n_sims"), variables, seed,
    everything = everything
  )
}

registerS3method(
  "prior_parameter_draws", "sbcmockfit", mock_parameter_draws,
  envir = asNamespace("bmmtools")
)

# Prior draws a `mixture2p` simulation can run from: the SDs positive, the
# correlation inside (-1, 1), no random numbers, so a test can assert on a row.
# `subjects` are the labels whose `r_` draws the matrix carries.
sbc_prior_draws <- function(n_draws = 60L, group = "id", subjects = NULL) {
  k <- seq_len(n_draws)
  values <- cbind(
    b_kappa_Intercept = log(4) + 0.01 * k,
    b_thetat_Intercept = stats::qlogis(0.7) + 0.005 * k,
    sd_kappa = 0.2 + 0.002 * k,
    sd_thetat = 0.3 + 0.002 * k,
    cor_pair = 0.5 * cos(k / 7)
  )
  colnames(values) <- c(
    "b_kappa_Intercept", "b_thetat_Intercept",
    paste0("sd_", group, "__kappa_Intercept"),
    paste0("sd_", group, "__thetat_Intercept"),
    paste0("cor_", group, "__kappa_Intercept__thetat_Intercept")
  )
  for (term in c("kappa", "thetat")) {
    for (i in seq_along(subjects)) {
      # deviations around zero, distinct per subject and term
      column <- 0.1 * i * sin(k / 5 + i) * if (term == "kappa") 1 else -1
      values <- cbind(values, column)
      colnames(values)[ncol(values)] <- paste0(
        "r_", group, "__", term, "[", subjects[[i]], ",Intercept]"
      )
    }
  }
  posterior::as_draws_matrix(values)
}

# A mock fitter for `sbc()`: one object serves as prior fit, read by
# prior_parameter_draws(), and as data set fit, read by SBC's
# `SBC_fit_to_draws_matrix()`. Returns `fitter` and `calls`, an environment
# holding the count `n` and the call `log`.
sbc_mock_fitter <- function(variables = NULL, n_draws = 60L, group = "id",
                            subjects = NULL, draws = NULL) {
  calls <- new.env(parent = emptyenv())
  calls$n <- 0L
  calls$log <- list()
  # a `draws` given is carried as it is, for names the default matrix cannot
  # have (a cell-means formula's `b_kappa_task1`); `variables` and `subjects`
  # are then ignored
  if (is.null(draws)) {
    # `subjects = NULL` carries no `r_` draw: a test of the subject level says
    # which labels its prior fit saw, as a real one names them after the values
    # in the user's `data`
    draws <- sbc_prior_draws(n_draws, group, subjects)
    # without `variables`, every column but `cor_`: a real fit of the default
    # recovery_formula() has none, and a mock carrying every name hides a
    # request for one
    variables <- variables %||%
      grep("^cor_", posterior::variables(draws), invert = TRUE, value = TRUE)
    draws <- posterior::subset_draws(draws, variable = variables)
  }
  fitter <- function(formula, data, model, prior = NULL, ...) {
    calls$n <- calls$n + 1L
    dots <- list(...)
    calls$log[[calls$n]] <- list(
      n_rows = nrow(data), columns = names(data),
      ids = unique(as.character(data[[1L]])),
      data = data, prior = prior,
      sample_prior = dots$sample_prior, cores = dots$cores,
      seed = dots$seed, chains = dots$chains, iter = dots$iter
    )
    structure(
      list(prior_draws = draws),
      class = c("sbcmockfit", "mockfit")
    )
  }
  # SBC hashes the backend with rlang::hash(), which serialises this
  # closure. Left in the test environment its parent chain reaches the
  # attached `package:bmmtools`, and serialize() then warns once per run
  # about it -- a warning that says nothing and would bury a real one.
  # Re-parenting to the namespace keeps everything the fitter needs and
  # stops the walk there.
  environment(fitter) <- rlang::env(
    asNamespace("bmmtools"),
    calls = calls, draws = draws
  )
  list(fitter = fitter, calls = calls)
}

# The calls that fitted a data set, i.e. every call after the prior fit
sbc_dataset_calls <- function(calls) {
  calls$log[-1L]
}

# SBC reads a fit through its own generic, so the mock fit needs a
# method there too. Registered into SBC's namespace, the way
# helper-generate.R registers extract_estimates.mockfit into bmmtools';
# guarded because SBC is in Suggests and the suite has to load without
# it.
if (requireNamespace("SBC", quietly = TRUE)) {
  registerS3method(
    "SBC_fit_to_draws_matrix", "sbcmockfit",
    function(fit, ...) fit$prior_draws,
    envir = asNamespace("SBC")
  )
}

# A real fit's draws have chains, which sbc() reads for its per-chain
# Rhat: the mock's draws, in their order, split into two chains of equal
# length (an odd last draw is left out)
sbc_mock_chains <- function(draws) {
  values <- as.matrix(posterior::as_draws_matrix(draws))
  n <- nrow(values) %/% 2L
  posterior::as_draws_array(array(
    values[seq_len(2L * n), , drop = FALSE],
    dim = c(n, 2L, ncol(values)),
    dimnames = list(NULL, NULL, colnames(values))
  ))
}

registerS3method(
  "as_draws_array", "sbcmockfit",
  function(x, ...) sbc_mock_chains(x$prior_draws),
  envir = asNamespace("posterior")
)
