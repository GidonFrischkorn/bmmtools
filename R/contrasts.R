# The contrast design. Data are generated from cell means as without contrasts; only the design the
# fit sees changes (the task column carries a contrast matrix), so the truth is transformed to the
# intercept and k - 1 contrasts brms estimates.

# `contrasts` is a k by k - 1 matrix, or a function of k such as stats::contr.treatment; NULL is
# treatment coding
check_contrasts <- function(contrasts, k, call = rlang::caller_env()) {
  if (is.null(contrasts)) {
    contrasts <- stats::contr.treatment
  }
  if (is.function(contrasts)) {
    contrasts <- tryCatch(
      contrasts(k),
      error = function(e) {
        cli::cli_abort(
          c(
            "{.arg contrasts} failed when called with {.val {k}} levels.",
            x = conditionMessage(e)
          ),
          call = call
        )
      }
    )
  }
  if (!is.matrix(contrasts) || !is.numeric(contrasts)) {
    cli::cli_abort(
      "{.arg contrasts} must be a numeric matrix or a function returning \\
       one, not {.obj_type_friendly {contrasts}}.",
      call = call
    )
  }
  if (nrow(contrasts) != k || ncol(contrasts) != k - 1L) {
    cli::cli_abort(
      c(
        "{.arg contrasts} must have {k} row{?s} and {k - 1} column{?s}, \\
         not {nrow(contrasts)} and {ncol(contrasts)}.",
        i = "One row per task level and one column per contrast."
      ),
      call = call
    )
  }
  if (anyNA(contrasts)) {
    cli::cli_abort(
      "{.arg contrasts} must not contain {.val {NA}}.",
      call = call
    )
  }
  design <- cbind(1, contrasts)
  inverse <- tryCatch(solve(design), error = function(e) NULL)
  if (is.null(inverse)) {
    cli::cli_abort(
      c(
        "{.arg contrasts} does not give an invertible design.",
        i = "Its columns must be linearly independent of each other and \\
             of the intercept."
      ),
      call = call
    )
  }
  # brms names a contrast coefficient after the design-matrix column, and
  # model.matrix() uses the contrast's column names when it has them:
  # contr.treatment(2) would make it `task2`, not the `task1` that
  # contrast_terms() and the truth use. Unnamed, it is always `task1`.
  colnames(contrasts) <- NULL
  contrasts
}

# `kappa` over two tasks becomes `kappa` (intercept) and `kappa_task1` (contrast): brms names the
# coefficient of a factor with an unnamed contrast matrix `<task_col>1` whatever the levels are
# called. contr.treatment has column names and gives `<task_col>2`, so check_contrasts() drops them.
contrast_terms <- function(par, k, task_col) {
  c(par, paste0(par, "_", task_col, seq_len(k - 1L)))
}

# with M = cbind(1, C) the design over the k task levels, mu = M beta, so beta = L mu with
# L = solve(M); population values, subject values, SDs and correlations all follow from L
contrast_map <- function(contrasts) {
  solve(cbind(1, contrasts))
}

# covariates, and any term that is not a task cell, pass through unchanged; `terms` is the cell
# terms in task_terms() order, then the covariate names
contrast_transform <- function(terms, pars, contrasts, tasks, task_col) {
  k <- length(tasks)
  map <- contrast_map(contrasts)
  cells <- task_terms(pars, tasks, task_col)
  blocks <- split(cells, rep(pars, each = k))[pars]
  new_terms <- unlist(lapply(pars, contrast_terms, k = k, task_col = task_col))
  passthrough <- setdiff(terms, cells)
  out <- matrix(
    0,
    nrow = length(new_terms) + length(passthrough),
    ncol = length(terms),
    dimnames = list(c(new_terms, passthrough), terms)
  )
  for (p in pars) {
    rownames_p <- contrast_terms(p, k, task_col)
    out[rownames_p, blocks[[p]]] <- map
  }
  for (g in passthrough) out[g, g] <- 1
  out
}

# population and subject values become beta = L mu, their covariance T Sigma T', on the link scale.
# The transform is exact: subject values are a linear function of the cell values. A contrast not
# orthogonal to the intercept gets a nonzero intercept-contrast correlation, the truth for it.
contrast_truth <- function(pars, sds, values, cors, contrasts, tasks,
                           task_col, covariates = NULL) {
  parameters <- unique(sub(
    paste0("_", task_col, "(", paste(tasks, collapse = "|"), ")$"), "",
    names(pars)
  ))
  cells <- task_terms(parameters, tasks, task_col)
  cov_names <- names(covariates)
  terms <- c(cells, cov_names)
  transform <- contrast_transform(
    terms, parameters, contrasts, tasks, task_col
  )
  new_terms <- rownames(transform)

  population <- stats::setNames(rep(0, length(terms)), terms)
  known <- intersect(terms, names(pars))
  population[known] <- pars[known]
  new_pars <- drop(transform %*% population)
  names(new_pars) <- new_terms

  # the subject values are transformed as they stand; their covariance is
  # transformed with them, so the SD and correlation truths stay exactly
  # the covariance of the values a fit sees
  new_values <- values[, terms, drop = FALSE] %*% t(transform)
  dimnames(new_values) <- list(rownames(values), new_terms)

  scale <- c(sds[cells], stats::setNames(rep(1, length(cov_names)), cov_names))
  sigma <- outer(scale, scale) * full_correlation(cors, terms)
  new_sigma <- transform %*% sigma %*% t(transform)
  new_sds <- sqrt(pmax(diag(new_sigma), 0))
  names(new_sds) <- new_terms

  correlations <- correlation_from_covariance(
    new_sigma,
    keep = c(names(new_sds)[new_sds > 0], cov_names)
  )
  list(
    # an orthogonal contrast has a true correlation of exactly zero and a
    # balanced design a true effect of exactly zero; solve() reaches them
    # as 1e-17 or so, and a truth of 1e-17 is not zero to the summary,
    # which asks whether a truth is zero before it reports a sign
    pars = zapsmall(new_pars[new_terms], digits = 12L),
    sds = new_sds[setdiff(new_terms, cov_names)],
    values = new_values,
    cors = zapsmall(correlations, digits = 12L),
    # which of the terms are effects rather than values of a parameter:
    # the same split `coefficient_kinds()` reads off a fit
    effects = setdiff(new_terms, c(parameters, cov_names))
  )
}

# `cors` names only the varying terms and the covariates; a cell whose SD is zero is absent and
# contributes a zero row and column to the covariance, which the identity gives once scaled by 0
full_correlation <- function(cors, terms) {
  out <- diag(length(terms))
  dimnames(out) <- list(terms, terms)
  if (is.null(cors) || nrow(cors) < 1L) {
    return(out)
  }
  keep <- intersect(rownames(cors), terms)
  out[keep, keep] <- cors[keep, keep]
  out
}

# cov2cor() divides by the SDs, so a term that does not vary gives NaN. cor_table() enumerates
# every pair it is given, so the result is restricted to `keep`: a constant has no correlation to
# record, and a row for one would be a row the cell-means truth never had.
correlation_from_covariance <- function(sigma, keep) {
  keep <- intersect(rownames(sigma), keep)
  out <- diag(length(keep))
  dimnames(out) <- list(keep, keep)
  if (length(keep) > 0L) {
    out[keep, keep] <- stats::cov2cor(sigma[keep, keep, drop = FALSE])
  }
  out
}
