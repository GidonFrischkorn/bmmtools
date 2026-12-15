# The grid runner.
#
# One durable file per cell, written as soon as the cell finishes; a
# resume that re-reads existing files and never depends on a temporary
# one; a smoke mode in its own directory; a preflight before the loop;
# cells ordered so the first completed block spans the design.

#' The cells of a grid, replication-major
#' @noRd
grid_cells <- function(n_rows, reps) {
  tibble::tibble(
    row = rep(seq_len(n_rows), times = reps),
    rep = rep(seq_len(reps), each = n_rows)
  )
}

#' One seed per cell, derived from the master seed
#' @noRd
cell_seed <- function(seed, row, rep) {
  if (is.null(seed)) {
    return(NA_real_)
  }
  (as.double(seed) + 7919 * row + rep) %% .Machine$integer.max
}

#' The files of one cell
#' @noRd
cell_paths <- function(dir, row, rep) {
  stem <- file.path(dir, sprintf("cell-%d-rep-%d", row, rep))
  list(
    sim = paste0(stem, "-sim.rds"), fit = stem,
    est = paste0(stem, "-est.rds"), ml = paste0(stem, "-ml")
  )
}

#' The cells of a grid with their seeds
#' @noRd
grid_cell_table <- function(n_rows, reps, seed) {
  cells <- grid_cells(n_rows, reps)
  cells$seed <- cell_seed(seed, cells$row, cells$rep)
  cells
}

#' Split a grid's cells into tasks for separate processes
#'
#' The cells of a [recovery_grid()] run, numbered as the grid numbers
#' them, cut into `n` runs of consecutive cells for `recovery_grid(cells
#' = )`. The grid orders its cells replication by replication, so a task
#' of at least `nrow(grid)` cells spans every design row, and with `n` at
#' most `reps` the tasks cost about the same whatever the rows cost. With
#' more tasks than replications, a task holds only some rows and the
#' tasks of the costly rows take longer.
#'
#' @param grid The grid that is passed to [recovery_grid()].
#' @param reps The replications that are passed to [recovery_grid()].
#' @param n The number of tasks, at most the number of cells.
#'
#' @return A list of `n` integer vectors that hold every cell exactly
#'   once. Their lengths differ by at most one, and the longer ones come
#'   first.
#'
#' @seealso [recovery_grid()], whose `cells` argument takes one element
#'   of the list.
#'
#' @examples
#' grid <- data.frame(n_subjects = c(20, 50), n_trials = c(30, 100))
#' grid_tasks(grid, reps = 10, n = 4)
#'
#' @export
grid_tasks <- function(grid, reps, n) {
  check_grid(grid)
  reps <- check_count(reps, "reps")
  n <- check_count(n, "n")
  n_cells <- nrow(grid) * reps
  if (n > n_cells) {
    cli::cli_abort(c(
      "{.arg n} is {n}, but the grid has {n_cells} cell{?s}.",
      i = "Ask for at most one task per cell."
    ))
  }
  sizes <- n_cells %/% n + (seq_len(n) <= n_cells %% n)
  unname(split(seq_len(n_cells), rep(seq_len(n), sizes)))
}

#' Check `cells`: `NULL`, `integer(0)`, or distinct cell numbers
#' @noRd
check_cells_arg <- function(cells, n_cells, call = rlang::caller_env()) {
  if (is.null(cells)) {
    return(NULL)
  }
  if (!is.numeric(cells) || any(!is.na(cells) & cells != round(cells))) {
    cli::cli_abort(
      "{.arg cells} must be whole cell numbers, not \\
       {.obj_type_friendly {cells}}.",
      call = call
    )
  }
  if (anyNA(cells) || any(cells < 1L | cells > n_cells)) {
    cli::cli_abort(
      c(
        "{.arg cells} must lie between 1 and {n_cells}, the cells of \\
         this grid.",
        i = "{.fn grid_tasks} splits them into tasks."
      ),
      call = call
    )
  }
  if (anyDuplicated(cells) > 0L) {
    cli::cli_abort("{.arg cells} must name each cell once.", call = call)
  }
  as.integer(cells)
}

#' The cells of a grid as `recovery_grid()` lists them
#' @noRd
cell_listing <- function(cells, grid, dir) {
  tibble::tibble(
    condition = sprintf("row-%d", cells$row),
    replication = cells$rep,
    n_subjects = as.integer(grid$n_subjects[cells$row]),
    n_trials = as.integer(grid$n_trials[cells$row]),
    seed = cells$seed,
    file = paste0(vapply(seq_len(nrow(cells)), function(i) {
      cell_paths(dir, cells$row[[i]], cells$rep[[i]])$fit
    }, character(1)), ".rds")
  )
}

#' @noRd
check_grid <- function(grid, required = c("n_subjects", "n_trials"),
                       call = rlang::caller_env()) {
  if (!is.data.frame(grid)) {
    cli::cli_abort(
      "{.arg grid} must be a data frame, not {.obj_type_friendly {grid}}.",
      call = call
    )
  }
  missing <- setdiff(required, names(grid))
  if (length(missing) > 0L) {
    cli::cli_abort(
      "{.arg grid} is missing the column{?s} {.val {missing}}.",
      call = call
    )
  }
  if (nrow(grid) == 0L) {
    cli::cli_abort("{.arg grid} has no rows.", call = call)
  }
  invisible(grid)
}

#' Check `reps`, `smoke` and `preflight`, apply smoke mode, create `dir`
#'
#' Shared by both forms of recovery_grid().
#'
#' @return A list with `grid`, `reps` and `dir` as run.
#' @noRd
grid_run_setup <- function(grid, reps, dir, smoke, preflight,
                           call = rlang::caller_env()) {
  reps <- check_count(reps, "reps", call = call)
  if (!rlang::is_bool(smoke) || !rlang::is_bool(preflight)) {
    cli::cli_abort(
      "{.arg smoke} and {.arg preflight} must be {.code TRUE} or \\
       {.code FALSE}.",
      call = call
    )
  }
  if (isTRUE(smoke)) {
    grid <- grid[seq_len(min(2L, nrow(grid))), , drop = FALSE]
    reps <- min(reps, 2L)
    dir <- file.path(dir, "smoke")
  }
  dir.create(dir, recursive = TRUE, showWarnings = FALSE)
  list(grid = grid, reps = reps, dir = dir)
}

#' Warn at the end of a grid about the cells that failed to fit
#' @param labels One label per failed cell (or cell and component).
#' @param message The first failure's message.
#' @noRd
warn_failed_cells <- function(labels, message, what = "cell") {
  if (length(labels) == 0L) {
    return(invisible(NULL))
  }
  # the noun is pluralised here: a string inside cli would set the quantity
  noun <- if (length(labels) == 1L) what else paste0(what, "s")
  cli::cli_warn(c(
    paste(length(labels), noun, "failed to fit: {.val {labels}}."),
    i = "The first message: {message}"
  ))
}

#' Apply a row's parameter columns
#'
#' Without tasks a column named after an entry of `pars` replaces it. With
#' tasks a column may also name a parameter whose task terms `pars` gives,
#' or a full task term: a bare column sets the bare value and every task
#' term `pars` already has, and a full-term column is applied after it, so
#' that within a row a full term still wins, as it does in
#' `simulate_recovery()`.
#'
#' @noRd
override_pars <- function(pars, row, tasks = NULL, task_col = NULL) {
  if (is.null(tasks)) {
    for (p in intersect(names(row), names(pars))) {
      pars[[p]] <- row[[p]]
    }
    return(pars)
  }
  override_task_values(pars, row, names(row), tasks, task_col)
}

#' @noRd
override_sds <- function(sds, row, tasks = NULL, task_col = NULL) {
  cols <- grep("^sd_", names(row), value = TRUE)
  if (length(cols) == 0L) {
    return(sds)
  }
  if (is.null(sds)) sds <- numeric()
  if (is.null(tasks)) {
    for (col in cols) {
      sds[sub("^sd_", "", col)] <- row[[col]]
    }
    return(sds)
  }
  # every sd_ column names a term, known to `sds` or not, as without tasks
  override_task_values(sds, row, cols, tasks, task_col,
    strip = "^sd_", add_all = TRUE
  )
}

#' The shared step of `override_pars()` and `override_sds()` with tasks
#'
#' @param cols The row columns to consider.
#' @param strip A pattern removed from a column name to give the term.
#' @param add_all Whether a column adds its term even when `x` has neither
#'   the term nor its task terms (the `sd_` columns do; a parameter column
#'   without a matching entry is some other grid column).
#' @noRd
override_task_values <- function(x, row, cols, tasks, task_col,
                                 strip = NULL, add_all = FALSE) {
  terms <- if (is.null(strip)) cols else sub(strip, "", cols)
  suffixes <- paste0("_", task_col, tasks)
  ends_in_task <- vapply(terms, function(t) {
    any(endsWith(t, suffixes))
  }, logical(1), USE.NAMES = FALSE)
  is_bare <- !ends_in_task
  for (k in which(is_bare)) {
    own <- intersect(paste0(terms[[k]], suffixes), names(x))
    if (terms[[k]] %in% names(x) || length(own) > 0L || add_all) {
      x[[terms[[k]]]] <- row[[cols[[k]]]]
      x[own] <- row[[cols[[k]]]]
    }
  }
  for (k in which(ends_in_task)) {
    term <- terms[[k]]
    suffix <- suffixes[endsWith(term, suffixes)][[1L]]
    par <- substr(term, 1L, nchar(term) - nchar(suffix))
    known <- term %in% names(x) || par %in% names(x) ||
      any(paste0(par, suffixes) %in% names(x))
    if (known || add_all) {
      x[[term]] <- row[[cols[[k]]]]
    }
  }
  x
}

#' The two terms of a `cor_<a>__<b>` column
#' @noRd
cor_column_terms <- function(col) {
  strsplit(sub("^cor_", "", col), "__", fixed = TRUE)[[1L]]
}

#' Apply a row's `cor_<a>__<b>` columns to a correlation matrix
#'
#' Starting from the identity over the named terms when `cors` is `NULL`;
#' terms `cors` lacks are added as uncorrelated dimensions first.
#'
#' @noRd
override_cors <- function(cors, row) {
  cols <- grep("^cor_", names(row), value = TRUE)
  if (length(cols) == 0L) {
    return(cors)
  }
  terms <- unique(unlist(lapply(cols, cor_column_terms)))
  have <- rownames(cors)
  dims <- c(have, setdiff(terms, have))
  out <- diag(length(dims))
  dimnames(out) <- list(dims, dims)
  if (!is.null(cors)) out[have, have] <- cors
  for (col in cols) {
    ab <- cor_column_terms(col)
    out[ab[[1L]], ab[[2L]]] <- row[[col]]
    out[ab[[2L]], ab[[1L]]] <- row[[col]]
  }
  out
}

#' Check the `cor_` columns of a grid against the model and covariates
#' @noRd
check_cor_columns <- function(grid, model, covariates, tasks = NULL,
                              task_col = NULL, call = rlang::caller_env()) {
  # every member of an alternative group: which one `pars` chose is
  # checked when the cell is simulated
  info <- model_parameters(model)
  known <- c(
    task_terms(info$candidates, tasks, task_col), info$fixed,
    names(covariates)
  )
  for (col in grep("^cor_", names(grid), value = TRUE)) {
    ab <- cor_column_terms(col)
    if (length(ab) != 2L || !all(ab %in% known) || ab[[1L]] == ab[[2L]]) {
      cli::cli_abort(
        c(
          "Grid column {.val {col}} does not name two known terms as \\
           {.code cor_<a>__<b>}.",
          i = "Known: {.val {known}}."
        ),
        call = call
      )
    }
  }
  invisible(grid)
}

#' Population values, SDs and correlations for one grid row
#'
#' A grid column named after a parameter overrides `pars` for that row;
#' a column `sd_<parameter>` overrides `sds`; a column `cor_<a>__<b>` sets
#' one correlation. With tasks, parameter and `sd_` columns may use full
#' task terms too. A `function(row)` default becomes a zero-argument
#' function applying the same overrides, so that [simulate_recovery()]
#' evaluates it under the cell seed.
#'
#' @noRd
row_values <- function(row, pars, sds, cors = NULL, tasks = NULL,
                       task_col = NULL) {
  wrap <- function(value, override) {
    if (is.function(value)) {
      force(value)
      return(function() override(value(row), row))
    }
    override(value, row)
  }
  list(
    pars = wrap(pars, function(x, r) override_pars(x, r, tasks, task_col)),
    sds = wrap(sds, function(x, r) override_sds(x, r, tasks, task_col)),
    cors = wrap(cors, override_cors)
  )
}

#' Fill in what a simulation written by an earlier version lacks
#'
#' A file from before 5.1 has no SD, correlation or covariate tables; its
#' draws were uncorrelated and it had no covariates, so they are rebuilt
#' from `sds`. A file from before 5.4 has no tasks, one from before
#' 21.1 no trial design, and one from before 21.3 no formula.
#'
#' @noRd
upgrade_simulation <- function(sim) {
  fields <- c("tasks", "task_col", "trial_design", "formula")
  for (field in setdiff(fields, names(sim))) {
    sim[field] <- list(NULL)
  }
  if (is.null(sim$trial_design_columns)) {
    sim$trial_design_columns <- character()
  }
  # a file from before 9.3 has no coding: it is cell means, whose truth is
  # the truth it already holds
  if (is.null(sim$coding)) {
    sim$coding <- "cell"
    sim["contrasts"] <- list(NULL)
    sim["cell_truth"] <- list(NULL)
  }
  if (!is.null(sim$truth$sd)) {
    return(sim)
  }
  varying <- names(sim$sds)[sim$sds > 0]
  cors <- diag(length(varying))
  dimnames(cors) <- list(varying, varying)
  sim$truth$sd <- sd_table(sim$sds)
  sim$truth$cor <- cor_table(cors)
  sim$truth$covariates <- tibble::tibble(
    id = character(), term = character(), true_value = double()
  )
  sim["cors"] <- list(if (length(varying) < 2L) NULL else cors)
  sim["covariates"] <- list(NULL)
  sim
}

#' Simulate one cell, or read it back
#'
#' With `subjects = "fixed"`, later replications take replication 1's
#' realised values as numbers, so a function-valued truth is not
#' evaluated again.
#'
#' @noRd
cell_simulation <- function(paths, model, values, row, seed, subjects,
                            first_rep, generator, covariates, tasks = NULL,
                            task_col = "task", coding = "cell",
                            contrasts = NULL, trial_design = NULL,
                            formula = NULL) {
  if (file.exists(paths$sim)) {
    sim <- readRDS(paths$sim)
    attr(sim, "subjects") <- NULL
    return(upgrade_simulation(sim))
  }
  subject_pars <- NULL
  if (identical(subjects, "fixed") && !is.null(first_rep)) {
    # under a contrast coding the first replication's `truth` is the
    # contrast truth, which is not what generated its data; the values to
    # reuse are always the cell ones
    generating <- first_rep$cell_truth %||% first_rep$truth
    subject_pars <- dplyr::bind_rows(
      generating$subjects, generating$covariates
    )
    values <- list(
      pars = first_rep$pars, sds = first_rep$sds, cors = first_rep$cors
    )
  }
  sim <- simulate_recovery(
    model, values$pars,
    n_subjects = row$n_subjects, n_trials = row$n_trials,
    sds = values$sds, cors = values$cors, covariates = covariates,
    tasks = tasks, task_col = task_col,
    coding = coding, contrasts = contrasts,
    subject_pars = subject_pars,
    formula = formula,
    trial_design = trial_design,
    generator = generator,
    seed = if (is.na(seed)) NULL else seed
  )
  # how the cell's subjects were drawn is stored with the cell only, so
  # that what is simulated, fitted and scored stays as it was
  stored <- sim
  attr(stored, "subjects") <- subjects
  write_atomic(paths$sim, function(tmp) saveRDS(stored, tmp))
  sim
}

#' The preflight: one short fit of the first cell before the loop
#' @noRd
run_preflight <- function(sim, model, formula, prior, dir, dots, fitter,
                          file = "preflight", call = rlang::caller_env()) {
  short <- utils::modifyList(dots, list(chains = 1, iter = 200))
  if (!is.null(short$warmup) && short$warmup >= 200) short$warmup <- 100
  cache_args <- c(
    list(
      formula = formula, data = sim$data, model = model,
      file = file.path(dir, file), prior = prior,
      refit = "always", .fitter = fitter
    ),
    short
  )
  started <- Sys.time()
  tryCatch(
    rlang::exec(fit_cached, !!!cache_args),
    error = function(e) {
      cli::cli_abort(
        c(
          "The preflight fit of the first cell failed; no cell was run.",
          i = "Fix the model, formula, prior or data before the grid."
        ),
        parent = e,
        call = call
      )
    }
  )
  as.double(difftime(Sys.time(), started, units = "secs"))
}

#' The version string a sidecar records
#'
#' A function of its own so that a test can pretend to be another version.
#'
#' @noRd
bmmtools_version <- function() {
  as.character(utils::packageVersion("bmmtools"))
}

#' What the grid extracts from every fit
#'
#' `ml` is `NULL`, or the record [ml_request()] makes of the `fit_ml()`
#' arguments: what a sidecar has to match before its ML rows are reused.
#'
#' @noRd
extraction_request <- function(levels = c("population", "subject"),
                               correlations = NULL,
                               cor_scale = "link",
                               links = NULL,
                               ml = NULL,
                               convergence = NULL) {
  list(
    levels = levels, correlations = correlations, cor_scale = cor_scale,
    links = links, ml = ml, convergence = convergence
  )
}

#' Validate `convergence` of recovery_grid() into `check_convergence()` args
#'
#' `NULL` keeps [check_convergence()]'s defaults. A named list gives its
#' arguments, checked against its formals before any cell runs, because a
#' misspelled threshold that reached the gate would silently score every
#' cell under the defaults.
#'
#' @noRd
check_convergence_arg <- function(convergence, call = rlang::caller_env()) {
  if (is.null(convergence)) {
    return(NULL)
  }
  if (!is.list(convergence) || !rlang::is_named(convergence)) {
    cli::cli_abort(
      c(
        "{.arg convergence} must be a named list or {.code NULL}, \\
         not {.obj_type_friendly {convergence}}.",
        i = "It gives arguments to {.fn check_convergence}."
      ),
      call = call
    )
  }
  allowed <- setdiff(
    names(formals(check_convergence.brmsfit)), c("fit", "...")
  )
  unknown <- setdiff(names(convergence), allowed)
  if (length(unknown) > 0L) {
    cli::cli_abort(
      c(
        "{.arg convergence} has no argument {.val {unknown}}.",
        i = "{.fn check_convergence} takes {.val {allowed}}."
      ),
      call = call
    )
  }
  convergence
}

#' The columns of a cell's convergence record, all missing
#'
#' A fit the gate cannot be applied to --- the mock fitter of the tests,
#' or anything that is not a `brmsfit` --- still gets a row, so that the
#' `cells` table has one shape whatever ran.
#'
#' @noRd
empty_diagnostics <- function() {
  tibble::tibble(
    max_rhat = NA_real_, min_ess_bulk = NA_real_, min_ess_tail = NA_real_,
    n_divergent = NA_integer_, n_max_treedepth = NA_integer_,
    n_variables = NA_integer_, pass = NA, failed = NA_character_
  )
}

#' The convergence gate of one cell, computed once
#'
#' The verdict goes to the extractors rather than each of them
#' recomputing it, and the whole row goes into the sidecar, so that a
#' study can report why a cell failed without reading the fit --- which,
#' as `?recovery_grid` says, it may have deleted.
#'
#' @noRd
cell_diagnostics <- function(fit, convergence = NULL) {
  if (!inherits(fit, "brmsfit")) {
    return(empty_diagnostics())
  }
  out <- rlang::exec(check_convergence, fit, !!!convergence)
  attr(out, "thresholds") <- NULL
  out
}

#' The `fit_ml()` arguments the grid owns and refuses in `ml`
#' @noRd
grid_owned_ml_args <- function() {
  c("model", "data", "file", "refit", "seed", "by")
}

#' Validate `ml` of recovery_grid() into a list of `fit_ml()` arguments
#'
#' `FALSE` is no ML fit; `TRUE` is [fit_ml()] with its defaults; a named
#' list gives arguments to it, and a name [fit_ml()] has no formal for
#' goes through its `...` to the fitter (`refresh`, `silent`, ...). The
#' grid supplies `model`, `data`, `file`, `refit` and `seed` itself and
#' its subjects are always `id`, so those are refused; `method` and
#' `prior` are checked here, before any cell runs, because [fit_ml()]
#' would otherwise refuse them once per cell.
#'
#' @return `NULL`, or a named list of arguments for [fit_ml()].
#' @noRd
check_ml_arg <- function(ml, levels, call = rlang::caller_env()) {
  if (isFALSE(ml)) {
    return(NULL)
  }
  if (isTRUE(ml)) {
    ml <- list()
  }
  is_arg_list <- is.list(ml) && !is.data.frame(ml) &&
    (length(ml) == 0L || !is.null(names(ml)) && all(nzchar(names(ml))))
  if (!is_arg_list) {
    cli::cli_abort(
      "{.arg ml} must be {.code TRUE}, {.code FALSE} or a named list of \\
       arguments for {.fn fit_ml}, not {.obj_type_friendly {ml}}.",
      call = call
    )
  }
  owned <- intersect(names(ml), grid_owned_ml_args())
  if (length(owned) > 0L) {
    cli::cli_abort(
      c(
        "{.arg ml} cannot set {.arg {owned}}; the grid supplies \\
         {?it/them}.",
        i = "Each cell is fitted on its own simulated data, cached next \\
             to the cell's files, under the cell's seed, by {.val id}."
      ),
      call = call
    )
  }
  if (!is.null(ml$method)) {
    ml$method <- rlang::arg_match0(
      ml$method, c("stan", "optim"),
      error_call = call
    )
  }
  if (!is.null(ml$prior)) {
    ml$prior <- rlang::arg_match0(
      ml$prior, c("flat", "default"),
      error_call = call
    )
  }
  # each value is legal on its own; what the grid must catch is a pair
  # that is not, because fit_ml() refuses it once per cell --- after every
  # hierarchical fit of the design has already run
  wrong_route <- if (identical(ml$method, "optim")) {
    c(
      if (identical(ml$prior, "default")) "prior",
      intersect(names(ml), c("formula", ".fitter", "draws"))
    )
  } else {
    intersect(names(ml), "nll")
  }
  if (length(wrong_route) > 0L) {
    # nolint next: object_usage_linter. Used by cli's glue interpolation.
    other <- if (identical(ml$method, "optim")) "stan" else "optim"
    cli::cli_abort(
      c(
        "{.arg {wrong_route}} {?belongs/belong} to \\
         {.code method = \"{other}\"}, not to \\
         {.code method = \"{ml$method %||% \"stan\"}\"}.",
        i = "{cli::qty(length(wrong_route))}{.fn fit_ml} would refuse \\
             {?it/them} once per cell, after every hierarchical fit had \\
             run."
      ),
      call = call
    )
  }
  # nothing consumes the dots on the optim route, so an unknown name there
  # is a typo that would reach nothing and say nothing
  if (identical(ml$method, "optim")) {
    unknown <- setdiff(names(ml), names(formals(fit_ml)))
    if (length(unknown) > 0L) {
      cli::cli_abort(
        c(
          "{.arg ml} has no argument{?s} {.val {unknown}} for \\
           {.code method = \"optim\"}.",
          i = "Unknown names reach the Stan optimiser through \\
               {.fn fit_ml}'s dots; the optim route calls no fitter."
        ),
        call = call
      )
    }
  }
  if (!"subject" %in% levels) {
    cli::cli_abort(
      c(
        "{.arg ml} needs the {.val subject} level, but {.arg levels} \\
         does not include it.",
        i = "A subject-wise ML fit has estimates at the subject level \\
             only."
      ),
      call = call
    )
  }
  ml
}

#' The record of an ML request a sidecar stores and has to match
#'
#' Every argument that changes the ML rows, at its `fit_ml()` default
#' when not given, so that `ml = TRUE` and `ml = list(prior = "flat")`
#' make the same record. The fit itself is cached by its own key; this
#' record also covers what is applied after the fit (`ci_level`,
#' `max_abs_link`), so a change there re-extracts from the cached fit.
#' A formula enters deparsed, as in the cache key. `.fitter` is not part
#' of what the rows are.
#'
#' @return `NULL` when `ml` is, else a named list of plain values.
#' @noRd
ml_request <- function(ml) {
  if (is.null(ml)) {
    return(NULL)
  }
  record <- list(
    formula = NULL, method = "stan", prior = "flat", ci_level = 0.95,
    draws = 1000, max_abs_link = 20, start = NULL, nll = NULL
  )
  given <- intersect(names(ml), names(record))
  # `[<-` with a list keeps a NULL element where `$<-` would drop it
  record[given] <- ml[given]
  record["formula"] <- list(formula_key(record$formula))
  # as for `init` in the cache key: a closure differs in every environment
  # it is built in, so what enters is its text
  record["nll"] <- list(function_key(record$nll))
  record
}

#' Validate `levels`, `correlations` and `cor_scale` of recovery_grid()
#' @noRd
check_extraction_args <- function(levels, correlations, cor_scale,
                                  call = rlang::caller_env()) {
  if (!is.character(levels) || length(levels) == 0L) {
    cli::cli_abort(
      "{.arg levels} must be one or more of {.val {c(\"population\", \\
       \"subject\", \"effect\", \"sd\")}}.",
      call = call
    )
  }
  levels <- unique(rlang::arg_match(
    levels, c("population", "subject", "effect", "sd"),
    multiple = TRUE, error_call = call
  ))
  if (!is.null(correlations)) {
    bad <- !is.character(correlations) || length(correlations) == 0L ||
      anyNA(correlations)
    if (bad) {
      cli::cli_abort(
        "{.arg correlations} must be {.code NULL} or one or more of \\
         {.val {c(\"model\", \"draws\", \"point\")}}.",
        call = call
      )
    }
    correlations <- unique(rlang::arg_match(
      correlations, c("model", "draws", "point"),
      multiple = TRUE, error_call = call
    ))
  }
  cor_scale <- rlang::arg_match(
    cor_scale, c("link", "natural"),
    error_call = call
  )
  if ("model" %in% correlations && identical(cor_scale, "natural")) {
    cli::cli_abort(
      c(
        "The {.val model} estimator is on the link scale only.",
        i = "Use {.code cor_scale = \"link\"}, or leave {.val model} out of \\
             {.arg correlations}."
      ),
      call = call
    )
  }
  list(levels = levels, correlations = correlations, cor_scale = cor_scale)
}

#' Read a cell's sidecar when it matches the cell and the request
#'
#' It matches when its key is the cell's cache key, it was written by this
#' version of bmmtools, it holds every requested level and estimator
#' (and, for correlations, the requested scale), and, with an ML fit
#' requested, its ML record is the request's. What it holds beyond the
#' request is dropped, so that the result is what a fresh extraction
#' would give. An unreadable file counts as no sidecar.
#'
#' The set-level sidecar of the component form stores its keys, one per
#' component, under `keys` and no estimates; `key_field` names the field.
#'
#' @return The trimmed sidecar, or `NULL`.
#' @noRd
read_sidecar <- function(path, key, request, key_field = "key") {
  if (!file.exists(path)) {
    return(NULL)
  }
  stored <- tryCatch(readRDS(path), error = function(e) NULL)
  scale_ok <- is.null(request$correlations) ||
    identical(stored$cor_scale, request$cor_scale)
  # decision 49: a table without the 50 % interval or, since Milestone 22,
  # the posterior moments is out of date
  cor_current <- is.null(request$correlations) ||
    (is.list(stored) && has_current_columns(stored$cor_estimates))
  current <- is.list(stored) && has_current_columns(stored$estimates) &&
    cor_current
  matches <- is.list(stored) &&
    identical(stored[[key_field]], key) &&
    identical(stored$bmmtools_version, bmmtools_version()) &&
    all(request$levels %in% stored$levels) &&
    all(request$correlations %in% stored$correlations) &&
    scale_ok &&
    current
  if (!matches) {
    return(NULL)
  }
  estimates <- stored$estimates
  if (!is.null(estimates)) {
    stored$estimates <- estimates[estimates$level %in% request$levels, ]
  }
  # `[["ml"]]`, not `$ml`: `$` on a list matches partially, so a sidecar
  # holding `ml_estimates` and no `ml` would answer with the rows
  if (is.null(request$ml)) {
    stored["ml_estimates"] <- list(NULL)
  } else if (!ml_current(stored, request)) {
    # the ML record is stale or absent while the hierarchical extraction
    # is current. Dropping the whole sidecar would refit the hierarchical
    # model too --- and once the fit files have been deleted, as
    # ?recovery_grid says they may be, that is the whole design resampled
    # to change `max_abs_link`. The caller runs ML alone.
    stored["ml"] <- list(NULL)
    stored["ml_estimates"] <- list(NULL)
  }
  if (is.null(request$correlations)) {
    stored["cor_estimates"] <- list(NULL)
  } else if (!is.null(stored$cor_estimates)) {
    cors <- stored$cor_estimates
    cors <- cors[cors$estimator %in% request$correlations, ]
    stored$cor_estimates <- cors[
      order(match(cors$estimator, request$correlations)), ,
      drop = FALSE
    ]
  }
  stored
}

#' Whether a stored table has the columns this version extracts
#'
#' The version stays 0.2.0 across Milestones 12 and 22 (decision 49), so a
#' sidecar written before the 50 % interval or the posterior moments
#' existed passes the version test. Its tables are what give it away:
#' without `ci_low_50` or `post_sd_link` the cell is re-extracted from its
#' cached fit, which costs a read and no refit. A table that is absent
#' (the set-level sidecar has no estimates) or empty has nothing to be
#' missing.
#'
#' @param columns The columns to look for.
#' @noRd
has_current_columns <- function(x, columns = optional_estimate_columns()) {
  if (is.null(x) || !is.data.frame(x) || nrow(x) == 0L) {
    return(TRUE)
  }
  all(columns %in% names(x))
}

#' Whether a sidecar's ML rows answer the ML request
#' @noRd
ml_current <- function(stored, request) {
  identical(stored[["ml"]], request$ml) &&
    has_current_columns(stored[["ml_estimates"]])
}

#' Write a sidecar: its key(s), what it was extracted with, the extraction
#'
#' @param keys A named list, `list(key = )` for a cell or a component,
#'   `list(keys = )` for the set-level sidecar.
#' @param levels Whether to record the requested levels (the set-level
#'   sidecar holds no estimates and records none).
#' @noRd
write_sidecar <- function(path, keys, request, extracted, levels = TRUE) {
  sidecar <- c(
    keys,
    list(bmmtools_version = bmmtools_version()),
    if (levels) list(levels = request$levels),
    list(
      correlations = request$correlations,
      cor_scale = request$cor_scale
    ),
    # only when ML rows are stored, so a sidecar without them keeps the
    # shape it had before there was an ML fit
    if (!is.null(request$ml)) list(ml = request$ml),
    extracted
  )
  write_atomic(path, function(tmp) saveRDS(sidecar, tmp))
}

#' Everything the grid keeps from one fit, while it is in memory
#' @noRd
extract_cell <- function(fit, sim, request) {
  diagnostics <- cell_diagnostics(fit, request$convergence)
  # the gate is computed once and its verdict handed to the extractors,
  # rather than each of them recomputing it under the defaults. A fit
  # the gate cannot be applied to keeps whatever verdict its own
  # extract_estimates() method reaches.
  gate <- if (is.na(diagnostics$pass)) NULL else as.logical(diagnostics$pass)
  # an extract_estimates() method of another fit class may not give the
  # 50 % interval; stored as NA, the sidecar still has the columns
  estimates <- fill_optional_estimates(extract_estimates(
    fit,
    level = request$levels, converged = gate
  ))
  converged <- NULL
  if (nrow(estimates) > 0L) converged <- as.logical(estimates$converged[[1L]])

  cor_estimates <- NULL
  if (!is.null(request$correlations)) {
    cov_names <- names(sim$covariates)
    covariates <- NULL
    if (length(cov_names) > 0L) {
      covariates <- as.data.frame(sim$data)[c("id", cov_names)]
    }
    cor_estimates <- extract_correlations(
      fit,
      estimator = request$correlations, covariates = covariates,
      scale = request$cor_scale, links = request$links,
      converged = converged
    )
  }

  subject_means <- empty_subject_means()
  if (nrow(sim$truth$subjects) > 0L) {
    subject_means <- subject_means_from_draws(
      extract_subject_draws(fit), sim$truth$covariates
    )
  }
  list(
    estimates = estimates, cor_estimates = cor_estimates,
    subject_means = subject_means, diagnostics = diagnostics
  )
}

#' What the cell was run with, for the runtime table
#'
#' The sampler arguments of the grid's `...`, by name, with `NULL` for
#' what was not given. Nothing else records them: the cache key holds
#' their hashes, which cannot be read back, and `cores`, `threads` and
#' `refresh` never enter it at all.
#'
#' @noRd
cell_sampler <- function(dots) {
  names <- c(
    "chains", "iter", "warmup", "thin", "threads", "cores", "backend",
    "algorithm"
  )
  out <- lapply(names, function(name) dots[[name]])
  names(out) <- names
  out$threads <- threads_key(out$threads)
  out
}

#' A `brms::threading()` object as a number of threads, or `NA`
#' @noRd
threads_key <- function(threads) {
  if (is.null(threads)) {
    return(NA_integer_)
  }
  value <- if (is.list(threads)) threads$threads else threads
  if (!is.numeric(value) || length(value) != 1L) {
    return(NA_integer_)
  }
  as.integer(value)
}

#' The subject-wise ML fit of one cell, on the same simulated data
#'
#' One [fit_ml()] call per cell, cached at `path` under the cell's seed,
#' so a resume reuses the ML fit as it reuses the hierarchical one. A
#' failure is the cell's ML status, not the grid's: the hierarchical fit
#' of the cell is still scored.
#'
#' @return A list with `status`, `message`, `estimates` (a `bmmtools_ml`,
#'   or `NULL`) and `elapsed`.
#' @noRd
run_cell_ml <- function(sim, model, path, seed, ml) {
  # the member of an alternative group the cell simulated (D91): fit_ml()
  # reads it from its formula or its start values, so the grid gives the
  # one its route reads unless `ml` already does; both equal fit_ml()'s
  # own defaults, so a model without alternatives is called as before
  if (length(alternative_groups(model)) > 0L &&
        is.null(ml$formula) && is.null(ml$start)) {
    if (identical(ml$method, "optim")) {
      free <- model_parameters(model, names(sim$pars))$free
      ml$start <- stats::setNames(rep(0, length(free)), free)
    } else {
      ml$formula <- no_pooling_formula(model, named = names(sim$pars))
    }
  }
  args <- c(
    list(model = model, data = sim$data, file = path, refit = "on_change"),
    if (!is.na(seed)) list(seed = seed),
    ml
  )
  started <- Sys.time()
  result <- tryCatch(
    list(
      status = "ok", message = NA_character_,
      estimates = rlang::exec(fit_ml, !!!args)
    ),
    error = function(e) {
      list(
        status = "error", message = redact_local_paths(conditionMessage(e)),
        estimates = NULL
      )
    }
  )
  result$elapsed <- as.double(difftime(Sys.time(), started, units = "secs"))
  result
}

#' Fit one cell and extract its estimates, or read them from its sidecar
#'
#' With `ml` (a list of [fit_ml()] arguments), the cell's ML fit follows
#' the hierarchical one and its rows go into the sidecar with the ML
#' record, so that a resume reads both or neither. When the ML fit fails
#' the sidecar is written without it and a resume tries the ML fit again.
#'
#' @return A list with `status`, `message`, `estimates`, `cor_estimates`,
#'   `subject_means`, `elapsed`, `converged`, and with `ml` also
#'   `ml_estimates`, `ml_status`, `ml_message` and `ml_elapsed`.
#' @noRd
run_cell <- function(sim, model, formula, prior, paths, seed, dots, fitter,
                     request = extraction_request(), ml = NULL) {
  fit_dots <- c(if (!is.na(seed)) list(seed = seed), dots)
  cache_args <- c(
    list(
      formula = formula, data = sim$data, model = model,
      file = paths$fit, prior = prior, .fitter = fitter
    ),
    fit_dots
  )
  # a cell whose hierarchical fit fails has no ML status: it is not scored
  ml_run <- list(
    status = NA_character_, message = NA_character_, estimates = NULL,
    elapsed = NA_real_
  )
  started <- Sys.time()
  result <- tryCatch(
    {
      key <- cache_key(formula, sim$data, model, prior, fit_dots)$key
      extracted <- read_sidecar(paths$est, key, request)
      reused <- !is.null(extracted)
      if (is.null(extracted)) {
        fit <- rlang::exec(fit_cached, !!!cache_args)
        extracted <- extract_cell(fit, sim, request)
        # the time the fit took, not the time this cell took: on a
        # resume that reuses the fit, fit_cached() reports the first
        # run's time from the meta file beside it
        extracted$fit_seconds <- attr(fit, "bmmtools_cache")$seconds %||%
          NA_real_
        extracted$sampler <- cell_sampler(dots)
        written <- request
        if (!is.null(ml)) {
          ml_run <- run_cell_ml(sim, model, paths$ml, seed, ml)
          extracted["ml_estimates"] <- list(ml_run$estimates)
          if (!identical(ml_run$status, "ok")) written["ml"] <- list(NULL)
        }
        write_sidecar(paths$est, list(key = key), written, extracted)
      } else if (!is.null(ml) && is.null(extracted$ml_estimates)) {
        # the hierarchical rows are current and the ML ones are not: run
        # the ML fit alone and rewrite the sidecar around the rows already
        # there, rather than refitting a model nothing asked about
        ml_run <- run_cell_ml(sim, model, paths$ml, seed, ml)
        extracted["ml_estimates"] <- list(ml_run$estimates)
        written <- request
        if (!identical(ml_run$status, "ok")) written["ml"] <- list(NULL)
        write_sidecar(
          paths$est, list(key = key), written,
          extracted[c(
            "estimates", "cor_estimates", "subject_means", "diagnostics",
            "fit_seconds", "sampler", "ml_estimates"
          )]
        )
      } else if (!is.null(ml)) {
        # the sidecar matched the ML record, so its ML rows are current
        ml_run <- list(
          status = "ok", message = NA_character_,
          estimates = extracted$ml_estimates, elapsed = 0
        )
      }
      list(
        status = "ok", message = NA_character_,
        estimates = extracted$estimates,
        cor_estimates = extracted$cor_estimates,
        subject_means = extracted$subject_means,
        diagnostics = extracted$diagnostics %||% empty_diagnostics(),
        fit_seconds = extracted$fit_seconds %||% NA_real_,
        sampler = extracted$sampler %||% cell_sampler(list()),
        reused = reused
      )
    },
    error = function(e) {
      list(
        status = "error", message = redact_local_paths(conditionMessage(e)),
        estimates = NULL
      )
    }
  )
  result$elapsed <- as.double(difftime(Sys.time(), started, units = "secs"))
  result$converged <- NA
  if (!is.null(result$estimates) && nrow(result$estimates) > 0L) {
    result$converged <- result$estimates$converged[[1L]]
  }
  if (is.null(result$diagnostics)) result$diagnostics <- empty_diagnostics()
  if (is.null(result$fit_seconds)) result$fit_seconds <- NA_real_
  if (is.null(result$sampler)) result$sampler <- cell_sampler(list())
  if (!is.null(ml)) {
    result["ml_estimates"] <- list(ml_run$estimates)
    result$ml_status <- ml_run$status
    result$ml_message <- ml_run$message
    result$ml_elapsed <- ml_run$elapsed
  }
  result
}

#' Write what the grid was run with, once per directory
#'
#' The cell files say what each cell is; nothing until now said what the
#' grid is. [collect_grid()] reads this record to rebuild a result from
#' the cell files alone, on a machine that has neither the fits nor the
#' package versions that produced them.
#'
#' A record that differs from the one stored is rewritten and the change
#' is named, never made silently: a directory reused with a different
#' design is the one case where the cell files and the record disagree.
#'
#' @noRd
write_grid_record <- function(dir, record) {
  path <- file.path(dir, "grid.rds")
  record <- c(
    record,
    list(
      bmmtools_version = bmmtools_version(),
      bmm = package_version_string("bmm"),
      brms = package_version_string("brms"),
      created = Sys.time()
    )
  )
  stored <- if (file.exists(path)) {
    tryCatch(readRDS(path), error = function(e) NULL)
  }
  if (!is.null(stored)) {
    changed <- grid_record_changes(stored, record)
    if (length(changed) == 0L) {
      return(invisible(path))
    }
    cli::cli_inform(
      "Rewriting {.file {path}}: {.val {changed}} differ{?s/} from the \\
       record already there."
    )
  }
  dir.create(dir, recursive = TRUE, showWarnings = FALSE)
  write_atomic(path, function(tmp) saveRDS(record, tmp))
  invisible(path)
}

#' The `fit` key of the grid record in `dir`, or `NULL`
#'
#' `NULL` also for a record written without `cells`, which has none, and
#' for one that cannot be read.
#'
#' @noRd
stored_grid_fit <- function(dir) {
  path <- file.path(dir, "grid.rds")
  stored <- if (file.exists(path)) {
    tryCatch(readRDS(path), error = function(e) NULL)
  }
  if (is.list(stored)) stored$fit
}

#' The fields of a grid record that differ from the stored one
#' @noRd
grid_record_changes <- function(stored, record) {
  # `trial_design` is written only when given, and `fit` only by a call
  # with `cells`, so a design dropped on a rerun, or a full run over a
  # setup call's record, shows only in the stored record; every other field
  # is always written, and comparing the union of all of them would flag
  # every record from a version that wrote a field since removed
  compare <- setdiff(
    union(
      names(record),
      intersect(names(stored), c("trial_design", "formula", "fit"))
    ),
    "created"
  )
  compare[!vapply(compare, function(name) {
    identical(stored[[name]], record[[name]])
  }, logical(1))]
}

#' Check a slice's call against the record its setup call wrote (D116)
#'
#' A slice never writes `grid.rds`: many may run at once, and the record
#' is what every one of them is checked against. One whose call differs
#' would write cells of another grid under this grid's names.
#'
#' @noRd
check_grid_record <- function(dir, record, call = rlang::caller_env()) {
  path <- file.path(dir, "grid.rds")
  stored <- if (file.exists(path)) {
    tryCatch(readRDS(path), error = function(e) NULL)
  }
  setup <- "Run the setup call, the same call with {.code cells = \\
            integer(0)}, before any slice."
  if (!file.exists(path)) {
    cli::cli_abort(
      c(
        "{.file {path}} does not exist, so {.arg cells} has no grid to \\
         take its cells from.",
        i = setup
      ),
      call = call
    )
  }
  if (!is.list(stored)) {
    cli::cli_abort(
      c("{.file {path}} cannot be read as a grid record.", i = setup),
      call = call
    )
  }
  if (is.null(stored$fit)) {
    # a record written by a call without `cells` says nothing about the
    # prior, model or fitter arguments, so no slice can be checked against it
    cli::cli_abort(
      c(
        "{.file {path}} was not written by a setup call.",
        i = setup
      ),
      call = call
    )
  }
  # `cores` does not change what a fit draws (it is not in a cell's key)
  stored$sampler$cores <- NULL
  record$sampler$cores <- NULL
  record <- c(
    record,
    list(
      bmmtools_version = bmmtools_version(),
      bmm = package_version_string("bmm"),
      brms = package_version_string("brms")
    )
  )
  changed <- grid_record_changes(stored, record)
  if (length(changed) > 0L) {
    cli::cli_abort(
      c(
        "This call differs from the one that set up {.file {dir}}: \\
         {.val {changed}} differ{?s/}.",
        i = if ("fit" %in% changed) {
          "{.val fit} covers the prior, the model and formula of every \\
           row, the fitter's arguments other than {.arg cores}, and \\
           {.arg prior_sd}."
        },
        i = "A slice must be the setup call with only {.arg cells} \\
             changed."
      ),
      call = call
    )
  }
  invisible(path)
}

#' What decides the fits of a grid beyond its record's fields
#'
#' A hash of every row's formula and model, the prior, the fitter's
#' arguments and `prior_sd`. `cores` is left out: it changes how fast a
#' fit runs, not what it draws, and is not in a cell's cache key either,
#' so a slice may run on fewer cores than the setup call named.
#'
#' @noRd
grid_fit_key <- function(rows, formula_for, model_for, prior, dots,
                         prior_sd) {
  dots <- dots[setdiff(names(dots), c("cores", "refresh", "silent"))]
  dots <- lapply(dots, function(x) if (is.function(x)) function_key(x) else x)
  rlang::hash(list(
    formulas = lapply(rows, function(i) formula_key(formula_for(i))),
    models = lapply(rows, model_for),
    prior = prior,
    dots = dots[sort(names(dots))],
    prior_sd = prior_sd
  ))
}

#' The prior SDs a slice scores with: given, or the setup call's record
#' @noRd
slice_prior_sd <- function(prior_sd, dir, levels,
                           call = rlang::caller_env()) {
  if (!is.character(prior_sd)) {
    return(prior_sd)
  }
  # subject rows have no contraction (D63), so no table was written
  if (length(intersect(levels, c("population", "effect", "sd"))) == 0L) {
    return(NULL)
  }
  stored <- read_prior_sd_record(dir)
  if (is.null(stored)) {
    cli::cli_abort(
      c(
        "{.file {prior_sd_record_path(dir)}} does not exist, so a slice \\
         has no prior SDs to read.",
        i = "Run the setup call with the same {.arg prior_sd} first."
      ),
      call = call
    )
  }
  stored
}

#' Bind one table of every scored cell, labelled with its cell
#' @noRd
bind_cells <- function(ok, cells, table_of) {
  dplyr::bind_rows(lapply(ok, function(i) {
    out <- table_of(i)
    out$replication <- rep(cells$rep[[i]], nrow(out))
    out$condition <- rep(sprintf("row-%d", cells$row[[i]]), nrow(out))
    out
  }))
}

#' Score the correlations of every cell that has estimates
#' @noRd
score_cell_correlations <- function(runs, sims, cells, ok, request, links) {
  if (is.null(request$correlations)) {
    return(NULL)
  }
  estimates <- bind_cells(ok, cells, function(i) runs[[i]]$cor_estimates)
  truth <- lapply(
    stats::setNames(nm = c("cor", "subjects", "covariates")),
    function(name) bind_cells(ok, cells, function(i) sims[[i]]$truth[[name]])
  )
  if (nrow(estimates) == 0L || nrow(truth$cor) == 0L) {
    cli::cli_warn(
      "Correlations were requested, but no cell has a correlation pair to \\
       score."
    )
    return(NULL)
  }
  recover_correlations(
    estimates, truth,
    estimator = request$correlations, scale = request$cor_scale,
    links = links
  )
}

#' Check `recovery_grid()`'s `prior_sd` before anything runs
#' @noRd
check_grid_prior_sd <- function(prior_sd, call = rlang::caller_env()) {
  if (is.null(prior_sd)) {
    return(NULL)
  }
  if (is.data.frame(prior_sd)) {
    return(check_prior_sd_table(prior_sd, call = call))
  }
  named <- is.character(prior_sd) && length(prior_sd) == 1L &&
    prior_sd %in% c("fit", "analytic")
  if (named) {
    return(prior_sd)
  }
  cli::cli_abort(
    c(
      "{.arg prior_sd} must be {.code NULL}, {.val fit}, {.val analytic} \\
       or a table of prior SDs, not {.obj_type_friendly {prior_sd}}.",
      i = "A table has the columns {.val term}, {.val level} and \\
           {.val prior_sd_link}."
    ),
    call = call
  )
}

#' The prior SD table a grid scores against (D89)
#'
#' One source per distinct formula, model and prior among the rows that
#' ran, never one per cell: a prior-only fit does not depend on the
#' design's size beyond needing data to be called with, so the first
#' cell of the first row in each set provides it. The table carries the
#' row's `condition` so that rows with different priors stay apart.
#'
#' @noRd
grid_prior_sd <- function(prior_sd, cells, sims, model_for, formula_for,
                          prior, dir, dots, fitter, levels) {
  if (is.null(prior_sd) || is.data.frame(prior_sd)) {
    return(prior_sd)
  }
  # subject rows have no contraction (D63): nothing to fit for
  if (length(intersect(levels, c("population", "effect", "sd"))) == 0L) {
    return(NULL)
  }
  rows <- sort(unique(cells$row))
  sets <- vapply(rows, function(r) {
    rlang::hash(list(formula_key(formula_for(r)), model_for(r), prior))
  }, character(1))
  if (identical(prior_sd, "analytic")) {
    return(grid_analytic_prior_sd(
      rows, sets, cells, sims, model_for, formula_for
    ))
  }
  tables <- list()
  for (set in unique(sets)) {
    r <- rows[sets == set][[1L]]
    i <- which(cells$row == r)[[1L]]
    tables[[set]] <- prior_sd_from_fit(
      grid_prior_fit(
        set, formula_for(r), sims[[i]]$data, model_for(r), prior,
        cells$seed[[i]], dir, dots, fitter
      ),
      levels
    )
  }
  bind_row_tables(tables[sets], rows)
}

#' The grid's prior SD tables, one per row, stacked with a `condition`
#' @noRd
bind_row_tables <- function(tables, rows) {
  dplyr::bind_rows(lapply(seq_along(rows), function(k) {
    out <- tables[[k]]
    if (is.null(out)) {
      return(NULL)
    }
    out$condition <- rep(sprintf("row-%d", rows[[k]]), nrow(out))
    out[c("term", "level", "prior_sd_link", "condition")]
  }))
}

#' `prior_sd = "analytic"`: bmm's default priors once per set, and, for
#' an intercept brms centres, the predictor means of every cell of the
#' row (`bmm::standata()`, read only when one is centred).
#'
#' The stored table has one prior SD per term and row (`condition`), and
#' [recover()] matches it by row alone, so a row whose cells have
#' different means (covariates drawn anew in each replication) cannot
#' carry a per-cell SD: the centred intercepts of the parameters whose
#' means differ are `NA` there, and the message names the row. One table
#' per distinct priors and means, so that its message comes once.
#'
#' `bmm::default_prior()` is called without `prior`: `recovery_grid()`
#' refuses `prior` with `"analytic"`.
#' @noRd
grid_analytic_prior_sd <- function(rows, sets, cells, sims, model_for,
                                   formula_for) {
  rlang::check_installed("bmm", "for the default priors.")
  priors <- list()
  for (set in unique(sets)) {
    r <- rows[sets == set][[1L]]
    i <- which(cells$row == r)[[1L]]
    priors[[set]] <- prior_rows(bmm::default_prior(
      formula_for(r), sims[[i]]$data, model_for(r)
    ))
  }
  keys <- character(length(rows))
  tables <- list()
  for (k in seq_along(rows)) {
    set <- sets[[k]]
    r <- rows[[k]]
    means <- NULL
    varying <- character()
    if (any(population_prior_rows(priors[[set]])$centred)) {
      row_means <- grid_row_means(
        sims[cells$row == r], formula_for(r), model_for(r)
      )
      means <- row_means$means
      varying <- row_means$varying
    }
    keys[[k]] <- rlang::hash(list(set, means, if (length(varying) > 0L) r))
    if (is.null(tables[[keys[[k]]]])) {
      tables[[keys[[k]]]] <- prior_sd_table_impl(
        priors[[set]],
        means = means,
        no_means = if (length(varying) > 0L) {
          sprintf(
            "differ between the replications of grid row %d, where the \\
             table keeps one prior SD per row",
            r
          )
        } else {
          no_data_reason()
        }
      )
    }
  }
  bind_row_tables(tables[keys], rows)
}

#' The predictor means of a grid row's cells, as [design_means()] gives
#' them, and the parameters whose means differ between the cells
#'
#' A cell is read through `bmm::standata()` only when the data columns
#' the formula reads differ from every cell read before it, so a row of
#' identical designs costs one call and a row of redrawn covariates one
#' per replication. A parameter whose means differ between any two cells
#' is dropped from `means`.
#' @noRd
grid_row_means <- function(sims, formula, model) {
  pieces <- Filter(rlang::is_formula, unclass(formula))
  vars <- unique(unlist(lapply(pieces, function(f) all.vars(rlang::f_rhs(f)))))
  first <- NULL
  seen <- character()
  varying <- character()
  for (sim in sims) {
    data <- sim$data
    key <- rlang::hash(data[intersect(vars, names(data))])
    if (key %in% seen) next
    seen <- c(seen, key)
    means <- design_means(bmm::standata(formula, data, model))
    if (is.null(first)) {
      first <- means
      next
    }
    same <- vapply(names(first), function(par) {
      isTRUE(all.equal(first[[par]], means[[par]]))
    }, logical(1))
    varying <- union(varying, names(first)[!same])
  }
  first[varying] <- NULL
  list(means = first, varying = varying)
}

#' Keep the prior SD table a grid scored with, for [collect_grid()]
#'
#' A table, not a fit, so that it travels with the cell files to the
#' machine that collects them. A run without one removes an earlier
#' run's, so that a collection never contracts against priors the grid
#' it reproduces did not use.
#'
#' @noRd
write_prior_sd_record <- function(dir, prior_sd) {
  path <- prior_sd_record_path(dir)
  if (is.null(prior_sd)) {
    if (file.exists(path)) unlink(path)
    return(invisible(NULL))
  }
  write_atomic(path, function(tmp) saveRDS(prior_sd, tmp))
  invisible(path)
}

#' @noRd
prior_sd_record_path <- function(dir) {
  file.path(dir, "prior-sd.rds")
}

#' The prior-only fit of one prior set, cached in the grid's directory
#'
#' The backend is named in the call, so the cache key records the one
#' that ran rather than resolving it again later (#24).
#'
#' @noRd
grid_prior_fit <- function(set, formula, data, model, prior, seed, dir,
                           dots, fitter) {
  backend <- resolve_backend(dots$backend)
  dots <- dots[setdiff(names(dots), c("sample_prior", "backend"))]
  args <- c(
    list(
      formula = formula, data = data, model = model, prior = prior,
      file = file.path(dir, paste0("prior-", substr(set, 1L, 12L))),
      sample_prior = "only",
      backend = backend,
      .fitter = fitter
    ),
    if (!is.na(seed)) list(seed = seed),
    dots
  )
  rlang::exec(fit_cached, !!!args)
}

#' Score every cell that has estimates
#'
#' @return A `bmmtools_recovery` with the attributes `correlations` (a
#'   `bmmtools_cor_recovery`, or absent) and `subject_means`.
#' @noRd
score_cells <- function(runs, sims, cells, links, scale = "natural",
                        request = extraction_request(), prior_sd = NULL) {
  ok <- which(vapply(runs, function(r) r$status == "ok", logical(1)))
  if (length(ok) == 0L) {
    cli::cli_abort("No cell produced a fit; nothing to score.")
  }

  estimates <- bind_cells(ok, cells, function(i) runs[[i]]$estimates)
  truth_of <- function(name) {
    bind_cells(ok, cells, function(i) sims[[i]]$truth[[name]])
  }
  # the names truth_pop and truth_sub reach the `call` attribute
  truth_pop <- truth_of("population")
  truth_sub <- truth_of("subjects")

  pieces <- list()
  if ("population" %in% request$levels) {
    pieces$population <- recover(
      estimates[estimates$level == "population", ],
      truth_pop,
      scale = scale, links = links, prior_sd = prior_sd
    )
  }
  # a cell-means simulation has no effect table at all, which is not the
  # same as an empty one: binding a missing table is an error, so the
  # level is skipped before the bind rather than after it
  has_effects <- any(vapply(
    ok, function(i) !is.null(sims[[i]]$truth$effect), logical(1)
  ))
  if ("effect" %in% request$levels && has_effects) {
    truth_effect <- truth_of("effect")
    if (nrow(truth_effect) > 0L) {
      # effects are scored on the link scale whatever `scale` says: a
      # contrast between link-scale values is not a contrast between
      # their inverse links
      pieces$effect <- recover(
        estimates[estimates$level == "effect", ],
        truth_effect,
        level = "effect", scale = "link", prior_sd = prior_sd
      )
    }
  }
  if ("subject" %in% request$levels && nrow(truth_sub) > 0L) {
    subjects <- estimates[estimates$level == "subject", ]
    if (!is.null(request$ml)) {
      # the ML rows are subject rows and nothing else: an ML fit has no
      # population or sd level. They are bound here, before scoring, so
      # that both estimators meet one truth and summary() groups them.
      # The natural scale needs `links`, which the ML rows do not carry.
      has_ml <- ok[vapply(ok, function(i) {
        !is.null(runs[[i]]$ml_estimates)
      }, logical(1))]
      ml_rows <- bind_cells(has_ml, cells, function(i) {
        tibble::as_tibble(runs[[i]]$ml_estimates)
      })
      subjects <- dplyr::bind_rows(subjects, ml_rows)
    }
    pieces$subjects <- recover_subjects(
      subjects, truth_sub,
      scale = scale, links = links
    )
  } else if (!is.null(request$ml)) {
    cli::cli_abort(c(
      "{.arg ml} was requested, but there is no subject level to score \\
       it at.",
      i = "The ML rows are subject rows; nothing varies between subjects \\
           in this grid."
    ))
  }
  truth_sd <- truth_of("sd")
  if ("sd" %in% request$levels && nrow(truth_sd) > 0L) {
    # SDs are scored on the link scale whatever `scale` says
    pieces$sd <- recover(
      estimates[estimates$level == "sd", ],
      truth_sd,
      level = "sd", scale = "link", prior_sd = prior_sd
    )
  }
  if (length(pieces) == 0L) {
    cli::cli_abort(
      "Nothing to score at the level{?s} {.val {request$levels}}."
    )
  }
  out <- new_bmmtools_recovery(
    dplyr::bind_rows(lapply(pieces, tibble::as_tibble)),
    scale = scale,
    ci_level = attr(pieces[[1L]], "ci_level"),
    call = attr(pieces[[1L]], "call")
  )

  attr(out, "correlations") <- score_cell_correlations(
    runs, sims, cells, ok, request, links
  )
  subject_means <- dplyr::bind_rows(
    label_subject_means(
      empty_subject_means(), list(), character(), character(), integer()
    ),
    lapply(ok, function(i) {
      label_subject_means(
        runs[[i]]$subject_means, sims[[i]]$truth, names(sims[[i]]$covariates),
        condition = sprintf("row-%d", cells$row[[i]]),
        replication = cells$rep[[i]]
      )
    })
  )
  attr(subject_means, "links") <- links
  attr(out, "subject_means") <- subject_means
  out
}

#' Refuse the model estimator when the default formula correlates nothing
#'
#' Without it the grid would fail to find a model correlation only after
#' every cell ran. `"within"` without tasks falls back to `"none"` in
#' [recovery_formula()], so it is refused too.
#'
#' @noRd
check_model_correlations <- function(correlations, formula, re_cor, tasks,
                                     call = rlang::caller_env()) {
  uncorrelated <- identical(re_cor, "none") ||
    (identical(re_cor, "within") && is.null(tasks))
  if ("model" %in% correlations && is.null(formula) && uncorrelated) {
    hint <- if (is.null(tasks)) {
      "{.code re_cor = \"all\"}"
    } else {
      "{.code re_cor = \"within\"} or {.code re_cor = \"all\"}"
    }
    cli::cli_abort(
      c(
        "{.code correlations = \"model\"} needs correlated random effects, \\
         but the default formula has none.",
        i = paste0(
          "Use ", hint, ", a {.arg formula} with correlated terms such as \\
           {.code (1 | p | id)}, or the {.val draws} and {.val point} \\
           estimators."
        )
      ),
      call = call
    )
  }
  invisible(NULL)
}

#' The model of grid row 1, evaluated when `model` is a function
#'
#' Evaluated once, before anything else, because its form decides which
#' form of the grid runs. A grid that is not a data frame with rows is left
#' to `check_grid()`.
#'
#' @noRd
grid_first_model <- function(model, grid) {
  if (!is.function(model) || !is.data.frame(grid) || nrow(grid) == 0L) {
    return(model)
  }
  model(grid[1L, , drop = FALSE])
}

#' Is `x` a non-empty plain list of components?
#' @noRd
is_component_list <- function(x) {
  is.list(x) && !is.object(x) && length(x) > 0L &&
    all(vapply(x, inherits, logical(1), what = "bmmtools_component"))
}

#' The formula of one grid row
#'
#' `formula` is `NULL` (the default formula of the row's model), a
#' `bmmformula`, or a `function(row)` returning one.
#'
#' @noRd
grid_formula <- function(formula, row, i, model, re_cor, task_col,
                         coding = "cell", pars = NULL,
                         call = rlang::caller_env()) {
  if (is.null(formula)) {
    return(recovery_formula(
      model,
      re_cor = re_cor, task_col = task_col, coding = coding, pars = pars
    ))
  }
  if (!is.function(formula)) {
    return(formula)
  }
  out <- formula(row)
  if (!inherits(out, "bmmformula")) {
    cli::cli_abort(
      "{.arg formula} returned {.obj_type_friendly {out}} for grid row {i}; \\
       it must return a {.cls bmmformula}.",
      call = call
    )
  }
  out
}

#' Run a parameter-recovery grid
#'
#' The loop the validation scripts in bmm wrote by hand, with the
#' requirements their overnight runs taught: one durable
#' file per cell written as soon as the cell finishes, a resume that
#' reads those files and needs no temporary state, a smoke mode in its
#' own directory, a preflight fit that catches a compile or init error
#' before any cell runs, and cells ordered so that the first completed
#' block spans the design rather than exhausting one level.
#'
#' @param model A `bmmodel`, or a function of one grid row (a one-row
#'   data frame) returning one, for models whose constructor depends on
#'   the design. Or a list of [recovery_component()]s, or a function of the
#'   row returning such a list, to simulate several models for the same
#'   people and fit each on its own; see the section "Components".
#' @param grid A data frame with the columns `n_subjects` and `n_trials`
#'   (with components, `n_subjects` only; see "Components" for their
#'   columns).
#'   A column named after a parameter gives that cell's population value
#'   on the link scale, overriding `pars`; a column `sd_<parameter>`
#'   overrides `sds`; a column `cor_<a>__<b>` sets the correlation of two
#'   parameters or covariates (the names in either order). With `tasks`,
#'   these columns may also use full task terms (`kappa_task2`,
#'   `sd_kappa_task2`, `cor_kappa_task1__kappa_task2`); a bare parameter
#'   column sets every task, and a full-term column in the same row
#'   overrides it for its task. A SimDesign design is a data frame and
#'   works as is.
#' @param pars,sds,cors Defaults for every cell, as in
#'   [simulate_recovery()]. Each may also be a `function(row)` of the
#'   one-row grid data frame, evaluated under the cell's seed, which draws
#'   new hyperparameters for every data set; the grid columns above are
#'   applied to its result.
#' @param covariates As in [simulate_recovery()], the same for every cell.
#' @param tasks,task_col As in [simulate_recovery()], the same for every
#'   cell. With `tasks`, the default formula is
#'   `recovery_formula(model, re_cor = re_cor, task_col = task_col)`.
#' @param coding,contrasts As in [simulate_recovery()], the same for every
#'   cell. `coding = "contrast"` needs `tasks`, makes the default formula
#'   `1 + task` rather than `0 + task`, and scores the intercept and the
#'   contrasts in place of the cell means. What is simulated does not
#'   change, so a grid can be run under both codings from one set of
#'   generating values.
#' @param dir Directory for the per-cell files; created if missing.
#' @param reps Replications per cell.
#' @param formula A `bmmformula`; `NULL` means [recovery_formula()] of the
#'   cell's model; or a `function(row)` of the one-row grid data frame
#'   returning a `bmmformula`, called once per row, for designs whose
#'   formula depends on the row. For a custom `m3` with its built-in
#'   generator the formula also holds the activations, so it reaches the
#'   generator too (see [simulate_recovery()]) and is written to the grid
#'   record.
#'
#'   For a model with alternative parameterizations (from bmm 1.4.1,
#'   `criterion` and `bias` of `sdt_yn` and `sdt_rating`), `pars` chooses
#'   the member that is simulated and recovered, and the default formula
#'   of each cell writes that member, as `recovery_formula(pars = )` does.
#'   A given formula, or a `formula` or `start` in `ml`, must estimate the
#'   same member; one that names the other, or names neither while `pars`
#'   chose the non-default member, is refused before any cell is fitted.
#'   A function `pars` is checked as each row's first cell is simulated,
#'   so a mismatch in a later row stops the grid after the earlier rows'
#'   fits. With
#'   `ml`, each cell's ML fit estimates the cell's member.
#' @param prior Passed to [fit_cached()]; with components, `NULL` or a list
#'   with a prior per component.
#' @param prior_sd The prior SD each posterior is contracted against
#'   (#16): `NULL` (the default) for no contraction and no
#'   extra fit; `"fit"` to fit the prior alone (`sample_prior = "only"`)
#'   once per distinct formula, model and prior among the grid's rows,
#'   cached in `dir` through [fit_cached()] with the backend named, and
#'   reused by every cell that shares it; `"analytic"` for the closed
#'   forms of [prior_sd_table()] applied to bmm's default priors
#'   (`bmm::default_prior()`; it refuses `prior`), which needs no fit and
#'   leaves `NA` where there is no closed form. An intercept brms centres
#'   takes the predictor means of the row's cells (`bmm::standata()`):
#'   exact where every cell of a row has the same means, as task
#'   contrasts do, and `NA`, with a message naming the row, where they
#'   differ, as covariates drawn anew in each replication make them; or
#'   a table as [recover()] takes it, which may carry a `condition`
#'   column (`"row-1"`, ...) to differ between rows. With `"analytic"`,
#'   every cell is simulated before the first fit. Subject
#'   rows have no contraction. The table used is written to
#'   `<dir>/prior-sd.rds`, which [collect_grid()] reads.
#' @param trial_design As in [simulate_recovery()], the same for every
#'   cell. A data frame without `id` needs every row of the grid to have
#'   its number of rows as `n_trials`; a function of `n_trials` serves a
#'   grid whose `n_trials` varies. Checked against every row before any
#'   cell runs, and recorded in `<dir>/grid.rds`.
#' @param generator As in [simulate_recovery()].
#' @param seed Master seed. Each cell derives its own from it and the
#'   cell's row and replication, so a cell is reproducible on its own:
#'   the cell's seed fixes its simulated data, the initial values of its
#'   chains and the sampler, so a rerun gives the same draws (see "Seed"
#'   in [fit_cached()] for what it does not fix: dynamic within-chain
#'   threading, the caller's `RNGkind()` and another platform's
#'   arithmetic). `NULL` leaves
#'   everything unseeded and records `NA`.
#' @param subjects `"redraw"` draws new subject values in every
#'   replication; `"fixed"` draws them once per row and reuses them, so
#'   replications become a simulated retest of the same people. The
#'   realised population values, SDs, correlations and covariate values of
#'   replication 1 are reused too.
#' @param re_cor Passed to [recovery_formula()] when `formula` is `NULL`.
#' @param scale The scale recovery is scored on, as in [recover()];
#'   natural by default.
#' @param levels The estimate levels extracted from every fit and scored:
#'   one or more of `"population"`, `"subject"` and `"sd"` (the
#'   between-subject standard deviations, always scored on the link
#'   scale).
#' @param correlations `NULL` (the default) for no correlations, or one or
#'   more of the estimators of [extract_correlations()], `"model"`,
#'   `"draws"` and `"point"`, to extract and score the between-subject
#'   correlations of every cell, pairs with covariates included.
#' @param cor_scale The scale the correlations are extracted and scored
#'   on, `"link"` or `"natural"`. The `"model"` estimator exists on the
#'   link scale only.
#' @param ml `FALSE`, the default, fits every cell hierarchically only.
#'   `TRUE` also fits every cell subject by subject with [fit_ml()] on
#'   the same simulated data, and scores both estimators against one
#'   truth at the subject level; the ML rows carry `estimator = "ml"`. A
#'   named list gives arguments to [fit_ml()] (`prior`, `draws`,
#'   `max_abs_link`, `ci_level`, `formula`, `.fitter`, and through its
#'   `...` the fitter's own, such as `refresh = 0, silent = 2` to quiet
#'   the optimiser); `model`, `data`, `file`, `refit`, `seed` and `by`
#'   are the grid's. Needs `"subject"` in `levels`. See the section
#'   "Subject-wise ML".
#' @param convergence `NULL`, the default, gates every cell with
#'   [check_convergence()]'s defaults. A named list gives its arguments
#'   (`rhat_max`, `ess_bulk_min`, `ess_tail_min`, `divergent_max`,
#'   `treedepth_max`, `variables`), checked before any cell runs. The
#'   gate is computed once per cell and its whole diagnostics row is
#'   stored in the cell's sidecar, so a study can report why a cell
#'   failed without reading the fit.
#' @param smoke `TRUE` runs the first two rows with two replications
#'   into `<dir>/smoke`, so a smoke run never overwrites a full one.
#' @param preflight Run the first cell once with one chain and 200
#'   iterations into `<dir>/preflight` before the loop. Skipped when the
#'   first cell already has a cached fit or a sidecar that can be used.
#' @param cells Which cells this call runs, to split one grid over several
#'   processes. `NULL`, the default, runs every cell. `integer(0)` is the
#'   setup call: it runs no cell. Cell numbers (one element of
#'   [grid_tasks()]) run those cells of the full grid. See "Running a grid
#'   in several processes".
#' @param refit What to do with a cell whose stored simulation in `dir`
#'   was made from other values than this call's (other true values, SDs,
#'   correlations, design, seed or generator; see "Stored cells").
#'   `"stop"`, the default, stops before anything in `dir` is written and
#'   names each such cell and what differs. `"on_change"` removes those
#'   cells' simulation, fit and sidecar and simulates and fits them again,
#'   with a message per cell; the cells that match are read as before. A
#'   slice (`cells` with cell numbers) always stops: the setup call is the
#'   one to redo the cells. A grid of components is not checked yet and
#'   takes only `"stop"`.
#' @param workers Where the cells are fitted. `NULL`, the default, or `1`
#'   fits them one after another in this R process. A whole number `n` of
#'   2 or more starts up to `n` local workers (a [future::multisession]
#'   plan), never more than the call has cells to fit, and shuts them down
#'   when it returns; `"plan"` uses the
#'   workers of the [future::plan()] you have set, such as
#'   `future::multicore`, a `future::cluster` or
#'   `future.mirai::mirai_multisession`, and leaves it as it is. Needs the
#'   future package and a single number as `seed`. See "Workers in one
#'   session".
#' @param ... Passed to [fit_cached()] and so to the fitter: `chains`,
#'   `iter`, `warmup`, `backend`, `cores`, ...
#' @param .fitter As in [fit_cached()].
#'
#' @return A `bmmtools_recovery` object over every cell that produced a
#'   fit, at the requested `levels`, with a `condition` column
#'   (`"row-<i>"`) naming the grid row. `summary()` groups by condition.
#'   Its attributes:
#'   * `cells`: a tibble with one row per cell (`condition`,
#'     `replication`, `n_subjects`, `n_trials`, `seed`, `file`, `status`,
#'     `elapsed` in seconds, `converged`), followed by the cell's
#'     convergence record (`max_rhat`, `min_ess_bulk`, `min_ess_tail`,
#'     `n_divergent`, `n_max_treedepth`, `n_variables`, `failed`) and
#'     what it was run with (`fit_seconds`, `chains`, `iter`,
#'     `threads`). All of these come from the cell's sidecar, so a
#'     resumed grid reports them without reading a fit. `elapsed` is how
#'     long the cell took in this run, read time included;
#'     `fit_seconds` is how long the fit itself took when it was run.
#'   * `grid`: the grid as run. The same record, with everything else the
#'     grid was called with, is written to `<dir>/grid.rds`, which is
#'     what [collect_grid()] reads.
#'   * `correlations`: with `correlations` requested, a
#'     `bmmtools_cor_recovery` from [recover_correlations()] over every
#'     cell, with `condition` and `replication`; otherwise `NULL`.
#'   * `subject_means`: a tibble with one row per cell, subject and term:
#'     `condition`, `replication`, `id`, `term`, `covariate` (whether the
#'     term is a covariate), the posterior `mean` and `median` on the link
#'     scale, and `true_value`, the generating value on the link scale (a
#'     covariate's value is its own mean, median and true value). Its
#'     attribute `links` is the model's link table. [subject_table()]
#'     turns it into one row per subject.
#'   * `ml_cells`: with `ml`, a tibble with one row per cell (`condition`,
#'     `replication`, `status`, `elapsed`, `n_subjects`, `n_converged`,
#'     `converged`, `file`) for the ML fit; see "Subject-wise ML".
#'     `cells` stays one row per cell and describes the hierarchical fit.
#'   * `run_info`: one row per call that reached its cells in `dir`
#'     (this one included), in the order they started, read from
#'     `<dir>/run-info/`: `call` (`"all"`, `"setup"` or `"slice"`),
#'     `cells` (as text, `"1-3,7"`), `n_cells`, `n_reused` (cells whose
#'     hierarchical results were read from their sidecar, not fitted),
#'     `n_failed`, `started`, `ended`, `pid`, `backend` and `workers`
#'     (how the cells were fitted: `"sequential"` and 1, or the future
#'     backend and the number of its workers, 0 when every cell was read
#'     from its sidecar), `process_mark` (the environment variable that
#'     marks the processes the call started, see [grid_processes()]; these
#'     three are `NA` in a record written before bmmtools kept them), the
#'     scheduler's
#'     `scheduler`, `job_id`, `array_job_id`, `array_task_id` and
#'     `cores_granted` (`NA` without one, as on a cloud VM), then every
#'     [run_info()] column. `ended`, `n_reused` and `n_failed` are `NA`
#'     while the call runs, and stay `NA` for a call that never finished
#'     its cells: a process that was stopped, or an R error outside a
#'     cell's fit once the cells had started (data that cannot be
#'     generated, say). A cell whose fit errors is counted in `n_failed`
#'     instead.
#'
#'   With cell numbers in `cells`, the object holds those cells only, and
#'   [collect_grid()] reads the whole grid. The setup call returns,
#'   invisibly, a tibble of every cell (`condition`, `replication`,
#'   `n_subjects`, `n_trials`, `seed`, `file`).
#'
#' @details
#' A cell whose fit errors is recorded with `status = "error"` and the
#' grid goes on; a warning at the end names the failed cells. A cell
#' whose data cannot be generated stops the grid, because that is a
#' design error rather than a sampler accident. Cell files are
#' `cell-<row>-rep-<rep>-sim.rds` (data and truth) and
#' `cell-<row>-rep-<rep>.rds` with its `.key` (the fit, through
#' [fit_cached()]); a resume reads an existing simulation file rather
#' than regenerating, so a cached fit and its truth always match.
#'
#' **Stored cells.** With a single model, before anything is written,
#' every stored simulation the call would read is compared with what the
#' call would simulate for that cell: the population values, SDs and
#' correlations (after the row's columns, the tasks and the coding are
#' applied, and a function-valued truth is evaluated under the cell seed),
#' the number of subjects and trials, the seed, the covariates, the tasks
#' and their coding and contrasts, the trial design, the generator, the
#' model, and the formula a generator reads. Numbers count as equal up to
#' a relative difference of 1e-12. Under `subjects = "fixed"` a later
#' replication must also hold its first replication's subjects, and is
#' stale whenever that one is. Each simulation file also records the
#' `subjects` its cell was drawn under, and a later replication drawn
#' under the other one is stale. A field a simulation written by an
#' earlier bmmtools lacks is not compared; for `subjects`, such a cell is
#' taken to be drawn under the `subjects` in `<dir>/grid.rds`, which holds
#' the last call's value. What a cell differs in is handled by `refit`.
#'
#' Some changes are not seen, so use a new `dir` for them. Without a
#' `seed`, a `pars`, `sds` or `cors` given as a function draws other
#' values on every call and is not compared (the arguments that are not
#' functions still are). A user `generator` is recorded only as being one,
#' so another generator function is not seen. A `trial_design` function is
#' compared by its text, so a changed value it takes from its environment
#' is not seen. In a folder written by an earlier bmmtools, a call with
#' fewer `reps` and the other `subjects` rewrites that record, so later
#' replications it did not read are not seen to be drawn under the other
#' `subjects`. A grid of components is not checked yet.
#'
#' **The sidecar.** While a fit is in memory, everything scored from it is
#' written to `cell-<row>-rep-<rep>-est.rds`: the estimates at `levels`,
#' the correlations, the subject means, and what they were extracted
#' with (the cell's cache key, the bmmtools version, `levels`,
#' `correlations`, `cor_scale`). A resume uses the sidecar without
#' reading the fit when the key and the version match and it holds every
#' requested level and estimator, so the fit files may be deleted once a
#' grid has run. Otherwise the cell goes through [fit_cached()] again,
#' which reuses a cached fit, and the sidecar is rewritten.
#' A sidecar written before bmmtools stored the central 50 % interval
#' counts as out of date for the same reason: it is re-extracted from the
#' cached fit, not refitted.
#'
#' @section Backend:
#' Use cmdstanr (`backend = "cmdstanr"`, or no `backend` and no
#' `brms.backend` option with cmdstanr installed, which is what bmm then
#' picks). It compiles a model once and
#' every cell with the same Stan code reuses the executable; rstan
#' compiles again for every fit. Measured 2026-10-04 on a `mixture2p`
#' grid (bmm 1.3.2.9000, brms 2.23.0, rstan 2.32.7, cmdstanr 0.9.0,
#' CmdStan 2.40.0, Apple M3 Max): under rstan each fit spent 19 to 23 s
#' compiling, 77 to 85 % of a small cell (10 to 20 subjects, 50 trials, 2
#' chains of 500 iterations) and 22 to 23 % of a cell of 40 subjects, 100
#' trials and 4 chains of 2000 iterations; under cmdstanr the one compile
#' took about 6 s and each later cell 0.03 to 0.05 s to find the
#' executable. cmdstanr keeps executables in [tempdir()] unless told
#' otherwise, so a grid resumed in a new R session compiles once more;
#' `options(cmdstanr_write_stan_file_dir = "<a directory that persists>")`
#' avoids that. The same holds for [sbc()].
#'
#' @section Running a grid in several processes:
#' A grid can be run as one setup call and then as slices, each in its
#' own R process (one per core group of a large machine, or one per
#' job), all writing into one `dir`:
#'
#' 1. The setup call, `cells = integer(0)`, runs once. It writes
#'    `grid.rds`, runs the preflight, fits the priors of `prior_sd` and
#'    writes `prior-sd.rds`, and simulates every cell. It fits no cell.
#' 2. Each slice is the same call with `cells = grid_tasks(grid, reps,
#'    n)[[k]]`. It checks its call against `grid.rds`, including the
#'    prior, model, formula, fitter arguments and `prior_sd` the setup
#'    call recorded, and stops when they differ or when no setup call
#'    wrote `grid.rds`. It fits its cells only and writes neither record.
#' 3. [collect_grid()] reads the cells of all slices as one grid.
#'
#' A full run (`cells = NULL`) in a `dir` that a setup call wrote, with
#' the setup call's arguments, leaves `grid.rds` as it is, and slices can
#' still run. One with another prior, model, formula, fitter arguments
#' (other than `cores`) or `prior_sd` rewrites `grid.rds` without what
#' the slices are checked against, since it may also have rewritten
#' `prior-sd.rds`; every slice after it stops until the setup call is run
#' again. One with another `seed` or `reps` rewrites `grid.rds` with its
#' own `seed` and `reps` but keeps what the slices are checked against, so
#' slices with its `seed` and `reps` are accepted. With `prior_sd =
#' "fit"`, `prior-sd.rds` holds the prior SDs of the old seed until that
#' run has fitted its priors: start slices only after it has returned,
#' and if it was stopped, run it or the setup call with its `seed` again
#' first.
#'
#' A cell has the seed and the files the full grid gives it, whichever
#' slice runs it and in whatever order, so the slices together write the
#' cells one call with `cells = NULL` writes. That needs a single number
#' as `seed` (a call with `cells` and any other `seed` is refused), and
#' each slice in its own R process under one [RNGkind()]: a slice started
#' by hand as a future runs the generator of its worker (L'Ecuyer-CMRG
#' under `future.seed = TRUE`), and its fits would differ. Within a slice,
#' `workers` spreads its cells over workers without that risk (see
#' "Workers in one session"). Slices given by
#' [grid_tasks()] share no cell; do not run the same cell in two
#' processes at once. Start the slices after the setup call has returned:
#' it simulates the cells last. A slice that is stopped and run again
#' resumes, like any grid. A slice may name fewer `cores` than the setup
#' call. Its sidecars then record those `cores` among the sampler
#' arguments where a sequential run's sidecars record its own; no result
#' reads that field, and a cell's cache key leaves `cores` out, so the
#' fits and estimates are the same. Each process compiles the Stan model
#' once (see "Backend"). Do not point `cmdstanr_write_stan_file_dir` at
#' one directory for processes that start together: they would compile
#' the same executable at the same time.
#'
#' The component form (a list of models) does not take `cells`, and
#' neither does `smoke = TRUE`.
#'
#' @section Workers in one session:
#' With `workers`, the cells of one call are fitted on several R worker
#' processes, so a machine with many cores runs one call instead of one
#' process per slice. A count starts at most that many local workers,
#' never more than the call has cells to fit, and none when every cell is
#' already stored; `"plan"` uses the workers of the plan you have set.
#'
#' The result, every cell file and every cache key are those of the same
#' call without `workers`, under any backend, so a run can be resumed with
#' other workers or none:
#'
#' * This session simulates every cell and runs the preflight and the
#'   prior fits of `prior_sd`; a worker only fits a cell, under the cell's
#'   own seed and this session's [RNGkind()]. A call with `workers`
#'   therefore needs a single number as `seed`.
#' * The bmm and brms options of this session, such as `brms.backend`,
#'   apply on the workers.
#' * A cell fails, with a message that says why, when its worker runs
#'   another bmmtools version than this session, or would fit it with
#'   another bmm, brms or Stan toolchain. A worker of a plan bmmtools
#'   starts (`workers = n`) loads the installed bmmtools: after
#'   `devtools::load_all()`, set a plan whose workers load the same code
#'   and use `workers = "plan"`.
#'
#' Before the first cell is sent, a warning says when the workers' fits
#' would ask for more cores than the machine has. Inside a multisession
#' worker the `mc.cores` option is 1, so give `cores` explicitly when the
#' chains of a cell should run in parallel. Each process compiles the Stan
#' model once (see "Backend").
#'
#' With `cells`, the cells of the slice are spread over its workers. The
#' setup call (`cells = integer(0)`) accepts `workers` and starts none, so
#' one list of arguments serves the setup call and every slice. The
#' component form does not take `workers`.
#'
#' **Stopping a run.** Every call, with or without `workers`, sets an
#' environment variable (`BMMTOOLS<pid>_<time>`, recorded as
#' `process_mark` in its run record before the first fit) that the workers
#' it starts and the Stan chains of every fit inherit. A call that ends
#' with an error or an interrupt (`Ctrl-C`, `SIGINT`) stops those
#' processes before it returns. A process killed with `SIGTERM` or
#' `SIGKILL` runs no R code, so its workers and chains can outlive it:
#' [grid_processes()] finds them from the run records and stops them. To
#' put a time limit on a run, prefer `timeout -s INT -k <grace>` to a
#' plain `timeout`. Without the ps package the mark is still set, and a
#' failed call says that its processes were not stopped.
#'
#' @section Subject-wise ML:
#' With `ml`, every cell is fitted twice on the same simulated data: the
#' hierarchical fit, and one [fit_ml()] call with no pooling, cached as
#' `cell-<row>-rep-<rep>-ml.rds` under the cell's seed. The ML rows are
#' bound to the hierarchical subject rows before scoring, so the result
#' has both estimators at the subject level, `"bayes"` and `"ml"`,
#' against one truth; `summary()` reports them as separate rows and
#' `plot_recovery(color_by = "estimator")` colours them. An ML fit has no
#' population or `sd` level, so those levels stay hierarchical only, and
#' its subject means are not added to `subject_means`. The `...` of the
#' grid (`chains`, `iter`, `backend`, `refresh`, ...) belong to the
#' hierarchical fit and do not reach [fit_ml()]; `ml = list(draws = ,
#' refresh = 0)` and the other [fit_ml()] arguments do.
#'
#' The sidecar records the ML request (its prior, draws, interval level,
#' link-scale range and formula) with the ML rows, and a resume reuses
#' them only when the request is the same; a change to `max_abs_link` or
#' `ci_level` re-extracts from the cached ML fit without refitting, and a
#' change to `prior`, `draws` or `formula` refits through [fit_cached()].
#' A cell whose ML fit fails keeps its hierarchical rows, is recorded
#' with `status = "error"` in `ml_cells`, and is named in a warning at
#' the end; its sidecar is written without ML rows, so a resume tries the
#' ML fit again. There is no ML preflight: a compile error of the
#' no-pooling model shows up as every cell's ML status.
#'
#' Within a cell, a subject whose ML estimate leaves the link-scale range
#' keeps its row with `estimate = NA` and `converged = FALSE`, as
#' [fit_ml()] documents; the recovery rows carry that verdict per subject
#' and term, and `ml_cells` counts the subjects per cell. Report `n` next
#' to any comparison of the two estimators.
#'
#' @section Components:
#' With `model` a list of [recovery_component()]s (or a `function(row)`
#' returning one, the same components by name in every row), each cell
#' simulates one set with [simulate_components()] under the cell's seed
#' and fits every component on its own through [fit_cached()]. `pars`,
#' `sds`, `generator`, `trial_design`, `tasks`, `task_col`, `re_cor` and
#' `formula` belong to the components and are errors here; `cors`,
#' `covariates`, `seed`, `reps`, `scale`, `levels`, `correlations`,
#' `cor_scale`, `smoke`, `preflight` and `...` keep their meaning, and
#' `prior` is `NULL` or a list by component, as in [fit_components()].
#' `subjects = "fixed"` is not supported for components yet. A component
#' cannot be named `sim`, `est`, `cor` or `sd`.
#'
#' Grid columns: `n_subjects`; `n_trials_<comp>` for a component's number
#' of trials (a plain `n_trials` column is an error); `<comp>_<par>` or
#' `<comp>_<par>_<task_col><level>` for population values, a bare parameter
#' setting every task and a full term overriding it; `sd_<comp>_<par>` for
#' SDs; `cor_<a>__<b>` with prefixed terms or covariates, in either order.
#' They apply to numeric `pars` and `sds` of a component and to the result
#' of a function-valued one. A missing value (`NA`) leaves the component's
#' value, so a column may name a task that only some rows have. A column
#' whose component or term is unknown is an error; so is a column whose
#' prefix is no component but whose remainder is a term of one, such as a
#' misspelt component name. Other columns are left for `model` and `cors`
#' functions.
#'
#' Files per cell: `cell-<row>-rep-<rep>-sim.rds` holds the set;
#' `cell-<row>-rep-<rep>-<comp>.rds` (with its `.key`) each fit; a sidecar
#' `cell-<row>-rep-<rep>-<comp>-est.rds` per component holds its estimates
#' and, with `"model"` requested, its model correlations; and
#' `cell-<row>-rep-<rep>-cor.rds` holds what needs every fit, the
#' correlations of [extract_correlations()] on the set of fits (covariates
#' included) and the subject means, with the components' keys. A resume in
#' which every sidecar matches reads no fit; otherwise the fits are obtained
#' through [fit_cached()], which reuses cached ones, and the stale sidecars
#' are rewritten. The preflight fits every component of the first cell
#' into `<dir>/preflight-<comp>`, and is skipped when each of them has a
#' cached fit or a usable sidecar.
#'
#' The result is one `bmmtools_recovery` with prefixed terms (`a_kappa`,
#' `b_c_task1`); `converged` is that component fit's verdict, and
#' `scale = "natural"` uses every component's links. The `cells` attribute
#' has one row per cell and component, with a `component` column; the
#' `correlations` and `subject_means` attributes use prefixed terms, so
#' [subject_table()] works on the result. A component whose fit fails is
#' recorded as `"error"` for that cell, the cell's other components are
#' still scored, its correlations and subject means are skipped, and the
#' grid goes on.
#'
#' Correlations between parameters of separately fitted components are
#' attenuated by the reliabilities of both estimates; see "Separate fits"
#' in [extract_correlations()]. The `"model"` estimator works within one
#' fit only and needs a component `formula` with correlated terms.
#'
#' @examples
#' \dontrun{
#' out <- recovery_grid(
#'   bmm::mixture2p(resp_error = "y"),
#'   grid = expand.grid(n_subjects = c(20, 50), n_trials = c(30, 100)),
#'   pars = c(kappa = log(8), thetat = qlogis(0.75)),
#'   sds = c(kappa = 0.3, thetat = 0.5),
#'   dir = "fits/mixture2p", reps = 10, seed = 1,
#'   chains = 4, iter = 2000, backend = "cmdstanr"
#' )
#' summary(out)
#' }
#'
#' @export
recovery_grid <- function(model,
                          grid,
                          pars,
                          dir,
                          reps = 1,
                          sds = NULL,
                          cors = NULL,
                          covariates = NULL,
                          tasks = NULL,
                          task_col = "task",
                          coding = c("cell", "contrast"),
                          contrasts = NULL,
                          formula = NULL,
                          prior = NULL,
                          prior_sd = NULL,
                          trial_design = NULL,
                          generator = NULL,
                          seed = NULL,
                          subjects = c("redraw", "fixed"),
                          re_cor = c("none", "within", "all"),
                          scale = c("natural", "link"),
                          levels = c("population", "subject"),
                          correlations = NULL,
                          cor_scale = "link",
                          convergence = NULL,
                          ml = FALSE,
                          smoke = FALSE,
                          preflight = TRUE,
                          cells = NULL,
                          refit = c("stop", "on_change"),
                          workers = NULL,
                          ...,
                          .fitter = NULL) {
  refit <- rlang::arg_match(refit)
  workers <- check_workers_arg(workers)
  first_model <- grid_first_model(model, grid)
  prior_sd <- check_grid_prior_sd(prior_sd)
  if (identical(prior_sd, "analytic") && !is.null(prior)) {
    # measured 2026-10-05 on bmm 1.3.2.9000: default_prior(prior = )
    # replaces bmm's own priors where bmm() merges them, so the closed
    # forms would describe priors the fits did not use
    cli::cli_abort(c(
      "{.code prior_sd = \"analytic\"} reads bmm's default priors and \\
       cannot take {.arg prior} into account.",
      i = "Use {.code prior_sd = \"fit\"}, or pass {.fn prior_sd_table} \\
           of one fitted cell as the table."
    ))
  }
  if (is_component_list(first_model)) {
    if (!is.null(cells)) {
      cli::cli_abort(
        "{.arg cells} is not supported for a grid of components."
      )
    }
    if (!identical(refit, "stop")) {
      cli::cli_abort(
        "{.arg refit} is not supported for a grid of components yet."
      )
    }
    if (!is.null(workers)) {
      cli::cli_abort(
        "{.arg workers} is not supported for a grid of components."
      )
    }
    if (!is.null(prior_sd)) {
      cli::cli_abort(c(
        "{.arg prior_sd} is not supported for a grid of components yet.",
        i = "Score the components with {.fn recover} and its \\
             {.arg prior_sd}."
      ))
    }
    given <- c(
      pars = !missing(pars), sds = !missing(sds),
      tasks = !missing(tasks), task_col = !missing(task_col),
      formula = !missing(formula), generator = !missing(generator),
      trial_design = !missing(trial_design), re_cor = !missing(re_cor)
    )
    return(recovery_grid_components(
      model, first_model, grid,
      dir = dir, reps = reps, cors = cors, covariates = covariates,
      prior = prior, seed = seed, subjects = subjects, scale = scale,
      levels = levels, correlations = correlations, cor_scale = cor_scale,
      ml = ml, smoke = smoke, preflight = preflight,
      dots = rlang::list2(...), fitter = .fitter,
      given = names(given)[given]
    ))
  }
  subjects <- rlang::arg_match(subjects)
  re_cor <- rlang::arg_match(re_cor)
  scale <- rlang::arg_match(scale)
  coding <- rlang::arg_match(coding)
  if (identical(coding, "contrast")) {
    if (is.null(tasks)) {
      cli::cli_abort(c(
        "{.code coding = \"contrast\"} needs {.arg tasks}.",
        i = "A contrast is a comparison between tasks; without tasks there \\
             is nothing to contrast."
      ))
    }
    contrasts <- check_contrasts(contrasts, length(tasks))
  } else {
    contrasts <- NULL
  }
  extraction <- check_extraction_args(levels, correlations, cor_scale)
  check_model_correlations(extraction$correlations, formula, re_cor, tasks)
  convergence <- check_convergence_arg(convergence)
  ml_args <- check_ml_arg(ml, extraction$levels)
  check_grid(grid)
  dots <- rlang::list2(...)
  if (!is.null(cells) && isTRUE(smoke)) {
    cli::cli_abort(c(
      "{.arg cells} cannot be combined with {.code smoke = TRUE}.",
      i = "A smoke run is one call on a smaller grid; run it before the \\
           setup call."
    ))
  }
  if (!is.null(cells) &&
        !(is.numeric(seed) && length(seed) == 1L && is.finite(seed))) {
    # before grid_run_setup() creates `dir`, so a refused call writes nothing;
    # `NA`, `Inf` or text leave the cells unseeded, as `NULL` does, and a
    # longer `seed` is recycled over the cells
    cli::cli_abort(c(
      "{.arg cells} needs a single number as {.arg seed}.",
      i = "A cell takes its seed from {.arg seed}, its row and its \\
           replication; without one, the slices would not write the cells \\
           one sequential run writes."
    ))
  }
  check_workers_needs(workers, list(seed))
  setup <- grid_run_setup(grid, reps, dir, smoke, preflight)
  grid <- setup$grid
  reps <- setup$reps
  dir <- setup$dir
  # D115: NULL runs every cell; integer(0) is the setup call; cell numbers
  # run those cells of the full grid, under its seeds and file names
  selected <- check_cells_arg(cells, nrow(grid) * reps)
  # the run record's start (D117): the preflight and prior fits count
  call_started <- Sys.time()
  run_mode <- if (is.null(selected)) {
    "all"
  } else if (length(selected) == 0L) {
    "setup"
  } else {
    "slice"
  }

  models <- vector("list", nrow(grid))
  model_for <- function(i) {
    if (is.null(models[[i]])) {
      models[[i]] <<- if (!is.function(model)) {
        model
      } else if (i == 1L) {
        first_model
      } else {
        model(grid[i, , drop = FALSE])
      }
      if (is_component_list(models[[i]])) {
        cli::cli_abort(c(
          "The model of grid row {i} is a list of components, but row 1's \\
           is a single model.",
          i = "Every row's {.arg model} must be of the same form."
        ))
      }
      check_model(models[[i]])
    }
    models[[i]]
  }
  formulas <- vector("list", nrow(grid))
  sims <- list()
  cells <- NULL
  # the realised `pars` of row r's first simulated cell, which choose the
  # member of an alternative group (D91); before any cell is simulated,
  # `pars` itself when it is not a function
  row_pars <- function(r) {
    for (i in which(cells$row == r)) {
      if (i <= length(sims) && !is.null(sims[[i]])) {
        return(sims[[i]]$pars)
      }
    }
    if (is.function(pars)) NULL else pars
  }
  formula_for <- function(i) {
    # a default formula of a model with alternatives follows the cell's
    # member, so it is built when asked rather than kept
    chooses <- is.null(formula) &&
      length(alternative_groups(model_for(i))) > 0L
    if (is.null(formulas[[i]]) || chooses) {
      formulas[[i]] <<- grid_formula(
        formula, grid[i, , drop = FALSE], i, model_for(i), re_cor,
        if (is.null(tasks)) NULL else task_col,
        coding = coding, pars = if (chooses) row_pars(i)
      )
    }
    formulas[[i]]
  }
  # a formula given for the fit, or the ML fit's, must estimate the member
  # `pars` chose (D92)
  check_member <- function(i, sim_pars) {
    where <- paste0("Grid row ", i, ": ")
    if (!is.null(formula)) {
      check_formula_member(formula_for(i), sim_pars, model_for(i), where)
    }
    for (arg in intersect(c("formula", "start"), names(ml_args))) {
      check_formula_member(
        ml_args[[arg]], sim_pars, model_for(i),
        paste0(where, "{.arg ml}'s "),
        arg = arg
      )
    }
  }

  design <- check_tasks(tasks, task_col, model_for(1L), covariates)
  check_cor_columns(
    grid, model_for(1L), covariates, design$tasks, design$task_col
  )
  # every row against the design before any cell runs: a grid whose
  # n_trials varies cannot share one data frame of trials, and finding
  # that out at row 2 would come after row 1's fits
  for (i in seq_len(nrow(grid))) {
    check_trial_design(
      trial_design, grid$n_subjects[[i]], grid$n_trials[[i]], model_for(i),
      names(covariates), design$task_col,
      where = paste0("Grid row ", i, ": ")
    )
  }
  # and whether the generator takes it, before grid.rds records it; a
  # resume reads cell 1 from its file and would never ask
  # (a missing or non-function generator is simulate_recovery()'s to name)
  first_generator <- generator %||% default_generator(model_for(1L))
  # a model with no generator at all is refused here too, before grid.rds
  # is written, as simulate_recovery() would refuse it at cell 1
  if (is.null(generator)) {
    for (i in seq_len(nrow(grid))) {
      if (!can_generate(model_for(i))) {
        abort_no_generator(model_for(i), call = rlang::current_env())
      }
    }
  }
  if (is.function(first_generator)) {
    check_trial_design_generator(
      trial_design, first_generator, model_for(1L),
      adapter = is.null(generator)
    )
  }
  # the fit formula is also the custom m3's activations (D58): handed to
  # an adapter that reads it, checked for every row before any cell
  reads_formula <- function(i) {
    is.null(generator) && adapter_reads_formula(model_for(i))
  }
  for (i in seq_len(nrow(grid))) {
    if (reads_formula(i)) {
      check_generator_formula(formula_for(i), model_for(i), adapter = TRUE)
    }
  }

  # only for a `pars` simulate_recovery() would accept, so that a bad one
  # gets its own error rather than one about the member it fails to name
  if (is.numeric(pars) && !is.null(names(pars))) {
    for (i in seq_len(nrow(grid))) check_member(i, pars)
    # a grid column replaces an entry of `pars` and adds none, so one
    # naming the member `pars` did not choose would be ignored in silence
    sd_cols <- grep("^sd_", names(grid), value = TRUE)
    cor_cols <- grep("^cor_", names(grid), value = TRUE)
    check_unchosen(
      c(
        setdiff(names(grid), c(sd_cols, cor_cols)), sub("^sd_", "", sd_cols),
        unlist(lapply(cor_cols, cor_column_terms))
      ),
      names(pars), model_for(1L), "The grid"
    )
  }

  cells <- grid_cell_table(nrow(grid), reps, seed)
  sims <- vector("list", nrow(cells))
  runs <- vector("list", nrow(cells))
  first_rep <- vector("list", nrow(grid))

  simulate_cell <- function(i) {
    row <- grid[cells$row[[i]], , drop = FALSE]
    values <- row_values(row, pars, sds, cors, design$tasks, design$task_col)
    sim <- cell_simulation(
      cell_paths(dir, cells$row[[i]], cells$rep[[i]]),
      model_for(cells$row[[i]]), values, row, cells$seed[[i]], subjects,
      first_rep[[cells$row[[i]]]], generator, covariates,
      tasks, task_col, coding, contrasts, trial_design,
      formula = if (reads_formula(cells$row[[i]])) {
        formula_for(cells$row[[i]])
      }
    )
    if (cells$rep[[i]] == 1L) first_rep[[cells$row[[i]]]] <<- sim
    check_member(cells$row[[i]], sim$pars)
    sim
  }

  # one link table scores every cell, so a row-wise model must not
  # change it; a differing table would score some cells on the wrong
  # scale without any sign of it
  # the object's own table, not the reader's: the reader's has another
  # entry and order for m3 under bmm's model_spec(), and the table goes
  # into the grid record, which a grid resumed under another bmm compares
  links <- model_for(1L)$links
  for (i in seq_len(nrow(grid))[-1L]) {
    if (!identical(model_for(i)$links, links)) {
      cli::cli_abort(c(
        "The model of grid row {i} has different links from row 1.",
        i = "A row-wise {.arg model} must keep one link table across rows."
      ))
    }
  }
  request <- extraction_request(
    extraction$levels, extraction$correlations, extraction$cor_scale,
    links = unlist(links), ml = ml_request(ml_args),
    convergence = convergence
  )
  record <- list(
    grid = grid, reps = reps, seed = seed, subjects = subjects,
    scale = scale, re_cor = re_cor, tasks = design$tasks,
    task_col = design$task_col, coding = coding, contrasts = contrasts,
    levels = extraction$levels,
    correlations = extraction$correlations, cor_scale = extraction$cor_scale,
    convergence = convergence, ml = ml_request(ml_args),
    sampler = cell_sampler(dots), links = links
  )
  # only when given, so a record written before 21.1 still matches; a
  # function as its text, so the same function built again matches too
  if (!is.null(trial_design)) {
    record$trial_design <- function_key(trial_design)
  }
  # likewise only when it reaches the generator: the cell files keep data
  # drawn under the activations of the run that wrote them
  # the activations only: they are what the data were drawn from, so a
  # new random-effects structure is not reported as a change
  reading <- Filter(reads_formula, seq_len(nrow(grid)))
  if (length(reading) > 0L) {
    first <- reading[[1L]]
    record$formula <- formula_key(
      formula_for(first)[model_resp_vars(model_for(first))$resp_cats]
    )
  }
  # what decides a cell's fit beyond the record's fields (prior, model,
  # formula, the fitter's arguments, prior_sd): written by the setup call
  # only, so that no grid.rds written without `cells` changes (D116). A
  # full run over a setup call's record keeps its `fit` when its own call
  # gives the same key, and otherwise rewrites the record without it: that
  # run changed the prior or prior-sd.rds, and no later slice may be checked
  # against the setup call it replaced
  fit_key <- function() {
    grid_fit_key(
      seq_len(nrow(grid)), formula_for, model_for, prior, dots, prior_sd
    )
  }
  if (!identical(run_mode, "all")) {
    record$fit <- fit_key()
  } else {
    stored_fit <- stored_grid_fit(dir)
    if (!is.null(stored_fit) && identical(stored_fit, fit_key())) {
      record$fit <- stored_fit
    }
  }
  # every stored simulation this call would read, against what it would
  # simulate, before anything in `dir` is written
  reading_cells <- if (identical(run_mode, "slice")) {
    union(selected, which(cells$rep == 1L & cells$row %in% cells$row[selected]))
  } else {
    seq_len(nrow(cells))
  }
  check_stale_cells <- function(call = rlang::caller_env()) {
    stale <- stale_grid_cells(
      cells, reading_cells, dir, subjects,
      expected = function(i, first_rep, stored) {
        r <- cells$row[[i]]
        row <- grid[r, , drop = FALSE]
        expected_simulation(
          model_for(r),
          row_values(row, pars, sds, cors, design$tasks, design$task_col),
          row, cells$seed[[i]], first_rep, generator, covariates, tasks,
          task_col, coding, contrasts, trial_design,
          formula = if (reads_formula(r)) formula_for(r),
          stored = stored,
          # an error in the truth reads as it does on a fresh `dir`
          call = quote(simulate_recovery())
        )
      },
      stored_subjects = stored_grid_subjects(dir)
    )
    handle_stale_cells(stale, cells, dir, refit, run_mode, call = call)
  }

  # D116: the setup call (or a full run) writes the record; a slice only
  # checks its call against it, and never runs the preflight
  if (identical(run_mode, "slice")) {
    check_grid_record(dir, record)
    # before anything else that could refuse the slice
    prior_sd <- slice_prior_sd(prior_sd, dir, extraction$levels)
    check_stale_cells()
  } else {
    check_stale_cells()
    write_grid_record(dir, record)
  }

  # every process this call starts (the workers, the chains of every fit)
  # carries the mark, and the record holds it before the first fit can
  # start one, so that grid_processes() finds them after a SIGTERM. An
  # error or an interrupt stops them; one before the cells start also
  # removes the record, since no cell ran.
  run <- switch(run_mode,
    setup = integer(0),
    slice = selected,
    seq_len(nrow(cells))
  )
  mark <- local_process_mark()
  completed <- FALSE
  cells_started <- FALSE
  withr::defer(if (!completed && mark$owner) {
    stop_marked_processes(mark$mark)
  })
  run_record <- open_run_record(
    dir, run_mode, run, call_started,
    backend = workers_plan(workers)$backend,
    workers = if (workers_parallel(workers)) 0L else 1L,
    process_mark = mark$mark
  )
  withr::defer(if (!cells_started && !completed) {
    unlink(run_record$path)
    folder <- dirname(run_record$path)
    if (length(list.files(folder, all.files = TRUE, no.. = TRUE)) == 0L) {
      unlink(folder, recursive = TRUE)
    }
  })

  first_paths <- cell_paths(dir, 1L, 1L)
  run_first <- !identical(run_mode, "slice") && isTRUE(preflight) &&
    !file.exists(paste0(first_paths$fit, ".rds"))
  if (run_first && file.exists(first_paths$est)) {
    sims[[1L]] <- simulate_cell(1L)
    first_dots <- c(
      if (!is.na(cells$seed[[1L]])) list(seed = cells$seed[[1L]]), dots
    )
    first_key <- cache_key(
      formula_for(1L), sims[[1L]]$data, model_for(1L), prior, first_dots
    )$key
    run_first <- is.null(read_sidecar(first_paths$est, first_key, request))
  }
  if (run_first) {
    if (is.null(sims[[1L]])) sims[[1L]] <- simulate_cell(1L)
    # nolint next: object_usage_linter. Used by cli's glue interpolation.
    elapsed <- run_preflight(
      sims[[1L]], model_for(1L), formula_for(1L), prior, dir, dots, .fitter
    )
    cli::cli_inform(if (identical(run_mode, "setup")) {
      "Preflight passed in {round(elapsed, 1)} s."
    } else {
      "Preflight passed in {round(elapsed, 1)} s; running \\
       {nrow(cells)} cell{?s}."
    })
  }

  if (!identical(run_mode, "slice")) {
    # before the cells, so that a prior that cannot be sampled alone fails
    # before the long part rather than after it
    if (identical(prior_sd, "analytic")) {
      # every cell: a centred intercept needs each cell's predictor means
      for (i in seq_len(nrow(cells))) {
        if (is.null(sims[[i]])) sims[[i]] <- simulate_cell(i)
      }
    } else if (is.character(prior_sd)) {
      for (r in unique(cells$row)) {
        i <- which(cells$row == r)[[1L]]
        if (is.null(sims[[i]])) sims[[i]] <- simulate_cell(i)
      }
    }
    prior_sd <- grid_prior_sd(
      prior_sd, cells, sims, model_for, formula_for, prior, dir, dots,
      .fitter, extraction$levels
    )
    write_prior_sd_record(dir, prior_sd)
  }

  if (identical(run_mode, "setup")) {
    # every cell's data before any slice starts: slices then only fit, and
    # a cell that reads another (subjects = "fixed") finds it on disk
    for (i in seq_len(nrow(cells))) {
      if (is.null(sims[[i]])) sims[[i]] <- simulate_cell(i)
    }
    listing <- cell_listing(cells, grid, dir)
    # `workers` is accepted and unused: the setup call fits no cell
    close_run_record(run_record)
    completed <- TRUE
    cli::cli_inform(c(
      "Set up {nrow(cells)} cells in {.file {dir}}; none is fitted.",
      i = "Run them with {.code cells = grid_tasks(grid, reps, n)[[k]]}, \\
           one task per process."
    ))
    return(invisible(listing))
  }

  if (identical(run_mode, "slice")) {
    # a cell can read its row's first replication (subjects = "fixed", the
    # member a model's alternatives chose): that one comes first, from its
    # file when the setup call wrote it
    for (r in unique(cells$row[run])) {
      i <- which(cells$row == r & cells$rep == 1L)
      if (is.null(sims[[i]])) sims[[i]] <- simulate_cell(i)
    }
  }

  if (!workers_parallel(workers)) {
    cells_started <- TRUE
    for (i in run) {
      if (is.null(sims[[i]])) sims[[i]] <- simulate_cell(i)
      runs[[i]] <- run_cell(
        sims[[i]], model_for(cells$row[[i]]), formula_for(cells$row[[i]]),
        prior, cell_paths(dir, cells$row[[i]], cells$rep[[i]]),
        cells$seed[[i]], dots, .fitter, request,
        ml = ml_args
      )
    }
  } else {
    # every cell's data in this process, before any worker fits: a
    # worker only fits, extracts and writes its cell's sidecar, so the
    # data and the member a model's alternatives chose are the ones a
    # sequential run draws, whatever the backend
    for (i in run) {
      if (is.null(sims[[i]])) sims[[i]] <- simulate_cell(i)
    }
    cell_args <- function(i) {
      list(
        sim = sims[[i]], model = model_for(cells$row[[i]]),
        formula = formula_for(cells$row[[i]]), prior = prior,
        paths = cell_paths(dir, cells$row[[i]], cells$rep[[i]]),
        seed = cells$seed[[i]], dots = dots, fitter = .fitter,
        request = request, ml = ml_args
      )
    }
    # the session's key of each cell: a cell whose sidecar can be read under
    # it is read here, and only the others are sent, with their key, so
    # that a worker that would key the cell otherwise refuses it. Anything
    # that keeps a key from being computed leaves the cell to its task,
    # where the error is the cell's.
    keys <- lapply(run, function(i) {
      tryCatch(cell_key(cell_args(i)), error = function(e) NULL)
    })
    to_fit <- run[vapply(seq_along(run), function(k) {
      args <- cell_args(run[[k]])
      extracted <- if (!is.null(keys[[k]])) {
        tryCatch(
          read_sidecar(args$paths$est, keys[[k]]$key, args$request),
          error = function(e) NULL
        )
      }
      is.null(extracted) ||
        (!is.null(args$ml) && is.null(extracted$ml_estimates))
    }, logical(1))]
    pool <- start_workers(workers, length(to_fit), dots)
    # on an error or an interrupt, the marked processes (the workers and
    # the chains they run) are stopped before the plan is restored
    withr::defer({
      if (!completed && mark$owner) stop_marked_processes(mark$mark)
      pool$stop()
    })
    run_record <- open_run_record(
      dir, run_mode, run, call_started,
      backend = pool$backend, workers = pool$workers,
      process_mark = mark$mark
    )
    cells_started <- TRUE
    for (i in setdiff(run, to_fit)) {
      runs[[i]] <- do.call(run_cell, cell_args(i))
    }
    # one future per cell, created in the grid's order with `seed = FALSE`:
    # every draw of a cell is made under its own seed. A task that fails
    # outside run_cell() (a worker that died, a value that cannot be sent)
    # is that cell's error, and the other cells go on.
    kind <- RNGkind()
    version <- package_version_string("bmmtools")
    state <- session_fit_state(dots$backend)
    task <- worker_cell_task
    futures <- lapply(to_fit, function(i) {
      args <- cell_args(i)
      expected <- keys[[match(i, run)]]$components
      tryCatch(
        future::future(
          task(args, kind, version, mark, state, expected),
          globals = list(
            task = task, args = args, kind = kind, version = version,
            mark = mark$mark, state = state, expected = expected
          ),
          packages = character(), seed = FALSE, lazy = FALSE,
          label = paste0("bmmtools-cell-", i)
        ),
        error = function(e) e
      )
    })
    runs[to_fit] <- lapply(seq_along(to_fit), function(k) {
      out <- if (inherits(futures[[k]], "error")) {
        list(refused = redact_local_paths(
          conditionMessage(futures[[k]])
        ))
      } else {
        tryCatch(
          future::value(futures[[k]]),
          error = function(e) {
            list(refused = redact_local_paths(conditionMessage(e)))
          }
        )
      }
      if (is.null(out$refused)) {
        return(out)
      }
      # the fields run_cell() returns for a cell whose fit errored
      failed <- list(
        status = "error", message = out$refused, estimates = NULL,
        elapsed = NA_real_, converged = NA,
        diagnostics = empty_diagnostics(), fit_seconds = NA_real_,
        sampler = cell_sampler(list())
      )
      if (!is.null(ml_args)) {
        failed["ml_estimates"] <- list(NULL)
        failed$ml_status <- NA_character_
        failed$ml_message <- NA_character_
        failed$ml_elapsed <- NA_real_
      }
      failed
    })
  }

  runs <- runs[run]
  sims <- sims[run]
  cells <- cells[run, , drop = FALSE]
  close_run_record(run_record, runs)

  status <- vapply(runs, function(r) r$status, character(1))
  failed <- which(status == "error")
  warn_failed_cells(
    sprintf("row-%d rep %d", cells$row[failed], cells$rep[failed]),
    if (length(failed) > 0L) runs[[failed[[1L]]]]$message
  )
  if (!is.null(ml_args)) {
    ml_status <- vapply(runs, function(r) r$ml_status, character(1))
    ml_failed <- which(ml_status %in% "error")
    warn_failed_ml_cells(
      sprintf("row-%d rep %d", cells$row[ml_failed], cells$rep[ml_failed]),
      if (length(ml_failed) > 0L) runs[[ml_failed[[1L]]]]$ml_message
    )
  }

  out <- score_cells(runs, sims, cells, unlist(links), scale, request,
    prior_sd = prior_sd
  )
  attr(out, "cells") <- tibble::tibble(
    cell_listing(cells, grid, dir),
    status = status,
    elapsed = vapply(runs, function(r) r$elapsed, numeric(1)),
    converged = vapply(runs, function(r) as.logical(r$converged), logical(1)),
    !!!cell_diagnostic_columns(runs)
  )
  attr(out, "grid") <- grid
  if (!is.null(ml_args)) {
    attr(out, "ml_cells") <- ml_cell_table(runs, cells, dir, ml_args)
  }
  attr(out, "run_info") <- read_run_records(dir)
  completed <- TRUE
  out
}

#' Warn at the end of a grid about the cells whose ML fit failed
#' @param labels One label per cell whose ML fit failed.
#' @param message The first failure's message.
#' @noRd
warn_failed_ml_cells <- function(labels, message) {
  if (length(labels) == 0L) {
    return(invisible(NULL))
  }
  cli::cli_warn(c(
    "{.fn fit_ml} failed in {length(labels)} cell{?s}: {.val {labels}}.",
    i = "The first message: {message}",
    i = "{cli::qty(length(labels))}The hierarchical rows of \\
         {?that cell/those cells} are scored; the ML rows are missing, \\
         and {.code attr(x, \"ml_cells\")} says where."
  ))
}

#' The diagnostic, timing and sampler columns of `cells`
#'
#' Every value comes from the cell's sidecar, so a resumed grid reports
#' them without reading a fit. A cell whose fit failed has `NA`
#' throughout. `fit_seconds` is the time the fit took when it was run,
#' which is what a runtime table wants; `elapsed`, beside it, is the time
#' the cell took in this run, read time included.
#'
#' @noRd
cell_diagnostic_columns <- function(runs) {
  pull <- function(field, template) {
    vapply(runs, function(r) {
      value <- r$diagnostics[[field]]
      if (length(value) != 1L) template else value
    }, template)
  }
  # a sampler argument arrives as whatever the user typed, and `chains =
  # 2` is a double, so every one is coerced rather than matched on type
  sampler <- function(field) {
    vapply(runs, function(r) {
      value <- r$sampler[[field]]
      if (length(value) != 1L || !is.numeric(value)) {
        NA_integer_
      } else {
        as.integer(value)
      }
    }, integer(1))
  }
  list(
    max_rhat = pull("max_rhat", NA_real_),
    min_ess_bulk = pull("min_ess_bulk", NA_real_),
    min_ess_tail = pull("min_ess_tail", NA_real_),
    n_divergent = pull("n_divergent", NA_integer_),
    n_max_treedepth = pull("n_max_treedepth", NA_integer_),
    n_variables = pull("n_variables", NA_integer_),
    failed = pull("failed", NA_character_),
    fit_seconds = vapply(runs, function(r) {
      if (length(r$fit_seconds) != 1L) NA_real_ else as.double(r$fit_seconds)
    }, numeric(1)),
    chains = sampler("chains"),
    iter = sampler("iter"),
    threads = sampler("threads")
  )
}

#' One row per cell for the ML fit, beside `cells`
#'
#' `n_subjects` and `n_converged` count the subjects of the cell's ML
#' fit, from its `ml_cells` attribute; a subject converged when every one
#' of its terms did. A cell whose ML fit failed, or was not attempted
#' because the hierarchical fit failed, has `NA` counts.
#'
#' `file` names the cell's cached ML fit, and is `NA` on the `optim`
#' route, which does not cache: a path to a file that will never exist is
#' worse than saying there is none.
#'
#' @noRd
ml_cell_table <- function(runs, cells, dir, ml = NULL) {
  count <- function(r, what) {
    rows <- attr(r$ml_estimates, "ml_cells")
    if (is.null(rows)) {
      return(NA_integer_)
    }
    if (identical(what, "n")) nrow(rows) else sum(rows$converged %in% TRUE)
  }
  n_subjects <- vapply(runs, count, integer(1), what = "n")
  n_converged <- vapply(runs, count, integer(1), what = "converged")
  tibble::tibble(
    condition = sprintf("row-%d", cells$row),
    replication = cells$rep,
    status = vapply(runs, function(r) r$ml_status, character(1)),
    elapsed = vapply(runs, function(r) r$ml_elapsed, numeric(1)),
    n_subjects = n_subjects,
    n_converged = n_converged,
    converged = n_converged == n_subjects,
    file = if (identical(ml$method, "optim")) {
      rep(NA_character_, nrow(cells))
    } else {
      paste0(vapply(seq_len(nrow(cells)), function(i) {
        cell_paths(dir, cells$row[[i]], cells$rep[[i]])$ml
      }, character(1)), ".rds")
    }
  )
}
