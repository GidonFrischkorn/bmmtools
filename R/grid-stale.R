# Stored cell simulations against the call that would read them.
#
# A cell reads its stored simulation rather than simulating again, so that
# a resume keeps the data its cached fit was made from. That is right only
# when the stored simulation is the one this call would make: one written
# by a call with other true values or another design would be scored as if
# it were this call's. Every stored simulation a call would read is compared
# with what the call would record before anything in `dir` is written.

#' The values a stored simulation of one cell is compared on
#'
#' What `simulate_recovery()` would record for the cell, computed as it
#' computes them, without drawing any data. A function-valued truth is
#' evaluated under the cell seed, as the simulation evaluates it. Without a
#' seed it is random and is not compared: the stored values stand in for
#' it, so that the arguments that are not functions are still checked, and
#' nothing is drawn from the caller's random stream.
#'
#' @param first_rep `NULL`, or the stored first replication of the row,
#'   whose values a later replication takes under `subjects = "fixed"`.
#' @param stored The stored simulation of the cell.
#' @param call The call an error in the truth is reported from.
#' @return A named list, one element per compared field.
#' @noRd
expected_simulation <- function(model, values, row, seed, first_rep,
                                generator, covariates, tasks, task_col,
                                coding, contrasts, trial_design, formula,
                                stored, call = rlang::caller_env()) {
  adapter <- is.null(generator)
  covariates <- check_covariates(covariates, model)
  design <- check_tasks(tasks, task_col, model, covariates)
  n_subjects <- check_count(row$n_subjects, "n_subjects")
  n_trials <- check_count(row$n_trials, "n_trials")
  if (identical(coding, "contrast")) {
    contrasts <- check_contrasts(contrasts, length(design$tasks))
  } else {
    contrasts <- NULL
  }
  trial_design <- check_trial_design(
    trial_design, n_subjects, n_trials, model, names(covariates),
    design$task_col
  )
  formula <- check_generator_formula(formula, model, adapter)
  out <- list(
    coding = coding, contrasts = contrasts, covariates = covariates,
    n_subjects = n_subjects, n_trials = n_trials,
    seed = if (is.na(seed)) NA_real_ else as.double(seed),
    model = model,
    generator = if (adapter) {
      paste0("adapter:", adapter_name(model))
    } else {
      "user"
    },
    tasks = design$tasks, task_col = design$task_col,
    trial_design = function_key(trial_design),
    # the activations only: they are what the data are drawn from, as the
    # grid record keys them
    formula = if (!is.null(formula)) {
      formula_key(formula[model$resp_vars$resp_cats])
    }
  )
  if (!is.null(first_rep)) {
    values <- list(
      pars = first_rep$pars, sds = first_rep$sds, cors = first_rep$cors
    )
  }
  random <- character()
  if (is.na(seed)) {
    random <- names(values)[vapply(values, is.function, logical(1))]
    for (name in random) values[name] <- list(stored[[name]])
  }
  truth <- with_seed_if(if (!is.na(seed)) seed, {
    resolve_simulation_truth(
      values$pars, values$sds, values$cors, model, design$tasks,
      design$task_col, covariates,
      call = call
    )
  })
  truth["cors"] <- list(if (nrow(truth$cors) < 2L) NULL else truth$cors)
  for (name in setdiff(c("pars", "sds", "cors"), random)) {
    out[name] <- list(truth[[name]])
  }
  out
}

#' Whether a stored value is the one the call would store
#'
#' Numbers are compared up to a relative difference of 1e-12, so that a
#' value computed another way or read back from text (a difference in the
#' last bits) is not a change; the model by its hash. A stored formula
#' holds every part, of which only those the expected one names (the
#' activations) are compared.
#'
#' @noRd
same_simulation_value <- function(stored, expected, field) {
  if (identical(field, "model")) {
    return(identical(rlang::hash(stored), rlang::hash(expected)))
  }
  if (identical(field, "formula") && is.list(stored) && is.list(expected)) {
    stored <- stored[names(expected)]
  }
  identical(stored, expected) ||
    isTRUE(all.equal(stored, expected, tolerance = 1e-12))
}

#' The fields of a stored simulation that differ from the expected ones
#'
#' A field the stored simulation lacks (written by an earlier bmmtools) is
#' not compared.
#'
#' @noRd
simulation_changes <- function(stored, expected) {
  fields <- intersect(names(expected), names(stored))
  fields[!vapply(fields, function(f) {
    same_simulation_value(stored[[f]], expected[[f]], f)
  }, logical(1))]
}

#' The subjects a simulation's data were drawn for
#' @noRd
generating_subjects <- function(sim) {
  generating <- sim$cell_truth %||% sim$truth
  list(subjects = generating$subjects, covariates = generating$covariates)
}

#' The `subjects` the grid record in `dir` was written with, or `NULL`
#' @noRd
stored_grid_subjects <- function(dir) {
  path <- file.path(dir, "grid.rds")
  stored <- if (file.exists(path)) {
    tryCatch(readRDS(path), error = function(e) NULL)
  }
  if (is.list(stored)) stored$subjects
}

#' The stored cells that differ from this call
#'
#' Cells are visited replication by replication, so a row's first
#' replication comes before its later ones. Under `subjects = "fixed"` a
#' later replication takes the first one's values and subjects: it is
#' compared with the stored first replication, and is stale whenever that
#' one is, since its data were drawn for the first one's subjects. A later
#' replication drawn under the other `subjects` is stale. Each cell says
#' how it was drawn (the `"subjects"` attribute of its stored file); a cell
#' written before it did falls back to the grid record, and without either
#' nothing is assumed.
#'
#' @param which The cells (rows of `cells`) the call would read.
#' @param stored_subjects The `subjects` of the grid record, or `NULL`.
#' @param expected A `function(i, first_rep, stored)` giving
#'   `expected_simulation()` for cell `i`.
#' @return A tibble with `cell` (row of `cells`), `condition`,
#'   `replication` and `fields` (a list of character vectors), one row per
#'   stale cell.
#' @noRd
stale_grid_cells <- function(cells, which, dir, subjects, expected,
                             stored_subjects = NULL) {
  first <- list()
  stale_rows <- integer()
  found <- list()
  for (i in sort(which)) {
    r <- cells$row[[i]]
    path <- cell_paths(dir, r, cells$rep[[i]])$sim
    if (!file.exists(path)) next
    stored <- readRDS(path)
    reuses_first <- identical(subjects, "fixed") && cells$rep[[i]] > 1L
    key <- as.character(r)
    first_rep <- if (reuses_first && !r %in% stale_rows) first[[key]]
    fields <- simulation_changes(stored, expected(i, first_rep, stored))
    if (reuses_first && r %in% stale_rows) {
      fields <- c(fields, "subjects")
    } else if (!is.null(first_rep)) {
      same <- isTRUE(all.equal(
        generating_subjects(stored), generating_subjects(first_rep),
        tolerance = 1e-12
      ))
      if (!same) fields <- c(fields, "subjects")
    }
    drawn <- attr(stored, "subjects") %||% stored_subjects
    if (cells$rep[[i]] > 1L && !is.null(drawn) && !identical(drawn, subjects)) {
      fields <- c(fields, "subjects")
    }
    fields <- unique(fields)
    if (cells$rep[[i]] == 1L) {
      first[[key]] <- upgrade_simulation(stored)
      if (length(fields) > 0L) stale_rows <- c(stale_rows, r)
    }
    if (length(fields) > 0L) found[[as.character(i)]] <- fields
  }
  at <- as.integer(names(found))
  tibble::tibble(
    cell = at,
    condition = sprintf("row-%d", cells$row[at]),
    replication = cells$rep[at],
    fields = unname(found)
  )
}

#' Stop on stale cells, or remove them so they are simulated and fitted again
#'
#' Removing a cell's files is what makes it new: its simulation, its fit
#' with its key and meta files, its sidecar and its ML fit. Nothing of the
#' old cell can then be read back.
#'
#' @noRd
handle_stale_cells <- function(stale, cells, dir, refit, run_mode,
                               call = rlang::caller_env()) {
  if (nrow(stale) == 0L) {
    return(invisible(stale))
  }
  labels <- sprintf(
    "%s rep %d: %s", stale$condition, stale$replication,
    vapply(stale$fields, paste, character(1), collapse = ", ")
  )
  if (identical(refit, "stop") || identical(run_mode, "slice")) {
    shown <- utils::head(labels, 10L)
    more <- length(labels) - length(shown)
    hint <- if (identical(run_mode, "slice")) {
      "A slice does not simulate again: run the setup call with \\
       {.code refit = \"on_change\"} first, or use another {.arg dir}."
    } else {
      "Use {.code refit = \"on_change\"} to simulate and fit these cells \\
       again, or another {.arg dir}."
    }
    cli::cli_abort(
      c(
        "In {.file {dir}}, {nrow(stale)} stored cell{?s} {?was/were} \\
         simulated from other values than this call's.",
        stats::setNames(shown, rep("*", length(shown))),
        if (more > 0L) c("*" = paste0("... and ", more, " more.")),
        i = hint
      ),
      class = "bmmtools_stale_cells",
      stale = stale[c("condition", "replication", "fields")],
      call = call
    )
  }
  for (k in seq_len(nrow(stale))) {
    i <- stale$cell[[k]]
    cli::cli_inform(paste0(
      "Cell ", labels[[k]], " differ", if (length(stale$fields[[k]]) == 1L) "s",
      " from its stored simulation; simulating and fitting it again."
    ))
    paths <- cell_paths(dir, cells$row[[i]], cells$rep[[i]])
    fit <- cache_paths(paths$fit)
    ml <- cache_paths(paths$ml)
    unlink(c(paths$sim, paths$est, unlist(fit), unlist(ml)))
  }
  invisible(stale)
}
