# Stored cell simulations against the call that would read them.
#
# A cell reads its stored simulation rather than simulating again, so that
# a resume keeps the data its cached fit was made from. That is right only
# when the stored simulation is the one this call would make: one written
# by a call with other true values or another design would be scored as if
# it were this call's. Every stored simulation a call would read is compared
# with what the call would record before anything in `dir` is written.

# What `simulate_recovery()` would record for one cell, computed as it computes
# it, without drawing data. Without a seed a function-valued truth is random:
# the stored value stands in for it, so the caller's random stream is untouched.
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
    generator = if (adapter) generator_label(model) else "user",
    tasks = design$tasks, task_col = design$task_col,
    trial_design = function_key(trial_design),
    # the activations only: they are what the data are drawn from, as the
    # grid record keys them
    formula = if (!is.null(formula)) {
      formula_key(formula[model_resp_vars(model)$resp_cats])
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

# Numbers count as equal up to a relative difference of 1e-12, so a value that
# differs in its last bits is not a change. A model is compared by its hash, a
# formula on the parts the expected one names.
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

# A field the stored simulation lacks (written by an earlier bmmtools) is not
# compared, so a folder from an earlier version still resumes.
simulation_changes <- function(stored, expected) {
  fields <- intersect(names(expected), names(stored))
  fields[!vapply(fields, function(f) {
    same_simulation_value(stored[[f]], expected[[f]], f)
  }, logical(1))]
}

# What a later replication under `subjects = "fixed"` must share with its
# row's first replication.
generating_subjects <- function(sim) {
  generating <- sim$cell_truth %||% sim$truth
  list(subjects = generating$subjects, covariates = generating$covariates)
}

# Stands in for cells that do not say how their subjects were drawn. A missing
# or unreadable record gives `NULL`: nothing is assumed about such a folder.
stored_grid_subjects <- function(dir) {
  path <- file.path(dir, "grid.rds")
  stored <- if (file.exists(path)) {
    tryCatch(readRDS(path), error = function(e) NULL)
  }
  if (is.list(stored)) stored$subjects
}

# Cells are visited so that a row's first replication comes before its later
# ones: under `subjects = "fixed"` a later one is stale whenever the first is,
# since its data were drawn for the first one's subjects.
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
    # a cell written before cells recorded how their subjects were drawn
    # falls back to the folder's record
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
  stale_cell_table(cells, found)
}

stale_cell_table <- function(cells, found) {
  at <- as.integer(names(found))
  tibble::tibble(
    cell = at,
    condition = sprintf("row-%d", cells$row[at]),
    replication = cells$rep[at],
    fields = unname(found)
  )
}

# Removing every file of a stale cell (simulation, fit with its key and meta
# files, sidecar, ML fit) is what makes it new: nothing of the old cell can be
# read back.
handle_stale_cells <- function(stale, cells, dir, refit, run_mode = "full",
                               components = NULL,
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
    row <- cells$row[[i]]
    rep <- cells$rep[[i]]
    paths <- if (is.null(components)) {
      cell_paths(dir, row, rep)
    } else {
      component_cell_paths(dir, row, rep, components)
    }
    fits <- lapply(c(paths$fit, paths$ml), cache_paths)
    unlink(c(paths$sim, paths$est, paths$cor, unlist(fits)))
  }
  invisible(stale)
}
