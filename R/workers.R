# Workers in one R session: the cells of a grid dispatched to the
# workers of a future plan, each cell fitted by exactly one task, with
# the results and files a sequential run gives.

#' Check `workers`: `NULL`, a whole number of at least 1, or `"plan"`
#'
#' @return `NULL`, an integer, or `"plan"`.
#' @noRd
check_workers_arg <- function(workers, call = rlang::caller_env()) {
  if (is.null(workers) || identical(workers, "plan")) {
    return(workers)
  }
  ok <- is.numeric(workers) && length(workers) == 1L && !is.na(workers) &&
    is.finite(workers) && workers == round(workers) && workers >= 1
  if (!ok) {
    cli::cli_abort(
      "{.arg workers} must be {.code NULL}, a whole number of at least 1, \\
       or {.code \"plan\"}.",
      call = call
    )
  }
  as.integer(workers)
}

#' Whether `workers` (as checked) asks for anything but this process
#' @noRd
workers_parallel <- function(workers) {
  !is.null(workers) && !identical(workers, 1L)
}

#' Whether `seed` is a single finite number
#' @noRd
is_single_seed <- function(seed) {
  is.numeric(seed) && length(seed) == 1L && is.finite(seed)
}

#' The checks `workers` needs before anything is written
#'
#' The seed (a cell fitted on a worker must draw what it would draw in
#' this process) and the future package.
#'
#' @param seeds The seeds the workers' fits are derived from, by name.
#' @noRd
check_workers_needs <- function(workers, seeds, call = rlang::caller_env()) {
  if (!workers_parallel(workers)) {
    return(invisible(workers))
  }
  for (seed in seeds) {
    if (!is_single_seed(seed)) {
      cli::cli_abort(
        c(
          "{.arg workers} needs a single number as {.arg seed}.",
          i = "A cell takes its seed from {.arg seed}, its row and its \\
               replication; without one, the cells fitted on workers \\
               would not be the cells one sequential run fits."
        ),
        call = call
      )
    }
  }
  rlang::check_installed("future", "to run cells on workers.", call = call)
  invisible(workers)
}

#' The name of the plan the user has set, as the run record gives it
#'
#' The first class of [future::plan()] that names a backend, such as
#' `"multicore"`, `"cluster"` or `"mirai_multisession"`.
#'
#' @noRd
current_plan_name <- function() {
  classes <- setdiff(
    class(future::plan()), c("FutureStrategy", "tweaked")
  )
  classes[[1L]]
}

#' Start the workers a call asks for, or take the user's
#'
#' `NULL` and `1` start nothing. A count starts `min(workers, n)` local
#' multisession workers and makes them the plan until `stop()` is called;
#' `"plan"` uses the plan as it is and never changes it. With nothing to
#' fit (`n` is 0) no worker is started.
#'
#' Before any cell is sent, warns when the workers' fits would ask for
#' more cores than the machine has (see `warn_oversubscribed()`).
#'
#' @param n The number of cells to fit.
#' @param dots The fitter's arguments, for the cores each fit uses.
#' @return A list with `backend`, `workers` (the number started, or the
#'   user's plan's), `parallel`, and `stop()`, which restores the plan
#'   the caller had and so shuts down the workers started here.
#' @noRd
start_workers <- function(workers, n, dots = list()) {
  none <- function() invisible(NULL)
  if (!workers_parallel(workers)) {
    return(list(
      backend = "sequential", workers = 1L, parallel = FALSE, stop = none
    ))
  }
  backend <- if (identical(workers, "plan")) {
    current_plan_name()
  } else {
    "multisession"
  }
  if (n == 0L) {
    return(list(backend = backend, workers = 0L, parallel = TRUE, stop = none))
  }
  if (identical(workers, "plan")) {
    count <- future::nbrOfWorkers()
    count <- if (is.finite(count)) as.integer(count) else NA_integer_
    warn_oversubscribed(count, dots)
    return(list(
      backend = backend, workers = count, parallel = TRUE, stop = none
    ))
  }
  count <- min(workers, n)
  warn_oversubscribed(count, dots)
  old <- future::plan(future::multisession, workers = count)
  stopped <- FALSE
  list(
    backend = backend,
    workers = as.integer(count),
    parallel = TRUE,
    stop = function() {
      if (!stopped) {
        stopped <<- TRUE
        future::plan(old)
      }
      invisible(NULL)
    }
  )
}

#' The workers of a validation run, started when a stage first needs them
#'
#' `run_validation()` fits on workers in two stages, the calibration's
#' data-set fits and the recovery cells, and starts one pool for both: a
#' count starts `workers` local multisession workers the first time
#' `use()` is called and makes them the plan until `stop()`; `"plan"` uses
#' the plan as it is. A run whose stages are all read starts nothing.
#'
#' @return A list with `parallel`, `backend`, `asked` (the workers the
#'   call asks for, as the start row of the run record gives them),
#'   `started()` (the number started or used, 0 when no stage used them),
#'   `use()` and `stop()`.
#' @noRd
validation_pool <- function(workers) {
  parallel <- workers_parallel(workers)
  backend <- if (!parallel) {
    "sequential"
  } else if (identical(workers, "plan")) {
    current_plan_name()
  } else {
    "multisession"
  }
  plan_workers <- function() {
    count <- future::nbrOfWorkers()
    if (is.finite(count)) as.integer(count) else NA_integer_
  }
  asked <- if (!parallel) {
    1L
  } else if (identical(workers, "plan")) {
    plan_workers()
  } else {
    workers
  }
  used <- FALSE
  old <- NULL
  list(
    parallel = parallel,
    backend = backend,
    asked = asked,
    started = function() {
      if (!parallel) 1L else if (used) asked else 0L
    },
    use = function() {
      if (parallel && !used) {
        used <<- TRUE
        if (!identical(workers, "plan")) {
          old <<- future::plan(future::multisession, workers = workers)
        }
      }
      invisible(NULL)
    },
    stop = function() {
      if (!is.null(old)) {
        future::plan(old)
        old <<- NULL
      }
      invisible(NULL)
    }
  )
}

#' The run of a cell that never reached `run_cell()`
#'
#' The fields `run_cell()` returns for a cell whose fit errored, so the
#' grid treats it like any failed cell.
#'
#' @noRd
failed_cell_run <- function(message, ml = NULL) {
  out <- list(
    status = "error", message = message, estimates = NULL,
    elapsed = NA_real_, converged = NA, diagnostics = empty_diagnostics(),
    fit_seconds = NA_real_, sampler = cell_sampler(list())
  )
  if (!is.null(ml)) {
    out["ml_estimates"] <- list(NULL)
    out$ml_status <- NA_character_
    out$ml_message <- NA_character_
    out$ml_elapsed <- NA_real_
  }
  out
}

#' Evaluate `expr` under the random number generator kinds `kind`
#'
#' `kind` is what [RNGkind()] returned in the calling session. The kinds
#' and `.Random.seed` this process had are restored afterwards, so the
#' task leaves no trace in the worker's stream, and none in the session's
#' when the plan evaluates in this process.
#'
#' @noRd
with_rng_kind <- function(kind, expr) {
  if (identical(RNGkind(), kind)) {
    return(expr)
  }
  env <- globalenv()
  had_seed <- exists(".Random.seed", envir = env, inherits = FALSE)
  old_seed <- if (had_seed) get(".Random.seed", envir = env, inherits = FALSE)
  old_kind <- RNGkind()
  on.exit({
    suppressWarnings(RNGkind(old_kind[[1L]], old_kind[[2L]], old_kind[[3L]]))
    # R's own name for the stream, in both branches
    if (had_seed) {
      # nolint next: object_name_linter.
      assign(".Random.seed", old_seed, envir = env)
    } else if (exists(".Random.seed", envir = env, inherits = FALSE)) {
      rm(".Random.seed", envir = env)
    }
  })
  # "Rounding" as the sample kind warns that it is not the default; the
  # caller chose it, and the cell must draw as the caller would
  suppressWarnings(RNGkind(kind[[1L]], kind[[2L]], kind[[3L]]))
  expr
}

#' One cell, as a worker runs it
#'
#' Refuses the cell when the worker runs another bmmtools than the
#' session that sent it, since the cell would be fitted and extracted by
#' other code; otherwise runs `run_cell()` under the session's random
#' number generator kinds. The refusal uses base R only and returns a
#' plain list that the session completes, so it still arrives when the
#' worker's bmmtools lacks the functions below.
#'
#' @param args The arguments of `run_cell()`.
#' @param kind The session's [RNGkind()].
#' @param version The session's bmmtools version.
#' @param mark The session's process mark, set in the worker while the
#'   cell runs unless the worker already carries it, so that the chains
#'   the fit starts carry it too.
#' @noRd
worker_cell_task <- function(args, kind, version, mark = NULL) {
  here <- tryCatch(
    as.character(utils::packageVersion("bmmtools")),
    error = function(e) "not installed"
  )
  if (!identical(here, version)) {
    return(list(refused = paste0(
      "A worker runs bmmtools ", here, "; this session runs ", version,
      ". Install this session's bmmtools where the workers run, or use ",
      "`workers = \"plan\"` with workers that load it."
    )))
  }
  if (!is.null(mark) && !nzchar(Sys.getenv(mark))) {
    do.call(Sys.setenv, stats::setNames(list("YES"), mark))
    on.exit(Sys.unsetenv(mark), add = TRUE)
  }
  with_rng_kind(kind, do.call(run_cell, args))
}

#' Fit cells on the workers of the current plan, one future per cell
#'
#' The futures are created in the order given (the grid's, replication by
#' replication), with `seed = FALSE`: every draw of a cell is made under
#' its own seed, in the session's generator kinds. A task that fails
#' outside `run_cell()` (a worker that died, a value that cannot be sent)
#' is that cell's error, and the other cells go on.
#'
#' @param tasks A list of `run_cell()` argument lists.
#' @param mark The process mark of the call.
#' @return A list of `run_cell()` results, in the order of `tasks`.
#' @noRd
dispatch_cells <- function(tasks, mark = NULL) {
  kind <- RNGkind()
  version <- package_version_string("bmmtools")
  task <- worker_cell_task
  futures <- lapply(seq_along(tasks), function(k) {
    args <- tasks[[k]]
    tryCatch(
      future::future(
        task(args, kind, version, mark),
        globals = list(
          task = task, args = args, kind = kind,
          version = version, mark = mark
        ),
        packages = character(), seed = FALSE, lazy = FALSE,
        label = paste0("bmmtools-cell-", k)
      ),
      error = function(e) e
    )
  })
  lapply(seq_along(futures), function(k) {
    f <- futures[[k]]
    out <- if (inherits(f, "error")) {
      list(refused = conditionMessage(f))
    } else {
      tryCatch(
        future::value(f),
        error = function(e) list(refused = conditionMessage(e))
      )
    }
    if (!is.null(out$refused)) {
      out <- failed_cell_run(out$refused, tasks[[k]]$ml)
    }
    out
  })
}

#' Whether a cell needs its fit, or can be read from its sidecar
#'
#' The test `run_cell()` makes before it fits: a sidecar under the cell's
#' key that holds every requested level and, with `ml`, the ML rows.
#' Anything that keeps the key from being computed leaves the cell to
#' its task, where the error is reported as the cell's.
#'
#' @param args The arguments of `run_cell()`.
#' @noRd
cell_needs_fit <- function(args) {
  fit_dots <- c(if (!is.na(args$seed)) list(seed = args$seed), args$dots)
  extracted <- tryCatch(
    {
      key <- cache_key(
        args$formula, args$sim$data, args$model, args$prior, fit_dots
      )$key
      read_sidecar(args$paths$est, key, args$request)
    },
    error = function(e) NULL
  )
  is.null(extracted) || (!is.null(args$ml) && is.null(extracted$ml_estimates))
}

# Cores ------------------------------------------------------------------------

#' The cores this machine offers, as parallelly counts them
#'
#' A function of its own so that a test can set the machine's size.
#'
#' @noRd
available_cores <- function() {
  as.integer(parallelly::availableCores())
}

#' The cores one fit asks for: `min(chains, cores) * threads`
#'
#' `cores` and `threads` as the fitter receives them; without `cores` a
#' fit runs its chains one after another (a multisession worker's
#' `mc.cores` is 1), and without `chains` it runs bmm's four.
#'
#' @noRd
cores_per_cell <- function(dots) {
  chains <- dots$chains %||% 4L
  cores <- dots$cores %||% 1L
  threads <- threads_key(dots$threads)
  if (is.na(threads)) threads <- 1L
  as.integer(min(chains, cores) * threads)
}

#' Warn when the workers' fits ask for more cores than the machine has
#'
#' Oversubscription makes a run slow, not wrong, and the count can be
#' off (a container, other sessions' load), so the run goes on.
#'
#' @param workers The number of workers that will fit cells.
#' @param dots The fitter's arguments.
#' @noRd
warn_oversubscribed <- function(workers, dots) {
  if (is.na(workers) || workers < 2L) {
    return(invisible(FALSE))
  }
  per_cell <- cores_per_cell(dots)
  total <- workers * per_cell
  available <- tryCatch(available_cores(), error = function(e) NA_integer_)
  if (is.na(available) || total <= available) {
    return(invisible(FALSE))
  }
  cli::cli_warn(
    c(
      paste0(
        workers, " workers \u00d7 ", per_cell, " cores per cell is ", total,
        " cores; this machine has ", available, "."
      ),
      i = "Lower {.arg workers} or {.arg cores}."
    ),
    class = "bmmtools_warning_oversubscribed"
  )
  invisible(TRUE)
}
