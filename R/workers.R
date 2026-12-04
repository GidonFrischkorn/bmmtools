# Workers in one R session: the cells of a grid dispatched to the
# workers of a future plan, each cell fitted by exactly one task, with
# the results and files a sequential run gives.

# `NULL`, a whole number of at least 1 (as an integer), or "plan"; shared by
# recovery_grid() and run_validation()
check_workers_arg <- function(workers, call = rlang::caller_env()) {
  if (is.null(workers) || identical(workers, "plan")) {
    return(workers)
  }
  ok <- is.numeric(workers) && length(workers) == 1L && !is.na(workers) &&
    is.finite(workers) && workers == round(workers) && workers >= 1 &&
    workers <= .Machine$integer.max
  if (!ok) {
    # nolint next: object_usage_linter. Used by cli's glue interpolation.
    largest <- .Machine$integer.max
    cli::cli_abort(
      c(
        "{.arg workers} must be {.code NULL}, a whole number from 1 to \\
         {largest}, or {.code \"plan\"}.",
        x = "It is {.obj_type_friendly {workers}}."
      ),
      call = call
    )
  }
  as.integer(workers)
}

# Whether `workers`, as checked, asks for anything but this process
workers_parallel <- function(workers) {
  !is.null(workers) && !identical(workers, 1L)
}

# What a call with workers needs before anything is written: a seed, so that
# a cell fitted on a worker draws what it would draw in this process, and
# the future package
check_workers_needs <- function(workers, seeds, call = rlang::caller_env()) {
  if (!workers_parallel(workers)) {
    return(invisible(workers))
  }
  for (seed in seeds) {
    if (!(is.numeric(seed) && length(seed) == 1L && is.finite(seed))) {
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

# The backend and the number of workers of a call, as its run record gives
# them: the first class of the user's plan that names a backend
# ("multicore", "cluster", "mirai_multisession"), NA workers for a plan
# without a finite count
workers_plan <- function(workers) {
  if (!workers_parallel(workers)) {
    return(list(backend = "sequential", workers = 1L))
  }
  if (!identical(workers, "plan")) {
    return(list(backend = "multisession", workers = workers))
  }
  count <- future::nbrOfWorkers()
  list(
    backend = setdiff(
      class(future::plan()), c("FutureStrategy", "tweaked")
    )[[1L]],
    workers = if (is.finite(count)) as.integer(count) else NA_integer_
  )
}

# The workers of a grid call: none for `NULL` or 1, the user's plan as it is
# for "plan", or min(workers, n) multisession workers that are the plan until
# stop(). Nothing is started when no cell needs a fit (n is 0).
start_workers <- function(workers, n, dots = list()) {
  planned <- workers_plan(workers)
  none <- function() invisible(NULL)
  parallel <- workers_parallel(workers)
  if (!parallel || n == 0L) {
    return(list(
      backend = planned$backend, workers = if (parallel) 0L else 1L,
      parallel = parallel, stop = none
    ))
  }
  count <- if (identical(workers, "plan")) {
    planned$workers
  } else {
    as.integer(min(workers, n))
  }
  # a run on more cores than the machine has is slow, not wrong, and the
  # count can be off (a container, other sessions' load): a warning only.
  # Without `cores` a fit runs its chains one after another (a
  # multisession worker's `mc.cores` is 1); without `chains`, bmm's four.
  threads <- threads_key(dots$threads)
  per_cell <- as.integer(
    min(dots$chains %||% 4L, dots$cores %||% 1L) *
      (if (is.na(threads)) 1L else threads)
  )
  available <- tryCatch(available_cores(), error = function(e) NA_integer_)
  if (!is.na(count) && count >= 2L && !is.na(available) &&
        count * per_cell > available) {
    cli::cli_warn(
      c(
        paste0(
          count, " workers \u00d7 ", per_cell, " cores per cell is ",
          count * per_cell, " cores; this machine has ", available, "."
        ),
        i = "Lower {.arg workers} or {.arg cores}."
      ),
      class = "bmmtools_warning_oversubscribed"
    )
  }
  if (identical(workers, "plan")) {
    return(list(
      backend = planned$backend, workers = count, parallel = TRUE,
      stop = none
    ))
  }
  old <- future::plan(future::multisession, workers = count)
  list(
    backend = planned$backend, workers = count, parallel = TRUE,
    stop = function() invisible(future::plan(old))
  )
}

# The workers of a validation run, one pool for the calibration and the
# recovery stage, started when a stage first calls use(); a run whose stages
# are all read starts nothing. The state lives in an environment because
# use() and stop() are called from different stages.
validation_pool <- function(workers) {
  parallel <- workers_parallel(workers)
  planned <- workers_plan(workers)
  state <- new.env(parent = emptyenv())
  state$used <- FALSE
  state$old <- NULL
  list(
    parallel = parallel,
    backend = planned$backend,
    asked = planned$workers,
    started = function() {
      if (!parallel) 1L else if (state$used) planned$workers else 0L
    },
    use = function() {
      if (parallel && !state$used) {
        state$used <- TRUE
        if (!identical(workers, "plan")) {
          state$old <- future::plan(future::multisession, workers = workers)
        }
      }
      invisible(NULL)
    },
    stop = function() {
      if (!is.null(state$old)) {
        future::plan(state$old)
        state$old <- NULL
      }
      invisible(NULL)
    }
  )
}

# What a fit reads from the session besides its arguments, for a worker that
# inherits none of it: the bmm and brms options, with the backend bmm would
# resolve here, and CmdStan's path when cmdstanr is the backend. The
# versions a fit's key holds travel too, so a worker can say which differ.
session_fit_state <- function(backend = NULL) {
  options <- options()
  options <- options[grepl("^(bmm|brms)\\.", names(options))]
  options$brms.backend <- resolve_backend(NULL)
  cmdstan <- NULL
  if (identical(resolve_backend(backend), "cmdstanr") &&
        isNamespaceLoaded("cmdstanr")) {
    cmdstan <- tryCatch(cmdstanr::cmdstan_path(), error = function(e) NULL)
  }
  list(options = options, cmdstan = cmdstan, versions = fit_versions(backend))
}

# Applies a session_fit_state() in this process until `envir` ends
local_fit_state <- function(state, envir = parent.frame()) {
  withr::local_options(state$options, .local_envir = envir)
  if (is.null(state$cmdstan) || !rlang::is_installed("cmdstanr")) {
    return(invisible(NULL))
  }
  old <- tryCatch(cmdstanr::cmdstan_path(), error = function(e) NULL)
  if (!identical(old, state$cmdstan)) {
    # a path missing on this machine leaves cmdstanr's own; the versions
    # check then names the toolchain
    try(suppressWarnings(suppressMessages(
      cmdstanr::set_cmdstan_path(state$cmdstan)
    )), silent = TRUE)
    if (!is.null(old)) {
      withr::defer(
        suppressMessages(cmdstanr::set_cmdstan_path(old)),
        envir = envir
      )
    }
  }
  invisible(NULL)
}

# The versions a fit's key holds that differ between this process and the
# session that sent the fit, as text; NULL when none does
fit_versions_differ <- function(session, backend = NULL) {
  here <- fit_versions(backend)
  differ <- names(session)[session != here[names(session)]]
  if (length(differ) == 0L) {
    return(NULL)
  }
  paste0(
    differ, " is ", here[differ], " on the worker and ", session[differ],
    " in the session",
    collapse = "; "
  )
}

# The key of a cell's hierarchical fit, as run_cell() computes it
cell_key <- function(args) {
  fit_dots <- c(if (!is.na(args$seed)) list(seed = args$seed), args$dots)
  cache_key(args$formula, args$sim$data, args$model, args$prior, fit_dots)
}

# One cell, as a worker runs it; a function of its own because it is the
# task sent to the worker. A worker that runs another bmmtools than the
# session refuses the cell with base R only, so the refusal arrives even when
# that bmmtools lacks what follows. Otherwise the session's fit state, mark
# and random number generator kinds apply while the cell runs, and a worker
# whose key for the cell still differs from the session's refuses it.
worker_cell_task <- function(args, kind, version, mark, state, expected) {
  # the worker's kinds and `.Random.seed` are put back on every exit: keying
  # a cell can load rstan, which creates the stream, and future warns of a
  # task that changes it; under a plan that evaluates in this process the
  # stream is the session's
  env <- globalenv()
  had_seed <- exists(".Random.seed", envir = env, inherits = FALSE)
  old_seed <- if (had_seed) get(".Random.seed", envir = env, inherits = FALSE)
  old_kind <- RNGkind()
  on.exit({
    if (!identical(RNGkind(), old_kind)) {
      suppressWarnings(RNGkind(old_kind[[1L]], old_kind[[2L]], old_kind[[3L]]))
    }
    if (had_seed) {
      # nolint next: object_name_linter. R's own name for the stream.
      assign(".Random.seed", old_seed, envir = env)
    } else if (exists(".Random.seed", envir = env, inherits = FALSE)) {
      rm(".Random.seed", envir = env)
    }
  })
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
  local_fit_state(state)
  if (!is.null(expected)) {
    key <- tryCatch(cell_key(args)$components, error = function(e) NULL)
    if (!is.null(key) && !identical(key, expected)) {
      worker_key <- key[names(expected)]
      differ <- names(expected)[is.na(worker_key) | worker_key != expected]
      versions <- fit_versions_differ(state$versions, args$dots$backend)
      return(list(refused = paste0(
        "This cell's cache key on the worker differs from the session's ",
        "in ", paste(differ, collapse = ", "),
        if (!is.null(versions)) paste0(" (", versions, ")"),
        ". Give the workers the session's bmm, brms and Stan toolchain."
      )))
    }
  }
  if (!is.null(mark) && !nzchar(Sys.getenv(mark))) {
    do.call(Sys.setenv, stats::setNames(list("YES"), mark))
    on.exit(Sys.unsetenv(mark), add = TRUE)
  }
  if (!identical(RNGkind(), kind)) {
    # "Rounding" as the sample kind warns that it is not the default; the
    # session chose it, and the cell must draw as the session would
    suppressWarnings(RNGkind(kind[[1L]], kind[[2L]], kind[[3L]]))
  }
  do.call(run_cell, args)
}

# The cores this machine offers; a function of its own so that a test can
# set the machine's size
available_cores <- function() {
  as.integer(parallelly::availableCores())
}
