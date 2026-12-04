# The process mark: every fitting call of recovery_grid() and
# run_validation() marks the processes it starts with an environment
# variable, stops them when it ends with an error or an interrupt, and
# records the mark so that grid_processes() can find what a killed run
# left behind.

# State of this session: the mark of the fitting call that is running, so
# that a call inside it (the recovery stage of run_validation()) reuses it
the <- new.env(parent = emptyenv())

# Whether the ps package can be used; a function of its own so that a test
# can answer it both ways without uninstalling anything
ps_available <- function() {
  rlang::is_installed("ps")
}

# Sets the mark, which every process started from here inherits, until
# `envir` ends. A call made while another call's mark is set reuses it and
# owns neither its removal nor its cleanup.
local_process_mark <- function(envir = parent.frame()) {
  if (!is.null(the$mark)) {
    return(list(mark = the$mark, owner = FALSE))
  }
  # from the process id and the clock, never from R's random number
  # generator, so that marking a call draws nothing from the caller's
  # stream; ps::ps_find_tree() reads `<name>_<time>` as "started after"
  mark <- sprintf(
    "BMMTOOLS%d_%d", Sys.getpid(), as.integer(floor(as.numeric(Sys.time())))
  )
  do.call(Sys.setenv, stats::setNames(list("YES"), mark))
  the$mark <- mark
  withr::defer(
    {
      Sys.unsetenv(mark)
      the$mark <- NULL
    },
    envir = envir
  )
  list(mark = mark, owner = TRUE)
}

# Stops every process that carries `mark`, this one excepted, when a fitting
# call ends with an error or an interrupt
stop_marked_processes <- function(mark) {
  if (!ps_available()) {
    cli::cli_inform(c(
      "!" = "The processes this call started were not stopped: the \\
             {.pkg ps} package is not installed.",
      i = "They carry the environment variable {.envvar {mark}}."
    ))
    return(invisible(integer()))
  }
  stopped <- tryCatch(
    ps::ps_kill_tree(mark),
    error = function(e) {
      cli::cli_inform(c(
        "!" = "The processes this call started could not be stopped.",
        x = conditionMessage(e)
      ))
      integer()
    }
  )
  if (length(stopped) > 0L) {
    cli::cli_inform(
      "Stopped {length(stopped)} process{?es} this call had started."
    )
  }
  invisible(stopped)
}

#' Find, and optionally stop, the processes a grid or validation left
#'
#' A run that is stopped from outside by `SIGTERM` or `SIGKILL` (a plain
#' `timeout`, a closed terminal, a scheduler's time limit) runs no R code
#' on its way out, so the workers it started and the Stan chains of the
#' cells that were running can outlive it. Every fitting call of
#' [recovery_grid()] and [run_validation()] marks the processes it starts
#' with an environment variable and writes the mark into its run record;
#' `grid_processes()` reads the marks from the records in `dir` and lists
#' the processes that still carry one.
#'
#' A run stopped by an interrupt (`Ctrl-C`, `SIGINT`, `timeout -s INT`)
#' stops its own processes before it returns, so prefer
#' `timeout -s INT -k <grace>` to a plain `timeout` as a time limit.
#'
#' @param dir The directory of a [recovery_grid()] or a [run_validation()].
#' @param kill `TRUE` stops the processes found. They are stopped even when
#'   the run that marked them is still going on in another session.
#'
#' @return A tibble with one row per running process that carries a mark
#'   of `dir`: `pid`, `ppid`, `name`, `process_mark` and `record`, the run
#'   record the mark was read from (relative to `dir`). Invisibly when
#'   `kill = TRUE`, after stopping them.
#'
#' @details
#' A process is found when the operating system lets this session read
#' its environment: R workers and the CmdStan executables your user
#' started, but not system binaries. The workers of a plan you set
#' yourself (`workers = "plan"`) were started before the mark and are not
#' listed; the chains they started for the run are. Needs the ps package.
#'
#' @seealso [recovery_grid()] ("Workers in one session").
#'
#' @examples
#' \dontrun{
#' grid_processes("fits/mixture2p")
#' grid_processes("fits/mixture2p", kill = TRUE)
#' }
#'
#' @export
grid_processes <- function(dir, kill = FALSE) {
  if (!is.character(dir) || length(dir) != 1L || is.na(dir) ||
        !dir.exists(dir)) {
    cli::cli_abort("{.arg dir} must be the path of an existing directory.")
  }
  if (!rlang::is_bool(kill)) {
    cli::cli_abort("{.arg kill} must be {.code TRUE} or {.code FALSE}.")
  }
  rlang::check_installed("ps", "to find the processes of a run.")
  # a grid's records in `<dir>/run-info/`, a validation's
  # `<dir>/run-info.rds`; a record without a mark, or one that cannot be
  # read, gives none
  files <- c(
    file.path("run-info", list.files(file.path(dir, "run-info"), "\\.rds$")),
    if (file.exists(file.path(dir, "run-info.rds"))) "run-info.rds"
  )
  marks <- dplyr::bind_rows(
    tibble::tibble(process_mark = character(), record = character()),
    lapply(files, function(file) {
      x <- tryCatch(readRDS(file.path(dir, file)), error = function(e) NULL)
      mark <- if (is.data.frame(x)) x[["process_mark"]]
      mark <- unique(mark[!is.na(mark)])
      if (length(mark) > 0L) {
        tibble::tibble(process_mark = as.character(mark), record = file)
      }
    })
  )
  marks <- marks[!duplicated(marks$process_mark), , drop = FALSE]
  rows <- lapply(seq_len(nrow(marks)), function(i) {
    procs <- tryCatch(
      ps::ps_find_tree(marks$process_mark[[i]]),
      error = function(e) list()
    )
    procs <- Filter(function(p) {
      isTRUE(tryCatch(ps::ps_is_running(p), error = function(e) FALSE))
    }, procs)
    if (length(procs) == 0L) {
      return(NULL)
    }
    tibble::tibble(
      pid = vapply(procs, ps::ps_pid, integer(1)),
      ppid = vapply(procs, function(p) {
        tryCatch(as.integer(ps::ps_ppid(p)), error = function(e) NA_integer_)
      }, integer(1)),
      name = vapply(procs, function(p) {
        tryCatch(ps::ps_name(p), error = function(e) NA_character_)
      }, character(1)),
      process_mark = marks$process_mark[[i]],
      record = marks$record[[i]]
    )
  })
  out <- dplyr::bind_rows(
    tibble::tibble(
      pid = integer(), ppid = integer(), name = character(),
      process_mark = character(), record = character()
    ),
    rows
  )
  if (!kill) {
    return(out)
  }
  for (mark in unique(out$process_mark)) {
    tryCatch(ps::ps_kill_tree(mark), error = function(e) NULL)
  }
  invisible(out)
}
