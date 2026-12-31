# Every stage caches under dir/<stage>/ (result.rds, status.rds, and what the
# stage function caches itself); a stage whose stored result was made from the
# same inputs is read, not rerun.

#' Run a validation plan
#'
#' `r lifecycle::badge("experimental")`
#'
#' Executes a [validation_plan()] stage by stage into `dir`, where every
#' stage keeps its result and its status. A rerun reads the stages whose
#' inputs have not changed and runs the rest, so an interrupted run is
#' resumed by calling it again.
#'
#' @param plan A `bmmtools_validation_plan`.
#' @param dir The directory every stage caches under, created if missing.
#' @param previous `NULL`, or an earlier result to compare with: a
#'   `bmmtools_validation`, its `result.rds`, or the directory it was run
#'   in. The comparison is the result's `changes`.
#' @param refit `"on_change"` (the default) reruns a stage when its
#'   inputs differ from those of its stored result, or when it has none;
#'   `"never"` reads what is stored and marks every stage without a stored
#'   result `"skipped"`; `"always"` reruns every stage, with
#'   `refit = "always"` for the prior fits of [prior_check()] and [sbc()].
#'   A rerun recovery stage passes `refit = "on_change"` to
#'   [recovery_grid()]: a cell whose stored simulation differs from the
#'   plan's values is simulated and fitted again, and the other cells are
#'   read from their cache keys; delete `<dir>/recovery/cells` to refit
#'   them all.
#' @param workers Where the calibration's data-set fits and the recovery
#'   cells are fitted. `NULL`, the default, or `1` fits the cells one after
#'   another in this session, and the calibration on the [future::plan()]
#'   you have set. A count of 2 or more starts that many local workers (a
#'   [future::multisession] plan) when the first of the two stages runs,
#'   for both, and stops them when the call ends; a run whose stages are
#'   all read starts none. `"plan"` uses the workers of the plan you have
#'   set for both. The prior check and the agreement stay single fits in
#'   this session. The bmm and brms options of this session apply on the
#'   workers, and a calibration fit on a worker with another bmm, brms or
#'   Stan toolchain fails; the recovery cells are fitted as
#'   [recovery_grid()] fits them ("Workers in one session"). Every stage's
#'   result and key are those of a run without `workers`; the run-info rows
#'   record the backend, the workers (asked for in the start row, started
#'   in the end row, 0 when every stage was read) and the process mark.
#' @param ... Passed to the fitter of every stage, after the plan's
#'   sampler lists, so an argument given here wins (`backend`, `iter`,
#'   `refresh`, ...). The arguments [sbc()] refuses in its `...`, such as
#'   `cores`, do not reach the calibration. A `prior`, or an abbreviation
#'   of it such as `pri`, is refused, here and in the plan's sampler lists:
#'   the calibration's prior is the plan's `sbc$prior`, and the recovery
#'   stage fits under bmm's default priors.
#' @param .fitter The fitting function of every stage, `bmm::bmm()` by
#'   default. Tests inject a stand-in so that nothing is compiled.
#'
#' @return A `bmmtools_validation`: a list with `plan`; `run_info`, the
#'   [run_info()] rows written when the run started and ended, with
#'   `model_version`, `contract_version` (of bmm's `model_spec()`, `NA` for
#'   a bmm without it) and `prior_set_version` (the version of bmm's
#'   default priors, `NA` until bmm records one), as the bmm of the run
#'   describes the model, and `when`, the elapsed `seconds`, `backend`,
#'   `workers` and `process_mark` (see `workers` and [grid_processes()]);
#'   `generator`,
#'   where the data came from (`"adapter:<name>"`,
#'   `"bmm::simulate_data"` or `"user"`); `stages`, a
#'   tibble with one row per stage (`stage`, `order`, `title`,
#'   `required`, `status`, `issue`, `reason`, `started`, `finished`,
#'   `seconds`, `resumed`, `message`, `warnings`); one element per stage
#'   holding its result object as the stage function returned it, or
#'   `NULL`; `numbers`, the
#'   [card_numbers()] tibble; `reference_trials`, the number of trials from
#'   which bias and computation are judged (the plan's `reference_trials`,
#'   or the grid's second smallest number of trials); `compared_cell`, the
#'   recovery cell the agreement stage compared with the plan's reference
#'   (a list of `condition`, `n_subjects`, `n_trials` and `replication`;
#'   absent for a result without an agreement stage); `guidance`, the
#'   [card_guidance()] tibble; `verdicts`, the
#'   [verdict_table()];
#'   `headline`, a list with `state` (`"validated"`, `"not validated"`,
#'   `"not judged"` or `"incomplete"`), `stages` (the stages the state
#'   names) and `text`; and `changes`, the
#'   [compare_validations()] of `previous` and this run, or `NULL`. The
#'   same object is written to `<dir>/result.rds`. A result has no
#'   `judged_by` until [rejudge_validation()] recomputes its numbers,
#'   guidance, verdicts and headline.
#'
#' @section Stages:
#' `status` is `"ok"`; `"failed"`, with the condition message in
#' `message`; `"skipped"`, when a stage it reads produced nothing or
#' `refit = "never"` found nothing stored; `"stale"`, when `refit =
#' "never"` read a result made from other inputs or software versions
#' than this plan's (the result is kept, but it is not this plan's); or
#' the plan's own status for a stage that does not run (`"not built"`,
#' `"not applicable"`, `"excluded"`). [rejudge_validation()] adds
#' `"not run"`: the run had no such stage, and the bmmtools that judged it
#' again has it. A failed stage is never an error of `run_validation()`.
#'
#' The headline is `"incomplete"` while a required stage is not `"ok"`,
#' other than one that is `"not built"`, `"not run"` or `"not applicable"`;
#' `"not validated"` when a criterion of a stage
#' that gates the headline failed; `"not judged"` when none failed but one
#' could not be evaluated (a response without a known range, say); and
#' `"validated"`, printed with the plan version and hash, only when every
#' such criterion was evaluated and met. A stage gates the headline when
#' it is required, except the prior predictive check, identifiability and
#' the data requirements, unless the plan's `gating` says otherwise (see
#' [validation_plan()]); a required stage that does not gate must still
#' run for the run to be complete, and its verdicts are reported. With
#' fewer replications per design than the plan's `reps_min` (10), the
#' recovery stage is not judged, and the headline is "not judged".
#'
#' What each stage runs:
#' * `run_record`: [run_info()], written to `<dir>/run-info.rds` before any
#'   other stage and again, with the end row, after the last.
#' * `prior_predictive`: [prior_check()] on data simulated at the plan's
#'   prior-check design point, under bmm's default priors and, when the
#'   calibration has its own, under that one too.
#' * `sbc`: [sbc()] at the plan's design point under the plan's prior.
#' * `recovery`: [recovery_grid()] over the plan's grid at the population,
#'   SD and subject levels, with the model correlations where there are at
#'   least two subject-varying parameters, every cell gated by
#'   [check_convergence()] and contracted against a prior-only fit
#'   (`prior_sd = "fit"`).
#' * `computation`, `identifiability`, `individual_differences`: tables
#'   read off the recovery grid's cells and summary.
#' * `data_requirements`: the read-off, [smallest_design()] of the
#'   subject-level `r_low` along `n_trials` at the plan's
#'   `read_off_n_subjects`, at `read_off_r_low` and at 0.70 and 0.90; one
#'   row per subject-varying parameter and threshold with `n_subjects`,
#'   `term`, `threshold`, `smallest` and `status`. It has no coverage
#'   condition of its own (see [verdict_table()]).
#' * `agreement`: [cross_check()] of the fit of the largest design's first
#'   fitted replication against the plan's reference. The card and the
#'   summary name the reference and that replication.
#' * `posterior_checks`: [check_loo()], [check_prior_sensitivity()] and
#'   [check_pp()] on one stored fit of the recovery grid per design (the
#'   lowest replication whose fit is stored), fitting nothing new; a list
#'   of three tibbles, `loo`, `sensitivity` and `pp`, each with the design
#'   as `condition`, the `replication` and the check's columns
#'   (`loo` also `n_subjects`), and `note`, the message of a check that
#'   failed on that fit (or, for `pp`, what `bmm::ppp()` said). A check
#'   that fails on one fit does not fail the stage. The draws of
#'   `bmm::ppp()` are taken under the plan's posterior-checks seed.
#'
#' @section Resuming:
#' A stage's inputs are the plan fields it reads, its seed, the `...` of
#' the call but `cores`, `refresh` and `silent` (which change how a fit
#' runs and what it prints, not its draws; `threads` is an input), the
#' fitter, the versions of bmm, brms, bmmtools, the Stan
#' toolchain (and SBC for the calibration, loo and priorsense for the
#' posterior checks) and, for a stage read off the
#' grid, the grid's inputs. They are hashed into the stage's status file,
#' and a stage is read rather than rerun while its hash is unchanged and
#' its status is `"ok"`, so a new bmm release reruns every stage.
#' `workers` is not an input either: a run resumed with other workers, or
#' with fewer `cores` to make room for them, reads every stage. A grid
#' with failed cells is rerun, which retries those cells and reads the
#' others from their cache, and a stage read off the grid is computed
#' again whenever the grid was not read. The whole
#' plan is written to `<dir>/plan.rds`; a plan whose hash differs from
#' the stored one is announced and replaces it.
#'
#' @seealso [validation_plan()], [card_numbers()], [card_guidance()],
#'   [verdict_table()], [compare_validations()], [rejudge_validation()].
#'
#' @examples
#' \dontrun{
#' plan <- validation_plan("ezdm", seed = 20261024)
#' result <- run_validation(plan, "validation/ezdm")
#' result
#' verdict_table(result)
#' }
#'
#' @export
run_validation <- function(plan,
                           dir,
                           previous = NULL,
                           refit = c("on_change", "never", "always"),
                           workers = NULL,
                           ...,
                           .fitter = NULL) {
  check_validation_plan(plan)
  refit <- rlang::arg_match(refit)
  workers <- check_workers_arg(workers)
  # the dots are checked before the directory is made, so a refused call
  # leaves nothing behind
  dots <- rlang::list2(...)
  if (length(dots) > 0L && !rlang::is_named(dots)) {
    cli::cli_abort(c(
      "Every argument in {.arg ...} must be named.",
      i = "They are passed on to the fitter by name."
    ))
  }
  check_validation_dots(dots)
  # a plan read back from an older write_plan(), or edited by hand, never
  # went through validation_plan()'s check of its sampler lists
  check_plan_sampler_prior(plan$sampler, "plan$sampler")
  check_plan_sampler_prior(plan$sbc$sampler, "plan$sbc$sampler")
  check_plan_sampler_prior(
    plan$prior_check$sampler, "plan$prior_check$sampler"
  )
  # the calibration's data-set fits and the recovery cells are fitted on
  # the workers, each under the plan's seed for its stage
  check_workers_needs(
    workers, list(plan$seeds[["recovery"]], plan$seeds[["sbc"]])
  )
  dir <- check_validation_dir(dir)
  fitter <- .fitter
  if (!is.null(fitter) && !is.function(fitter)) {
    cli::cli_abort(
      "{.arg .fitter} must be a function, not {.obj_type_friendly {fitter}}."
    )
  }
  previous <- read_previous_validation(previous)

  # every process this call starts (workers, the chains of every fit)
  # carries the mark; a call that ends with an error or an interrupt stops
  # them, before the plan is restored
  mark <- local_process_mark()
  pool <- validation_pool(workers)
  withr::defer(pool$stop())
  completed <- FALSE
  withr::defer(if (!completed && mark$owner) {
    stop_marked_processes(mark$mark)
  })

  # what the run's bmm says about the model, kept with the run: a summary
  # written later reads the result, not the bmm of its own session
  meta <- model_metadata(plan$model)
  model_facts <- tibble::tibble(
    model_version = meta$version,
    contract_version = meta$contract_version,
    prior_set_version = meta$prior_version
  )
  started <- Sys.time()
  info <- dplyr::bind_cols(run_info(), model_facts)
  info$when <- "start"
  info$seconds <- 0
  info$backend <- pool$backend
  info$workers <- pool$asked
  info$process_mark <- mark$mark
  write_validation_file(file.path(dir, "run-info.rds"), info)
  record_plan(dir, plan, refit)

  table <- validation_stage_table()
  results <- list()
  records <- list()
  for (stage in plan$stages$stage) {
    row <- plan$stages[plan$stages$stage == stage, ]
    reads <- table$reads[table$stage == stage]
    run <- run_validation_stage(
      stage, row, reads, plan, dir, dots, fitter, refit, results, records,
      info, pool
    )
    records[[stage]] <- run$status
    results[stage] <- list(run$result)
  }
  pool$stop()

  ended <- dplyr::bind_cols(run_info(), model_facts)
  ended$when <- "end"
  ended$seconds <- as.double(difftime(Sys.time(), started, units = "secs"))
  ended$backend <- pool$backend
  ended$workers <- pool$started()
  ended$process_mark <- mark$mark
  run_info_rows <- dplyr::bind_rows(info, ended)
  write_validation_file(file.path(dir, "run-info.rds"), run_info_rows)
  records$run_record$finished <- Sys.time()
  records$run_record$seconds <- ended$seconds
  write_stage_status(
    validation_stage_paths(dir, "run_record"), records$run_record
  )

  out <- c(
    list(
      plan = plan,
      run_info = run_info_rows,
      stages = validation_stage_rows(plan, records),
      generator = if (is.null(plan$generator)) {
        generator_label(plan$model)
      } else {
        "user"
      }
    ),
    results
  )
  out <- structure(out, class = "bmmtools_validation")
  # every stage has run and is cached; an error in what is read off them
  # is reported and the result still written, so it can be inspected
  derived <- derive_validation(out)
  out <- derived$result
  failure <- derived$error
  if (is.null(failure) && !is.null(previous)) {
    changes <- tryCatch(compare_validations(previous, out), error = identity)
    if (inherits(changes, "error")) {
      failure <- changes
    } else {
      out$changes <- changes
    }
  }
  if (!is.null(failure)) {
    message <- conditionMessage(failure)
    cli::cli_warn(c(
      "The numbers and verdicts could not be computed from the stages.",
      x = "{message}"
    ))
    message <- redact_local_paths(message, dir)
    out$headline <- list(
      state = "incomplete", stages = character(),
      text = paste("incomplete (no verdicts:", message, ")")
    )
  }
  write_validation_file(file.path(dir, "result.rds"), out)
  completed <- TRUE
  out
}

# What a result reads off its stages, in one place so that a run and
# rejudge_validation() compute it alike. It reads the stored stage objects
# and the plan only: nothing in the run directory, no stage cache, no bmm.
# `reference_trials` and `compared_cell` are stored so that the card, which
# calls no bmmtools function, can print them.
# An error stops the steps and is returned with the fields computed before
# it: a run keeps those in an incomplete result, a re-judging discards them.
derive_validation <- function(result) {
  steps <- list(
    reference_trials = function(x) resolve_reference_trials(x$plan),
    compared_cell = function(x) {
      if (!is.null(x[["agreement"]])) agreement_record(x$plan, x$recovery)
    },
    numbers = card_numbers,
    guidance = card_guidance,
    verdicts = verdict_table,
    headline = validation_headline
  )
  for (field in names(steps)) {
    value <- tryCatch(steps[[field]](result), error = identity)
    if (inherits(value, "error")) {
      return(list(result = result, error = value))
    }
    result[[field]] <- value
  }
  list(result = result, error = NULL)
}

check_validation_dir <- function(dir, call = rlang::caller_env()) {
  bad <- !is.character(dir) || length(dir) != 1L || is.na(dir) ||
    !nzchar(dir)
  if (bad) {
    cli::cli_abort(
      "{.arg dir} must be a single path, not {.obj_type_friendly {dir}}.",
      call = call
    )
  }
  dir.create(dir, recursive = TRUE, showWarnings = FALSE)
  if (!dir.exists(dir) || file.access(dir, 2L) != 0L) {
    cli::cli_abort("{.path {dir}} cannot be written to.", call = call)
  }
  normalizePath(dir, mustWork = TRUE)
}

# reads the argument that holds a result (`previous` here, `result` in
# render_card(), write_card_summary() and rejudge_validation()) into a result
read_previous_validation <- function(previous, arg = "previous",
                                     allow_null = TRUE,
                                     call = rlang::caller_env()) {
  accepted <- if (allow_null) {
    "a validation result, a path to one, or {.code NULL}"
  } else {
    "a validation result or a path to one"
  }
  if (is.null(previous) && !allow_null) {
    cli::cli_abort(
      paste0("{.arg {arg}} must be ", accepted, ", not {.code NULL}."),
      call = call
    )
  }
  if (is.null(previous) || inherits(previous, "bmmtools_validation")) {
    return(previous)
  }
  if (!is.character(previous) || length(previous) != 1L || is.na(previous)) {
    cli::cli_abort(
      paste0(
        "{.arg {arg}} must be ", accepted,
        ", not {.obj_type_friendly {previous}}."
      ),
      call = call
    )
  }
  path <- if (dir.exists(previous)) {
    file.path(previous, "result.rds")
  } else {
    previous
  }
  if (!file.exists(path)) {
    cli::cli_abort("{.file {path}} does not exist.", call = call)
  }
  out <- readRDS(path)
  if (!inherits(out, "bmmtools_validation")) {
    cli::cli_abort(
      "{.file {path}} holds {.obj_type_friendly {out}}, not a validation \\
       result.",
      call = call
    )
  }
  out
}

# writes dir/plan.rds, saying so when it replaces another plan
record_plan <- function(dir, plan, refit) {
  path <- file.path(dir, "plan.rds")
  if (file.exists(path)) {
    old <- tryCatch(readRDS(path), error = function(e) NULL)
    old_hash <- if (inherits(old, "bmmtools_validation_plan")) old$hash
    if (!identical(old_hash, plan$hash)) {
      # nolint next: object_usage_linter. Used by cli's glue interpolation.
      what <- switch(refit,
        never = paste(
          "Nothing is rerun: stages made from other inputs are read and",
          "marked stale, and the stored plan is kept."
        ),
        on_change = "Stages whose inputs changed are rerun; the rest are read.",
        always = "Every stage is rerun."
      )
      cli::cli_inform(c(
        "i" = "The plan differs from the one stored in {.path {dir}} \\
               ({substr(old_hash %||% 'none', 1, 8)} -> \\
               {substr(plan$hash, 1, 8)}).",
        " " = "{what}"
      ))
      if (identical(refit, "never")) {
        return(invisible(path))
      }
    }
  }
  write_validation_file(path, plan)
}

write_validation_file <- function(path, object) {
  dir.create(dirname(path), recursive = TRUE, showWarnings = FALSE)
  write_atomic(path, function(tmp) saveRDS(object, tmp))
  invisible(path)
}

validation_stage_paths <- function(dir, stage) {
  stage_dir <- file.path(dir, gsub("_", "-", stage, fixed = TRUE))
  list(
    dir = stage_dir,
    result = file.path(stage_dir, "result.rds"),
    status = file.path(stage_dir, "status.rds")
  )
}

read_stage_status <- function(paths) {
  if (!file.exists(paths$status)) {
    return(NULL)
  }
  tryCatch(readRDS(paths$status), error = function(e) NULL)
}

write_stage_status <- function(paths, status) {
  write_validation_file(paths$status, status)
}

stage_status <- function(stage, status, message = NA_character_,
                         started = as.POSIXct(NA), finished = as.POSIXct(NA),
                         seconds = NA_real_, warnings = character(),
                         input_hash = NA_character_, resumed = FALSE,
                         retry = FALSE) {
  list(
    stage = stage, status = status, message = message, started = started,
    finished = finished, seconds = seconds, warnings = warnings,
    input_hash = input_hash, resumed = resumed, retry = retry
  )
}

# A grid whose cells failed is stored, so its other cells are read on a rerun,
# but it is not reused as it is: rerunning the stage retries the failed cells
# and reads the rest from their cache.
stage_needs_retry <- function(stage, result) {
  if (!identical(stage, "recovery")) {
    return(FALSE)
  }
  cells <- attr(result, "cells")
  !is.null(cells) && any(cells$status != "ok")
}

# Runs, reads or skips one stage.
run_validation_stage <- function(stage, row, reads, plan, dir, dots, fitter,
                                 refit, results, records, info,
                                 pool = validation_pool(NULL)) {
  paths <- validation_stage_paths(dir, stage)
  if (!identical(row$status, "planned")) {
    status <- stage_status(stage, row$status, message = row$reason)
    write_stage_status(paths, status)
    return(list(status = status, result = NULL))
  }
  if (identical(stage, "run_record")) {
    status <- stage_status(
      stage, "ok",
      started = Sys.time(), finished = Sys.time(), seconds = 0
    )
    write_validation_file(paths$result, info)
    write_stage_status(paths, status)
    return(list(status = status, result = info))
  }

  key <- stage_input_hash(plan, stage, dots, fitter)
  old <- read_stage_status(paths)
  stored <- !is.null(old) && identical(old$status, "ok") &&
    file.exists(paths$result)
  fresh <- stored && identical(old$input_hash, key) && !isTRUE(old$retry)
  # a view is read only when what it reads was read too: after a rerun of
  # the grid its inputs hash the same, but the grid may have changed
  # (retried cells), and after a failure it reads nothing
  upstream <- if (!is.na(reads)) records[[reads]]
  upstream_read <- is.na(reads) ||
    (identical(upstream$status, "ok") && isTRUE(upstream$resumed))
  reuse <- switch(refit,
    never = stored,
    on_change = fresh && upstream_read,
    always = FALSE
  )
  stored_result <- if (reuse) {
    tryCatch(readRDS(paths$result), error = function(e) NULL)
  }
  if (!is.null(stored_result)) {
    old$resumed <- TRUE
    if (!fresh) {
      # refit = "never" reads a result made from other inputs; it is
      # returned, but it is not this plan's, and the card says so
      old$status <- "stale"
      old$message <- paste(
        "read under `refit = \"never\"`, made from other inputs or",
        "software versions than this plan's"
      )
    }
    cli::cli_inform("Stage {.field {stage}}: read from {.path {paths$dir}}.")
    return(list(status = old, result = stored_result))
  }
  if (identical(refit, "never")) {
    status <- stage_status(
      stage, "skipped",
      message = "`refit = \"never\"` and no stored result",
      input_hash = key
    )
    write_stage_status(paths, status)
    return(list(status = status, result = NULL))
  }
  if (!is.na(reads) && is.null(results[[reads]])) {
    status <- stage_status(
      stage, "skipped",
      message = sprintf("needs the %s stage, which produced no result", reads),
      input_hash = key
    )
    write_stage_status(paths, status)
    return(list(status = status, result = NULL))
  }

  cli::cli_inform("Stage {.field {stage}}: running.")
  dir.create(paths$dir, recursive = TRUE, showWarnings = FALSE)
  # an older result never survives next to a newer status: a failure, or
  # an interruption before the status is written, leaves no result
  unlink(paths$result)
  started <- Sys.time()
  warnings <- character()
  result <- tryCatch(
    {
      out <- withCallingHandlers(
        run_stage_body(
          stage, plan, paths, dots, fitter, refit, results, pool
        ),
        warning = function(w) {
          warnings <<- c(
            warnings, redact_local_paths(conditionMessage(w), dir)
          )
        }
      )
      write_validation_file(paths$result, out)
      out
    },
    error = function(e) e
  )
  finished <- Sys.time()
  seconds <- as.double(difftime(finished, started, units = "secs"))
  if (inherits(result, "error")) {
    message <- conditionMessage(result)
    cli::cli_warn(c(
      "Stage {.field {stage}} failed; the other stages go on.",
      x = "{message}"
    ))
    message <- redact_local_paths(message, dir)
    status <- stage_status(
      stage, "failed",
      message = message, started = started, finished = finished,
      seconds = seconds, warnings = warnings, input_hash = key
    )
    write_stage_status(paths, status)
    return(list(status = status, result = NULL))
  }
  status <- stage_status(
    stage, "ok",
    started = started, finished = finished, seconds = seconds,
    warnings = warnings, input_hash = key,
    retry = stage_needs_retry(stage, result)
  )
  write_stage_status(paths, status)
  list(status = status, result = result)
}

# A `prior` would reach the recovery fits only, which the card says fit under
# bmm's default priors, and the prior check and the calibration pass a prior of
# their own, so it would collide there.
validation_refused_dots <- function() {
  c(
    prior = "the calibration's prior belongs in the plan, as \\
             {.code sbc$prior} of {.fn validation_plan}; the recovery \\
             stage fits under bmm's default priors"
  )
}

# `pri` is refused like `prior`: `bmm::bmm()` takes `prior` before `...`, so R
# matches an abbreviation of it there partially.
prior_abbreviations <- function(x) {
  x <- x %||% character()
  x[!is.na(x) & nzchar(x) & startsWith("prior", x)]
}

check_validation_dots <- function(dots, call = rlang::caller_env()) {
  refused <- validation_refused_dots()
  given <- names(dots)
  offending <- c(
    intersect(given, setdiff(names(refused), "prior")),
    prior_abbreviations(given)
  )
  if (length(offending) == 0L) {
    return(invisible(dots))
  }
  why <- refused[ifelse(offending %in% names(refused), offending, "prior")]
  bullets <- stats::setNames(
    paste0("{.arg ", offending, "}: ", why),
    rep("x", length(offending))
  )
  cli::cli_abort(
    c(
      "{.fn run_validation} refuses {cli::qty(length(offending))}\\
       {?this/these} argument{?s} in {.arg ...}: {.val {offending}}.",
      bullets
    ),
    call = call
  )
}

stage_input_fields <- function(stage) {
  truth <- c(
    "model", "pars", "sds", "cors", "formula", "re_cor", "trial_design",
    "generator"
  )
  switch(stage,
    prior_predictive = c(truth, "prior_check"),
    sbc = c(truth, "sbc"),
    recovery = c(
      truth, "grid", "reps", "sampler", "convergence", "correlations"
    ),
    agreement = "reference",
    # the read-off bar and the subjects it reads at
    data_requirements = "criteria",
    character()
  )
}

stage_input_hash <- function(plan, stage, dots, fitter = NULL) {
  table <- validation_stage_table()
  reads <- table$reads[table$stage == stage]
  fields <- stage_input_fields(stage)
  seed_name <- switch(stage,
    prior_predictive = "prior_predictive",
    sbc = "sbc",
    recovery = "recovery",
    posterior_checks = "posterior_checks",
    NULL
  )
  inputs <- without_plan_reasons(unclass(plan)[fields])
  # the read-off reads its bar and its number of subjects, and no other
  # criterion, so changing another reruns no stage
  if (is.list(inputs$criteria)) {
    read_off <- c("read_off_r_low", "read_off_n_subjects")
    inputs$criteria <- inputs$criteria[read_off]
  }
  parts <- list(
    stage = stage,
    fields = plan_key(inputs),
    seed = if (!is.null(seed_name)) plan$seeds[[seed_name]],
    # `cores`, `refresh` and `silent` change how a fit runs and what it
    # prints, never its draws; `threads` can change the draws. Without
    # another argument the dots hash as a call without `...` does.
    dots = plan_key(
      if (all(names(dots) %in% c("cores", "refresh", "silent"))) {
        list()
      } else {
        dots[!names(dots) %in% c("cores", "refresh", "silent")]
      }
    ),
    # the prior check reads the calibration's prior, nothing else of it
    sbc_prior = if (identical(stage, "prior_predictive")) {
      plan_key(plan$sbc[["prior"]])
    },
    # a new bmm, brms, Stan toolchain or bmmtools reruns the stage: the
    # card is regenerated on each release, and a stage read from
    # its result file never reaches the fit caches that key on them
    software = stage_software(stage, plan, dots),
    fitter = if (is.null(fitter)) "bmm::bmm" else function_key(fitter),
    upstream = if (!is.na(reads)) stage_input_hash(plan, reads, dots, fitter)
  )
  # added only where it applies, so that no other model's key moves
  if (identical(stage, "prior_predictive") &&
        is.null(plan$prior_check[["summary"]]) &&
        draws_observables(plan$model)) {
    parts["observables"] <- list(observable_rules())
  }
  rlang::hash(parts)
}

stage_software <- function(stage, plan, dots) {
  sampler <- switch(stage,
    prior_predictive = plan$prior_check$sampler,
    sbc = plan$sbc$sampler,
    plan$sampler
  )
  backend <- merge_sampler(sampler, dots)$backend
  c(
    bmm = package_version_string("bmm"),
    brms = package_version_string("brms"),
    bmmtools = package_version_string("bmmtools"),
    SBC = if (identical(stage, "sbc")) package_version_string("SBC"),
    loo = if (identical(stage, "posterior_checks")) {
      package_version_string("loo")
    },
    priorsense = if (identical(stage, "posterior_checks")) {
      package_version_string("priorsense")
    },
    toolchain = backend_version_string(backend)
  )
}

# The stage-specific work. The calibration's data-set fits and the recovery
# cells run on the call's workers; `workers` reaches neither through `dots`,
# so it enters no stage's key.
run_stage_body <- function(stage, plan, paths, dots, fitter, refit, results,
                           pool = validation_pool(NULL)) {
  if (stage %in% c("sbc", "recovery")) pool$use()
  switch(stage,
    prior_predictive = stage_prior_predictive(plan, paths, dots, fitter, refit),
    sbc = stage_sbc(plan, paths, dots, fitter, refit),
    recovery = stage_recovery(
      plan, paths, dots, fitter, refit, pool$parallel
    ),
    computation = stage_computation(plan, results$recovery),
    identifiability = stage_identifiability(plan, results$recovery),
    individual_differences = stage_individual_differences(
      plan, results$recovery
    ),
    data_requirements = stage_data_requirements(plan, results$recovery),
    agreement = stage_agreement(plan, results$recovery),
    posterior_checks = stage_posterior_checks(
      plan, results$recovery, dirname(paths$dir)
    ),
    cli::cli_abort("No stage {.val {stage}} can be run.")
  )
}

validation_formula <- function(plan) {
  plan$formula %||% recovery_formula(plan$model, re_cor = plan$re_cor)
}

# The prior check and the calibration fit a data set of the model's own layout;
# its responses do not enter a prior-only fit, and SBC replaces them with its
# own simulations.
validation_data <- function(plan, n_subjects, n_trials, seed) {
  args <- list(
    model = plan$model, pars = plan$pars, n_subjects = n_subjects,
    n_trials = n_trials, sds = plan$sds, cors = plan$cors,
    trial_design = plan$trial_design, generator = plan$generator,
    seed = seed
  )
  if (adapter_reads_formula(plan$model)) args$formula <- plan$formula
  rlang::exec(simulate_recovery, !!!args)$data
}

merge_sampler <- function(sampler, dots) {
  out <- sampler %||% list()
  for (name in names(dots)) out[name] <- list(dots[[name]])
  out
}

as_brms_prior <- function(prior) {
  if (is.null(prior) || inherits(prior, "brmsprior")) {
    return(prior)
  }
  rlang::check_installed("brms", "to build the plan's prior.")
  columns <- intersect(
    names(prior),
    c("prior", "class", "coef", "group", "nlpar", "dpar", "lb", "ub")
  )
  rows <- lapply(seq_len(nrow(prior)), function(i) {
    args <- lapply(prior[i, columns, drop = FALSE], function(v) {
      v <- as.character(v)
      if (is.na(v)) "" else v
    })
    rlang::exec(brms::set_prior, !!!args)
  })
  Reduce(`+`, rows)
}

stage_prior_predictive <- function(plan, paths, dots, fitter, refit) {
  pc <- plan$prior_check
  data <- validation_data(
    plan, pc$n_subjects, pc$n_trials, plan$seeds[["prior_predictive"]]
  )
  sbc_prior <- as_brms_prior(plan$sbc[["prior"]])
  prior <- if (!is.null(sbc_prior)) list(default = NULL, sbc = sbc_prior)
  args <- c(
    list(
      model = plan$model, formula = validation_formula(plan), data = data,
      prior = prior, summary = pc$summary, n_draws = pc$n_draws,
      range = pc[["range"]], file = file.path(paths$dir, "fit"),
      refit = if (identical(refit, "always")) "always" else "on_change",
      seed = plan$seeds[["prior_predictive"]]
    ),
    merge_sampler(pc$sampler, dots),
    list(.fitter = fitter)
  )
  rlang::exec(prior_check, !!!args)
}

stage_sbc <- function(plan, paths, dots, fitter, refit) {
  s <- plan$sbc
  data <- validation_data(plan, s$n_subjects, s$n_trials, plan$seeds[["sbc"]])
  sampler <- merge_sampler(s$sampler, dots)
  sampler <- sampler[setdiff(names(sampler), names(sbc_refused_dots()))]
  args <- c(
    list(
      model = plan$model, formula = validation_formula(plan), data = data,
      prior = as_brms_prior(s[["prior"]]), n_sims = s$n_sims,
      level = s$level %||% c("population", "sd"), generator = s$generator,
      # [[ ]]: without a rule, `s$accept` would match `accept_reason`
      accept = s[["accept"]]
    ),
    sampler,
    list(
      seed = plan$seeds[["sbc"]], file = file.path(paths$dir, "prior-fit"),
      refit = if (identical(refit, "always")) "always" else "on_change",
      cores_per_fit = s$cores_per_fit, thin_ranks = s$thin_ranks,
      .fitter = fitter
    )
  )
  rlang::exec(sbc, !!!args)
}

stage_recovery <- function(plan, paths, dots, fitter, refit,
                           parallel = FALSE) {
  args <- c(
    list(
      model = plan$model, grid = plan$grid, pars = plan$pars,
      dir = file.path(paths$dir, "cells"), reps = plan$reps,
      sds = plan$sds, cors = plan$cors, formula = plan$formula,
      trial_design = plan$trial_design, generator = plan$generator,
      seed = plan$seeds[["recovery"]], re_cor = plan$re_cor,
      levels = c("population", "sd", "subject"),
      correlations = plan$correlations, convergence = plan$convergence,
      prior_sd = "fit",
      # a rerun stage redoes the cells the plan changed; under "never" a
      # stage is read, never run, so this is the stop of a direct call
      refit = if (identical(refit, "never")) "stop" else "on_change"
    ),
    merge_sampler(plan$sampler, dots),
    # the cells go to the plan run_validation() has set (or the user's)
    if (parallel) list(workers = "plan"),
    list(.fitter = fitter)
  )
  rlang::exec(recovery_grid, !!!args)
}

# the label of each grid row ("20 x 50"), named by the row's condition
# (`row-<i>`)
design_labels <- function(grid) {
  stats::setNames(
    sprintf("%d x %d", grid$n_subjects, grid$n_trials),
    sprintf("row-%d", seq_len(nrow(grid)))
  )
}

# the condition of the largest design: most observations, then most subjects
largest_condition <- function(grid) {
  size <- grid$n_subjects * grid$n_trials
  i <- order(-size, -grid$n_subjects)[[1L]]
  sprintf("row-%d", i)
}

stage_computation <- function(plan, recovery) {
  cells <- attr(recovery, "cells")
  labels <- design_labels(plan$grid)
  one <- function(rows, condition) {
    converged <- rows$converged %in% TRUE
    tibble::tibble(
      condition = condition,
      n_cells = nrow(rows),
      n_ok = sum(rows$status == "ok"),
      n_converged = sum(converged),
      pass_rate = if (nrow(rows) > 0L) mean(converged) else NA_real_,
      max_rhat = safe_stat(rows$max_rhat, max),
      min_ess_bulk = safe_stat(rows$min_ess_bulk, min),
      min_ess_tail = safe_stat(rows$min_ess_tail, min),
      n_divergent = safe_stat(rows$n_divergent, sum),
      median_fit_seconds = safe_stat(rows$fit_seconds, stats::median)
    )
  }
  by_row <- lapply(names(labels), function(condition) {
    one(cells[cells$condition == condition, ], labels[[condition]])
  })
  dplyr::bind_rows(c(by_row, list(one(cells, "all"))))
}

# The bars of the computation verdict: the plan's `convergence` over
# check_convergence()'s defaults, so that the verdict and every cell's
# `converged` flag read one definition of each bar
convergence_thresholds <- function(plan) {
  bars <- c("rhat_max", "ess_bulk_min", "ess_tail_min", "divergent_max")
  given <- plan$convergence[intersect(names(plan$convergence), bars)]
  rlang::exec(check_thresholds, !!!given)
}

# "From the reference design upward": every design of the grid with at
# least `trials` trials, at every number of subjects. The one definition
# the computation and bias verdicts, the numbers and the card's label rest on
upward_conditions <- function(grid, trials) {
  sprintf("row-%d", which(grid$n_trials >= trials))
}

upward_label <- function(trials) sprintf("from %d trials", trials)

# Per design, over all designs and over the designs from the reference
# upward: the recovery cells that fail on Rhat or divergences, and the cells
# that fail on their effective sample size alone. A cell without a fit, or
# whose fit check_convergence() could not assess (no `converged` verdict),
# fails; a missing number fails nothing, as in check_convergence().
computation_counts <- function(plan, recovery, trials) {
  cells <- attr(recovery, "cells")
  bars <- convergence_thresholds(plan)
  above <- function(x, bar) !is.na(x) & x > bar
  below <- function(x, bar) {
    if (is.null(bar)) rep(FALSE, length(x)) else !is.na(x) & x < bar
  }
  hard <- cells$status != "ok" | is.na(cells$converged) |
    above(cells$max_rhat, bars$rhat_max) |
    above(cells$n_divergent, bars$divergent_max)
  low_bulk <- below(cells$min_ess_bulk, bars$ess_bulk_min)
  ess <- !hard & (low_bulk | below(cells$min_ess_tail, bars$ess_tail_min))
  labels <- design_labels(plan$grid)
  groups <- c(
    lapply(names(labels), function(condition) cells$condition == condition),
    list(rep(TRUE, nrow(cells))),
    list(cells$condition %in% upward_conditions(plan$grid, trials))
  )
  tibble::tibble(
    condition = c(unname(labels), "all", upward_label(trials)),
    n_cells = vapply(groups, sum, integer(1)),
    n_failed_rhat_divergent = vapply(groups, function(g) sum(hard[g]), 0L),
    n_low_ess_only = vapply(groups, function(g) sum(ess[g]), 0L)
  )
}

# The mean z-score of every population and SD parameter over its fits from
# the reference design upward: one mean over those fits' rows, not a mean of
# the designs' means
upward_z <- function(plan, recovery, trials) {
  rows <- tibble::as_tibble(unclass(recovery))
  upward <- rows$condition %in% upward_conditions(plan$grid, trials)
  rows <- rows[rows$level %in% c("population", "sd") & upward, ]
  keys <- unique(rows[c("level", "term")])
  dplyr::bind_rows(lapply(seq_len(nrow(keys)), function(i) {
    z <- summarise_z(
      rows[rows$level == keys$level[[i]] & rows$term == keys$term[[i]], ]
    )
    tibble::tibble(
      level = keys$level[[i]], term = keys$term[[i]], z_mean = z$z_mean,
      z_mean_mcse = z$z_mean_mcse
    )
  }))
}

# For every subject-varying parameter, the share of a fit's subject intervals
# that cover the truth, averaged over the fits of every design. A fit's
# subjects share its population posterior, so the MCSE is the SD of the
# shares between fits over the root of the number of fits.
subject_fit_coverage <- function(recovery) {
  rows <- tibble::as_tibble(unclass(recovery))
  rows <- rows[rows$level == "subject", ]
  dplyr::bind_rows(lapply(unique(rows$term), function(term) {
    sub <- rows[rows$term == term, ]
    fits <- split(sub, list(sub$condition, sub$replication), drop = TRUE)
    shares <- vapply(fits, function(fit) {
      metric_coverage(fit$true_value, fit$ci_low, fit$ci_high)
    }, double(1))
    average <- replication_mean(shares)
    tibble::tibble(
      term = term, coverage = average$mean, coverage_mcse = average$mcse
    )
  }))
}

safe_stat <- function(x, f) {
  x <- x[!is.na(x)]
  if (length(x) == 0L) NA_real_ else as.double(f(x))
}

labelled_summary <- function(plan, recovery) {
  out <- tibble::as_tibble(unclass(summary(recovery)))
  labels <- design_labels(plan$grid)
  out$largest <- out$condition == largest_condition(plan$grid)
  out$condition <- unname(labels[out$condition])
  out
}

stage_identifiability <- function(plan, recovery) {
  rows <- labelled_summary(plan, recovery)
  rows <- rows[rows$level %in% c("population", "sd"), ]
  rows[c(
    "condition", "largest", "term", "level", "n_replications", "z_mean",
    "z_sd", "contraction", "z_mean_mcse", "z_sd_mcse"
  )]
}

stage_individual_differences <- function(plan, recovery) {
  cors <- attr(recovery, "correlations")
  if (is.null(cors) || nrow(cors) == 0L) {
    return(tibble::as_tibble(empty_cor_recovery_summary()))
  }
  out <- tibble::as_tibble(unclass(summary(cors)))
  if ("condition" %in% names(out)) {
    out$condition <- unname(design_labels(plan$grid)[out$condition])
  }
  out
}

# the plan's threshold, and 0.70 and 0.90 beside it
read_off_thresholds <- function(criteria) {
  sort(unique(c(0.70, criteria$read_off_r_low, 0.90)))
}

# The smallest number of trials at each read-off threshold: reads off `r_low`
# alone at the plan's subjects, with no per-design coverage condition; the
# coverage leg is the pooled test of the verdict.
stage_data_requirements <- function(plan, recovery) {
  n <- plan$criteria$read_off_n_subjects
  rows <- summary(recovery)
  rows <- rows[rows$level == "subject" & rows$n_subjects == n, , drop = FALSE]
  columns <- c("n_subjects", "term", "threshold", "smallest", "status")
  varying <- varying_parameters(plan$sds)
  scored <- any(!is.na(rows$r_low))
  dplyr::bind_rows(lapply(
    read_off_thresholds(plan$criteria),
    function(threshold) {
      found <- if (scored) {
        out <- smallest_design(rows, c(r_low = threshold), by = "n_subjects")
        tibble::as_tibble(unclass(out))[columns]
      }
      # smallest_design() leaves out a term without a correlation at any
      # design; the data requirements ask for every subject-varying
      # parameter, so it is listed, and not judged
      missing <- setdiff(varying, found$term)
      dplyr::bind_rows(found, tibble::tibble(
        n_subjects = rep(as.integer(n), length(missing)), term = missing,
        threshold = rep(threshold, length(missing)),
        smallest = rep(NA_integer_, length(missing)),
        status = rep("not scored: no person-level correlation", length(missing))
      ))
    }
  ))
}

# The answer of the data requirements at the plan's bar: the largest of the
# parameters' smallest designs, NA when one does not reach the bar or none
# was scored. The verdict reports it and a card summary publishes it.
read_off_at_bar <- function(rows, bar) {
  at_bar <- rows[rows$threshold == bar, , drop = FALSE]
  if (nrow(at_bar) == 0L) {
    return(NA_real_)
  }
  as.double(read_off_all_terms(at_bar)$smallest)
}

# The read-off for all subject-varying terms at once: per threshold, the largest
# of the terms' smallest numbers of trials, or `NA` when one term does not reach
# the threshold.
read_off_all_terms <- function(x) {
  dplyr::bind_rows(lapply(split(x, x$threshold), function(rows) {
    tibble::tibble(
      n_subjects = rows$n_subjects[[1L]], term = "all",
      threshold = rows$threshold[[1L]],
      smallest = if (anyNA(rows$smallest)) NA else max(rows$smallest)
    )
  }))
}

# The recovery cell the agreement stage compares with the reference: the
# first fitted replication of the largest design. The stage, the numbers and
# the stored record all ask here, so they cannot name different cells. NULL
# when the design has no fitted cell.
agreement_cell <- function(plan, recovery) {
  cells <- attr(recovery, "cells")
  if (is.null(cells)) {
    return(NULL)
  }
  candidates <- cells[
    cells$condition %in% largest_condition(plan$grid) &
      cells$status %in% "ok", ,
    drop = FALSE
  ]
  if (nrow(candidates) == 0L) {
    return(NULL)
  }
  candidates[order(candidates$replication), ][1L, ]
}

# The compared cell as a result stores it, readable without bmm and without
# the run directory: the design's label, its size and the replication. NULL
# for a result without an agreement stage or without the cell.
agreement_record <- function(plan, recovery) {
  cell <- agreement_cell(plan, recovery)
  if (is.null(cell)) {
    return(NULL)
  }
  list(
    condition = unname(design_labels(plan$grid)[[cell$condition]]),
    n_subjects = cell$n_subjects,
    n_trials = cell$n_trials,
    replication = cell$replication
  )
}

stage_agreement <- function(plan, recovery) {
  cell <- agreement_cell(plan, recovery)
  if (is.null(cell)) {
    cli::cli_abort(
      "The largest design \\
       ({design_labels(plan$grid)[[largest_condition(plan$grid)]]}) has no \\
       fitted cell to compare."
    )
  }
  if (!file.exists(cell$file)) {
    cli::cli_abort(c(
      "The fit of the largest design's replication {cell$replication} is \\
       gone: {.file {cell$file}}.",
      i = "Agreement compares a fit; refit the cell or keep its file."
    ))
  }
  fit <- readRDS(cell$file)
  columns <- intersect(
    c("term", "estimate", "ci_low", "ci_high", "source"),
    names(plan$reference)
  )
  cross_check(fit, plan$reference[columns], level = "population")
}

# A check that fails on one fit leaves a note on that fit's rows; only a
# stage that can read no fit at all fails
stage_posterior_checks <- function(plan, recovery, dir = NULL) {
  rlang::check_installed(
    c("loo", "priorsense"), "to run the posterior checks of a validation."
  )
  # one stored fit per design, the lowest replication that has one,
  # smallest design first: a check costs seconds to minutes per fit, and
  # the designs show how the diagnostics move with the data
  stored <- attr(recovery, "cells")
  stored <- stored[stored$status == "ok" & !is.na(stored$file), , drop = FALSE]
  stored <- stored[file.exists(stored$file), , drop = FALSE]
  size <- plan$grid$n_subjects * plan$grid$n_trials
  conditions <- sprintf("row-%d", order(size, plan$grid$n_subjects))
  cells <- dplyr::bind_rows(lapply(conditions, function(condition) {
    rows <- stored[stored$condition == condition, , drop = FALSE]
    utils::head(rows[order(rows$replication), , drop = FALSE], 1L)
  }))
  labels <- design_labels(plan$grid)
  seed <- plan$seeds[["posterior_checks"]]
  read <- lapply(cells$file, function(file) {
    tryCatch(readRDS(file), error = function(e) e)
  })
  if (length(read) == 0L || all(vapply(read, inherits, logical(1), "error"))) {
    cli::cli_abort("No fitted cell of the recovery grid could be read.")
  }
  checks <- list(
    loo = check_loo,
    sensitivity = check_prior_sensitivity,
    pp = function(fit) check_pp(fit, seed = seed)
  )
  empty <- list(
    loo = tibble::tibble(
      elpd = NA_real_, se_elpd = NA_real_, p_loo = NA_real_,
      looic = NA_real_, n_obs = NA_integer_, ndraws = NA_integer_,
      k_threshold = NA_real_, n_k_high = NA_integer_,
      share_k_high = NA_real_, max_k = NA_real_
    ),
    sensitivity = tibble::tibble(
      term = NA_character_, prior_sensitivity = NA_real_,
      likelihood_sensitivity = NA_real_, diagnosis = NA_character_
    ),
    pp = tibble::tibble(
      observable = NA_character_, statistic = NA_character_,
      observed = NA_real_, replicated = NA_real_, ppp = NA_real_,
      ndraws = NA_integer_, source = NA_character_
    )
  )
  out <- lapply(stats::setNames(names(checks), names(checks)), function(name) {
    dplyr::bind_rows(lapply(seq_len(nrow(cells)), function(i) {
      fit <- read[[i]]
      value <- if (inherits(fit, "error")) {
        fit
      } else {
        tryCatch(checks[[name]](fit), error = function(e) e)
      }
      failed <- inherits(value, "error")
      rows <- if (failed || nrow(value) == 0L) empty[[name]] else value
      note <- if (failed) {
        redact_local_paths(conditionMessage(value), dir)
      } else {
        attr(value, "note")
      }
      keys <- tibble::tibble(
        condition = rep(unname(labels[[cells$condition[[i]]]]), nrow(rows)),
        replication = rep(as.integer(cells$replication[[i]]), nrow(rows))
      )
      if (identical(name, "loo")) {
        keys$n_subjects <- rep(as.integer(cells$n_subjects[[i]]), nrow(rows))
      }
      rows <- dplyr::bind_cols(keys, tibble::as_tibble(rows))
      rows$note <- rep(note %||% NA_character_, nrow(rows))
      rows
    }))
  })
  attr(out$sensitivity, "threshold") <- priorsense_threshold()
  attr(out, "software") <- c(
    loo = package_version_string("loo"),
    priorsense = package_version_string("priorsense"),
    bmm = package_version_string("bmm")
  )
  out
}

# the plan's stage table, with what this run did
validation_stage_rows <- function(plan, records) {
  stages <- plan$stages
  get <- function(field, empty) {
    lapply(stages$stage, function(s) records[[s]][[field]] %||% empty)
  }
  stages$status <- vapply(
    seq_len(nrow(stages)),
    function(i) records[[stages$stage[[i]]]]$status %||% stages$status[[i]],
    character(1)
  )
  stages$started <- do.call(c, get("started", as.POSIXct(NA)))
  stages$finished <- do.call(c, get("finished", as.POSIXct(NA)))
  stages$seconds <- vapply(get("seconds", NA_real_), as.double, double(1))
  stages$resumed <- vapply(get("resumed", FALSE), isTRUE, logical(1))
  message <- vapply(
    get("message", NA_character_),
    function(m) if (length(m) == 0L) NA_character_ else as.character(m[[1L]]),
    character(1)
  )
  stages$message <- ifelse(is.na(message), stages$reason, message)
  stages$warnings <- get("warnings", character())
  stages
}

#' The numbers of a validation, one per row
#'
#' `r lifecycle::badge("experimental")`
#'
#' The results a validation card gives by design, parameter or check, in one
#' long tibble, so a card can be checked against it and two runs compared
#' with [compare_validations()]. The single estimates and intervals a card
#' also shows are in the result's `recovery`.
#'
#' @param result A `bmmtools_validation`.
#'
#' @return A tibble with the columns `stage`, `condition` (the design as
#'   `"<subjects> x <trials>"`, the prior set, `"all"`, `"<subjects>
#'   subjects"` for the data requirements read-off, or `NA`), `level`
#'   (the estimate level or the correlation estimator, or `NA`), `term`,
#'   `metric`, `value` and `mcse`, the Monte Carlo standard error where
#'   one follows from the stored results: binomial for a rate, at the rate
#'   `(x + 1) / (n + 2)` so that a rate of 0 or 1 keeps an error above 0,
#'   `sqrt((rmse^2 - bias^2) / (n - 1))` for a bias, and the summary's own
#'   for a mean z-score and its SD. `NA` elsewhere.
#'
#'   The agreement rows (`estimate`, `reference`, `bias`, `covered`) carry
#'   the design of the fit that was compared with the reference as their
#'   `condition`; the stage's `seconds` row has `NA`, and so do the
#'   agreement rows when the result does not say which fit was compared.
#'
#'   The numbers the recovery and computation verdicts judge are rows of
#'   their own: in recovery, `z_mean` of every population and SD parameter
#'   over the fits from the reference design upward (condition
#'   `"from <trials> trials"`), and `coverage` at level `"subject"` and
#'   condition `"all"`, the mean over all fits of each fit's share of
#'   covered subject intervals, with the SD of the shares between fits over
#'   the root of their number as its error; in computation,
#'   `n_failed_rhat_divergent` (cells over the Rhat or divergence bar, or
#'   without a fit) and `n_low_ess_only` (cells that fail on the effective
#'   sample size alone) by design, over `"all"` and from the reference
#'   design upward, where `n_cells` and `rate_rhat_divergent`, the share of
#'   cells that pass, are the computation verdict's.
#'
#'   The numbers [card_guidance()] selects are rows of their own too: in
#'   recovery, `r_median` of every subject-level parameter by design (see
#'   [summary()][summary.bmmtools_recovery()]), and in the individual
#'   differences, `power` and `false_positive_rate` by design. `power` and
#'   `false_positive_rate` carry a binomial error over the replications;
#'   `r_median` carries none (`mcse` is `NA`).
#'
#' @seealso [run_validation()], which stores it as `numbers`;
#'   [card_guidance()].
#' @export
card_numbers <- function(result) {
  check_validation_result(result)
  trials <- if (!is.null(result$recovery)) {
    resolve_reference_trials(result$plan)
  }
  pieces <- list(
    numbers_stage_seconds(result$stages),
    numbers_prior_predictive(result$prior_predictive, result$plan),
    numbers_sbc(result$sbc, result$plan),
    numbers_recovery(result$recovery, result$plan, trials),
    numbers_computation(
      result$computation, result$recovery, result$plan, trials
    ),
    numbers_identifiability(result$identifiability),
    numbers_individual_differences(result$individual_differences),
    numbers_data_requirements(result$data_requirements),
    numbers_agreement(result$agreement, result$plan, result$recovery),
    numbers_posterior_checks(result$posterior_checks)
  )
  out <- dplyr::bind_rows(c(list(empty_card_numbers()), pieces))
  out
}

empty_card_numbers <- function() {
  tibble::tibble(
    stage = character(), condition = character(), level = character(),
    term = character(), metric = character(), value = double(),
    mcse = double()
  )
}

# rows of the numbers tibble from wide columns
long_numbers <- function(stage, rows, metrics, mcse = list(),
                         condition = NULL, level = NULL, term = NULL) {
  if (is.null(rows) || nrow(rows) == 0L) {
    return(NULL)
  }
  pick <- function(column) {
    if (is.null(column) || !column %in% names(rows)) {
      return(rep(NA_character_, nrow(rows)))
    }
    as.character(rows[[column]])
  }
  metrics <- intersect(metrics, names(rows))
  keys <- list(
    condition = pick(condition), level = pick(level), term = pick(term)
  )
  dplyr::bind_rows(lapply(metrics, function(m) {
    # computed outside tibble(), whose columns would mask the arguments
    values <- as.double(rows[[m]])
    se <- mcse[[m]]
    se <- if (is.null(se)) rep(NA_real_, nrow(rows)) else as.double(se)
    tibble::tibble(
      stage = rep(stage, nrow(rows)),
      condition = keys$condition,
      level = keys$level,
      term = keys$term,
      metric = rep(m, nrow(rows)),
      value = values,
      mcse = se
    )
  }))
}

rate_mcse <- function(p, n) {
  p[!is.na(p) & (p < 0 | p > 1)] <- NA_real_
  # the rate of (x + 1) / (n + 2) successes, so that a rate of 0 or 1,
  # common at ten replications, keeps an error above zero
  p <- (p * n + 1) / (n + 2)
  out <- sqrt(p * (1 - p) / n)
  out[!is.finite(out)] <- NA_real_
  out
}

bias_mcse <- function(bias, rmse, n) {
  out <- sqrt(pmax(rmse^2 - bias^2, 0) / (n - 1))
  out[!is.finite(out) | n <= 1] <- NA_real_
  out
}

numbers_stage_seconds <- function(stages) {
  rows <- stages[!is.na(stages$seconds), ]
  if (nrow(rows) == 0L) {
    return(NULL)
  }
  tibble::tibble(
    stage = rows$stage, condition = NA_character_, level = NA_character_,
    term = NA_character_, metric = "seconds", value = rows$seconds,
    mcse = NA_real_
  )
}

numbers_prior_predictive <- function(x, plan) {
  if (is.null(x)) {
    return(NULL)
  }
  rows <- tibble::as_tibble(unclass(x))
  rate <- rows$statistic %in%
    c("floor_rate", "ceiling_rate", names(observable_rules()))
  mcse <- rep(NA_real_, nrow(rows))
  mcse[rate] <- rate_mcse(rows$value[rate], plan$prior_check$n_draws)
  tibble::tibble(
    stage = "prior_predictive",
    condition = as.character(rows$prior),
    level = NA_character_,
    term = as.character(rows$response),
    metric = as.character(rows$statistic),
    value = as.double(rows$value),
    mcse = mcse
  )
}

numbers_sbc <- function(x, plan) {
  if (is.null(x)) {
    return(NULL)
  }
  meta <- attr(x, "bmmtools_sbc")
  diagnostics <- meta$diagnostics
  counts <- c("n_fits", "n_high_rhat", "n_low_ess_to_rank", "n_missing")
  out <- tibble::tibble(
    stage = "sbc", condition = NA_character_, level = NA_character_,
    term = NA_character_, metric = counts,
    value = vapply(counts, function(k) {
      as.double(diagnostics[[k]] %||% NA_real_)
    }, double(1), USE.NAMES = FALSE),
    mcse = NA_real_
  )
  # only under "chains", so a card that reads SBC's statistics keeps its rows
  if (identical(plan$criteria$sbc_diagnostics_source, "chains")) {
    counts <- sbc_check_counts(
      meta$chains, diagnostics$rhat_max %||% NA_real_,
      diagnostics$ess_to_rank_min %||% NA_real_
    )
    out <- dplyr::bind_rows(out, tibble::tibble(
      stage = "sbc", condition = NA_character_, level = NA_character_,
      term = NA_character_,
      metric = c(
        "n_high_rhat_chains", "n_low_ess_to_rank_chains", "n_missing_chains"
      ),
      value = as.double(c(
        counts$n_high_rhat, counts$n_low_ess_to_rank, counts$n_missing
      )),
      mcse = NA_real_
    ))
  }
  # only with a rule, so a calibration without one keeps its old rows
  if (!is.null(meta$accept)) {
    out <- dplyr::bind_rows(out, tibble::tibble(
      stage = "sbc", condition = NA_character_, level = NA_character_,
      term = NA_character_, metric = c("n_generated", "n_rejected"),
      value = as.double(c(meta$accept$n_generated, meta$accept$n_rejected)),
      mcse = NA_real_
    ))
  }
  band <- sbc_ecdf_band(x, plan$criteria$sbc_ecdf_prob)
  if (is.data.frame(band)) {
    out <- dplyr::bind_rows(out, tibble::tibble(
      stage = "sbc", condition = NA_character_, level = NA_character_,
      term = band$variable, metric = "outside_band",
      value = as.double(band$outside), mcse = NA_real_
    ))
  }
  out
}

# A variable whose ECDF leaves the band at any grid point is rejected as
# non-uniform at `prob`.
sbc_ecdf_band <- function(results, prob = 0.95) {
  curves <- sbc_ecdf_curves(results, prob)
  if (!is.data.frame(curves)) {
    return(curves)
  }
  variables <- unique(curves$variable)
  tibble::tibble(
    variable = variables,
    outside = vapply(variables, function(v) {
      any(curves$outside[curves$variable == v])
    }, logical(1), USE.NAMES = FALSE)
  )
}

# The ECDF of every ranked variable and the band it is held to, at each grid
# point: the verdict and the card's curves both read them here. The band is
# the one `SBC::plot_ecdf_diff()` draws, from `SBC::data_for_ecdf_plots()`.
sbc_ecdf_curves <- function(results, prob = 0.95) {
  if (!rlang::is_installed("SBC")) {
    return(structure(list(), reason = "SBC is not installed"))
  }
  # SBC takes its bin count from the fits that returned, and a failed fit can
  # leave the last grid point under 1. SBC's default rule on the planned number
  # of simulations keeps the bins; NULL (SBC's own default) when unknown.
  n_sims <- attr(results, "bmmtools_sbc")$n_sims
  max_rank <- unique(results$stats$max_rank)
  bins <- NULL
  known <- length(n_sims) == 1L && length(max_rank) == 1L
  if (known && !anyNA(c(n_sims, max_rank))) {
    bins <- if (n_sims < 50) max_rank + 1 else min(max_rank + 1, n_sims)
  }
  data <- tryCatch(
    SBC::data_for_ecdf_plots(results, prob = prob, K = bins),
    error = function(e) {
      structure(list(), reason = redact_local_paths(conditionMessage(e)))
    }
  )
  # an empty list with a "reason" attribute stands for a band SBC cannot compute
  if (!is.null(attr(data, "reason"))) {
    return(data)
  }
  limits <- data$limits_df
  # the limits are a step function: the row of each grid point is the one
  # at which the uniform value has reached it
  limits <- limits[abs(limits$x - limits$uniform_val) < 1e-12, ]
  points <- data$ecdf_df
  at <- match(round(points$z, 10), round(limits$x, 10))
  lower <- as.double(limits$lower[at])
  upper <- as.double(limits$upper[at])
  tibble::tibble(
    variable = as.character(points$variable),
    z = as.double(points$z),
    ecdf = as.double(points$ecdf),
    lower = lower,
    upper = upper,
    outside = !is.na(at) &
      (points$ecdf < lower - 1e-12 | points$ecdf > upper + 1e-12)
  )
}

numbers_recovery <- function(x, plan, trials) {
  if (is.null(x)) {
    return(NULL)
  }
  rows <- labelled_summary(plan, x)
  levels <- rows$level %in% c("population", "sd")
  population <- rows[levels, ]
  subject <- rows[rows$level == "subject", ]
  upward <- upward_z(plan, x, trials)
  if (nrow(upward) > 0L) upward$condition <- upward_label(trials)
  fit_coverage <- subject_fit_coverage(x)
  if (nrow(fit_coverage) > 0L) {
    fit_coverage$condition <- "all"
    fit_coverage$level <- "subject"
  }
  dplyr::bind_rows(
    long_numbers(
      "recovery", population,
      c(
        "n_replications", "bias", "rmse", "coverage", "coverage_50",
        "ci_width"
      ),
      mcse = list(
        bias = bias_mcse(population$bias, population$rmse, population$n),
        coverage = rate_mcse(population$coverage, population$n_replications),
        coverage_50 = rate_mcse(
          population$coverage_50, population$n_replications
        )
      ),
      condition = "condition", level = "level", term = "term"
    ),
    long_numbers(
      "recovery", subject,
      c(
        "n_replications", "r", "r_low", "r_high", "r_median", "rmse",
        "coverage"
      ),
      mcse = list(
        coverage = rate_mcse(subject$coverage, subject$n_replications)
      ),
      condition = "condition", level = "level", term = "term"
    ),
    long_numbers(
      "recovery", upward, "z_mean",
      mcse = list(z_mean = upward$z_mean_mcse),
      condition = "condition", level = "level", term = "term"
    ),
    long_numbers(
      "recovery", fit_coverage, "coverage",
      mcse = list(coverage = fit_coverage$coverage_mcse),
      condition = "condition", level = "level", term = "term"
    )
  )
}

# The stage's table, then the counts the computation verdict reads, with its
# share of the cells from the reference design upward
numbers_computation <- function(x, recovery, plan, trials) {
  stage <- long_numbers(
    "computation", x,
    c(
      "n_cells", "n_converged", "pass_rate", "max_rhat", "min_ess_bulk",
      "min_ess_tail", "n_divergent", "median_fit_seconds"
    ),
    mcse = if (!is.null(x)) list(pass_rate = rate_mcse(x$pass_rate, x$n_cells)),
    condition = "condition"
  )
  if (is.null(x) || is.null(attr(recovery, "cells"))) {
    return(stage)
  }
  counts <- computation_counts(plan, recovery, trials)
  upward <- counts[counts$condition == upward_label(trials), ]
  upward$rate_rhat_divergent <- if (upward$n_cells > 0L) {
    (upward$n_cells - upward$n_failed_rhat_divergent) / upward$n_cells
  } else {
    NA_real_
  }
  dplyr::bind_rows(
    stage,
    long_numbers(
      "computation", counts, c("n_failed_rhat_divergent", "n_low_ess_only"),
      condition = "condition"
    ),
    long_numbers(
      "computation", upward, c("n_cells", "rate_rhat_divergent"),
      mcse = list(
        rate_rhat_divergent = rate_mcse(
          upward$rate_rhat_divergent, upward$n_cells
        )
      ),
      condition = "condition"
    )
  )
}

numbers_identifiability <- function(x) {
  long_numbers(
    "identifiability", x, c("z_mean", "z_sd", "contraction"),
    mcse = if (!is.null(x)) list(z_mean = x$z_mean_mcse, z_sd = x$z_sd_mcse),
    condition = "condition", level = "level", term = "term"
  )
}

numbers_individual_differences <- function(x) {
  if (is.null(x) || nrow(x) == 0L) {
    return(NULL)
  }
  long_numbers(
    "individual_differences", x,
    c(
      "n_replications", "true_value", "mean_estimate", "bias", "rmse",
      "coverage", "ci_width", "z_mean", "power", "false_positive_rate"
    ),
    mcse = list(
      bias = bias_mcse(x$bias, x$rmse, x$n_replications),
      coverage = rate_mcse(x$coverage, x$n_replications),
      z_mean = x$z_mean_mcse,
      power = rate_mcse(x$power, x$n_replications),
      false_positive_rate = rate_mcse(x$false_positive_rate, x$n_replications)
    ),
    condition = "condition", level = "estimator", term = "term"
  )
}

numbers_data_requirements <- function(x) {
  if (is.null(x) || nrow(x) == 0L) {
    return(NULL)
  }
  rows <- dplyr::bind_rows(
    x[c("n_subjects", "term", "threshold", "smallest")], read_off_all_terms(x)
  )
  tibble::tibble(
    stage = "data_requirements",
    condition = sprintf("%s subjects", format(rows$n_subjects)),
    level = "subject",
    term = rows$term,
    # one at a time: format() pads a vector to a common width, which
    # would rename a metric with the thresholds beside it
    metric = paste0(
      "n_trials_at_r_low_", vapply(rows$threshold, fmt, character(1))
    ),
    value = as.double(rows$smallest),
    mcse = NA_real_
  )
}

numbers_agreement <- function(x, plan, recovery) {
  if (is.null(x)) {
    return(NULL)
  }
  rows <- tibble::as_tibble(unclass(x))
  rows$covered <- as.double(rows$covered)
  rows$condition <- agreement_record(plan, recovery)$condition %||%
    NA_character_
  long_numbers(
    "agreement", rows, c("estimate", "reference", "bias", "covered"),
    condition = "condition", level = "level", term = "term"
  )
}

# The posterior checks by design: over replications, the fit with the
# largest share of high Pareto k (its other loo numbers with it), the
# largest sensitivity of each parameter and the smallest p-value; a check
# that gave no number adds no row
numbers_posterior_checks <- function(x) {
  if (is.null(x)) {
    return(NULL)
  }
  by_design <- function(rows, keys, f) {
    groups <- split(
      rows, interaction(rows[keys], drop = TRUE, lex.order = TRUE)
    )
    groups <- groups[order(match(
      vapply(groups, function(g) g$condition[[1L]], character(1)),
      unique(rows$condition)
    ))]
    dplyr::bind_rows(lapply(groups, f))
  }
  loo <- x$loo[!is.na(x$loo$share_k_high), , drop = FALSE]
  loo <- if (nrow(loo) > 0L) {
    by_design(loo, "condition", function(g) {
      g[which.max(g$share_k_high), , drop = FALSE]
    })
  }
  sensitivity <- x$sensitivity[!is.na(x$sensitivity$term), , drop = FALSE]
  sensitivity <- if (nrow(sensitivity) > 0L) {
    by_design(sensitivity, c("condition", "term"), function(g) {
      tibble::tibble(
        condition = g$condition[[1L]], term = g$term[[1L]],
        prior_sensitivity = safe_stat(g$prior_sensitivity, max),
        likelihood_sensitivity = safe_stat(g$likelihood_sensitivity, max)
      )
    })
  }
  pp <- x$pp[!is.na(x$pp$ppp), , drop = FALSE]
  pp <- if (nrow(pp) > 0L) {
    pp$term <- paste0(pp$observable, ":", pp$statistic)
    by_design(pp, c("condition", "term"), function(g) {
      tibble::tibble(
        condition = g$condition[[1L]], term = g$term[[1L]],
        ppp = min(g$ppp)
      )
    })
  }
  dplyr::bind_rows(
    long_numbers(
      "posterior_checks", loo,
      c("share_k_high", "max_k", "n_k_high", "k_threshold"),
      condition = "condition"
    ),
    long_numbers(
      "posterior_checks", sensitivity,
      c("prior_sensitivity", "likelihood_sensitivity"),
      condition = "condition", term = "term"
    ),
    long_numbers(
      "posterior_checks", pp, "ppp",
      condition = "condition", term = "term"
    )
  )
}

#' The verdict of every stage against the plan's criteria
#'
#' `r lifecycle::badge("experimental")`
#'
#' One row per criterion, with the bar written out, so a card can print
#' the criterion next to its verdict rather than a bare pass or fail. The
#' last three columns say the same in the short form a card opens with.
#'
#' @param result A `bmmtools_validation`.
#'
#' @return A tibble with `stage`, `title`, `required`, `gates` (whether
#'   the stage's verdicts enter the headline; see `gating` in
#'   [validation_plan()]), `status` (the
#'   stage's), `criterion` (the bar in words), `value` (the number judged),
#'   `pass` (`TRUE`, `FALSE`, or `NA` when the stage did not run or the
#'   criterion cannot be evaluated), `note`, `label` (the criterion in a few
#'   words), `needed` (the bar, such as `"at least 80%"`) and `shown` (the
#'   value as a card prints it beside the bar, `NA` when there is none). A
#'   stage that did not run has one row, without a `shown`; its `label` and
#'   `needed` are those of the stage's first criterion for the SBC, recovery,
#'   computation, individual differences and data requirements stages, and
#'   `NA` for the others.
#'
#' @details
#' The criteria are the plan's (see [validation_plan()], "Criteria"):
#' * prior predictive: the largest floor or ceiling rate under the
#'   calibration's prior (or bmm's defaults when the calibration uses
#'   them) at most `prior_bound_rate_max`; not judged for a response
#'   without a known range.
#' * SBC: no ranked variable outside the `sbc_ecdf_prob` simultaneous
#'   ECDF band, and at most a share `sbc_flagged_fits_max` (0.05) of the
#'   fits failing a check (a high Rhat, a low rank ESS or missing
#'   diagnostics), a fit failing two counted once; the value is that share
#'   and the note gives the count ("3 of 100 fits flagged; the criterion
#'   allows up to 0.05 (5 of 100)"). With `sbc_flagged_fits_max = 0` the second
#'   row asks for no failed check in any fit, and its value is the number
#'   of failed checks, so a fit that fails two counts twice. The checks
#'   read the Rhat and ESS that
#'   `sbc_diagnostics_source` names, and both rows say which: SBC's
#'   statistics of each fit's draws taken as one chain (`"sbc"`, the
#'   default) or the statistics over each fit's chains (`"chains"`). Under
#'   `"chains"`, a calibration stored without the per-chain values is not
#'   judged until its stage reruns.
#' * computation: of the recovery fits from the reference design upward
#'   (every design with at least the plan's `reference_trials`), the share
#'   whose largest Rhat and number of divergent transitions are within the
#'   bars of the plan's `convergence` at least `convergence_rate_min`. A
#'   cell without a fit fails. A fit whose effective sample size is below
#'   its bar is not failed for it; the note counts such fits.
#' * recovery, five rows, or three for a plan without a subject-varying
#'   parameter (no `sds` above 0), which has no SD or subject row to judge:
#'   the coverage of every population parameter,
#'   pooled over the designs, not below `coverage_level` by a one-sided
#'   binomial test at `coverage_alpha` divided by the number of
#'   parameters; the same test for the between-subject SDs; the mean
#'   z-score of every population parameter over its fits from the
#'   reference design upward within `bias_z_max` of 0; for every
#'   subject-varying parameter, the mean over all fits of the share of a
#'   fit's subject intervals that cover the truth at least
#'   `subject_coverage_min`; and at least `reps_min` replications of every
#'   design, without which this row is not judged. The coverage of each
#'   design is reported, not judged.
#' * identifiability: at the largest design, every population parameter's
#'   mean contraction above `contraction_min` and its mean z-score within
#'   `z_mean_max` of 0.
#' * individual differences: the coverage of every generating correlation
#'   held to the same pooled test, divided by the number of correlations.
#' * data requirements: every subject-varying parameter reaches `r_low >=
#'   read_off_r_low` within the grid at `read_off_n_subjects` subjects,
#'   the value being the largest read-off over the parameters; a
#'   parameter the grid gave no person-level correlation is not judged.
#'   Its coverage leg is the recovery criterion's pooled test, repeated as
#'   a second row: a per-design coverage bar changed or removed a
#'   calibrated `ezdm` model's read-off in 24 % to 56 % of runs at 10
#'   replications.
#' * agreement: reported, not judged.
#' * posterior checks: reported, not judged, in three rows: the largest
#'   share of observations whose Pareto k exceeds loo's threshold, the
#'   number of parameters priorsense flags (counted once per design), and
#'   the smallest posterior predictive p-value of `bmm::ppp()`.
#'
#' By default the prior predictive check, identifiability and the data
#' requirements are reported without gating the headline; the plan's
#' `gating` changes which stages gate (see [validation_plan()]). A result
#' stored under other defaults is judged by the criteria and defaults of
#' the installed bmmtools for every criterion its plan does not set.
#'
#' The ECDF band is simultaneous over the ranks of one variable; it is not
#' corrected for the number of variables, so with more ranked variables a
#' calibrated model leaves some band more often.
#'
#' @export
verdict_table <- function(result) {
  check_validation_result(result)
  stages <- result$stages
  criteria <- plan_criteria(result$plan)
  # the plan's `gating` over the installed default; a plan stored before
  # `gating` existed has none
  gates <- validation_gating_default()[stages$stage]
  given <- result$plan$gating
  given <- given[names(given) %in% names(gates)]
  gates[names(given)] <- given
  rows <- lapply(seq_len(nrow(stages)), function(i) {
    stage <- stages$stage[[i]]
    status <- stages$status[[i]]
    judged <- if (identical(status, "ok")) {
      stage_verdicts(stage, result, criteria)
    }
    if (is.null(judged)) {
      if (identical(stage, "run_record") && identical(status, "ok")) {
        return(NULL)
      }
      judged <- verdict_row(
        stage_criterion(stage, result, criteria), NA_real_, NA,
        if (identical(status, "ok")) NA_character_ else stages$message[[i]]
      )
    }
    judged$stage <- stage
    judged$title <- stages$title[[i]]
    judged$required <- stages$required[[i]]
    judged$gates <- gates[[stage]]
    judged$status <- status
    judged
  })
  dplyr::bind_rows(c(list(empty_verdict_table()), rows))
}

empty_verdict_table <- function() {
  tibble::tibble(
    stage = character(), title = character(), required = logical(),
    gates = logical(), status = character(), criterion = character(),
    value = double(), pass = logical(), note = character(),
    label = character(), needed = character(), shown = character()
  )
}

# `words` is a criterion_words(). `shown` is the value as a table prints
# it; a caller gives it when the value is a share or a count of something.
verdict_row <- function(words, value, pass, note = NA_character_,
                        shown = shown_value(value)) {
  tibble::tibble(
    criterion = words$text, value = as.double(value),
    pass = as.logical(pass), note = as.character(note),
    label = words$label, needed = words$needed, shown = shown
  )
}

# One criterion in its three wordings, written side by side so that they name
# the same bar: the full sentence, what is judged and what is needed
criterion_words <- function(text, label = NA_character_,
                            needed = NA_character_) {
  list(text = text, label = label, needed = needed)
}

fmt <- function(x) format(signif(x, 3), trim = TRUE)

# A bar of the plan, which is not rounded: a value that misses "at least
# 50.01%" would seem to meet "at least 50%"
in_full <- function(x) {
  format(x, digits = 15L, trim = TRUE, scientific = FALSE)
}

percent <- function(x) paste0(in_full(100 * x), "%")

# A judged value as a table prints it: a whole number in full, any other to
# three significant digits, or to more where rounding would put it on the
# other side of `bar` (0.9496 is not printed as 95% beside "at least 95%")
shown_value <- function(x, bar = NA_real_, share = FALSE) {
  if (is.na(x)) {
    return(NA_character_)
  }
  digits <- 3L
  if (!is.na(bar)) {
    while (digits < 15L && sign(signif(x, digits) - bar) != sign(x - bar)) {
      digits <- digits + 1L
    }
  }
  if (share) x <- 100 * x
  whole <- is.finite(x) && x == round(x)
  text <- format(
    if (whole) x else signif(x, digits),
    digits = 15L, trim = TRUE,
    scientific = if (abs(x) >= 1e-4) FALSE else NA
  )
  if (share) paste0(text, "%") else text
}

# The pooled coverage criterion for `of`, the terms it covers, named by
# `every` in the sentence and by `label` in the short form
pooled_coverage_words <- function(criteria, every, label, of = "parameters",
                                  suffix = "") {
  level <- percent(criteria$coverage_level)
  criterion_words(
    sprintf(
      "%s interval coverage of every %s, pooled across designs, %s%s",
      level, every, pooled_test_text(criteria, of), suffix
    ),
    paste("Intervals that contain the true value:", label),
    paste("not reliably below", level)
  )
}

pooled_test_text <- function(criteria, of = "parameters") {
  sprintf(
    paste(
      "not below %s by a one-sided binomial test at %s divided by the",
      "number of %s"
    ),
    fmt(criteria$coverage_level), fmt(criteria$coverage_alpha), of
  )
}

# the criterion of a stage as a whole: a stage that did not run prints it, and
# a stage with one criterion is judged by it
stage_criterion <- function(stage, result, criteria) {
  switch(stage,
    prior_predictive = criterion_words(sprintf(
      "largest floor or ceiling rate of the prior predictive draws at most %s",
      fmt(criteria$prior_bound_rate_max)
    )),
    sbc = criterion_words(
      sprintf(
        "no ranked variable outside SBC's %s simultaneous ECDF band",
        percent(criteria$sbc_ecdf_prob)
      ),
      "Parameters outside the expected range", "none"
    ),
    recovery = pooled_coverage_words(
      criteria, "population parameter", "population means"
    ),
    computation = {
      bars <- convergence_thresholds(result$plan)
      trials <- resolve_reference_trials(result$plan)
      criterion_words(
        sprintf(
          paste(
            "at least %s of the recovery fits at %d trials and above have a",
            "largest Rhat of at most %s and at most %s divergent transitions;",
            "the effective sample size is reported, not judged"
          ),
          fmt(criteria$convergence_rate_min), trials, fmt(bars$rhat_max),
          fmt(bars$divergent_max)
        ),
        sprintf(
          "Fits within the Rhat and divergence limits (%d trials and more)",
          trials
        ),
        paste("at least", percent(criteria$convergence_rate_min))
      )
    },
    identifiability = criterion_words(sprintf(
      paste(
        "contraction above %s and mean z-score within +/-%s for every",
        "population parameter at the largest design"
      ),
      fmt(criteria$contraction_min), fmt(criteria$z_mean_max)
    )),
    individual_differences = pooled_coverage_words(
      criteria, "generating correlation", "correlations", "correlations"
    ),
    data_requirements = criterion_words(
      sprintf(
        paste(
          "the smallest number of trials at which every subject-varying",
          "parameter has person-level r_low >= %s at %s subjects (%s is",
          "a convention, not a finding)"
        ),
        fmt(criteria$read_off_r_low), format(criteria$read_off_n_subjects),
        fmt(criteria$read_off_r_low)
      ),
      sprintf(
        paste(
          "Trials per person from which the lower limit of r is at least",
          "%s (%s subjects)"
        ),
        in_full(criteria$read_off_r_low), format(criteria$read_off_n_subjects)
      ),
      "reached in the grid"
    ),
    agreement = criterion_words("reported, not judged"),
    model_recovery = criterion_words("not defined yet"),
    posterior_checks = criterion_words(paste(
      "reported, not judged:",
      paste(
        vapply(
          posterior_checks_criteria(priorsense_threshold()), `[[`,
          character(1), "text"
        ),
        collapse = "; "
      )
    )),
    run_record = criterion_words("the run is recorded"),
    criterion_words(NA_character_)
  )
}

# the verdict rows of a stage that ran
stage_verdicts <- function(stage, result, criteria) {
  switch(stage,
    prior_predictive = verdict_prior_predictive(result, criteria),
    sbc = verdict_sbc(result, criteria),
    computation = verdict_computation(result, criteria),
    recovery = verdict_recovery(result, criteria),
    identifiability = verdict_identifiability(result, criteria),
    individual_differences = verdict_individual(result, criteria),
    data_requirements = verdict_data_requirements(result, criteria),
    agreement = verdict_agreement(result),
    posterior_checks = verdict_posterior_checks(result),
    NULL
  )
}

verdict_prior_predictive <- function(result, criteria) {
  x <- tibble::as_tibble(unclass(result$prior_predictive))
  set <- if ("sbc" %in% x$prior) "sbc" else "default"
  label <- if (identical(set, "sbc")) {
    "the calibration's prior"
  } else {
    "bmm's default priors"
  }
  bounds <- x$statistic %in% c("floor_rate", "ceiling_rate")
  rates <- x$value[x$prior == set & bounds]
  unit <- attr(result$prior_predictive, "rate_unit")
  per_subject <- identical(unit, "subject")
  words <- criterion_words(
    sprintf(
      paste(
        c(
          "largest floor or ceiling rate",
          if (per_subject) "per simulated subject (draw \u00d7 subject)",
          "of the prior predictive draws under %s at most %s"
        ),
        collapse = " "
      ),
      label, fmt(criteria$prior_bound_rate_max)
    ),
    paste(
      "Simulated", if (per_subject) "subjects" else "data",
      "at the floor or ceiling of the scale"
    ),
    paste("at most", percent(criteria$prior_bound_rate_max))
  )
  if (length(rates) == 0L || all(is.na(rates))) {
    return(verdict_row(
      words, NA_real_, NA,
      "not judged: no floor or ceiling is known for this response"
    ))
  }
  value <- max(rates, na.rm = TRUE)
  verdict_row(
    words, value, value <= criteria$prior_bound_rate_max,
    shown = shown_value(value, criteria$prior_bound_rate_max, share = TRUE)
  )
}

verdict_sbc <- function(result, criteria) {
  meta <- attr(result$sbc, "bmmtools_sbc")
  d <- meta$diagnostics
  counts <- c(d$n_high_rhat, d$n_low_ess_to_rank, d$n_missing)
  # without the record bmmtools writes, nothing was checked: NA, not 0
  bad <- if (length(counts) == 3L) sum(counts) else NA_real_
  d$rhat_max <- d$rhat_max %||% NA_real_
  d$ess_to_rank_min <- d$ess_to_rank_min %||% NA_real_
  band <- sbc_ecdf_band(result$sbc, criteria$sbc_ecdf_prob)
  band_words <- stage_criterion("sbc", result, criteria)
  band_row <- if (!is.data.frame(band)) {
    verdict_row(
      band_words, NA_real_, NA,
      paste("not judged: no ECDF band:", attr(band, "reason"))
    )
  } else {
    outside <- band$variable[band$outside]
    verdict_row(
      band_words, length(outside), length(outside) == 0L,
      if (length(outside) > 0L) paste(outside, collapse = ", ") else NA,
      shown = sprintf("%d of %d", length(outside), nrow(band))
    )
  }
  # the plan chooses whose Rhat and ESS the per-fit checks read; under
  # "sbc" the counts are the record's, so a stored verdict reads as before
  chains <- identical(criteria$sbc_diagnostics_source, "chains")
  source_text <- if (chains) {
    "Rhat and ESS over each fit's chains"
  } else {
    "SBC's Rhat and ESS of each fit's draws taken as one chain"
  }
  fits <- if (chains) {
    meta$chains
  } else if (is.list(result$sbc)) {
    result$sbc$default_diagnostics
  }
  unread <- NULL
  if (chains) {
    # a calibration stored before the per-chain values were recorded has
    # none, and counting none would pass it
    recorded <- !is.na(bad) && !is.na(d$rhat_max) && !is.na(d$ess_to_rank_min)
    if (recorded && is.null(meta$chains)) {
      unread <- paste(
        "not judged: the stored calibration has no per-chain diagnostics;",
        "rerun its stage"
      )
    }
    counts <- sbc_check_counts(fits, d$rhat_max, d$ess_to_rank_min)
    bad <- counts$n_high_rhat + counts$n_low_ess_to_rank + counts$n_missing
  }
  tolerated <- criteria$sbc_flagged_fits_max %||%
    unstored_criteria_defaults()$sbc_flagged_fits_max
  if (tolerated > 0) {
    return(dplyr::bind_rows(
      band_row,
      verdict_sbc_flagged(
        fits, d, tolerated, source_text,
        unread %||% "not judged: no per-fit SBC diagnostics"
      )
    ))
  }
  dplyr::bind_rows(
    band_row,
    verdict_row(
      criterion_words(
        sprintf(
          paste(
            "no failed check in any fit (Rhat above %s, rank ESS ratio below",
            "%s, or missing diagnostics, from %s); the value counts failed",
            "checks, not fits"
          ),
          fmt(d$rhat_max), fmt(d$ess_to_rank_min), source_text
        ),
        "Failed convergence checks, over all fits", "none"
      ),
      bad, if (is.na(bad)) NA else bad == 0L,
      if (is.na(bad)) unread %||% "not judged: no SBC diagnostics" else NA
    )
  )
}

# A fit is flagged when it fails any of the checks `sbc_diagnostics()` counts
# (Rhat above its bar, rank ESS ratio below its bar, a missing diagnostic), so a
# fit that fails two counts once.
verdict_sbc_flagged <- function(fits, d, tolerated, source_text, unread) {
  words <- criterion_words(
    sprintf(
      paste(
        "at most a share of %s of the fits with a failed check (Rhat above",
        "%s, rank ESS ratio below %s, or missing diagnostics, from %s); the",
        "value is the share of fits flagged, and a fit that fails two checks",
        "counts once"
      ),
      fmt(tolerated), fmt(d$rhat_max), fmt(d$ess_to_rank_min), source_text
    ),
    "Fits with a failed convergence check",
    paste("at most", percent(tolerated))
  )
  needed <- c("max_rhat", "min_ess_to_rank")
  if (!is.data.frame(fits) || !all(needed %in% names(fits)) ||
    nrow(fits) == 0L || is.na(d$rhat_max) || is.na(d$ess_to_rank_min)) {
    return(verdict_row(words, NA_real_, NA, unread))
  }
  flagged <- is.na(fits$max_rhat) | is.na(fits$min_ess_to_rank) |
    fits$max_rhat > d$rhat_max | fits$min_ess_to_rank < d$ess_to_rank_min
  k <- sum(flagged %in% TRUE)
  n <- nrow(fits)
  # a count, so the comparison does not depend on how the share rounds
  allowed <- floor(tolerated * n + 1e-8)
  verdict_row(
    words, k / n, k <= allowed,
    sprintf(
      "%d of %d fits flagged; the criterion allows up to %s (%d of %d)",
      k, n, fmt(tolerated), as.integer(allowed), n
    ),
    shown = shown_value(k / n, tolerated, share = TRUE)
  )
}

verdict_computation <- function(result, criteria) {
  words <- stage_criterion("computation", result, criteria)
  trials <- resolve_reference_trials(result$plan)
  counts <- if (!is.null(attr(result$recovery, "cells"))) {
    computation_counts(result$plan, result$recovery, trials)
  }
  row <- counts[counts$condition == upward_label(trials), , drop = FALSE]
  if (is.null(counts) || row$n_cells == 0L) {
    return(verdict_row(
      words, NA_real_, NA,
      "not judged: no recovery cell at the reference design and above"
    ))
  }
  passed <- row$n_cells - row$n_failed_rhat_divergent
  value <- passed / row$n_cells
  note <- paste(c(
    sprintf(
      "%d of %d fits at %d trials and above pass", passed, row$n_cells, trials
    ),
    if (row$n_low_ess_only > 0L) {
      sprintf(
        "%d of them %s a low effective sample size, reported, not judged",
        row$n_low_ess_only, if (row$n_low_ess_only == 1L) "has" else "have"
      )
    }
  ), collapse = "; ")
  verdict_row(
    words, value, value >= criteria$convergence_rate_min, note,
    shown = shown_value(value, criteria$convergence_rate_min, share = TRUE)
  )
}

# A term fails when `pbinom(covered, n, level)` is below `coverage_alpha` over
# the number of terms. `label` is unused, kept for the callers.
coverage_verdict <- function(words, rows, label, criteria, empty_note) {
  if (is.null(rows) || nrow(rows) == 0L || all(is.na(rows$coverage))) {
    return(verdict_row(words, NA_real_, NA, empty_note))
  }
  rows <- rows[!is.na(rows$coverage), ]
  # coverage leaves out a replication without an interval while
  # n_replications counts it; such a replication is a failed fit, which
  # the runner retries and the computation stage judges
  covered <- round(rows$coverage * rows$n_replications)
  # pooled over the designs: a bar of nominal minus one MCSE in each design
  # fails a calibrated model's stage two times in three at 95% and 10
  # replications over 12 cells
  terms <- unique(rows$term)
  k <- tapply(covered, factor(rows$term, terms), sum)
  n <- tapply(rows$n_replications, factor(rows$term, terms), sum)
  p <- stats::pbinom(k, n, criteria$coverage_level)
  low <- p < criteria$coverage_alpha / length(terms)
  note <- if (any(low)) {
    paste(
      sprintf(
        "%s: %d of %d covered, p = %s", terms[low], k[low], n[low],
        fmt(p[low])
      ),
      collapse = "; "
    )
  } else {
    NA_character_
  }
  lowest <- unname(min(k / n))
  verdict_row(
    words, lowest, !any(low), note,
    shown = shown_value(lowest, criteria$coverage_level, share = TRUE)
  )
}

verdict_recovery <- function(result, criteria) {
  plan <- result$plan
  rows <- labelled_summary(plan, result$recovery)
  trials <- resolve_reference_trials(plan)
  population <- coverage_verdict(
    stage_criterion("recovery", result, criteria),
    rows[rows$level == "population", ], "condition", criteria,
    "not judged: no population rows were scored"
  )
  sds <- coverage_verdict(
    pooled_coverage_words(
      criteria, "between-subject SD", "between-subject SDs", "SDs"
    ),
    rows[rows$level == "sd", ], "condition", criteria,
    "not judged: no SD rows were scored"
  )

  z <- upward_z(plan, result$recovery, trials)
  if (nrow(z) > 0L) z <- z[z$level == "population" & !is.na(z$z_mean), ]
  bias_words <- criterion_words(
    sprintf(
      paste(
        "mean z-score within +/-%s for every population parameter over the",
        "fits at %d trials and above"
      ),
      fmt(criteria$bias_z_max), trials
    ),
    sprintf(
      "Largest average error, in posterior SDs (%d trials and more)", trials
    ),
    paste("at most", in_full(criteria$bias_z_max))
  )
  bias <- if (nrow(z) == 0L) {
    verdict_row(bias_words, NA_real_, NA, "not judged: no z-scores")
  } else {
    far <- abs(z$z_mean) > criteria$bias_z_max
    verdict_row(
      bias_words, max(abs(z$z_mean)), !any(far),
      if (any(far)) {
        paste(
          sprintf("%s: mean z %s", z$term[far], fmt(z$z_mean[far])),
          collapse = "; "
        )
      } else {
        NA_character_
      },
      shown = shown_value(max(abs(z$z_mean)), criteria$bias_z_max)
    )
  }

  fits <- subject_fit_coverage(result$recovery)
  if (nrow(fits) > 0L) fits <- fits[!is.na(fits$coverage), ]
  subject_words <- criterion_words(
    sprintf(
      paste(
        "subject-level %s interval coverage of at least %s for every",
        "subject-varying parameter, the mean over all fits of each fit's share"
      ),
      percent(criteria$coverage_level), fmt(criteria$subject_coverage_min)
    ),
    "Intervals that contain the true value: individual subjects",
    paste("at least", percent(criteria$subject_coverage_min))
  )
  subject <- if (nrow(fits) == 0L) {
    verdict_row(
      subject_words, NA_real_, NA, "not judged: no subject rows were scored"
    )
  } else {
    low <- fits$coverage < criteria$subject_coverage_min
    verdict_row(
      subject_words, min(fits$coverage), !any(low),
      if (any(low)) {
        paste(
          sprintf("%s: %s", fits$term[low], fmt(fits$coverage[low])),
          collapse = "; "
        )
      } else {
        NA_character_
      },
      shown = shown_value(
        min(fits$coverage), criteria$subject_coverage_min,
        share = TRUE
      )
    )
  }

  cells <- attr(result$recovery, "cells")
  reps <- vapply(names(design_labels(plan$grid)), function(condition) {
    length(unique(cells$replication[cells$condition == condition]))
  }, integer(1))
  enough <- min(reps) >= criteria$reps_min
  replications <- verdict_row(
    criterion_words(
      sprintf("at least %s replications per design", fmt(criteria$reps_min)),
      "Simulated data sets per design",
      paste("at least", in_full(criteria$reps_min))
    ),
    min(reps), if (enough) TRUE else NA,
    if (enough) {
      NA_character_
    } else {
      sprintf("not judged: fewer than %s replications", fmt(criteria$reps_min))
    }
  )
  if (length(varying_parameters(plan$sds)) == 0L) {
    return(dplyr::bind_rows(population, bias, replications))
  }
  dplyr::bind_rows(population, sds, bias, subject, replications)
}

verdict_identifiability <- function(result, criteria) {
  x <- result$identifiability
  x <- x[x$largest & x$level == "population", ]
  design <- if (nrow(x) > 0L) x$condition[[1L]] else "none"
  design_words <- sub(" x ", " \u00d7 ", design, fixed = TRUE)
  contraction_words <- criterion_words(
    sprintf(
      paste(
        "contraction above %s for every population parameter at the largest",
        "design (%s)"
      ),
      fmt(criteria$contraction_min), design
    ),
    sprintf(
      "How much the data narrow the prior (largest design, %s)", design_words
    ),
    paste("above", in_full(criteria$contraction_min))
  )
  z_words <- criterion_words(
    sprintf(
      paste(
        "mean z-score within +/-%s for every population parameter at the",
        "largest design (%s)"
      ),
      fmt(criteria$z_mean_max), design
    ),
    sprintf(
      "Largest average error, in posterior SDs (largest design, %s)",
      design_words
    ),
    paste("at most", in_full(criteria$z_mean_max))
  )
  contraction <- if (nrow(x) == 0L || all(is.na(x$contraction))) {
    verdict_row(contraction_words, NA_real_, NA, "not judged: no prior SD")
  } else {
    value <- min(x$contraction, na.rm = TRUE)
    verdict_row(
      contraction_words, value, value > criteria$contraction_min,
      shown = shown_value(value, criteria$contraction_min)
    )
  }
  z <- if (nrow(x) == 0L || all(is.na(x$z_mean))) {
    verdict_row(z_words, NA_real_, NA, "not judged: no z-scores")
  } else {
    value <- max(abs(x$z_mean), na.rm = TRUE)
    verdict_row(
      z_words, value, value <= criteria$z_mean_max,
      shown = shown_value(value, criteria$z_mean_max)
    )
  }
  dplyr::bind_rows(contraction, z)
}

verdict_individual <- function(result, criteria) {
  x <- result$individual_differences
  if (!is.null(x) && nrow(x) > 0L) x <- x[x$estimator == "model", ]
  coverage_verdict(
    stage_criterion("individual_differences", result, criteria), x,
    if (!is.null(x) && "condition" %in% names(x)) "condition" else "term",
    criteria, "not judged: no correlation was scored"
  )
}

# The read-off verdicts and, as the read-off's coverage leg, the recovery
# stage's pooled coverage test.
verdict_data_requirements <- function(result, criteria) {
  x <- result$data_requirements
  x <- x[x$threshold == criteria$read_off_r_low, , drop = FALSE]
  reached <- startsWith(x$status, "met")
  # a term that does not reach the bar fails it; one the grid could not
  # score (or, for a rate, cannot decide) is not judged
  failed <- startsWith(x$status, "not reached")
  pass <- if (any(failed)) {
    FALSE
  } else if (nrow(x) == 0L || !all(reached)) {
    NA
  } else {
    TRUE
  }
  note <- if (any(!reached)) {
    paste(
      sprintf("%s: %s", x$term[!reached], x$status[!reached]),
      collapse = "; "
    )
  } else if (nrow(x) == 0L) {
    "not judged: no subject-varying parameter was scored"
  } else {
    NA_character_
  }
  value <- read_off_at_bar(result$data_requirements, criteria$read_off_r_low)
  read_off <- verdict_row(
    stage_criterion("data_requirements", result, criteria), value, pass,
    note,
    shown = if (pass %in% FALSE) "not reached" else shown_value(value)
  )
  population <- labelled_summary(result$plan, result$recovery)
  coverage <- coverage_verdict(
    pooled_coverage_words(
      criteria, "population parameter", "population means",
      suffix = " (the recovery stage's test)"
    ),
    population[population$level == "population", ], "condition", criteria,
    "not judged: no population rows were scored"
  )
  dplyr::bind_rows(read_off, coverage)
}

verdict_agreement <- function(result) {
  x <- result$agreement
  value <- if (nrow(x) > 0L) max(abs(x$bias), na.rm = TRUE) else NA_real_
  verdict_row(
    criterion_words(
      "reported, not judged: largest absolute difference from the reference",
      "Largest difference from the reference", "reported, not judged"
    ),
    value, NA
  )
}

# The three posterior checks in words, without the "reported, not judged"
# that both the verdict rows and the text of a stage that did not run put
# in front, each with its short form; the threshold is priorsense's
posterior_checks_criteria <- function(threshold) {
  bar <- if (is.na(threshold)) {
    "its threshold"
  } else {
    sprintf("its threshold of %s", fmt(threshold))
  }
  needed <- "reported, not judged"
  list(
    criterion_words(
      "largest share of observations with Pareto k above loo's threshold",
      "Observations with a high Pareto k (largest share)", needed
    ),
    criterion_words(
      sprintf(
        paste(
          "number of parameters priorsense flags, counted once per design",
          "(prior sensitivity at least %s)"
        ),
        bar
      ),
      "Parameters flagged as sensitive to their prior", needed
    ),
    criterion_words(
      "smallest posterior predictive p-value from bmm::ppp()",
      "Smallest posterior predictive p-value", needed
    )
  )
}

# Reported, never judged: a model whose rows are subjects exceeds any k bar,
# and small designs of a correctly specified model reach priorsense's
# threshold, so a pass or fail here would fail calibrated models
verdict_posterior_checks <- function(result) {
  x <- result$posterior_checks
  threshold <- attr(x$sensitivity, "threshold") %||% NA_real_
  words <- lapply(posterior_checks_criteria(threshold), function(w) {
    w$text <- paste("reported, not judged:", w$text)
    w
  })
  rows <- x$sensitivity[!is.na(x$sensitivity$diagnosis), , drop = FALSE]
  flagged <- if (nrow(rows) > 0L) {
    nrow(unique(rows[rows$diagnosis != "-", c("condition", "term")]))
  } else {
    NA_real_
  }
  share <- safe_stat(x$loo$share_k_high, max)
  dplyr::bind_rows(
    verdict_row(
      words[[1L]], share, NA,
      shown = shown_value(share, share = TRUE)
    ),
    verdict_row(words[[2L]], flagged, NA),
    verdict_row(words[[3L]], safe_stat(x$pp$ppp, min), NA)
  )
}

# Complete when every required stage the run could run has a stored result;
# validated, with the plan's version and hash, when in addition every criterion
# of a stage that gates the headline was met.
validation_headline <- function(result) {
  stages <- result$stages
  plan <- result$plan
  required <- stages[
    stages$required &
      !stages$status %in% c("not built", "not run", "not applicable"),
  ]
  missing <- required$stage[required$status != "ok"]
  titles <- function(s) stages$title[match(s, stages$stage)]
  if (length(missing) > 0L) {
    return(list(
      state = "incomplete", stages = missing,
      text = sprintf(
        "incomplete (stages %s)", paste(titles(missing), collapse = ", ")
      )
    ))
  }
  # recomputed, never read from the result, so an edited result cannot
  # carry a stale verdict into its headline; a stage that did not run is
  # judged by completeness above, not here
  verdicts <- verdict_table(result)
  # the stages that gate it, by default all required stages but the prior check,
  # identifiability and the data requirements; the others are reported only
  verdicts <- verdicts[verdicts$gates & verdicts$status == "ok", ]
  failed <- unique(verdicts$stage[verdicts$pass %in% FALSE])
  if (length(failed) > 0L) {
    return(list(
      state = "not validated", stages = failed,
      text = sprintf(
        "complete, not validated (stages %s)",
        paste(titles(failed), collapse = ", ")
      )
    ))
  }
  # validated means every required criterion was met, so one that
  # could not be evaluated withholds the word
  open <- unique(verdicts$stage[is.na(verdicts$pass)])
  if (length(open) > 0L) {
    return(list(
      state = "not judged", stages = open,
      text = sprintf(
        "complete, not judged (stages %s)",
        paste(titles(open), collapse = ", ")
      )
    ))
  }
  list(
    state = "validated", stages = character(),
    text = sprintf(
      "validated at plan %s (hash %s)",
      format_plan_version(plan$version), substr(plan$hash, 1L, 8L)
    )
  )
}

#' Compare the numbers of two validations
#'
#' `r lifecycle::badge("experimental")`
#'
#' Joins the [card_numbers()] of an earlier and a later run and flags the
#' numbers that moved by more than their Monte Carlo error, so a card
#' regenerated after a bmm release can say what changed.
#'
#' @param old,new Each a `bmmtools_validation`, a path to its
#'   `result.rds` or its directory, or a [card_numbers()] tibble.
#'
#' @return A tibble with the key columns of [card_numbers()] (`stage`,
#'   `condition`, `level`, `term`, `metric`), then `old`, `new`, `diff`
#'   (`new - old`), `mcse_old`, `mcse_new` and `moved`: where both runs
#'   have an MCSE, `TRUE` when `|diff|` exceeds
#'   `2 * sqrt(mcse_old^2 + mcse_new^2)`; otherwise when it exceeds the
#'   new plan's tolerance for the metric (its `criteria$tolerance`, 0 by
#'   default, so any change of such a number is flagged; timings never
#'   are). A number of both runs that is missing (`NA`) in one of them
#'   moved, such as a read-off that reaches its bar in one run only; a
#'   number present in one run only has `moved = NA`. A result's agreement
#'   numbers match a new result's whether or not it was stored before they
#'   carried their design; the `card_numbers()` table of such a result does
#'   not, so pass the result. The attributes `old_bmm` and `new_bmm` name
#'   the bmm versions of the two runs, `n_compared` counts the numbers
#'   present in both, and `mcse_multiplier` is the 2 of the rule.
#'
#' @export
compare_validations <- function(old, new) {
  old_result <- validation_or_numbers(old, "old")
  new_result <- validation_or_numbers(new, "new")
  keys <- c("stage", "condition", "level", "term", "metric")
  a <- numbers_of(old_result)
  b <- numbers_of(new_result)
  a$in_old <- rep(TRUE, nrow(a))
  b$in_new <- rep(TRUE, nrow(b))
  joined <- dplyr::full_join(
    a[c(keys, "value", "mcse", "in_old")],
    b[c(keys, "value", "mcse", "in_new")],
    by = keys, suffix = c("_old", "_new"), na_matches = "na",
    relationship = "one-to-one"
  )
  tolerance <- if (inherits(new_result, "bmmtools_validation")) {
    new_result$plan$criteria$tolerance
  } else {
    default_validation_criteria()$tolerance
  }
  tol <- tolerance[joined$metric]
  tol[is.na(tol)] <- tolerance[["default"]] %||% 0
  diff <- joined$value_new - joined$value_old
  with_mcse <- !is.na(joined$mcse_old) & !is.na(joined$mcse_new)
  multiplier <- moved_mcse_multiplier()
  moved <- ifelse(
    with_mcse,
    abs(diff) > multiplier * sqrt(joined$mcse_old^2 + joined$mcse_new^2),
    abs(diff) > tol
  )
  # a number present in one run only stays NA: it was added or dropped,
  # which is not a move; a number missing in both did not move; a number
  # of both runs that has a value in one only did (a read-off that
  # reaches its bar in one run and not in the other)
  both_missing <- is.na(joined$value_old) & is.na(joined$value_new)
  moved[both_missing] <- FALSE
  in_both <- joined$in_old %in% TRUE & joined$in_new %in% TRUE
  moved[in_both & xor(is.na(joined$value_old), is.na(joined$value_new))] <- TRUE
  out <- tibble::tibble(
    joined[keys],
    old = joined$value_old, new = joined$value_new, diff = diff,
    mcse_old = joined$mcse_old, mcse_new = joined$mcse_new,
    moved = as.logical(moved)
  )
  structure(
    out,
    old_bmm = bmm_version_of(old_result),
    new_bmm = bmm_version_of(new_result),
    n_compared = sum(!is.na(out$moved)),
    mcse_multiplier = multiplier
  )
}

# How many combined Monte Carlo standard errors a number must move by; stored on
# the comparison, so the card prints it rather than typing it
moved_mcse_multiplier <- function() 2

validation_or_numbers <- function(x, arg, call = rlang::caller_env()) {
  if (is.data.frame(x) && !inherits(x, "bmmtools_validation")) {
    needed <- names(empty_card_numbers())
    missing <- setdiff(needed, names(x))
    if (length(missing) > 0L) {
      cli::cli_abort(
        "{.arg {arg}} lacks the column{?s} {.val {missing}} of \\
         {.fn card_numbers}.",
        call = call
      )
    }
    return(x)
  }
  if (inherits(x, "bmmtools_validation")) {
    return(x)
  }
  tryCatch(
    read_previous_validation(x),
    error = function(e) {
      cli::cli_abort(
        c(
          "{.arg {arg}} must be a validation result, a path to one, or a \\
           {.fn card_numbers} tibble.",
          x = conditionMessage(e)
        ),
        call = call
      )
    }
  )
}

# A result stored before the agreement rows carried their design has NA
# there; the design is read from its stored recovery, so that such a result
# still matches a new one row by row. The stage's time belongs to no design.
numbers_of <- function(x) {
  if (!inherits(x, "bmmtools_validation")) {
    return(x)
  }
  numbers <- x$numbers %||% card_numbers(x)
  condition <- agreement_record(x$plan, x$recovery)$condition
  open <- numbers$stage == "agreement" & is.na(numbers$condition) &
    numbers$metric != "seconds"
  if (!is.null(condition) && any(open)) {
    numbers$condition[open] <- condition
  }
  numbers
}

bmm_version_of <- function(x) {
  if (!inherits(x, "bmmtools_validation") || is.null(x$run_info)) {
    return(NA_character_)
  }
  as.character(x$run_info$bmm_version[[1L]])
}

check_validation_result <- function(result, call = rlang::caller_env()) {
  if (!inherits(result, "bmmtools_validation")) {
    cli::cli_abort(
      c(
        "{.arg result} must be a validation result, \\
         not {.obj_type_friendly {result}}.",
        i = "{.fn run_validation} makes one."
      ),
      call = call
    )
  }
  invisible(result)
}

#' Format and print a validation result
#'
#' @param x A `bmmtools_validation`.
#' @param ... Not used.
#' @return `format()` returns the lines; `print()` writes them and returns
#'   `x` invisibly.
#' @export
format.bmmtools_validation <- function(x, ...) {
  plan <- x$plan
  stages <- x$stages
  seconds <- ifelse(
    is.na(stages$seconds), "", sprintf("%.1f s", stages$seconds)
  )
  note <- ifelse(
    stages$status == "ok",
    ifelse(stages$resumed, "read", ""),
    ifelse(is.na(stages$message), "", stages$message)
  )
  c(
    sprintf(
      "<bmmtools validation> %s: %s", plan$model_name, x$headline$text
    ),
    sprintf(
      "Plan %s (hash %s), bmm %s",
      format_plan_version(plan$version), substr(plan$hash, 1L, 8L),
      bmm_version_of(x)
    ),
    sprintf(
      "  %2d %-24s %-15s %9s  %s",
      stages$order, stages$stage, stages$status, seconds, note
    )
  )
}

#' @rdname format.bmmtools_validation
#' @export
print.bmmtools_validation <- function(x, ...) {
  cat(format(x, ...), sep = "\n")
  invisible(x)
}
