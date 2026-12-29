#' Judge a stored validation result with the installed bmmtools
#'
#' `r lifecycle::badge("experimental")`
#'
#' Recomputes what a [run_validation()] result reads off its stages, with
#' the criteria, defaults and guidance of the bmmtools you have installed,
#' and fits nothing. Use it after updating bmmtools, so that a stored
#' result and its card are judged as a new run would judge them, without
#' running a stage again.
#'
#' Recomputed: `reference_trials`, `compared_cell` (the recovery cell the
#' agreement stage compared), `numbers` ([card_numbers()]),
#' `guidance` ([card_guidance()]), `verdicts` ([verdict_table()]) and
#' `headline`. The plan is judged as [verdict_table()] judges it: by its own
#' `criteria`, `gating` and `reference_trials`, and by the installed
#' defaults for whatever it does not set. Kept as stored: the plan, the run
#' record (`run_info`), every stage's result and `changes`, the comparison
#' with the earlier result of the run.
#'
#' The stage table (`stages`) is kept too, except for a stage that is
#' stored as `"not built"` and that the installed bmmtools has: its `status`
#' becomes `"not run"`, its `issue` `NA`, and its `reason` and `message` say
#' that the run had no such stage. Such a stage does not enter the headline.
#' To run it, make the plan again with [validation_plan()]: the stored plan
#' still leaves the stage out.
#'
#' Nothing is fitted, no bmm function is called, nothing in the run
#' directory is read but `result.rds` (when you pass its path or the
#' directory), and no file is written: save the returned result
#' yourself, where [render_card()] and [write_card_summary()] can read it.
#'
#' @param result A `bmmtools_validation`, its `result.rds`, or the
#'   directory it was run in.
#'
#' @return The result, with the recomputed parts, `judged_by`, the
#'   version of bmmtools that judged it (a string), and `run_headline`, the
#'   `headline` the result had when it came from the run. Judging it again
#'   keeps that first one. A result judged before by a bmmtools that did not
#'   keep it gets no `run_headline`. The run's own version
#'   stays in `run_info$bmmtools_version`; the card prints "Judged by
#'   bmmtools" with `judged_by` when the two differ, and
#'   [write_card_summary()] writes it as `judged_by`. An error while
#'   judging is an error of `rejudge_validation()`: no result is returned,
#'   so a stored result is never replaced by a half-judged one.
#'
#' @seealso [run_validation()], [render_card()], [card_guidance()].
#'
#' @examples
#' \dontrun{
#' result <- rejudge_validation("validation/ezdm")
#' saveRDS(result, "validation/ezdm/result.rds")
#' render_card(result, "validation/ezdm/card.html")
#' }
#'
#' @export
rejudge_validation <- function(result) {
  result <- read_previous_validation(result, "result", allow_null = FALSE)
  table <- validation_stage_table()
  newer <- result$stages$status == "not built" &
    result$stages$stage %in% table$stage[table$built]
  if (any(newer)) {
    # said of the run, not of its bmmtools: a bmmtools that has the stage may
    # have run a plan that was made without it
    version <- run_versions(result$run_info)[["bmmtools_version"]]
    why <- sprintf(
      "the run by %s had no such stage",
      if (is.na(version)) {
        "the bmmtools that made this result"
      } else {
        paste("bmmtools", version)
      }
    )
    result$stages$status[newer] <- "not run"
    result$stages$issue[newer] <- NA
    result$stages$reason[newer] <- why
    result$stages$message[newer] <- why
  }
  derived <- derive_validation(result)
  if (!is.null(derived$error)) {
    # the cause keeps its message and drops its call, which names an
    # internal step
    cause <- derived$error
    cause$call <- NULL
    cli::cli_abort(
      c(
        "{.arg result} could not be judged again from its stored stages.",
        i = "The stored result is unchanged."
      ),
      parent = cause
    )
  }
  out <- derived$result
  # the headline the run was given, taken once: a result judged before without
  # keeping it no longer says what that headline was
  if (is.null(result[["judged_by"]])) out$run_headline <- result$headline
  out$judged_by <- package_version_string("bmmtools")
  out
}
