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
#' Recomputed: `reference_trials`, `numbers` ([card_numbers()]),
#' `guidance` ([card_guidance()]), `verdicts` ([verdict_table()]) and
#' `headline`. The plan is judged as [verdict_table()] judges it: by its own
#' `criteria`, `gating` and `reference_trials`, and by the installed
#' defaults for whatever it does not set. Kept as stored: the plan, the run
#' record (`run_info`), the stage table, every stage's result and
#' `changes`, the comparison with the earlier result of the run.
#'
#' Nothing is fitted, no bmm function is called, and neither the run
#' directory nor any file is read beyond `result.rds` or written: save the
#' returned result yourself, where [render_card()] and
#' [write_card_summary()] can read it.
#'
#' @param result A `bmmtools_validation`, its `result.rds`, or the
#'   directory it was run in.
#'
#' @return The result, with the recomputed parts and `judged_by`, the
#'   version of bmmtools that judged it (a string). The run's own version
#'   stays in `run_info$bmmtools_version`; the card prints "Judged by
#'   bmmtools" with `judged_by` when the two differ. An error while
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
  call <- rlang::current_env()
  out <- tryCatch(
    derive_validation(result),
    error = function(e) {
      cli::cli_abort(
        c(
          "The stored stages could not be judged again.",
          i = "The stored result is unchanged."
        ),
        parent = e,
        call = call
      )
    }
  )
  out$judged_by <- package_version_string("bmmtools")
  out
}
