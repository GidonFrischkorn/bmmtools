# The template calls no bmmtools function and reads only what render_card()
# hands it (stored result with its card_contents(), benchmark record): Quarto
# renders it in a fresh R session, which loads the installed bmmtools, not the
# one in memory.

#' Render the validation card of a result
#'
#' `r lifecycle::badge("experimental")`
#'
#' Renders the card of a [run_validation()] result to one HTML file that
#' holds everything it shows: it loads nothing, and can be read without a
#' connection.
#'
#' The card opens with the model, its version and the settings it was made
#' with, the verdict, the reason for it, and three facts: from how many trials
#' per person the model scores individuals, how many data sets were simulated
#' for the recovery, and the version of bmm. Below them are three parts:
#' * *Checks at a glance*: one line per check, in groups: those that count
#'   for the verdict, those that are reported without changing it, and those
#'   that did not run or do not apply. A line unfolds to the check's criteria,
#'   each with its result and what was needed, to their exact wording, and to
#'   the numbers behind them.
#' * *Results by design*: every estimate of a population mean or a
#'   between-subject SD with its interval, beside the true value; how well
#'   each design measures individuals and detects correlations; how the
#'   results change with the design; and how the sampler worked, with the
#'   `benchmark` when one is given. A filter shows one parameter, number of
#'   subjects or number of trials.
#' * *How the check was run*: the plan, the sampler settings, the
#'   calibration's prior, the software and the machine, the model's own
#'   sections, the numbers that moved since the earlier result the run was
#'   compared with, and what "validated" means.
#'
#' Without JavaScript the card has no filter and no charts. Its tables hold
#' the same numbers; of the calibration's curves it says whether they stay in
#' their range.
#'
#' The card holds every interval of the recovery fits, so a very large plan
#' makes a large file: about 3 MB for twelve parameters, twelve designs and
#' 80 replications of each.
#'
#' The template prints no number of its own: every number on the card is
#' read off the result or, for the performance of the sampler, off the
#' `benchmark` record given to `render_card()`. It only formats them
#' (microseconds as milliseconds, counts of rows), so a card always
#' describes the run it was rendered from. Whole numbers and sampler settings
#' are printed in full, other numbers to three significant digits, or to more
#' where a label needs it. The designs and sampler settings on the card are the
#' plan's: arguments passed to [run_validation()] through `...` replace them in
#' the run and are not on the card.
#'
#' The reference the agreement stage compared with is named by the
#' `source`, `package`, `version`, `call` and `date` that
#' [write_card_summary()] writes: a path under a home or temporary directory
#' is replaced by its file name, or by `<path>` when that has no extension.
#' Another local path can remain, such as one on a shared or external drive:
#' look for it before you publish the card. `result` and its file keep the
#' five as they are.
#'
#' A result that [rejudge_validation()] judged with another bmmtools than
#' the one of the run has its `judged_by`, and the card names that version
#' beside the run's software. It says under "What 'validated' means" what a
#' judgement by another version means, and under the verdict which headline
#' the run was given, when the result has its `run_headline`. A later build of
#' the same development version is named as such when its headline is not the
#' run's.
#'
#' @param result A `bmmtools_validation`, its `result.rds`, or the
#'   directory it was run in.
#' @param output The HTML file to write. Its directory is created if
#'   missing, and an existing file is replaced.
#' @param format `"html"`, the only format so far.
#' @param template `NULL` for the card bmmtools ships
#'   (`system.file("card", "card.qmd", package = "bmmtools")`), or the
#'   path to a Quarto document of your own that takes the parameter
#'   `result`, the path to a copy of `result` as an `.rds` file. In the
#'   copy the `source`, `package`, `version`, `call` and `date` of the
#'   plan's reference are the text the card shows (see Details), the
#'   results of a stale check are left out, and the element `card` holds
#'   what the shipped card says in words, such as the sentence under the
#'   verdict and the checks in their groups. Your template is rendered as
#'   `card.qmd` in a temporary directory, beside copies of the shipped
#'   template's helper functions, style and scripts, so a changed copy of
#'   the shipped template finds them. The element `card` and these files
#'   can change with a new version of bmmtools.
#' @param quiet Passed to [quarto::quarto_render()].
#' @param benchmark `NULL`, or a [benchmark_model()] result or its record
#'   (as `readRDS()` gives back the `benchmark.rds` of
#'   [write_benchmark_record()]) of the same model, run with the same bmm
#'   version and commit as `result`. The card then shows under "Does the
#'   sampler work reliably?" the benchmark's design and data rows, and per
#'   implementation its threads per chain, the median milliseconds per
#'   gradient in sampling and in warmup, the median bulk and tail effective
#'   draws per chain and second of sampling, the speed-up over one thread
#'   (when a one-thread run defines it), how many of its runs converged and
#'   how many failed; then the machine (CPU, cores, the load at the start
#'   and at the end, CmdStan) and the day it ran. A record that is not
#'   publishable says so and why. Every number is read off the record. The
#'   record is passed to the template beside the result, and `result` is
#'   not changed; a template of your own then also takes the parameter
#'   `benchmark`, the path to the record's `.rds`.
#'
#' @return `output`, invisibly.
#'
#' @section Requirements:
#' The quarto R package and the Quarto CLI (<https://quarto.org>); both
#' are checked before anything is rendered.
#'
#' @seealso [run_validation()], [verdict_table()], [card_numbers()],
#'   [card_guidance()], [compare_validations()], [rejudge_validation()],
#'   [benchmark_model()]; [plot_design()] for figures of a recovery grid.
#'
#' @examples
#' \dontrun{
#' plan <- validation_plan("ezdm", seed = 2026)
#' result <- run_validation(plan, "validation/ezdm")
#' render_card(result, "validation/ezdm/card.html")
#' }
#'
#' @export
render_card <- function(result, output, format = "html", template = NULL,
                        quiet = TRUE, benchmark = NULL) {
  result <- read_previous_validation(result, "result", allow_null = FALSE)
  if (!is.null(benchmark)) {
    benchmark <- check_published_benchmark(benchmark, result)
  }
  single <- is.character(output) && length(output) == 1L
  if (!single || is.na(output) || !nzchar(output)) {
    cli::cli_abort(
      "{.arg output} must be a single file path, not \\
       {.obj_type_friendly {output}}."
    )
  }
  format <- rlang::arg_match(format, "html")
  template <- template %||% system.file("card", "card.qmd",
    package = "bmmtools"
  )
  single <- is.character(template) && length(template) == 1L
  if (!single || !file.exists(template)) {
    cli::cli_abort("The template {.file {template}} does not exist.")
  }
  rlang::check_installed("quarto", reason = "to render a validation card.")
  if (is.null(quarto_cli_path())) {
    cli::cli_abort(c(
      "Rendering a card needs the Quarto CLI, which was not found.",
      i = "Install it from {.url https://quarto.org}; the quarto R \\
           package is installed."
    ))
  }

  # Quarto writes beside its input, which for the shipped template is the
  # installed package: render a copy in a directory of its own
  work <- tempfile("bmmtools-card-")
  dir.create(work)
  on.exit(unlink(work, recursive = TRUE), add = TRUE)
  input <- file.path(work, "card.qmd")
  # the shipped template reads its helpers, style and script from beside
  # itself, and so does a copy of it that a user changed
  shipped <- list.files(system.file("card", package = "bmmtools"),
    pattern = "[.](R|css|m?js)$", full.names = TRUE
  )
  file.copy(shipped, work)
  file.copy(template, input)
  path <- file.path(work, "result.rds")
  # the template calls no bmmtools function, so the copy it reads holds what
  # the page may show: the results of this plan, and the reference redacted
  shown <- card_result(result)
  reference <- result$plan[["reference"]]
  if (!is.null(reference)) {
    published <- published_reference(reference)
    published <- published[lengths(published) > 0L]
    reference[names(published)] <- published
    shown$plan$reference <- reference
  }
  shown$card <- card_contents(shown)
  saveRDS(shown, path)
  params <- list(result = path)
  if (!is.null(benchmark)) {
    params$benchmark <- file.path(work, "benchmark.rds")
    saveRDS(benchmark, params$benchmark)
  }
  quarto::quarto_render(
    input,
    execute_params = params, quiet = quiet, as_job = FALSE
  )
  rendered <- file.path(work, "card.html")
  if (!file.exists(rendered)) {
    cli::cli_abort("Quarto wrote no {.file card.html}.")
  }
  dir.create(dirname(output), recursive = TRUE, showWarnings = FALSE)
  # file.copy() warns with the reason before it returns FALSE
  copied <- tryCatch(
    file.copy(rendered, output, overwrite = TRUE),
    warning = function(w) structure(FALSE, reason = conditionMessage(w))
  )
  if (!isTRUE(copied)) {
    cli::cli_abort(c(
      "Could not write {.file {output}}.",
      x = attr(copied, "reason")
    ))
  }
  invisible(output)
}

# The one statement of what a card's name is, for the writers that name a
# card's files. `default` finishes "Without `card`, ... is used": what the
# calling writer takes when `card` is not given.
check_card_name <- function(card, default, call = rlang::caller_env()) {
  if (rlang::is_string(card) && grepl("^[a-z][a-z0-9_]*$", card)) {
    return(card)
  }
  # nolint next: object_usage_linter. Used by cli's glue interpolation.
  found <- if (rlang::is_string(card)) {
    cli::format_inline("{.val {card}}")
  } else {
    cli::format_inline("{.obj_type_friendly {card}}")
  }
  cli::cli_abort(
    c(
      "{.arg card} must be lower-case letters, digits and underscores, \\
       starting with a letter, not {found}.",
      i = "Without {.arg card}, {default} is used."
    ),
    call = call
  )
}

# The Quarto CLI, or `NULL`; a seam for the tests
quarto_cli_path <- function() {
  quarto::quarto_path()
}
