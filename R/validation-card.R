# The template calls no bmmtools function and reads only what render_card()
# hands it (stored result, benchmark record, figure files): Quarto renders it in
# a fresh R session, which loads the installed bmmtools, not the one in memory.

#' Render the validation card of a result
#'
#' `r lifecycle::badge("experimental")`
#'
#' Renders the card of a [run_validation()] result to one self-contained
#' HTML file: the headline verdict, the run record and the plan, the
#' verdict of every stage beside its criterion, a section per stage in
#' the order of the workflow (results, or why the stage did not run), the
#' model's own sections, and the numbers that moved since the earlier
#' result the run was compared with. With a `benchmark`, a section
#' "Performance" follows the computation stage.
#'
#' With ggplot2 installed, the card shows three figures drawn by
#' [plot_design()] from the recovery stage of the result: the population
#' and the subject profiles in the recovery section, and the convergence
#' tiles in the computation section. A plan with no parameter that varies
#' between subjects has no subject profile. Without ggplot2 the card says
#' that the figures need it. A result without a recovery stage has no
#' figures. If drawing a figure fails, `render_card()` warns and renders the
#' card without the figures. They are not written beside `output`: they are
#' inside the HTML file. A template of your own gets the figures when it
#' declares the parameter `figures` (see `template`); otherwise it is
#' rendered without them.
#'
#' The template prints no number of its own: every number on the card is
#' read off the result or, in the "Performance" section, off the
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
#' beside the run's software. It says under the verdicts what a judgement by
#' another version means, and under the headline which headline the run was
#' given, when the result has its `run_headline`.
#'
#' @param result A `bmmtools_validation`, its `result.rds`, or the
#'   directory it was run in.
#' @param output The HTML file to write. Its directory is created if
#'   missing, and an existing file is replaced.
#' @param format `"html"`, the only format so far.
#' @param template `NULL` for the card bmmtools ships
#'   (`system.file("card", "card.qmd", package = "bmmtools")`), or the
#'   path to a Quarto document of your own that takes the parameter
#'   `result`, the path to a copy of `result` as an `.rds` file, in which the
#'   `source`, `package`, `version`, `call` and `date` of the plan's
#'   reference are the text the card shows (see Details). A template of
#'   your own gets the
#'   figures of the card when it declares `figures: ""` among its `params`;
#'   otherwise it is rendered without them. When figures were drawn, or
#'   ggplot2 is missing, `figures` is a list: `files`, the PNG file of each
#'   figure by name (`population`, `subject`, `convergence`) as a path
#'   relative to the document being rendered, and `needs`, `"ggplot2"` when
#'   it is missing and `""` otherwise. Without a recovery stage in the
#'   result, or when the figures could not be drawn, `figures` keeps the
#'   value the template declares.
#' @param quiet Passed to [quarto::quarto_render()].
#' @param benchmark `NULL`, or a [benchmark_model()] result or its record
#'   (as `readRDS()` gives back the `benchmark.rds` of
#'   [write_benchmark_record()]) of the same model, run with the same bmm
#'   version and commit as `result`. The card then gets a section
#'   "Performance": the benchmark's design and data rows, and per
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
#' @seealso [plot_design()], [run_validation()], [verdict_table()],
#'   [card_numbers()],
#'   [compare_validations()], [rejudge_validation()],
#'   [benchmark_model()].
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
  file.copy(template, input)
  path <- file.path(work, "result.rds")
  # the template calls no bmmtools function, so the copy it reads holds the
  # reference as the page may show it
  shown <- result
  reference <- result$plan[["reference"]]
  if (!is.null(reference)) {
    published <- published_reference(reference)
    published <- published[lengths(published) > 0L]
    reference[names(published)] <- published
    shown$plan$reference <- reference
  }
  saveRDS(shown, path)
  params <- list(result = path)
  if (!is.null(benchmark)) {
    params$benchmark <- file.path(work, "benchmark.rds")
    saveRDS(benchmark, params$benchmark)
  }
  # A template that does not declare `figures` is not given it, because
  # Quarto refuses an undeclared parameter. Without knitr the declaration
  # cannot be read, and no figures are sent.
  declares_figures <- rlang::is_installed("knitr") && tryCatch(
    "figures" %in% names(
      knitr::knit_params(readLines(template, warn = FALSE), evaluate = FALSE)
    ),
    error = function(e) FALSE
  )
  # A figure step that fails costs the figures, not the card.
  if (declares_figures && !is.null(result$recovery)) {
    if (!ggplot2_installed()) {
      params$figures <- list(files = list(), needs = "ggplot2")
    } else {
      files <- tryCatch(
        draw_card_figures(result, work),
        error = function(e) {
          # nolint next: object_usage_linter. Used by cli's interpolation.
          reason <- conditionMessage(e)
          cli::cli_warn(c(
            "Could not draw the figures of the card.",
            x = "{reason}",
            i = "The card is rendered without them."
          ))
          NULL
        }
      )
      if (length(files) > 0L) {
        # beside the template: Quarto reads a path with a leading slash from
        # the project root, not from the file system
        params$figures <- list(
          files = as.list(stats::setNames(basename(files), names(files))),
          needs = ""
        )
      }
    }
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

# The figure step, a seam for the tests: the population and subject
# profiles and the convergence tile of the recovery stage, one PNG file
# each in `dir`, named by figure. plot_design() draws all of them, so the
# card has no drawing code of its own. A plan without a subject-varying
# parameter has no subject level, and that figure is left out.
draw_card_figures <- function(result, dir) {
  recovery <- result$recovery
  plots <- list(
    population = plot_design(recovery),
    subject = if ("subject" %in% recovery$level) {
      plot_design(recovery, level = "subject")
    },
    convergence = plot_design(recovery, type = "convergence")
  )
  plots <- plots[lengths(plots) > 0L]
  # a PNG of 7 by 4.5 inches at 150 dpi is 1050 pixels wide: sharp at the
  # card's text width, which Quarto scales the image to
  vapply(names(plots), function(name) {
    file <- file.path(dir, paste0(name, ".png"))
    # while it renders, ggplot2 sends a message for every line of one point,
    # which a grid with one level of the x axis per line draws; the figure
    # is as intended
    suppressMessages(ggplot2::ggsave(file, plots[[name]],
      device = "png", width = 7, height = 4.5, dpi = 150
    ))
    file
  }, character(1))
}

# Whether ggplot2 can draw the card's figures; a seam for the tests
ggplot2_installed <- function() {
  rlang::is_installed("ggplot2")
}

# The Quarto CLI, or `NULL`; a seam for the tests
quarto_cli_path <- function() {
  quarto::quarto_path()
}
