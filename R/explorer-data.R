#' Write the data of a recovery grid's cell explorer as JSON
#'
#' `r lifecycle::badge("experimental")`
#'
#' Writes what a page needs to show one design of a recovery grid at a
#' time: every fit's estimate against its truth, the summary numbers of
#' each design, and the design profiles of [plot_design()] with their
#' bars, so that the page can mark the chosen design on the profile. The
#' ezdm recovery article embeds such a file in its cell explorer.
#'
#' The file is read off `x` and `run_info` only: no bmm function is
#' called, and the bars are those [plot_design()] draws, computed by the
#' same code.
#'
#' @param x A `bmmtools_recovery` from [recovery_grid()], with the grid
#'   and the cells it carries. For a validation result, give
#'   `result$recovery`.
#' @param path The `.json` file to write. Its directory is created if
#'   missing, and an existing file is replaced.
#' @param run_info The run record of the grid: a data frame shaped as
#'   [run_info()] returns it, or `NULL` for none. For a validation result,
#'   give `result$run_info`.
#' @param model The model's name, a string, or `NULL`.
#'
#' @return `path`, invisibly.
#'
#' @section The file:
#' A JSON object with, in this order: `schema_version` (`"1"`), `model`,
#' `bmm_version`, `bmm_ref` and `bmmtools_version` (of the run, from the
#' start row of `run_info`), `generated` (the date the file was written),
#' `written_by` (the bmmtools that wrote it), `design`, `terms`,
#' `ci_level`, `summary`, `profiles`, `fits`, `correlations`, `cells` and
#' `run_record`.
#'
#' Tables are written by column: an object whose keys are the column names
#' and whose values are arrays of equal length, so that row `i` of a table
#' is element `i` of each array.
#'
#' * `design`: `columns`, the names of the grid's design columns, and
#'   `rows`, a table of `condition` and those columns, one row per design.
#' * `terms`: per level, in the order `population`, `sd`, `subject`,
#'   `correlation` (those `x` has), the terms in the model's order.
#' * `ci_level`: the nominal mass of the intervals, `null` when the rows
#'   hold several.
#' * `summary`: [summary()][summary.bmmtools_recovery()] of `x` without
#'   its `ci_level` column, one row per design, level and term.
#' * `profiles`: `level`, the design columns, `term`, `metric`, `value`,
#'   `lower` and `upper`: the points and bars of [plot_design()] for each
#'   level with its default metrics, and for `pass_rate` and `fit_seconds`
#'   (level `"cells"`, term `null`; `fit_seconds` only where the cells
#'   record a time). The section "Error bars" of
#'   [plot_design()] says where each bar comes from.
#' * `fits`: `condition`, `replication`, `level`, `term`, `id`,
#'   `true_value`, `estimate`, `ci_low`, `ci_high`, `covered`, one row per
#'   row of `x`.
#' * `correlations`: the model correlations [plot_design()] draws, with
#'   `condition`, `replication`, `term`, `true_value`, `estimate`,
#'   `ci_low`, `ci_high`, `covered`; `null` when the grid has none.
#' * `cells`: `condition`, `replication`, `converged`, `failed` and
#'   `fit_seconds`, one row per fit of the designs whose cells
#'   [plot_design()] draws for `x`: every replication of each design `x`
#'   holds, and the designs whose fits all errored (its details say
#'   which).
#' * `run_record`: the rows of `run_info`, with the columns
#'   [write_card_summary()] publishes; no host name, process mark, seed or
#'   file name.
#'
#' The values of the design columns are written as they are, so that a
#' design is found by its values; every other number has 4 significant
#' digits. Missing values and non-finite numbers are `null`. The rules of
#' [write_card_summary()] for a new key and for `schema_version` apply: a
#' reader should ignore keys it does not know, and removing or renaming a
#' key, changing its type or the meaning of a value changes
#' `schema_version`.
#'
#' @section Requirements:
#' The jsonlite package.
#'
#' @seealso [plot_design()] for the profiles,
#'   [write_card_summary()] for the summary of a validation card.
#'
#' @examplesIf rlang::is_installed("jsonlite")
#' path <- tempfile(fileext = ".json")
#' write_explorer_data(recovery_mixture2p, path, model = "mixture2p")
#' data <- jsonlite::read_json(path)
#' names(data)
#' data$terms
#'
#' @export
write_explorer_data <- function(x, path, run_info = attr(x, "run_info"),
                                model = NULL) {
  call <- rlang::current_env()
  if (!inherits(x, "bmmtools_recovery")) {
    cli::cli_abort(
      "{.arg x} must be a {.cls bmmtools_recovery} object, not \\
       {.obj_type_friendly {x}}."
    )
  }
  check_recovery_contract(x)
  grid <- grid_design_columns(x)
  if (is.null(grid)) {
    cli::cli_abort(c(
      "{.arg x} carries no design grid.",
      i = "{.fn write_explorer_data} writes the result of \\
           {.fn recovery_grid}."
    ))
  }
  check_json_path(path)
  if (!is.null(run_info) && !is.data.frame(run_info)) {
    cli::cli_abort(
      "{.arg run_info} must be a data frame from {.fn run_info} or \\
       {.code NULL}, not {.obj_type_friendly {run_info}}."
    )
  }
  if (!is.null(model) && !rlang::is_string(model)) {
    cli::cli_abort(
      "{.arg model} must be a string or {.code NULL}, not \\
       {.obj_type_friendly {model}}."
    )
  }
  rlang::check_installed("jsonlite", reason = "to write explorer data.")

  design <- design_columns_of(grid)
  check_design_names(design, "profile", call)
  cells <- design_cells(x, grid, call)
  known <- c("population", "sd", "subject")
  levels <- unique(x$level)
  levels <- c(intersect(known, levels), setdiff(levels, known))
  cors <- attr(x, "correlations")
  if (!is.null(cors) && nrow(cors) > 0L) {
    levels <- c(levels, "correlation")
  }

  terms <- list()
  profiles <- list()
  cor_rows <- NULL
  for (level in levels) {
    profile <- design_profile_source(x, level, grid, design, call)
    check_one_estimator(profile$summary, call)
    data <- design_profile_data(
      profile$summary, design_default_metrics(level), level, design,
      design_row_mcse(profile$rows), unique(profile$rows$term), call
    )
    terms[[level]] <- I(levels(data$term))
    profiles[[level]] <- tibble::add_column(data, level = level, .before = 1L)
    if (identical(level, "correlation")) cor_rows <- profile$rows
  }
  cell_data <- design_cell_data(
    cells, design_cell_metrics(cells), design, call
  )
  cell_data <- tibble::add_column(cell_data, level = "cells", .before = 1L)
  cell_data$term <- NA_character_
  profiles <- dplyr::bind_rows(c(profiles, list(cell_data)))
  profiles <- profiles[c(
    "level", design, "term", "metric", "value", "lower", "upper"
  )]

  s <- tibble::as_tibble(unclass(summary(x)))
  nominal <- unique(s$ci_level[!is.na(s$ci_level)])
  # design_cells() keeps or drops a design with all its cells, so its
  # conditions select the cells plot_design() counts
  held_cells <- tibble::as_tibble(attr(x, "cells"))
  held_cells <- held_cells[held_cells$condition %in% cells$condition, ]

  data <- list(
    schema_version = "1",
    model = model %||% NA_character_,
    bmm_version = NA_character_,
    bmm_ref = NA_character_,
    bmmtools_version = NA_character_,
    generated = format(Sys.Date()),
    written_by = as.character(utils::packageVersion("bmmtools")),
    design = list(
      columns = I(design),
      rows = json_columns(grid[c("condition", design)])
    ),
    terms = terms,
    ci_level = if (length(nominal) == 1L) nominal else NA_real_,
    summary = json_columns(
      explorer_digits(s[setdiff(names(s), "ci_level")], design)
    ),
    profiles = json_columns(explorer_digits(profiles, design)),
    fits = json_columns(explorer_columns(x, c(
      "condition", "replication", "level", "term", "id", "true_value",
      "estimate", "ci_low", "ci_high", "covered"
    ))),
    correlations = if (!is.null(cor_rows)) {
      json_columns(explorer_columns(cor_rows, c(
        "condition", "replication", "term", "true_value", "estimate",
        "ci_low", "ci_high", "covered"
      )))
    },
    cells = json_columns(explorer_columns(held_cells, c(
      "condition", "replication", "converged", "failed", "fit_seconds"
    ))),
    run_record = if (is.null(run_info)) list() else run_record_rows(run_info)
  )
  if (!is.null(run_info)) {
    versions <- run_versions(run_info)
    for (key in c("bmm_version", "bmm_ref", "bmmtools_version")) {
      data[[key]] <- versions[[key]]
    }
  }
  # every measured number is rounded already, and the design values are
  # written as they are
  write_json_file(data, path, digits = NA, pretty = FALSE)
  invisible(path)
}

# The named columns of a table, NA where it lacks one: an older grid has no
# replication, a component grid's cells no `failed`. Measured numbers keep 4
# significant digits.
explorer_columns <- function(rows, columns) {
  rows <- tibble::as_tibble(rows)
  out <- lapply(columns, function(column) {
    rows[[column]] %||% rep(NA, nrow(rows))
  })
  explorer_digits(tibble::as_tibble(stats::setNames(out, columns)))
}

# Measured numbers at 4 significant digits; the design columns stay exact,
# because the page finds a design by its values and two that agree in four
# digits would be one
explorer_digits <- function(rows, exact = character()) {
  for (column in setdiff(names(rows), exact)) {
    if (is.double(rows[[column]])) {
      rows[[column]] <- signif(rows[[column]], 4L)
    }
  }
  rows
}
