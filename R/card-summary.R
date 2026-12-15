#' Write the summary of a validation card as JSON
#'
#' `r lifecycle::badge("experimental")`
#'
#' Writes what a validation card says to a JSON file a program can read:
#' the headline verdict, every stage with its verdict, criteria and
#' numbers, the data requirements, and the run record. It is meant to be
#' published beside the card, as `cards/<card>.json`.
#'
#' The summary is read off the result only, as the card is: no bmm
#' function is called, so it describes the bmm the run had, not the one
#' installed now, and a summary can be written for an old result.
#'
#' @param result A `bmmtools_validation`, its `result.rds`, or the
#'   directory it was run in.
#' @param path The `.json` file to write. Its directory is created if
#'   missing, and an existing file is replaced.
#' @param card The card's name: lower-case letters, digits and
#'   underscores, starting with a letter. `NULL` takes the file name of
#'   `path` without `.json`.
#' @param benchmark `NULL`, the only value so far. The key `benchmark` is
#'   written as `null`.
#'
#' @return `path`, invisibly.
#'
#' @section The file:
#' A JSON object with, in this order: `schema_version` (`"1"`), `card`,
#' `model` (the plan's model name), `model_version`, `bmm_version`,
#' `bmm_ref` (the commit of a bmm installed from GitHub), `bmmtools_version`
#' (the bmmtools of the run), `contract_version` (of bmm's `model_spec()`),
#' `prior_set_version`, `generated` (the date the file was written),
#' `written_by` (the bmmtools that wrote it), `plan` (`version`, `hash`,
#' `seed`, `defaults`, `generator`), `headline` (`state`, `stages`,
#' `text`, as [run_validation()] stored them), `stages`,
#' `data_requirements`, `run_record`, `changes` and `benchmark`.
#'
#' `stages` holds every stage of the plan in card order, also those that
#' did not run. Each has `stage`, `title`, `order`, `required`, `gates`
#' (whether its verdicts enter the headline), `judged` (`false` for a
#' stage that reports numbers without a criterion: the run record, the
#' agreement and the posterior checks), `status`, `reason` (why a stage is
#' not `"ok"`), `verdict`, `seconds` and `finished` (of the run that made
#' the stage), `resumed`, `verdicts` (the rows of [verdict_table()]:
#' `criterion`, `value`, `pass`, `note`) and `numbers` (the rows of
#' [card_numbers()]: `condition`, `level`, `term`, `metric`, `value`,
#' `mcse`). `verdict` is `null` for a stage that is not `"ok"` or has no
#' verdict rows, `"reported"` for a stage that is not judged, `"not met"`
#' when a criterion failed, `"not judged"` when one could not be
#' evaluated, and `"met"` otherwise.
#'
#' `data_requirements` has `n_subjects` and `bar`, the plan's read-off
#' design and `r_low`, `grid_trials`, the numbers of trials in the grid,
#' `minimum_trials`, the smallest number of trials at which every
#' subject-varying parameter reaches the bar (`null` when one does not
#' within the grid, or the stage did not run), and `rows`, the stage's
#' read-off per parameter and threshold.
#'
#' `run_record` has one object per [run_info()] row of the run (its start
#' and its end), without the host name or the process mark. Its `seconds`
#' are those of the last call to [run_validation()], which for a resumed
#' run is not what the card cost; the stages' `seconds` are. `changes` is
#' `null` unless the run was compared with an earlier one; then it counts
#' the numbers compared and the numbers that moved (see
#' [compare_validations()]).
#'
#' Missing values and non-finite numbers are `null`, numbers have 15
#' significant digits, and arrays stay arrays when they hold one element.
#' A reader should ignore keys it does not know: a new key does not change
#' `schema_version`; removing or renaming a key, changing its type or the
#' meaning of a value does.
#'
#' @section Requirements:
#' The jsonlite package.
#'
#' @seealso [render_card()], [verdict_table()], [card_numbers()].
#'
#' @examples
#' \dontrun{
#' plan <- validation_plan("ezdm", seed = 2026)
#' result <- run_validation(plan, "validation/ezdm")
#' write_card_summary(result, "site/cards/ezdm.json")
#' }
#'
#' @export
write_card_summary <- function(result, path, card = NULL, benchmark = NULL) {
  result <- read_validation_result(result)
  single <- is.character(path) && length(path) == 1L
  if (!single || is.na(path) || !grepl("\\.json$", path)) {
    # nolint next: object_usage_linter. Used by cli's glue interpolation.
    found <- if (single && !is.na(path)) {
      cli::format_inline("{.file {path}}")
    } else {
      cli::format_inline("{.obj_type_friendly {path}}")
    }
    cli::cli_abort(
      "{.arg path} must be a single file path ending in {.file .json}, \\
       not {found}."
    )
  }
  card <- card %||% sub("\\.json$", "", basename(path))
  if (!rlang::is_string(card) || !grepl("^[a-z][a-z0-9_]*$", card)) {
    # nolint next: object_usage_linter. Used by cli's glue interpolation.
    found <- if (rlang::is_string(card)) {
      cli::format_inline("{.val {card}}")
    } else {
      cli::format_inline("{.obj_type_friendly {card}}")
    }
    cli::cli_abort(c(
      "{.arg card} must be lower-case letters, digits and underscores, \\
       starting with a letter, not {found}.",
      i = "Without {.arg card}, the name of {.arg path} is used."
    ))
  }
  if (!is.null(benchmark)) {
    cli::cli_abort(c(
      "{.arg benchmark} must be {.code NULL}, not \\
       {.obj_type_friendly {benchmark}}.",
      i = "A benchmark cannot be written into a card summary yet."
    ))
  }
  rlang::check_installed("jsonlite", reason = "to write a card summary.")

  plan <- result$plan
  info <- as.data.frame(result$run_info)
  first <- info[match("start", info$when, nomatch = 1L), , drop = FALSE]
  # what the run recorded; a result stored before the run recorded the
  # model's metadata and bmm's commit has none of them
  recorded <- function(column) {
    if (!column %in% names(first)) {
      return(NA_character_)
    }
    string_or_na(first[[column]])
  }
  model_version <- if ("model_version" %in% names(first)) {
    recorded("model_version")
  } else {
    metadata_from_fields(plan$model)$version
  }
  criteria <- plan_criteria(plan)
  stages <- json_frame(result$stages[order(result$stages$order), ])
  message <- stages$message %||% stages$reason
  verdicts <- result$verdicts
  numbers <- result$numbers
  table <- validation_stage_table()
  reported <- table$stage[!table$judged]

  summary_stages <- lapply(seq_len(nrow(stages)), function(i) {
    stage <- stages$stage[[i]]
    status <- stages$status[[i]]
    rows <- if (!is.null(verdicts)) {
      verdicts[verdicts$stage == stage, , drop = FALSE]
    }
    # as the card reads it: a result stored before `gates` existed, and a
    # stage without verdict rows, gate when they are required
    gates <- if ("gates" %in% names(rows) && nrow(rows) > 0L) {
      rows$gates[[1L]]
    } else {
      stages$required[[i]]
    }
    judged <- !stage %in% reported
    # the words the card prints per verdict row, lifted to the stage; a
    # judged stage with no verdict rows is one whose verdicts could not be
    # computed, and it has no verdict rather than "met"
    verdict <- if (!identical(status, "ok")) {
      NA_character_
    } else if (!judged) {
      "reported"
    } else if (length(rows$pass) == 0L) {
      NA_character_
    } else if (any(rows$pass %in% FALSE)) {
      "not met"
    } else if (anyNA(rows$pass)) {
      "not judged"
    } else {
      "met"
    }
    list(
      stage = stage,
      title = stages$title[[i]],
      order = stages$order[[i]],
      required = stages$required[[i]],
      gates = gates,
      judged = judged,
      status = status,
      reason = if (identical(status, "ok")) NA_character_ else message[[i]],
      verdict = verdict,
      seconds = stages$seconds[[i]],
      resumed = isTRUE(stages$resumed[[i]]),
      finished = stages$finished[[i]],
      verdicts = json_rows(rows[c("criterion", "value", "pass", "note")]),
      numbers = json_rows(if (!is.null(numbers)) {
        numbers[
          numbers$stage == stage,
          c("condition", "level", "term", "metric", "value", "mcse")
        ]
      })
    )
  })

  # the read-off the data requirements verdict reports: the largest of the
  # parameters' smallest designs at the bar, NA when one does not reach it
  bar <- criteria$read_off_r_low
  requirements <- result$data_requirements
  ran <- result$stages$status[result$stages$stage == "data_requirements"]
  minimum <- NA_real_
  if (identical(ran, "ok") && !is.null(requirements)) {
    at_bar <- requirements[requirements$threshold == bar, , drop = FALSE]
    all_terms <- read_off_all_terms(at_bar)
    if (nrow(all_terms) == 1L) minimum <- all_terms$smallest
  } else {
    requirements <- NULL
  }

  changes <- result$changes
  summary_changes <- if (!is.null(changes)) {
    list(
      old_bmm = string_or_na(attr(changes, "old_bmm")),
      new_bmm = string_or_na(attr(changes, "new_bmm")),
      n_compared = json_number(attr(changes, "n_compared")),
      n_moved = sum(changes$moved, na.rm = TRUE),
      mcse_multiplier = json_number(attr(changes, "mcse_multiplier"))
    )
  }

  # An allowlist, so that a column added to run_info() later (one that
  # names the machine, say) is not published until it is added here
  published <- c(
    "when", "timestamp", "seconds", "r_version", "platform", "cores",
    "cpu_model", "memory_gb", "bmm_version", "bmm_ref", "brms_version",
    "cmdstanr_version", "posterior_version", "bmmtools_version",
    "cmdstan_version", "backend", "workers", "model_version",
    "contract_version", "prior_set_version"
  )

  # Every array of the schema is a list or wrapped in I(): with auto_unbox,
  # a vector of length one would be a scalar in one card and an array in
  # another
  summary <- list(
    schema_version = "1",
    card = card,
    model = string_or_na(plan$model_name),
    model_version = model_version,
    bmm_version = recorded("bmm_version"),
    bmm_ref = recorded("bmm_ref"),
    bmmtools_version = recorded("bmmtools_version"),
    contract_version = recorded("contract_version"),
    prior_set_version = recorded("prior_set_version"),
    generated = format(Sys.Date()),
    written_by = as.character(utils::packageVersion("bmmtools")),
    plan = list(
      version = format_plan_version(plan$version),
      hash = string_or_na(plan$hash),
      seed = json_number(plan$seed),
      defaults = string_or_na(plan$defaults),
      generator = string_or_na(result$generator)
    ),
    headline = list(
      state = string_or_na(result$headline$state),
      stages = I(as.character(result$headline$stages)),
      text = string_or_na(result$headline$text)
    ),
    stages = summary_stages,
    data_requirements = list(
      n_subjects = json_number(criteria$read_off_n_subjects),
      bar = json_number(bar),
      grid_trials = I(sort(unique(as.double(plan$grid$n_trials)))),
      minimum_trials = json_number(minimum),
      rows = json_rows(
        requirements[c("term", "threshold", "smallest", "status")]
      )
    ),
    run_record = json_rows(info[intersect(published, names(info))]),
    changes = summary_changes,
    benchmark = NULL
  )
  json <- jsonlite::toJSON(
    summary,
    auto_unbox = TRUE, null = "null", na = "null", digits = NA,
    pretty = TRUE
  )
  dir.create(dirname(path), recursive = TRUE, showWarnings = FALSE)
  writeLines(enc2utf8(as.character(json)), path, useBytes = TRUE)
  invisible(path)
}

# A data frame with the values JSON can hold: times as ISO 8601 in UTC,
# non-finite numbers as NA, factors as strings
json_frame <- function(rows) {
  rows <- as.data.frame(rows)
  for (column in names(rows)) {
    x <- rows[[column]]
    if (inherits(x, "POSIXt")) {
      rows[[column]] <- format(x, "%Y-%m-%dT%H:%M:%SZ", tz = "UTC")
    } else if (is.double(x)) {
      x[!is.finite(x)] <- NA_real_
      rows[[column]] <- x
    } else if (is.factor(x)) {
      rows[[column]] <- as.character(x)
    }
  }
  rows
}

# The rows of a data frame as a list of objects of scalars; no frame is no
# rows
json_rows <- function(rows) {
  if (is.null(rows)) {
    return(list())
  }
  rows <- json_frame(rows)
  lapply(seq_len(nrow(rows)), function(i) {
    lapply(rows[i, , drop = FALSE], function(x) x[[1L]])
  })
}

# One number for a scalar field of the schema: NA when absent or not finite
json_number <- function(x) {
  if (length(x) == 0L || !is.finite(x[[1L]])) {
    return(NA_real_)
  }
  as.double(x[[1L]])
}
