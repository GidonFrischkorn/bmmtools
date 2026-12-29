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
#' @param benchmark `NULL`, or a [benchmark_model()] result or its record
#'   (as `readRDS()` gives back the `benchmark.rds` of
#'   [write_benchmark_record()]) of the same model, run with the same bmm
#'   version and commit as `result`. It fills the key `benchmark`, which is
#'   `null` without one. The record is not stored in `result`.
#'
#' @return `path`, invisibly.
#'
#' @section The file:
#' A JSON object with, in this order: `schema_version` (`"1"`), `card`,
#' `model` (the plan's model name), `model_version`, `bmm_version`,
#' `bmm_ref` (the commit of a bmm installed from GitHub), `bmmtools_version`
#' (the bmmtools of the run), `contract_version` (of bmm's `model_spec()`),
#' `prior_set_version`, `generated` (the date the file was written),
#' `written_by` (the bmmtools that wrote it), `judged_by` (the bmmtools
#' that computed the numbers and verdicts again with [rejudge_validation()],
#' as the result stored it; `null` for a result never re-judged), `plan`
#' (`version`, `hash`, `seed`, `defaults`, `generator`,
#' `reference_trials`), `headline`
#' (`state`, `stages`, `text`, as the result stores them), `run_headline`
#' (the same three of the headline the run was given, which
#' [rejudge_validation()] keeps; `null` for a result never re-judged, or
#' re-judged before that headline was kept), `stages`, `data_requirements`,
#' `guidance`, `agreement`, `run_record`,
#' `changes` and `benchmark`. `reference_trials` is the number of trials
#' from which bias and computation were judged, as the result stored it;
#' `null` for a result stored before it was recorded.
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
#' `guidance` has one object per row of [card_guidance()] as
#' [run_validation()] stored it: `condition`, `purpose`, `term`, `metric`,
#' `value` and `label`. It is `null` for a result stored without the
#' guidance, and an empty array for a guidance with no rows.
#'
#' `agreement` is `null` for a plan without a reference. Otherwise it names
#' the reference implementation the agreement stage compared the fit with:
#' `source`, `package`, `version`, `call` and `date`, each an array of the
#' distinct values of that column of the reference that are neither
#' missing, empty nor white space only, in order of appearance (an array
#' also when there is one, and an empty array when there is none). A `Date`
#' or time is written as its day (`YYYY-MM-DD`, in UTC). In all five a path
#' under a home or temporary directory is replaced by its file name, or by
#' `<path>` when that has no extension. Another local path can remain, such
#' as one on a shared or external drive: look for it before you publish the
#' file. `compared` is the
#' recovery cell of that fit, with `condition` (the design as the `numbers`
#' rows of the stage label it), `n_subjects`, `n_trials` and `replication`.
#' `compared` is `null` when the stage did not run or the result was stored
#' without the cell; [rejudge_validation()] records it. The reference's
#' estimates are in the stage's `numbers`.
#'
#' `run_record` has one object per [run_info()] row of the run (its start
#' and its end), without the host name or the process mark. Its `seconds`
#' are those of the last call to [run_validation()], which for a resumed
#' run is not what the card cost; the stages' `seconds` are. `changes` is
#' `null` unless the run was compared with an earlier one; then it counts
#' the numbers compared and the numbers that moved (see
#' [compare_validations()]).
#'
#' `benchmark` is `null` unless a benchmark was given; then it has `record`,
#' the path of the benchmark's summary CSV under the site's root
#' (`cards/<card>/benchmark-summary.csv`, where [write_benchmark_record()]
#' writes it when its `dir` is the site's `cards` folder and its `card`
#' is this summary's), `date` (the day
#' the benchmark started, in UTC), `machine` (`cpu_model`, `cores`,
#' `cmdstan_version`, `load_start` and `load_end`, the 1-minute load before
#' the first run and after the last (the end includes the benchmark's own
#' chains), and `publishable`) and `implementations`, one object per
#' implementation with
#' `implementation`, `threads`, `us_per_gradient_median`,
#' `us_per_gradient_mad`, `us_per_gradient_warmup_median`,
#' `ess_bulk_per_chain_sec_sampling_median`,
#' `ess_tail_per_chain_sec_sampling_median` and `speedup`, copied from the
#' record's summary (see [benchmark_model()]): times in microseconds per
#' gradient, rates in effective draws per chain and second of sampling, and
#' the speed-up as the cost per gradient at one thread over this
#' implementation's.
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
#' @seealso [render_card()], [verdict_table()], [card_numbers()],
#'   [benchmark_model()].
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
  result <- read_previous_validation(result, "result", allow_null = FALSE)
  check_json_path(path)
  card <- check_card_name(
    card %||% sub("\\.json$", "", basename(path)),
    cli::format_inline("the name of {.arg path}")
  )
  if (!is.null(benchmark)) {
    benchmark <- check_published_benchmark(benchmark, result)
  }
  rlang::check_installed("jsonlite", reason = "to write a card summary.")

  plan <- result$plan
  info <- as.data.frame(result$run_info)
  recorded <- run_versions(info)
  model_version <- if ("model_version" %in% names(info)) {
    recorded[["model_version"]]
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

  bar <- criteria$read_off_r_low
  requirements <- result$data_requirements
  ran <- result$stages$status[result$stages$stage == "data_requirements"]
  minimum <- NA_real_
  if (identical(ran, "ok") && !is.null(requirements)) {
    minimum <- read_off_at_bar(requirements, bar)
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

  # copied from the record as it was published, without recomputing; the CSV
  # lies where write_benchmark_record() puts it under the site's cards
  # folder, in the folder of the card's name
  summary_benchmark <- if (!is.null(benchmark)) {
    machine <- benchmark$machine
    list(
      record = paste0("cards/", card, "/benchmark-summary.csv"),
      date = format(machine$timestamp[[1L]], "%Y-%m-%d", tz = "UTC"),
      machine = list(
        cpu_model = string_or_na(machine$cpu_model),
        cores = json_number(machine$cores),
        cmdstan_version = string_or_na(machine$cmdstan_version),
        load_start = json_number(machine$load_start),
        load_end = json_number(machine$load_end),
        publishable = as.logical(machine$publishable[[1L]])
      ),
      implementations = json_rows(
        benchmark$summary[published_benchmark_fields()$summary]
      )
    )
  }

  reference <- plan[["reference"]]
  compared <- result$compared_cell
  summary_agreement <- if (!is.null(reference)) {
    c(
      # a column of the reference may hold several values; the array's type
      # does not depend on how many
      lapply(published_reference(reference), function(value) {
        I(unique(value[!is.na(value) & nzchar(trimws(value))]))
      }),
      list(compared = if (!is.null(compared)) {
        list(
          condition = string_or_na(compared$condition),
          n_subjects = json_number(compared$n_subjects),
          n_trials = json_number(compared$n_trials),
          replication = json_number(compared$replication)
        )
      })
    )
  }

  summary <- list(
    schema_version = "1",
    card = card,
    model = string_or_na(plan$model_name),
    model_version = model_version,
    bmm_version = recorded[["bmm_version"]],
    bmm_ref = recorded[["bmm_ref"]],
    bmmtools_version = recorded[["bmmtools_version"]],
    contract_version = recorded[["contract_version"]],
    prior_set_version = recorded[["prior_set_version"]],
    generated = format(Sys.Date()),
    written_by = as.character(utils::packageVersion("bmmtools")),
    judged_by = string_or_na(result$judged_by),
    plan = list(
      version = format_plan_version(plan$version),
      hash = string_or_na(plan$hash),
      seed = json_number(plan$seed),
      defaults = string_or_na(plan$defaults),
      generator = string_or_na(result$generator),
      reference_trials = json_number(result$reference_trials)
    ),
    headline = summary_headline(result$headline),
    run_headline = if (!is.null(result[["run_headline"]])) {
      summary_headline(result[["run_headline"]])
    },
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
    guidance = if (!is.null(result$guidance)) {
      json_rows(result$guidance[
        c("condition", "purpose", "term", "metric", "value", "label")
      ])
    },
    agreement = summary_agreement,
    run_record = run_record_rows(info),
    changes = summary_changes,
    benchmark = summary_benchmark
  )
  write_json_file(summary, path, digits = NA, pretty = TRUE)
  invisible(path)
}

# the headline as the summary writes it, the result's own and the run's
summary_headline <- function(headline) {
  list(
    state = string_or_na(headline$state),
    stages = I(as.character(headline$stages)),
    text = string_or_na(headline$text)
  )
}
