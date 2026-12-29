# write_card_summary(): the JSON summary of a validation card. The results
# come from run_validation() against the mock of helper-validation.R, or are
# such a result edited to stand for an older or a broken one. Every expected
# value is read off the result (its stored verdicts, card_numbers(), the
# stage table) or computed by hand, never from the file the writer wrote.

skip_card_summary <- function() {
  skip_if_not_installed("jsonlite")
  skip_validation_run()
  skip_if_no_bmm_model("mixture2p")
}

# One mock run, kept for the session: the tests that only read it, or edit
# a copy, share it
summary_results <- new.env(parent = emptyenv())
summary_base_result <- function() {
  if (is.null(summary_results$base)) {
    summary_results$base <- mock_validation(
      small_validation_plan(), tempfile("summary-"), validation_mock_fitter()
    )
  }
  summary_results$base
}

# Write the summary and read it back without simplifying, so an array stays
# a list and a null stays NULL
summary_of <- function(result, card = "mock") {
  dir <- withr::local_tempdir(.local_envir = parent.frame())
  path <- file.path(dir, "s.json")
  write_card_summary(result, path, card = card)
  jsonlite::read_json(path, simplifyVector = FALSE)
}

summary_stage <- function(json, stage) {
  Filter(function(s) identical(s$stage, stage), json$stages)[[1L]]
}

# A list of objects as a data frame, null as the column's NA in `empty`
summary_rows <- function(rows, empty) {
  out <- lapply(names(empty), function(column) {
    vapply(rows, function(r) r[[column]] %||% empty[[column]], empty[[column]])
  })
  stats::setNames(as.data.frame(out, stringsAsFactors = FALSE), names(empty))
}

test_that("judged_by is the judge the result stored, or null", {
  skip_card_summary()
  fresh <- summary_base_result()
  expect_false("judged_by" %in% names(fresh))
  json <- summary_of(fresh)
  expect_true("judged_by" %in% names(json))
  expect_null(json$judged_by)

  rejudged <- rejudge_validation(fresh)
  expect_identical(
    summary_of(rejudged)$judged_by,
    as.character(utils::packageVersion("bmmtools"))
  )
  # read from the result, not from the bmmtools that writes the file
  stored <- fresh
  stored$judged_by <- "99.0.0"
  expect_identical(summary_of(stored)$judged_by, "99.0.0")
})

test_that("the summary gives the headline the run was given, or null", {
  skip_card_summary()
  fresh <- summary_base_result()
  json <- summary_of(fresh)
  expect_true("run_headline" %in% names(json))
  expect_null(json$run_headline)

  stored <- fresh
  stored$run_headline <- list(
    state = "not validated", stages = "sbc", text = "the run's"
  )
  expect_identical(
    summary_of(stored)$run_headline,
    list(state = "not validated", stages = list("sbc"), text = "the run's")
  )
})

test_that("the summary has the schema's keys, in order, with their types", {
  skip_card_summary()
  result <- summary_base_result()
  json <- summary_of(result)

  expect_named(json, c(
    "schema_version", "card", "model", "model_version", "bmm_version",
    "bmm_ref", "bmmtools_version", "contract_version", "prior_set_version",
    "generated", "written_by", "judged_by", "plan", "headline", "run_headline",
    "stages",
    "data_requirements", "guidance", "agreement", "run_record", "changes",
    "benchmark"
  ))
  expect_identical(json$schema_version, "1")
  expect_identical(json$card, "mock")
  expect_identical(json$model, result$plan$model_name)
  expect_identical(json$bmm_version, result$run_info$bmm_version[[1L]])
  expect_identical(
    json$bmmtools_version, result$run_info$bmmtools_version[[1L]]
  )
  versions <- c(
    "model_version", "bmm_ref", "contract_version", "prior_set_version"
  )
  for (key in versions) {
    expect_true(is.null(json[[key]]) || is.character(json[[key]]), info = key)
  }
  expect_match(json$generated, "^[0-9]{4}-[0-9]{2}-[0-9]{2}$")
  expect_identical(
    json$written_by, as.character(utils::packageVersion("bmmtools"))
  )
  expect_named(json$plan, c(
    "version", "hash", "seed", "defaults", "generator", "reference_trials"
  ))
  expect_identical(json$plan$hash, result$plan$hash)
  expect_equal(json$plan$seed, result$plan$seed)
  expect_identical(json$plan$generator, result$generator)
  expect_named(json$headline, c("state", "stages", "text"))
  expect_named(json$data_requirements, c(
    "n_subjects", "bar", "grid_trials", "minimum_trials", "rows"
  ))

  # every stage of the plan, in card order, each with the same keys
  expect_identical(
    vapply(json$stages, `[[`, "", "stage"),
    result$stages$stage[order(result$stages$order)]
  )
  for (stage in json$stages) {
    expect_named(stage, c(
      "stage", "title", "order", "required", "gates", "judged", "status",
      "reason", "verdict", "seconds", "resumed", "finished", "verdicts",
      "numbers"
    ))
    expect_type(stage$required, "logical")
    expect_type(stage$verdicts, "list")
    expect_type(stage$numbers, "list")
  }
  ran <- summary_stage(json, "recovery")
  expect_match(ran$finished, "^[0-9]{4}-[0-9]{2}-[0-9]{2}T[0-9:]{8}Z$")
  expect_length(json$run_record, nrow(result$run_info))
  expect_identical(
    vapply(json$run_record, `[[`, "", "when"), c("start", "end")
  )
})

test_that("the numbers of the summary are those of card_numbers()", {
  skip_card_summary()
  result <- summary_base_result()
  json <- summary_of(result)

  keys <- c("condition", "level", "term", "metric")
  got <- do.call(rbind, lapply(json$stages, function(s) {
    rows <- summary_rows(s$numbers, list(
      condition = NA_character_, level = NA_character_, term = NA_character_,
      metric = NA_character_, value = NA_real_, mcse = NA_real_
    ))
    if (nrow(rows) > 0L) cbind(stage = s$stage, rows)
  }))
  ref <- as.data.frame(card_numbers(result))
  # the file groups the rows by stage, in card order
  ref <- ref[order(match(ref$stage, result$stages$stage)), ]
  expect_identical(got$stage, ref$stage)
  for (key in keys) expect_identical(got[[key]], ref[[key]], info = key)
  expect_identical(is.na(got$value), is.na(ref$value))
  expect_identical(is.na(got$mcse), is.na(ref$mcse))
  # 15 significant digits: equal to a relative 1e-12, not bit for bit
  expect_equal(got$value, ref$value, tolerance = 1e-12)
  expect_equal(got$mcse, ref$mcse, tolerance = 1e-12)
})

test_that("the guidance and the reference design are the stored ones", {
  skip_card_summary()
  result <- summary_base_result()
  json <- summary_of(result)

  # the small plan's grid has 10 and 20 trials: the second is the reference
  expect_identical(json$plan$reference_trials, 20L)
  expect_identical(result$reference_trials, 20L)
  got <- summary_rows(json$guidance, list(
    condition = NA_character_, purpose = NA_character_, term = NA_character_,
    metric = NA_character_, value = NA_real_, label = NA_character_
  ))
  ref <- as.data.frame(result$guidance)
  expect_true(nrow(ref) > 0L)
  for (key in c("condition", "purpose", "term", "metric", "label")) {
    expect_identical(got[[key]], ref[[key]], info = key)
  }
  expect_equal(got$value, ref$value, tolerance = 1e-12)
  for (row in json$guidance) {
    expect_named(
      row, c("condition", "purpose", "term", "metric", "value", "label")
    )
  }

  # a guidance with no rows is an empty array
  result$guidance <- result$guidance[0L, ]
  json <- summary_of(result)
  expect_identical(json$guidance, list())

  # a result stored before the guidance and the reference design has
  # neither: both are null, not derived from the plan
  result$guidance <- NULL
  result$reference_trials <- NULL
  json <- summary_of(result)
  expect_true("guidance" %in% names(json))
  expect_null(json$guidance)
  expect_true("reference_trials" %in% names(json$plan))
  expect_null(json$plan$reference_trials)
})

test_that("the verdict rows of the summary are the stored verdict table", {
  skip_card_summary()
  result <- summary_base_result()
  json <- summary_of(result)

  got <- do.call(rbind, lapply(json$stages, function(s) {
    summary_rows(s$verdicts, list(
      criterion = NA_character_, value = NA_real_, pass = NA,
      note = NA_character_
    ))
  }))
  stored <- as.data.frame(result$verdicts)
  for (column in c("criterion", "pass", "note")) {
    expect_identical(got[[column]], stored[[column]], info = column)
  }
  expect_equal(got$value, stored$value, tolerance = 1e-12)
})

test_that("a report-only agreement is reported, and gates when asked to", {
  skip_card_summary()
  # without the calibration, which the mock always fails, the agreement
  # alone leaves the headline open
  plan <- small_validation_plan(
    reference = summary_reference(),
    gating = c(sbc = FALSE, agreement = TRUE)
  )
  result <- mock_validation(
    plan, withr::local_tempdir(), validation_mock_fitter()
  )
  json <- summary_of(result)

  agreement <- summary_stage(json, "agreement")
  expect_identical(agreement$status, "ok")
  expect_false(agreement$judged)
  expect_identical(agreement$verdict, "reported")
  expect_true(agreement$gates)
  expect_gt(length(agreement$verdicts), 0L)
  for (row in agreement$verdicts) expect_null(row$pass)

  expect_identical(result$headline$state, "not judged")
  expect_identical(json$headline$state, result$headline$state)
  expect_identical(unlist(json$headline$stages), result$headline$stages)
  expect_identical(json$headline$text, result$headline$text)
})

test_that("the posterior checks are reported, not judged", {
  skip_card_summary()
  skip_if_not_installed("loo")
  skip_if_not_installed("priorsense")
  result <- summary_base_result()
  expect_identical(
    result$stages$status[result$stages$stage == "posterior_checks"], "ok"
  )
  json <- summary_of(result)

  checks <- summary_stage(json, "posterior_checks")
  expect_false(checks$judged)
  expect_false(checks$gates)
  expect_identical(checks$verdict, "reported")
  stored <- result$verdicts[result$verdicts$stage == "posterior_checks", ]
  expect_length(checks$verdicts, nrow(stored))
  for (row in checks$verdicts) expect_null(row$pass)
  expect_length(
    checks$numbers, sum(result$numbers$stage == "posterior_checks")
  )
})

test_that("a stage that did not run has a reason and no verdict", {
  skip_card_summary()
  # every prior-only fit at the prior check's design point fails
  fails <- function(data, dots, prior) {
    identical(dots$sample_prior, "only") && length(unique(data$id)) == 3L
  }
  run <- collect_warnings(mock_validation(
    small_validation_plan(), withr::local_tempdir(),
    validation_mock_fitter(fail_on = fails)
  ))
  result <- run$value
  json <- summary_of(result)

  for (stage in c("model_recovery", "prior_predictive")) {
    at <- result$stages$stage == stage
    got <- summary_stage(json, stage)
    expect_identical(got$status, result$stages$status[at], info = stage)
    expect_null(got$verdict)
    expect_identical(got$reason, result$stages$message[at], info = stage)
    expect_length(got$verdicts, 1L)
    expect_null(got$verdicts[[1L]]$pass)
    expect_identical(got$verdicts[[1L]]$note, got$reason, info = stage)
    expect_length(got$numbers, sum(result$numbers$stage == stage))
  }
  expect_identical(summary_stage(json, "prior_predictive")$status, "failed")
  not_built <- summary_stage(json, "model_recovery")
  expect_identical(not_built$status, "not built")
  expect_length(not_built$numbers, 0L)
  expect_null(not_built$seconds)
  expect_null(not_built$finished)

  # the small plan's grid has no design at the read-off's 50 subjects: no
  # read-off, and the plan's design beside it
  expect_identical(
    result$stages$status[result$stages$stage == "data_requirements"],
    "not applicable"
  )
  requirements <- json$data_requirements
  expect_null(requirements$minimum_trials)
  expect_identical(requirements$rows, list())
  expect_equal(
    requirements$n_subjects, result$plan$criteria$read_off_n_subjects
  )
  expect_equal(requirements$bar, result$plan$criteria$read_off_r_low)
  expect_equal(
    unlist(requirements$grid_trials), sort(unique(result$plan$grid$n_trials))
  )
})

test_that("a stage's verdict follows from its rows' pass", {
  skip_card_summary()
  result <- summary_base_result()
  # identifiability has two verdict rows
  cases <- list(
    list(pass = c(TRUE, TRUE), verdict = "met"),
    list(pass = c(TRUE, FALSE), verdict = "not met"),
    list(pass = c(NA, FALSE), verdict = "not met"),
    list(pass = c(TRUE, NA), verdict = "not judged")
  )
  at <- result$verdicts$stage == "identifiability"
  expect_identical(sum(at), 2L)
  for (case in cases) {
    edited <- result
    edited$verdicts$pass[at] <- case$pass
    json <- summary_of(edited)
    expect_identical(
      summary_stage(json, "identifiability")$verdict, case$verdict,
      info = paste(case$pass, collapse = ", ")
    )
  }
  # the run record has no criterion and no verdict row
  record <- summary_stage(summary_of(result), "run_record")
  expect_false(record$judged)
  expect_identical(record$verdict, "reported")
  expect_length(record$verdicts, 0L)
})

test_that("the data requirements give the smallest design at the bar", {
  skip_card_summary()
  # the mock's read-off (helper-validation.R): kappa reaches r_low 0.80 at
  # 20 trials, 0.95 nowhere in the grid; thetat reaches both at 10
  noise <- c(kappa = 1.34, thetat = 0.5)
  cases <- list(
    list(bar = 0.80, minimum = 20),
    list(bar = 0.95, minimum = NULL)
  )
  for (case in cases) {
    result <- mock_validation(
      readoff_validation_plan(criteria = list(read_off_r_low = case$bar)),
      withr::local_tempdir(), validation_mock_fitter(subject_noise = noise)
    )
    json <- summary_of(result)
    got <- json$data_requirements
    stored <- result$data_requirements
    info <- paste("bar", case$bar)
    expect_equal(got$bar, case$bar, info = info)
    expect_equal(got$n_subjects, 8, info = info)
    expect_equal(unlist(got$grid_trials), c(10, 20, 40), info = info)
    if (is.null(case$minimum)) {
      expect_null(got$minimum_trials)
    } else {
      at_bar <- stored$smallest[stored$threshold == case$bar]
      expect_equal(got$minimum_trials, max(at_bar), info = info)
      expect_equal(got$minimum_trials, case$minimum, info = info)
    }
    rows <- summary_rows(got$rows, list(
      term = NA_character_, threshold = NA_real_, smallest = NA_real_,
      status = NA_character_
    ))
    expect_identical(rows$term, stored$term, info = info)
    expect_equal(rows$threshold, stored$threshold, info = info)
    expect_equal(rows$smallest, as.double(stored$smallest), info = info)
    expect_identical(rows$status, stored$status, info = info)
  }
})

test_that("the run record publishes only its allowlisted columns", {
  skip_card_summary()
  result <- summary_base_result()
  result$run_info$hostname <- Sys.info()[["nodename"]]
  result$run_info$secret <- "classified"
  json <- summary_of(result)

  for (row in json$run_record) {
    expect_false(any(c("hostname", "process_mark", "secret") %in% names(row)))
    expect_true(all(
      c("when", "timestamp", "bmm_version", "bmmtools_version", "cores") %in%
        names(row)
    ))
  }
})

test_that("the written bytes name no path, user or machine", {
  skip_card_summary()
  dir <- withr::local_tempdir()
  result <- mock_validation(
    small_validation_plan(), dir, validation_mock_fitter()
  )
  result$run_info$hostname <- Sys.info()[["nodename"]]
  path <- file.path(withr::local_tempdir(), "s.json")
  write_card_summary(result, path)
  expect_no_local_bytes(path, extra = c(dir, normalizePath(dir)))
})

test_that("a result stored before the summary existed is written with nulls", {
  skip_card_summary()
  result <- summary_base_result()
  result$verdicts$gates <- NULL
  result$generator <- NULL
  recorded <- c(
    "model_version", "contract_version", "prior_set_version", "bmm_ref"
  )
  result$run_info <- result$run_info[setdiff(names(result$run_info), recorded)]
  # bmm 1.4 writes the string "NA" into a model without versions
  cases <- list(
    list(stored = "3par", version = "3par"),
    list(stored = "NA", version = NULL)
  )
  for (case in cases) {
    result$plan$model$version <- case$stored
    json <- summary_of(result)
    expect_identical(json$model_version, case$version, info = case$stored)
  }
  expect_null(json$plan$generator)
  expect_null(json$contract_version)
  expect_null(json$prior_set_version)
  expect_null(json$bmm_ref)
  required <- stats::setNames(result$stages$required, result$stages$stage)
  for (stage in json$stages) {
    expect_identical(stage$gates, required[[stage$stage]], info = stage$stage)
  }
})

test_that("a run records what its bmm says about the model, and no key moves", {
  skip_card_summary()
  plan <- small_validation_plan()
  plain_dir <- withr::local_tempdir()
  plain <- mock_validation(plan, plain_dir, validation_mock_fitter())
  plain_keys <- all_stage_keys(plan)
  # without the stub, what the installed bmm says
  expect_identical(
    plain$run_info$contract_version,
    rep(model_metadata(plan$model)$contract_version, 2L)
  )

  real <- model_metadata
  local_mocked_bindings(model_metadata = function(model) {
    out <- real(model)
    out$contract_version <- "0.9"
    out$prior_version <- "1.5"
    out
  })
  stub_dir <- withr::local_tempdir()
  stubbed <- mock_validation(plan, stub_dir, validation_mock_fitter())
  expect_identical(stubbed$run_info$contract_version, c("0.9", "0.9"))
  expect_identical(stubbed$run_info$prior_set_version, c("1.5", "1.5"))

  json <- summary_of(stubbed)
  expect_identical(json$contract_version, "0.9")
  expect_identical(json$prior_set_version, "1.5")
  expect_identical(json$run_record[[1L]]$contract_version, "0.9")

  expect_identical(all_stage_keys(plan), plain_keys)
  for (stage in plan$stages$stage) {
    paths <- function(dir) validation_stage_paths(dir, stage)
    expect_identical(
      read_stage_status(paths(stub_dir))$input_hash,
      read_stage_status(paths(plain_dir))$input_hash,
      info = stage
    )
  }
})

test_that("run_info records the commit bmm was installed from", {
  lib <- withr::local_tempdir()
  dir.create(file.path(lib, "fromgithub"))
  writeLines(
    c("Package: fromgithub", "Version: 1.0", "RemoteSha: 0123abc"),
    file.path(lib, "fromgithub", "DESCRIPTION")
  )
  dir.create(file.path(lib, "fromcran"))
  writeLines(
    c("Package: fromcran", "Version: 1.0"),
    file.path(lib, "fromcran", "DESCRIPTION")
  )
  expect_identical(remote_sha("fromgithub", lib), "0123abc")
  expect_identical(remote_sha("fromcran", lib), NA_character_)
  expect_identical(remote_sha("notinstalled", lib), NA_character_)
  expect_type(run_info()$bmm_ref, "character")
})

test_that("a card name that is not lower-case words is refused", {
  skip_if_not_installed("jsonlite")
  result <- structure(list(), class = "bmmtools_validation")
  path <- file.path(withr::local_tempdir(), "s.json")
  rule <- paste(
    "`card` must be lower-case letters, digits and underscores, starting",
    "with a letter, not"
  )
  hint <- "Without `card`, the name of `path` is used."
  cases <- list(
    upper_case = list("Bad-Name", '"Bad-Name"'),
    leading_digit = list("1abc", '"1abc"'),
    separator = list("a/b", '"a/b"'),
    number = list(1, "a number"),
    vector = list(c("a", "b"), "a character vector"),
    missing = list(NA_character_, "a character `NA`")
  )
  for (case in names(cases)) {
    message <- tryCatch(
      write_card_summary(result, path, card = cases[[case]][[1L]]),
      error = function(e) conditionMessage(e)
    )
    # the bullet is `i` or its Unicode form, by the console
    one_line <- sub(
      "\\. [i\u2139] ", ". ", gsub("\\s+", " ", cli::ansi_strip(message))
    )
    expect_identical(
      one_line,
      paste0(rule, " ", cases[[case]][[2L]], ". ", hint),
      info = case
    )
  }
})

test_that("the arguments are checked before anything is written", {
  skip_if_not_installed("jsonlite")
  result <- structure(list(), class = "bmmtools_validation")
  path <- file.path(withr::local_tempdir(), "s.json")
  cases <- list(
    list(call = quote(write_card_summary(list(), path)), arg = "result"),
    list(call = quote(write_card_summary(NULL, path)), arg = "result"),
    list(call = quote(write_card_summary(result, c(path, path))), arg = "path"),
    list(call = quote(write_card_summary(result, "s.txt")), arg = "path"),
    list(
      call = quote(write_card_summary(result, path, card = "Bad-Name")),
      arg = "card"
    ),
    list(
      call = quote(write_card_summary(
        result, file.path(dirname(path), "Bad-Name.json")
      )),
      arg = "card"
    ),
    list(
      call = quote(write_card_summary(result, path, benchmark = list())),
      arg = "benchmark"
    )
  )
  for (case in cases) {
    expect_error(
      eval(case$call), paste0("`", case$arg, "`"),
      fixed = TRUE, info = deparse(case$call)
    )
  }
  # `result` cannot be NULL, so its message does not offer it
  for (bad in list(NULL, list())) {
    message <- tryCatch(
      write_card_summary(bad, path),
      error = conditionMessage
    )
    expect_match(message, "must be a validation result or a path to one,")
    expect_no_match(message, "or `NULL`,")
  }
  local_mocked_bindings(
    check_installed = function(pkg, reason = NULL, ...) {
      cli::cli_abort("The package \"{pkg}\" is required {reason}")
    },
    .package = "rlang"
  )
  expect_error(
    write_card_summary(result, path),
    "\"jsonlite\" is required to write a card summary",
    fixed = TRUE
  )
  expect_false(file.exists(path))
})

test_that("a result without numbers or verdicts is written with empty stages", {
  skip_card_summary()
  result <- summary_base_result()
  result$numbers <- NULL
  result$verdicts <- NULL
  result$headline <- list(
    state = "incomplete", stages = character(),
    text = "incomplete (no verdicts: a stage could not be read )"
  )
  json <- summary_of(result)

  expect_identical(json$headline$state, "incomplete")
  expect_identical(json$headline$text, result$headline$text)
  expect_identical(json$headline$stages, list())
  for (stage in json$stages) {
    expect_length(stage$numbers, 0L)
    expect_length(stage$verdicts, 0L)
  }
  # a judged stage that ran but has no verdict rows has no verdict
  expect_null(summary_stage(json, "recovery")$verdict)
  expect_identical(summary_stage(json, "run_record")$verdict, "reported")
})

test_that("changes and benchmark are always keys, null when absent", {
  skip_card_summary()
  result <- summary_base_result()
  json <- summary_of(result)
  expect_true(all(c("changes", "benchmark") %in% names(json)))
  expect_null(json$changes)
  expect_null(json$benchmark)

  dir <- withr::local_tempdir()
  plan <- small_validation_plan()
  mock_validation(plan, dir, validation_mock_fitter())
  later <- mock_validation(plan, dir, validation_mock_fitter(),
    previous = file.path(dir, "result.rds")
  )
  later$changes$moved <- FALSE
  later$changes$moved[1:2] <- TRUE
  changes <- summary_of(later)$changes
  expect_named(changes, c(
    "old_bmm", "new_bmm", "n_compared", "n_moved", "mcse_multiplier"
  ))
  expect_identical(changes$n_moved, 2L)
  expect_identical(changes$n_compared, attr(later$changes, "n_compared"))
  expect_identical(changes$new_bmm, later$run_info$bmm_version[[1L]])
})

test_that("a benchmark is copied from its record, the result unchanged", {
  skip_card_summary()
  result <- summary_base_result()
  kept <- result
  record <- hand_benchmark_record(result)
  dir <- withr::local_tempdir()
  path <- file.path(dir, "mock.json")
  write_card_summary(result, path, benchmark = record)
  expect_identical(result, kept)
  json <- jsonlite::read_json(path, simplifyVector = FALSE)
  benchmark <- json$benchmark

  expect_named(benchmark, c("record", "date", "machine", "implementations"))
  # where write_benchmark_record() writes the CSV under a site's cards
  # folder: the folder is the card's name, here the file's
  expect_identical(benchmark$record, "cards/mock/benchmark-summary.csv")
  expect_identical(benchmark$date, "2026-01-01")
  machine <- record$machine
  expect_identical(benchmark$machine, list(
    cpu_model = machine$cpu_model, cores = machine$cores,
    cmdstan_version = machine$cmdstan_version,
    load_start = machine$load_start, load_end = machine$load_end,
    publishable = machine$publishable
  ))
  columns <- list(
    implementation = NA_character_, threads = NA_integer_,
    us_per_gradient_median = NA_real_, us_per_gradient_mad = NA_real_,
    us_per_gradient_warmup_median = NA_real_,
    ess_bulk_per_chain_sec_sampling_median = NA_real_,
    ess_tail_per_chain_sec_sampling_median = NA_real_, speedup = NA_real_
  )
  for (implementation in benchmark$implementations) {
    expect_named(implementation, names(columns))
  }
  written <- summary_rows(benchmark$implementations, columns)
  expected <- as.data.frame(record$summary[names(columns)])
  for (column in names(columns)) {
    expect_equal(written[[column]], expected[[column]], info = column)
  }
  expect_no_local_bytes(path)

  # a benchmark_model() result writes what its record writes
  again <- file.path(dir, "again", "mock.json")
  from_result <- structure(
    tibble::tibble(implementation = "current:1"),
    class = c("bmmtools_benchmark", "tbl_df", "tbl", "data.frame"),
    record = record
  )
  write_card_summary(result, again, benchmark = from_result)
  expect_identical(readLines(again), readLines(path))
  expect_identical(result, kept)
})

test_that("the benchmark's path follows the card's name, not the model's", {
  skip_card_summary()
  result <- summary_base_result()
  record <- hand_benchmark_record(result)
  dir <- withr::local_tempdir()
  # the base's path for a card named like its model is cards/<model>/..., and
  # a card of another name has its own folder
  cases <- list(
    like_the_model = list(
      card = record$model,
      record = paste0("cards/", record$model, "/benchmark-summary.csv")
    ),
    other_name = list(
      card = "second_card", record = "cards/second_card/benchmark-summary.csv"
    )
  )
  for (case in names(cases)) {
    path <- file.path(dir, paste0(case, ".json"))
    write_card_summary(
      result, path, card = cases[[case]]$card, benchmark = record
    )
    json <- jsonlite::read_json(path, simplifyVector = FALSE)
    expect_identical(json$card, cases[[case]]$card, info = case)
    expect_identical(json$benchmark$record, cases[[case]]$record, info = case)
  }
})

test_that("the end load follows the start load, a number or null", {
  skip_card_summary()
  result <- summary_base_result()
  dir <- withr::local_tempdir()
  for (end in list(2.5, NA_real_)) {
    path <- file.path(dir, "mock.json")
    write_card_summary(
      result, path, benchmark = hand_benchmark_record(result, load_end = end)
    )
    json <- jsonlite::read_json(path, simplifyVector = FALSE)
    machine <- json$benchmark$machine
    expect_identical(
      names(machine),
      c("cpu_model", "cores", "cmdstan_version", "load_start", "load_end",
        "publishable")
    )
    expect_identical(machine$load_end, if (is.na(end)) NULL else end)
  }
})

test_that("an array of one element stays an array", {
  skip_card_summary()
  result <- summary_base_result()
  result$headline$stages <- "sbc"
  result$plan$grid <- data.frame(n_subjects = 5L, n_trials = 10L)
  json <- summary_of(result)
  expect_identical(json$headline$stages, list("sbc"))
  expect_identical(json$data_requirements$grid_trials, list(10L))
})

test_that("the two stored cards are summarised as they were run", {
  skip_if_not_installed("jsonlite")
  skip_if_not_installed("SBC")
  # the article assets are not in the built package
  assets <- test_path("..", "..", "vignettes", "articles", "assets", "cards")
  for (card in c("ezdm", "mixture2p")) {
    file <- file.path(assets, paste0(card, ".rds"))
    skip_if_not(file.exists(file))
    result <- readRDS(file)
    path <- file.path(withr::local_tempdir(), paste0(card, ".json"))
    write_card_summary(file, path)
    json <- jsonlite::read_json(path, simplifyVector = FALSE)

    expect_identical(json$card, card)
    expect_identical(json$headline$state, "not validated", info = card)
    read_off <- result$verdicts[result$verdicts$stage == "data_requirements", ]
    expect_equal(json$data_requirements$minimum_trials, read_off$value[[1L]])
    expect_equal(json$data_requirements$minimum_trials, 300, info = card)

    numbers <- do.call(rbind, lapply(json$stages, function(s) {
      rows <- summary_rows(
        s$numbers, list(metric = NA_character_, value = NA_real_)
      )
      if (nrow(rows) > 0L) cbind(stage = s$stage, rows)
    }))
    # the numbers the run stored, which the summary reads rather than
    # recomputes
    ref <- as.data.frame(result$numbers)
    ref <- ref[order(match(ref$stage, result$stages$stage)), ]
    expect_identical(numbers$metric, ref$metric, info = card)
    expect_identical(is.na(numbers$value), is.na(ref$value), info = card)
    expect_equal(numbers$value, ref$value, tolerance = 1e-12, info = card)

    expect_no_local_bytes(path)
  }
})


# The agreement stage's reference and compared cell. The mock plan has the
# designs 5 x 10 and 6 x 20 with two replications each, so the largest design
# is "6 x 20" (6 subjects, 20 trials) and its first replication is 1.

reference_results <- new.env(parent = emptyenv())
reference_result <- function() {
  if (is.null(reference_results$with)) {
    reference_results$with <- mock_validation(
      small_validation_plan(reference = summary_reference()),
      tempfile("reference-"), validation_mock_fitter()
    )
  }
  reference_results$with
}

expected_cell <- list(
  condition = "6 x 20", n_subjects = 6L, n_trials = 20L, replication = 1L
)

test_that("the compared cell is the largest design's first fitted fit", {
  skip_card_summary()
  result <- reference_result()
  cells <- attr(result$recovery, "cells")
  # the precondition of the expectation: the 6 x 20 design (row 2 of the
  # grid) was fitted
  expect_true(all(cells$status[cells$condition == "row-2"] == "ok"))
  expect_identical(result$compared_cell, expected_cell)
})

test_that("the agreement rows of the numbers carry the compared design", {
  skip_card_summary()
  numbers <- card_numbers(reference_result())
  rows <- numbers[numbers$stage == "agreement", ]
  fit_rows <- rows[rows$metric != "seconds", ]
  expect_gt(nrow(fit_rows), 0L)
  expect_identical(unique(fit_rows$condition), "6 x 20")
  # the stage's time belongs to no design
  expect_true(is.na(rows$condition[rows$metric == "seconds"]))
})

test_that("the summary's agreement object names the reference and the cell", {
  skip_card_summary()
  json <- summary_of(reference_result())
  expect_identical(json$schema_version, "1")
  agreement <- json$agreement
  expect_setequal(
    names(agreement),
    c("source", "package", "version", "call", "date", "compared")
  )
  # each field is an array, also with one value; the values are those of
  # summary_reference()
  expect_identical(agreement$source, list("mixtur"))
  expect_identical(agreement$package, list("mixtur"))
  expect_identical(agreement$version, list("1.2.3"))
  expect_identical(agreement$call, list("mixtur::fit_mixtur()"))
  expect_identical(agreement$date, list("2026-10-24"))
  expect_identical(agreement$compared, expected_cell)
  expect_false("data_hash" %in% names(agreement))
  rows <- summary_stage(json, "agreement")$numbers
  labels <- vapply(rows, function(r) r$condition %||% NA_character_, "")
  expect_gt(sum(!is.na(labels)), 0L)
  expect_true(all(labels[!is.na(labels)] == "6 x 20"))
})

test_that("a plan without a reference writes a null agreement", {
  skip_card_summary()
  json <- summary_of(summary_base_result())
  expect_true("agreement" %in% names(json))
  expect_null(json$agreement)
  expect_false("compared_cell" %in% names(summary_base_result()))
})

test_that("a column with two values is an array of two", {
  skip_card_summary()
  reference <- summary_reference()
  reference$package <- c("mixtur", "other")
  result <- mock_validation(
    small_validation_plan(reference = reference),
    withr::local_tempdir(), validation_mock_fitter()
  )
  agreement <- summary_of(result)$agreement
  expect_identical(agreement$package, list("mixtur", "other"))
  expect_identical(agreement$version, list("1.2.3"))
  expect_identical(agreement$source, list("mixtur"))
})

test_that("a local path in the reference's call is not written", {
  skip_card_summary()
  reference <- summary_reference()
  home <- path.expand("~")
  reference$call <- paste0("fit('", home, "/data/trials.csv')")
  result <- mock_validation(
    small_validation_plan(reference = reference),
    withr::local_tempdir(), validation_mock_fitter()
  )
  path <- file.path(withr::local_tempdir(), "s.json")
  write_card_summary(result, path)
  expect_no_local_bytes(path, extra = home)
  expect_identical(
    jsonlite::read_json(path)$agreement$call, list("fit('trials.csv')")
  )
})

test_that("an older result still writes, and re-judging records its cell", {
  skip_card_summary()
  old <- reference_result()
  old$compared_cell <- NULL
  old$numbers$condition[old$numbers$stage == "agreement"] <- NA_character_

  json <- summary_of(old)
  expect_identical(json$agreement$package, list("mixtur"))
  expect_true("compared" %in% names(json$agreement))
  expect_null(json$agreement$compared)

  again <- rejudge_validation(old)
  expect_identical(again$compared_cell, expected_cell)
  rows <- again$numbers[
    again$numbers$stage == "agreement" & again$numbers$metric != "seconds",
  ]
  expect_identical(unique(rows$condition), "6 x 20")
  expect_identical(summary_of(again)$agreement$compared, expected_cell)
})

test_that("the plan of a stored result keeps its hash through re-judging", {
  skip_if_not_installed("SBC")
  assets <- test_path("..", "..", "vignettes", "articles", "assets", "cards")
  file <- file.path(assets, "mixture2p.rds")
  skip_if_not(file.exists(file))
  stored <- readRDS(file)
  # the hash is the one stored with the result
  expect_identical(stored$plan$hash, plan_hash(stored$plan))
  again <- rejudge_validation(stored)
  expect_identical(again$plan$hash, stored$plan$hash)
  expect_identical(plan_hash(again$plan), stored$plan$hash)
})

test_that("a run whose first replication did not fit compares the next", {
  skip_card_summary()
  cells <- attr(reference_result()$recovery, "cells")
  # the seed of replication 1 of the 6 x 20 design in an unfailed run of the
  # same plan; the failing fit is that cell's, not a prior-only fit's
  seed <- cells$seed[cells$condition == "row-2" & cells$replication == 1L]
  fails <- eval(bquote(function(data, dots, prior) {
    !identical(dots$sample_prior, "only") && identical(dots$seed, .(seed))
  }))
  run <- collect_warnings(mock_validation(
    small_validation_plan(reference = summary_reference()),
    withr::local_tempdir(), validation_mock_fitter(fail_on = fails)
  ))
  expect_match(run$warnings, "1 cell failed to fit", all = FALSE)
  result <- run$value
  stages <- result$stages
  expect_identical(stages$status[stages$stage == "agreement"], "ok")
  expect_identical(
    result$compared_cell,
    list(
      condition = "6 x 20", n_subjects = 6L, n_trials = 20L, replication = 2L
    )
  )
  rows <- result$numbers[
    result$numbers$stage == "agreement" & result$numbers$metric == "estimate",
  ]
  expect_identical(rows$term, c("kappa", "thetat"))
  expect_identical(summary_of(result)$agreement$compared$replication, 2L)
})

test_that("a missing or empty provenance value is no value; a date is a day", {
  skip_card_summary()
  reference <- summary_reference()
  reference$version <- c("1.2.3", NA)
  reference$source <- c("", "  ")
  reference$call <- c("\t", "\t")
  reference$package <- c("mixtur", "mixtur")
  reference$date <- as.POSIXct(
    c("2026-10-24 23:30:00", "2026-10-24 01:00:00"), tz = "UTC"
  )
  result <- mock_validation(
    small_validation_plan(reference = reference),
    withr::local_tempdir(), validation_mock_fitter()
  )
  agreement <- summary_of(result)$agreement
  expect_identical(agreement$version, list("1.2.3"))
  expect_identical(agreement$source, list())
  expect_identical(agreement$call, list())
  expect_identical(agreement$package, list("mixtur"))
  expect_identical(agreement$date, list("2026-10-24"))
  expect_identical(
    summary_of(reference_result())$agreement$date, list("2026-10-24")
  )
})

test_that("an older result still matches a new one on its agreement numbers", {
  skip_card_summary()
  new <- reference_result()
  old <- new
  old$compared_cell <- NULL
  old$numbers$condition[old$numbers$stage == "agreement"] <- NA_character_
  changes <- compare_validations(old, new)
  rows <- changes[changes$stage == "agreement", ]
  # one row per agreement number of the new result, each present in both
  expect_identical(nrow(rows), sum(new$numbers$stage == "agreement"))
  expect_false(anyNA(rows$moved))
  expect_true(all(!rows$moved))
  # nothing else is lost: as many numbers are compared as the new result has
  expect_identical(attr(changes, "n_compared"), nrow(new$numbers))
})

test_that("results compared on different cells stay unmatched", {
  skip_card_summary()
  new <- reference_result()
  other <- new
  other$numbers$condition[
    other$numbers$stage == "agreement" & other$numbers$metric != "seconds"
  ] <- "5 x 10"
  changes <- compare_validations(other, new)
  rows <- changes[
    changes$stage == "agreement" & changes$metric != "seconds",
  ]
  expect_true(all(is.na(rows$moved)))
})

test_that("a stage the run did not have is not run, with its reason", {
  skip_card_summary()
  assets <- test_path("..", "..", "vignettes", "articles", "assets", "cards")
  file <- file.path(assets, "ezdm.rds")
  skip_if_not(file.exists(file))
  json <- summary_of(rejudge_validation(readRDS(file)), card = "ezdm")
  # the card was run by bmmtools 0.3.0, which had no posterior checks
  stage <- summary_stage(json, "posterior_checks")
  expect_identical(stage$status, "not run")
  expect_identical(
    stage$reason, "the run by bmmtools 0.3.0 had no such stage"
  )
  expect_null(stage$verdict)
  expect_length(stage$numbers, 0L)
  # ezdm meets every criterion of the stages that ran
  expect_identical(json$headline$state, "validated")
})
